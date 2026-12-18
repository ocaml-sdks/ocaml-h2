Unreleased
--------------

- h2 (server): add `Server_connection.goaway` for graceful shutdown (`NO_ERROR`,
  refusing new streams with `REFUSED_STREAM` while letting in-flight streams
  finish) and explicit error `GOAWAY` frames (e.g. `ENHANCE_YOUR_CALM`)
- h2 (server): expose received request trailers via `Reqd.request_trailers`
- h2 (server): do not treat a second `HEADERS` frame on a stream whose initial
  `HEADERS` failed validation (`Open FullHeaders`) as trailers, avoiding an
  `Assert_failure` in `Reqd.deliver_trailer_headers`
- h2 (server): support sending 1xx informational responses (e.g.
  `100 Continue`) before the final response
- h2 (server): reject requests whose total `DATA` payload length is shorter
  than the declared `Content-Length` when `END_STREAM` arrives (on initial
  `HEADERS`, on `DATA`, or on trailing `HEADERS`), per RFC 9113 §8.1.1
- h2 (server): immediately credit back flow-control window for padding bytes
  (and the Pad Length field) in padded `DATA` frames, which are stripped during
  frame parsing and never passed to `done_reading`
- h2 (server): do not prematurely close an open stream as `Finished` on
  receiving trailing `HEADERS`; move it to `HalfClosed` when the server has
  not responded yet (or `Finished` once the response is complete) only after
  valid trailers finish decoding, allowing `CONTINUATION` trailers and
  responses sent after request trailers
- h2: refund queued unread request-body bytes to the server's connection
  flow-control window when a stream closes (draining and closing the reader
  on reset, and keeping the bytes readable on normal finish without
  double-crediting)
- h2: a stream error for a closed stream that the client still tracks no
  longer calls the request's error handler, as for one it no longer tracks.
  A request that ended, for example with the server's RST_STREAM with
  NO_ERROR, got an error from a later frame in error only if the frame came
  within a few reads, so the outcome depended on how the server's bytes were
  split across reads
- h2: the reader reads each frame header after the connection preface
  itself, and the payload of a DATA or HEADERS frame without padding or
  priority, or of a WINDOW_UPDATE frame, when the input holds all of it.
  Other payloads still go through the Angstrom parsers. Reading a frame went
  through several Angstrom combinators and allocated about 240 words; a
  small DATA or HEADERS frame now allocates about 35, in about a third of the
  time
- h2: `Body.Reader.schedule_read_in_place`, a read that gets the bytes of a
  DATA frame where they were read, in the runtime's buffer, rather than a copy.
  The slice is valid only as long as the runtime leaves that buffer as it is,
  in general until `on_read` returns. Bytes that come while no read is
  scheduled are copied, as before. The parser no longer copies a DATA payload:
  the connection copies it when it is to be kept
- h2: until a stream has a priority other than the default one, the write
  scheduler keeps the streams with something to send in a plain queue and
  serves them in turn, and uses the priority tree only from then on. The
  tree's persistent priority queues were rebuilt several times in each
  stream's life, at a cost that grew with the number of open streams
- hpack: a dynamic table starts with room for the entries its size can hold,
  one per 32 bytes, and the encoder's table of names with as many buckets.
  Both were sized one per byte: 96 KiB of the OCaml heap per HTTP/2
  connection at the default 4,096 bytes
- h2 (client): the buffer of a request body is `request_body_buffer_size`
  bytes, 4 KiB by default, where it was the peer's
  `SETTINGS_MAX_FRAME_SIZE`, up to 16 MiB. It grows if a write needs more
- h2: a block of trailers is decoded in a buffer the size of the fragment
  in its HEADERS frame, as the first block is, not in a 4 KiB buffer
- h2 (server): hold back the credit for the bytes of a request body read
  until it reaches half the window, up to 1 MiB, and send it in one
  WINDOW_UPDATE frame, where each read sent two, one for the connection and
  one for the stream
- h2: the table of a connection's streams starts with 64 buckets instead of
  65,536, which took 512 KiB per connection
- h2: a write operation carries the frames of several streams, up to 64 KiB.
  The scheduler stopped at the first stream that wrote, so k streams with a
  message each took k write operations
- h2: the write scheduler keeps in its queues only the streams that have
  something to send, and the streams they depend on. It walked every open
  stream, including those with nothing to send, at each write operation, so
  the cost of a write grew with the number of open streams
- h2: a change of `SETTINGS_INITIAL_WINDOW_SIZE` adjusts the windows of the
  streams that are not closed. A closed stream stays in the table for some
  reads, so a change that overflowed its window was a connection error or
  not, depending on how the input had been read
- h2: a frame larger than `SETTINGS_MAX_FRAME_SIZE` gives FRAME_SIZE_ERROR
  however the input is cut, and the frames that follow it are read. When
  its payload was all in the buffer, the frame was skipped but later reads
  could give a FRAME_SIZE_ERROR of their own; a read that held the end of
  the payload and the next frame hit `assert false`; and parsing resumed
  with the connection preface, so the next frame was refused
- h2 (client): when the connection ends after a response ended but before
  the request body did, the response stands, and its body is read to its
  end; the stream failed with `` `Malformed_response "unexpected eof" ``
- h2 (server): a response to a stream that the client reset, which the
  request handler cannot see coming, is dropped; it hit `assert false` in
  `Reqd`. `Reqd.respond_with_streaming` then gives a closed body.
  `Reqd.push` on a closed stream gives `` Error `Stream_cant_push ``, and
  `Reqd.response_exn` raises `Failure`, where both hit `assert false`.
  `Reqd.schedule_trailers` drops the trailers of a reset stream, where it
  raised `Failure`
- h2 (client): after the server's GOAWAY, once no stream is left, the
  frames that follow are not read, whether they came in the same read as
  the GOAWAY frame or later, and the end of the connection is no error. A
  frame in error in the same read, or the server closing the connection
  before the client's GOAWAY was written, made a connection error of a
  graceful shutdown
- h2 (client): set the last stream identifier of the GOAWAY frames that the
  client sends to the last stream the server pushed (0 if none), instead of
  the last stream the client opened
- h2 (client): handle GOAWAY frames from the server gracefully. Streams above
  the frame's last stream identifier fail with
  `` `Protocol_error (RefusedStream, _) `` (safe to retry); with NO_ERROR, the
  other streams go on, and the connection is shut down once they have
  completed, instead of at once. A GOAWAY frame with another error code fails
  all the streams with it. `request` fails, with `RefusedStream`, once a
  GOAWAY frame has been received or sent (after `shutdown` or a connection
  error); `Client_connection.is_going_away` tells whether that is the case
  ([#240](https://github.com/anmonteiro/ocaml-h2/issues/240))
- h2 (client): when the response ends while the request body is still open,
  keep the stream "half-closed (remote)" and close it once the request body
  ends. A response ending with HEADERS or DATA left the stream open until the
  connection closed; a response ending with trailers closed the stream at
  once, and the rest of the request body was never sent. A DATA frame received
  after the response ended is now a stream error (STREAM_CLOSED), a HEADERS
  frame a connection error (STREAM_CLOSED)
- h2 (client): accept response trailers split over HEADERS and CONTINUATION
  frames. The stream was closed after the HEADERS frame, and the CONTINUATION
  frame caused a connection error
- h2: a connection error fails the streams still open. They were not told:
  in the client, their response bodies waited for ever, unless the runtime
  called `read_eof` afterwards; in the server, their request bodies waited
  for ever, and the error handler was not called
- h2 (client): hold back the credit for the bytes read until it reaches half
  the window, up to 1 MiB, and send it in one WINDOW_UPDATE frame, where
  each read sent two, one for the connection and one for the stream. The
  connection's threshold comes from its own window, so that a connection
  window smaller than the streams' still gets its credit in time. A closed
  stream gets no more WINDOW_UPDATE frames
- h2: `Body.Reader` keeps the chunks not read yet in a queue, where it used
  a Faraday: a read took the list of all the chunks waiting, then used the
  first. With a large stream window, many chunks wait, and each read cost
  in proportion to their number. Readers no longer allocate a buffer that
  they did not use either: `Config.request_body_buffer_size` is not used
- h2 (client): drop interim (1xx) responses, such as 100 Continue or 103
  Early Hints, and wait for the final response, instead of taking the first
  for the response and rejecting the final one as trailers. An interim
  response that ends the stream is malformed
- h2 (server): close the stream of a response without a body
  (`respond_with_string`/`respond_with_bigstring` with an empty body) sent
  after the request has ended, as for other responses. The stream stayed
  open, and kept counting toward `max_concurrent_streams`: once that many
  such responses were sent, new requests were refused
- h2 (server): accept a DATA frame that uses up exactly the space left in the
  connection's flow-control window. The frame was deducted from the window
  before the check, so a frame larger than half the space left was refused
  with a stream error (FLOW_CONTROL_ERROR)
- h2: add `Config.initial_connection_window_size`, the size of the
  connection's flow-control window for receiving, which was always
  `initial_window_size`. A larger connection window lets other streams go on
  while one stream's body is not read. The default, `None`, keeps the
  connection window equal to `initial_window_size`
- h2 (client): add `Client_connection.cancel_request`, which resets the stream
  of one request with RST_STREAM (CANCEL by default), given its request body.
  The request body is closed (pending flushes get `` `Closed ``), and the
  unread part of the response body is dropped and given back to the
  connection's flow-control window
  ([#279](https://github.com/anmonteiro/ocaml-h2/issues/279))
- h2 (client): set the last stream identifier of the GOAWAY frames that the
  client sends to the last stream the server pushed (0 if none), instead of
  the last stream the client opened
- h2 (client): handle GOAWAY frames from the server gracefully. Streams above
  the frame's last stream identifier fail with
  `` `Protocol_error (RefusedStream, _) `` (safe to retry); with NO_ERROR, the
  other streams go on, and the connection is shut down once they have
  completed, instead of at once. A GOAWAY frame with another error code fails
  all the streams with it. `request` fails, with `RefusedStream`, once a
  GOAWAY frame has been received or sent (after `shutdown` or a connection
  error); `Client_connection.is_going_away` tells whether that is the case
  ([#240](https://github.com/anmonteiro/ocaml-h2/issues/240))
- h2 (client): handle the frames that the server sent for a stream before it
  got the client's RST_STREAM frame. Header blocks (HEADERS, PUSH_PROMISE,
  CONTINUATION) are decoded, to keep the HPACK decoder in sync, then
  dropped, instead of causing a connection error or being dropped undecoded;
  the bytes of DATA frames are given back to the connection's flow-control
  window, also once the stream is no longer tracked; a PUSH_PROMISE frame on
  such a stream gets its promised stream reset. No stream-level WINDOW_UPDATE
  is sent for a reset stream when its response body is read
- h2 (client): when the response ends while the request body is still open,
  keep the stream "half-closed (remote)" and close it once the request body
  ends. A response ending with HEADERS or DATA left the stream open until the
  connection closed; a response ending with trailers closed the stream at
  once, and the rest of the request body was never sent. A DATA frame received
  after the response ended is now a stream error (STREAM_CLOSED), a HEADERS
  frame a connection error (STREAM_CLOSED)
- h2 (client): accept response trailers split over HEADERS and CONTINUATION
  frames. The stream was closed after the HEADERS frame, and the CONTINUATION
  frame caused a connection error
- h2 (client): call pending PING callbacks with `` Error `EOF `` when the
  connection shuts down (`shutdown`, a connection error, or a GOAWAY frame
  from the server), as on an unexpected EOF. They were never called
- h2: don't end a request or response body early when it is closed with bytes
  that the peer's flow-control window doesn't let through yet: END_STREAM now
  waits for them
  ([#278](https://github.com/anmonteiro/ocaml-h2/issues/278))
- hpack: an entry larger than the dynamic table empties the table and is not
  added to it; the encoder still recorded it, then referred to an entry the
  decoder never had and computed wrong indices for the entries added after
  it, which the decoder rejects
- hpack, h2: the encoder tells the decoder of a change to the size of its
  dynamic table, at the start of the next header block, as RFC 7541 requires
  (the smallest size since the last block, then the final one). It used to
  apply a new `SETTINGS_HEADER_TABLE_SIZE` silently; after a reduction,
  RFC 9113 makes the next header block a `COMPRESSION_ERROR` if it does not
  start with the update. The encoder also keeps its table to 4,096 bytes,
  the initial size, when the peer allows more. New function
  `Hpack.Encoder.start_block`
- hpack: the decoder treats an integer longer than four octets after its
  prefix as a decoding error, as RFC 7541 allows for integers beyond an
  implementation's limits. A longer one could overflow and become negative,
  and a negative index raised `Invalid_argument` out of the parser: a peer
  could make `read` raise with a malformed header block
- hpack: a NUL byte in a Huffman-coded string is decoded, where it was
  dropped: the decoding table marked the transitions that output no
  symbol with `'\000'`, which is also a symbol. The table now marks them
  with -1 ([#275](https://github.com/anmonteiro/ocaml-h2/issues/275))
- h2: check header names and values as RFC 9113 §8.2 asks: a name that is
  not a token (RFC 9110 §5.1), such as one with control characters, spaces,
  delimiters like `{`, uppercase letters or bytes from 0x80, or a value
  with NUL, CR or LF, makes a request or a response malformed, as
  do the connection-specific headers `Keep-Alive`, `Proxy-Connection`,
  `Transfer-Encoding` and `Upgrade`, besides `Connection`
- h2 (client): reject malformed response headers, which were not checked:
  the error handler gets `` `Malformed_response ``, and the response
  handler is not called. Invalid trailers give an error that says what is
  wrong with them, where every case was reported as a pseudo-header field
- h2 (server): an h2c upgrade drops the connection-specific headers of the
  HTTP/1.1 request and those that its `Connection` header names, such as
  `HTTP2-Settings`, where it only dropped `Connection`
- h2: a content-length must be made of digits (RFC 9110 §8.6), where
  `0x10`, `+5` or `1_0` were read as numbers; several content-length
  headers with different values make the message invalid, where its
  length was taken as unknown
- h2 (client): a response whose body is shorter than its content-length
  is malformed (RFC 9113 §8.1.1), whether the stream ends with its
  HEADERS, a DATA frame or trailers, except for the responses that have
  no content: to a HEAD request, 204 and 304. Only longer bodies were
  rejected
- h2: the largest frame that a connection sends is 16,384 octets until the
  peer's SETTINGS_MAX_FRAME_SIZE says otherwise. It was the largest frame
  that the connection accepts, `Config.read_buffer_size`: with a value above
  16,384, a peer that kept the default got frames larger than it allows,
  which RFC 9113 §4.2 makes a FRAME_SIZE_ERROR
- h2: after a connection error, the frames that follow in the bytes already
  read are not processed (RFC 9113 §5.4.1): the reader closes at once, where
  it closed once the GOAWAY frame was written. A response, or a request,
  that came in the same read as the error was processed. A frame cut short
  in those bytes no longer leaves the reader asking for more input after the
  end of the input
- h2: a HEADERS frame with an empty header block fragment, the block coming
  in CONTINUATION frames, made `read` raise `Failure` (Angstrom refuses an
  initial buffer of 0 bytes). The buffer has at least 2 bytes now: Angstrom
  cannot grow a buffer of 1 byte, and loops for ever
- h2: a response whose `:status` is not three digits, or is below 100, is
  malformed. The client raised `Failure` out of `read`, from
  `Status.of_string`
- h2: setting values from 2^31 up are read as unsigned. They were negative:
  a HEADER_TABLE_SIZE of 0xffffffff made `read` raise `Invalid_argument`
  from the HPACK encoder, in the client and the server
- h2 (client): frames for a closed stream are handled the same whether the
  stream is still tracked or not: header blocks are decoded and dropped,
  the bytes of DATA frames go back to the connection's window, and a
  PUSH_PROMISE frame gets its promised stream reset. While the stream was
  tracked, a HEADERS or PUSH_PROMISE frame after its response was a
  connection error, and a DATA frame called the request's error handler, so
  the outcome depended on how the server's bytes were split across reads
- h2: `Client_connection.request` takes an optional `~end_stream` argument.
  With `~end_stream:true`, the request has no body: its HEADERS frame carries
  the END_STREAM flag, rather than an empty DATA frame ending the stream once
  the request body is closed. Some servers, such as lighttpd, reject a GET
  request ended by a DATA frame.
- h2: in the client, an error that the bytes given with the end of the input
  hold, such as a frame too large, is reported as it would be had the bytes
  come before the end, rather than hidden by the end's PROTOCOL_ERROR
  ("unexpected eof"); a frame cut short by the end still gives the latter
- h2: in the client, a stream error after the response's headers, such as
  trailers that are malformed or that do not end the stream, calls the
  request's error handler before it closes the response body. A read that
  waited got `on_eof` first, as if the body had ended well, so a body cut
  short looked whole, or malformed trailers were dropped without an error
- h2 (client): the header block of trailers without END_STREAM, which make
  the response malformed, is decoded before it is dropped, as for a reset
  stream: dropped undecoded, it left the HPACK decoder out of step with the
  server's encoder, and the header blocks that followed, on any stream,
  could decode to other headers
- h2: the streams are gone through in the order of their identifiers, as
  when the client fails them all at an unexpected end of the input, or when
  a SETTINGS frame changes their windows, rather than in the order of a
  randomized table, which changed from one run to the next

0.13.0 2024-09-04
--------------

- h2: surface (body) write failures through `flush`
  ([#247](https://github.com/anmonteiro/ocaml-h2/pull/247))
    - `Body.Writer.flush` now takes a callback of the type
       ``([ `Written | ` Closed] -> unit)``, informing the caller whether the
       previous writes have been written or whether the output channel was
       closed.

0.12.0 2024-06-23
--------------

- hpack: fix huffman encoding for codes > 24bit
  ([#229](https://github.com/anmonteiro/ocaml-h2/pull/229))
- h2-eio: don't require `Eio_unix.stream_socket_ty`, allowing the use of mock
  sockets ([#236](https://github.com/anmonteiro/gluten/pull/236))
- h2: drop the dependency on `httpaf`, use
  [`httpun-types`](https://ocaml.org/p/httpun-types/latest) instead
([#243](https://github.com/anmonteiro/ocaml-h2/pull/243))
- hpack: use `String.unsafe_get` when the string length is known
  ([#244](https://github.com/anmonteiro/ocaml-h2/pull/244))

0.11.0 2023-10-26
--------------

- h2-eio: adapt to Eio v0.12
  ([#225](https://github.com/anmonteiro/ocaml-h2/pull/225))
- h2-eio: track sw for gluten
  ([#215](https://github.com/anmonteiro/ocaml-h2/pull/215))
- h2: Add hpack {= version} constraint
  ([#214](https://github.com/anmonteiro/ocaml-h2/pull/214))
- h2, hpack, h2-async: Add opam constraints for angstrom and gluten-async
  ([#212](https://github.com/anmonteiro/ocaml-h2/pull/212))
- h2: read available `Body.Reader.t` immediately upon calling
  `Body.Reader.schedule_read`
  ([#238](https://github.com/anmonteiro/ocaml-h2/pull/238))

0.10.0 2023-03-17
---------------

- hpack: fix a case where hpack would raise an array out of bounds exception
  ([#183](https://github.com/anmonteiro/ocaml-h2/pull/183))
  ([@jonathanjameswatson](https://github.com/jonathanjameswatson))
- h2: (client) handle multiple RST_STREAM frames
  ([#184](https://github.com/anmonteiro/ocaml-h2/pull/184))
  ([@jonathanjameswatson](https://github.com/jonathanjameswatson))
- h2: (client) Fix a race condition with `~flush_headers_immediately:false` and
  empty request bodies
  ([#186](https://github.com/anmonteiro/ocaml-h2/pull/186))
- h2: Make `H2.Reqd.error_code` part of the public interface
  ([#188](https://github.com/anmonteiro/ocaml-h2/pull/188))
- h2: Add `~request_method` argument to `H2.Method.body_length`
  ([#190](https://github.com/anmonteiro/ocaml-h2/pull/190))
  ([@jonathanjameswatson](https://github.com/jonathanjameswatson))
- h2: Don't send any frames on a stream after an `RST_STREAM` frame
  ([#187](https://github.com/anmonteiro/ocaml-h2/pull/187),
  [#194](https://github.com/anmonteiro/ocaml-h2/pull/194))
- h2: call error handler on the client if the remote peer closes the
  commmunication channel
  ([#177](https://github.com/anmonteiro/ocaml-h2/pull/177),
  [#196](https://github.com/anmonteiro/ocaml-h2/pull/194))
- h2: when reprioritizing a stream, respect its new priority (accounts for
  inferred default priority when a dependent stream is not in the tree
  ([RFC7540§5.3.1](https://www.rfc-editor.org/rfc/rfc7540.html#section-5.3.1)))
  ([#200](https://github.com/anmonteiro/ocaml-h2/pull/200))
- h2: don't remove parent streams from the scheduler if they have children
  ([#201](https://github.com/anmonteiro/ocaml-h2/pull/201))
- h2: don't schedule streams as dependencies of others marked for removal
  ([#205](https://github.com/anmonteiro/ocaml-h2/pull/205))
- h2: revise scheduling algorithm to avoid starvation
  ([#199](https://github.com/anmonteiro/ocaml-h2/pull/199),
  [#204](https://github.com/anmonteiro/ocaml-h2/pull/204), reported in
  [#162](https://github.com/anmonteiro/ocaml-h2/issues/162), thanks
  [@quernd](https://github.com/quernd))
- h2-eio: adapt to the next gluten-eio version
  ([#210](https://github.com/anmonteiro/ocaml-h2/pull/210))

0.9.0 2022-08-14
---------------

- h2: Fix tests on 32-bit platforms
  ([#152](https://github.com/anmonteiro/ocaml-h2/pull/152))
- h2-mirage: adapt to Conduit v4 and remove `H2_mirage.Server_with_conduit`
  ([#154](https://github.com/anmonteiro/ocaml-h2/pull/154))
- h2: fix memory leaks related to trailer headers in the server and client
  implementations ([#159](https://github.com/anmonteiro/ocaml-h2/pull/159)
  (thanks [@quernd](https://github.com/quernd)!),
  [#160](https://github.com/anmonteiro/ocaml-h2/pull/160))
- h2: allow configuring `flush_headers_immediately` on the client and default
  to `false`. This means that h2 will wait for the first request body bytes to
  be scheduled and batch `HEADERS` and `DATA` frames when sending requests
  ([#163](https://github.com/anmonteiro/ocaml-h2/pull/163),
  [#164](https://github.com/anmonteiro/ocaml-h2/pull/164))
- h2: Split `Body.t` into `Body.Writer.t` and `Body.Reader.t`
  ([#165](https://github.com/anmonteiro/ocaml-h2/pull/165))
- h2: OCaml 5.00 compatibility -- add `seeded_hash` to `scheduler.ml`
  ([#168](https://github.com/anmonteiro/ocaml-h2/pull/168))
- h2: Use a tail-recursive version of `Angstrom.skip_many`. Fixes a memory leak
  in long-running connections e.g. gRPC
  ([#172](https://github.com/anmonteiro/ocaml-h2/pull/172))
- h2-async: Add an OCaml-TLS client to `h2-async`
  ([#174](https://github.com/anmonteiro/ocaml-h2/pull/174))
- h2: Fix a bug that caused different requests to share the same headers buffer
  under concurrency ([#182](https://github.com/anmonteiro/ocaml-h2/pull/182))

0.8.0 2021-04-11
---------------

- h2: scheduler: fix bug that caused zero length DATA frames not to be sent if
  there were no flow-control credits
  ([#142](https://github.com/anmonteiro/ocaml-h2/pull/142)) -- reported  by
  [@blandinw](https://github.com/blandinw)
- h2,h2-lwt,h2-lwt-unix,h2-async,h2-mirage Add `trailers_handler` to
  `Connection.request` ([#146](https://github.com/anmonteiro/ocaml-h2/pull/146))
- h2: client / server: fix a security issue that allowed a malicious peer to
  make h2 allocate as much as it wanted
  ([#149](https://github.com/anmonteiro/ocaml-h2/pull/149))

0.7.0 2020-08-09
---------------

- h2: client / server: execute request/response body reads as data frames
  arrive ([#130](https://github.com/anmonteiro/ocaml-h2/pull/130))
- h2: client / server: only give back flow control tokens after surfacing reads
  to the application ([#131](https://github.com/anmonteiro/ocaml-h2/pull/131))
- h2: Set a default of 128MiB for the initial receiving window size
  ([#132](https://github.com/anmonteiro/ocaml-h2/pull/132))
- h2: don't attempt to write frames to an encoder that has closed
  ([#134](https://github.com/anmonteiro/ocaml-h2/pull/134))
- h2: Handle frame size errors in a more robust manner when parsing
  ([#133](https://github.com/anmonteiro/ocaml-h2/pull/133))
- h2: Create push streams with the right priority (as per
  [RFC7540§5.3.5](https://tools.ietf.org/html/rfc7540#section-5.3.5), pushed
  streams initially depend on their associated stream)
  ([#136](https://github.com/anmonteiro/ocaml-h2/pull/136))

0.6.1 2020-05-16
---------------
- h2-async: add Async adapter
  ([#94](https://github.com/anmonteiro/ocaml-h2/pull/94))
- h2-async: Use [gluten](https://github.com/anmonteiro/gluten) to implement
  h2-async ([#125](https://github.com/anmonteiro/ocaml-h2/pull/125))
- h2-mirage: Use [gluten](https://github.com/anmonteiro/gluten) to implement
  h2-mirage ([#120](https://github.com/anmonteiro/ocaml-h2/pull/120))
- h2: Don't put parser in error state when force-closing
  ([#127](https://github.com/anmonteiro/ocaml-h2/pull/127))

0.6.0 2020-04-29
--------------

- h2-lwt: Close the communication channel after shutting down the client
  ([#108](https://github.com/anmonteiro/ocaml-h2/pull/108))
- h2-lwt-unix: fix premature SSL termination in the SSL / TLS runtimes
  ([#109](https://github.com/anmonteiro/ocaml-h2/pull/109))
- h2-lwt-unix: TLS runtime: adapt to TLS v0.11.0
  ([#109](https://github.com/anmonteiro/ocaml-h2/pull/109))
- h2-lwt-unix: feed EOF to the state machine if the socket has been closed --
  this is especially important on the client because it allows connections to
  terminate cleanly. ([#112](https://github.com/anmonteiro/ocaml-h2/pull/112))
- h2: Refactor the `Settings` module API
  ([#113](https://github.com/anmonteiro/ocaml-h2/pull/113))
- h2-lwt, h2-lwt-unix: Use [gluten](https://github.com/anmonteiro/gluten) to
  implement the Lwt-based runtimes
  ([#114](https://github.com/anmonteiro/ocaml-h2/pull/114))
- h2: set a lower bound on Angstrom 0.14.0
  ([#118](https://github.com/anmonteiro/ocaml-h2/pull/118))
- h2: in the client implementation, don't report an error if the server has
  sent an `RST_STREAM` frame after sending a complete response
  ([#119](https://github.com/anmonteiro/ocaml-h2/pull/119)).
- h2-lwt-unix: fix a regression that prevented the SSL / TLS runtimes to
  negotiate an HTTP/2 connection over the ALPN extension of TLS, in their
  default implementations
  ([#122](https://github.com/anmonteiro/ocaml-h2/pull/122))

0.5.0 2019-12-19
--------------

- h2, h2-lwt, h2-lwt-unix, h2-mirage: Remove support for versions of OCaml
  lower than 4.06 ([#74](https://github.com/anmonteiro/ocaml-h2/pull/74))
- h2: Expose more information in client error handlers when initiating a
  connection ([#80](https://github.com/anmonteiro/ocaml-h2/pull/80))
- h2: Make H2.Status.t a strict superset of Httpaf.Status.t
  ([#83](https://github.com/anmonteiro/ocaml-h2/pull/83))
- h2-lwt, h2-lwt-unix: split HTTPS functions in 2: one that sets up a default
  secure connection and performs the TLS handshake / accept, and one that is
  more "raw", i.e. leaves that responsibility to the caller. Also exposes the
  `socket` type to make it easier to abstract over HTTP / HTTPS
  ([#84](https://github.com/anmonteiro/ocaml-h2/pull/84))
- h2-lwt, h2-lwt-unix, h2-mirage: Improve the `H2_lwt.IO` interface, don't
  require a `report_exn` function, only a `state` function that returns the
  socket state ([#85](https://github.com/anmonteiro/ocaml-h2/pull/85))
- h2, h2-lwt, h2-lwt-unix, h2-mirage: Add support for starting HTTP/2 for
  "http" URIs. Covers [section 3.2](https://tools.ietf.org/html/rfc7540#section-3.2)
  of the HTTP/2 specification
  ([#87](https://github.com/anmonteiro/ocaml-h2/pull/87))
- h2: Fix misinterpretation of the spec where h2 would consider a request /
  response malformed if it had a non-zero `content-length` header and no DATA
  frames ([#89](https://github.com/anmonteiro/ocaml-h2/pull/89))
- h2: Add `Request.body_length` and `Response.body_length`
  ([#90](https://github.com/anmonteiro/ocaml-h2/pull/90))
- h2: Fix a bug that caused DATA frames to be incorrectly chunked when
  returning a streaming response
  ([#91](https://github.com/anmonteiro/ocaml-h2/pull/91))
- h2: Drain pending bytes after getting a `Close` report from the runtime
  ([#92](https://github.com/anmonteiro/ocaml-h2/pull/92))
- h2: Report connection errors for unknown frames that exceed the maximum
  payload size -- they may not be speaking HTTP/2
 ([#93](https://github.com/anmonteiro/ocaml-h2/pull/93))

0.4.0 2019-11-05
--------------

- h2-mirage: depend on `mirage-conduit` instead of `conduit-mirage`,
  effectively placing a lower bound of OCaml 4.07 on the next release of
  h2-mirage ([#67](https://github.com/anmonteiro/ocaml-h2/pull/67))
- h2-lwt-unix: replace the `dune` file (previously written in OCaml) with a
  `(select)` form to avoid depending on `ocamlfind`
  ([#68](https://github.com/anmonteiro/ocaml-h2/pull/68))
- h2-lwt, h2-lwt-unix, h2-mirage: Refactor interface code through common
  `H2_lwt_intf` and expose less (internal) types
  ([#65](https://github.com/anmonteiro/ocaml-h2/pull/65))
- h2-lwt, h2-lwt-unix, h2-mirage: Expose `Client.is_closed`
  ([#65](https://github.com/anmonteiro/ocaml-h2/pull/65))
- h2: Don't count peer max concurrent streams based on what the endpoint
  receives; the endpoint is responsible for selecting it
  ([#71](https://github.com/anmonteiro/ocaml-h2/pull/71))
- h2: Fix bug in `Headers.remove` that prevented removing the last header pair
  ([#73](https://github.com/anmonteiro/ocaml-h2/pull/73))
- h2: Fix bug in `Headers.replace` that prevented replacing the last header
  pair ([#76](https://github.com/anmonteiro/ocaml-h2/pull/76))
- h2-mirage: Adapt to Mirage 3.7 interfaces. `h2_mirage` now requires
  `conduit-mirage` >= 2.0.2 and `mirage-flow` >= 2.0.0
  ([#77](https://github.com/anmonteiro/ocaml-h2/pull/77))

0.3.0 2019-05-04
--------------

- h2-mirage: Provide `Server` and `Client` functors that take a
  `Mirage_flow_lwt.S` module as an argument
  ([#37](https://github.com/anmonteiro/ocaml-h2/pull/37))
- h2: Fix bug in the client implementation that didn't report connection
  preface errors as soon as they happened
  ([#38](https://github.com/anmonteiro/ocaml-h2/pull/38))
- h2: optimize the stream scheduler: previously when the writer yielded between
  writes, a wake up function was registered with all the (active) streams,
  which required a linear traversal of all the streams. The optimization is to
  allow every stream to wake up a global writer to which they hold a reference
  ([#40](https://github.com/anmonteiro/ocaml-h2/pull/40))
- h2: improve handling of received frames against closed streams
  ([#40](https://github.com/anmonteiro/ocaml-h2/pull/40))
- h2: in the client implementation, call the stream level error handler when
  receiving an `RST_STREAM` frame
  ([#42](https://github.com/anmonteiro/ocaml-h2/pull/42))
- h2-lwt-unix: fail earlier when setting up a SSL/TLS server without the
  depopts being available
  ([#46](https://github.com/anmonteiro/ocaml-h2/pull/46))
- h2-lwt-unix: improve the default ALPN negotiation mechanism in the SSL
  binding ([#46](https://github.com/anmonteiro/ocaml-h2/pull/46))

0.2.0 2019-04-06
--------------

- h2: Fix false negative related to receiving trailer headers with CONTINUATION
  frames ([#11](https://github.com/anmonteiro/ocaml-h2/pull/11))
- hpack: Fix bug where trying to add an entry to an HPACK dynamic table with 0
  capacity resulted in an out-of-bounds array access
  ([#13](https://github.com/anmonteiro/ocaml-h2/pull/13),
  [#35](https://github.com/anmonteiro/ocaml-h2/pull/35))
- h2: Add support for the 421 (Misdirected Request) status code as per
  [RFC7540§9.1.2](https://tools.ietf.org/html/rfc7540#section-9.1.2)
  ([#15](https://github.com/anmonteiro/ocaml-h2/pull/15))
- h2, h2-lwt, h2-lwt-unix, h2-mirage: Add an HTTP/2 client implementation
  ([#16](https://github.com/anmonteiro/ocaml-h2/pull/16))
- h2: Remove dependency on the `result` package
  ([#18](https://github.com/anmonteiro/ocaml-h2/pull/18))
- h2: Track SETTINGS frames that haven't been acknowledged by the peer
  ([#22](https://github.com/anmonteiro/ocaml-h2/pull/22))
- h2: Don't treat `CONNECT` requests as malformed
  ([#32](https://github.com/anmonteiro/ocaml-h2/pull/32),
  [#34](https://github.com/anmonteiro/ocaml-h2/pull/34))
- h2: Respect the initial MAX\_FRAME\_SIZE setting when allocating the
  underlying buffer for the frame writer
  ([#34](https://github.com/anmonteiro/ocaml-h2/pull/34))

0.1.0 2019-03-27
--------------

- Initial public release
