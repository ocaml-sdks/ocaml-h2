(*----------------------------------------------------------------------------
 *  Copyright (c) 2017 Inhabited Type LLC.
 *  Copyright (c) 2019 Antonio N. Monteiro.
 *
 *  All rights reserved.
 *
 *  Redistribution and use in source and binary forms, with or without
 *  modification, are permitted provided that the following conditions
 *  are met:
 *
 *  1. Redistributions of source code must retain the above copyright
 *     notice, this list of conditions and the following disclaimer.
 *
 *  2. Redistributions in binary form must reproduce the above copyright
 *     notice, this list of conditions and the following disclaimer in the
 *     documentation and/or other materials provided with the distribution.
 *
 *  3. Neither the name of the author nor the names of his contributors
 *     may be used to endorse or promote products derived from this software
 *     without specific prior written permission.
 *
 *  THIS SOFTWARE IS PROVIDED BY THE CONTRIBUTORS ``AS IS'' AND ANY EXPRESS
 *  OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE IMPLIED
 *  WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
 *  DISCLAIMED.  IN NO EVENT SHALL THE AUTHORS OR CONTRIBUTORS BE LIABLE FOR
 *  ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
 *  DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS
 *  OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION)
 *  HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT,
 *  STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
 *  ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
 *  POSSIBILITY OF SUCH DAMAGE.
 *---------------------------------------------------------------------------*)

module AB = Angstrom.Buffered
module Reader = Parse.Reader
module Writer = Serialize.Writer

module Scheduler = Scheduler.Make (struct
    include Stream

    type t = Reqd.t

    let flush_write_body = Reqd.flush_response_body
    let requires_output = Reqd.requires_output
    let has_output = Reqd.has_output
  end)

type request_handler = Reqd.t -> unit

type error =
  [ `Bad_request
  | `Request_header_fields_too_large
  | `Internal_server_error
  | `Exn of exn
  ]

type error_handler =
  ?request:Request.t -> error -> (Headers.t -> Body.Writer.t) -> unit

type t =
  { mutable settings : Settings.t
  ; reader : Reader.frame
  ; writer : Writer.t
  ; config : Config.t
  ; request_handler : request_handler
  ; error_handler : error_handler
  ; streams : Scheduler.t
    (* Number of currently open client streams. Used for
     * MAX_CONCURRENT_STREAMS bookkeeping *)
  ; mutable current_client_streams : int
  ; mutable max_client_stream_id : Stream_identifier.t
  ; mutable max_pushed_stream_id : Stream_identifier.t
  ; mutable receiving_headers_for_stream : Stream_identifier.t option
    (* Keep track of number of SETTINGS frames that we sent and for which
     * we haven't eceived an acknowledgment from the client. *)
  ; mutable unacked_settings : int
  ; mutable draining : bool
  ; mutable goaway_last_stream_id : Stream_identifier.t option
  ; mutable did_send_go_away : bool
    (* The bytes read by the application that are not yet given back to the
     * connection's flow-control window. See {!give_back}. *)
  ; mutable connection_credit : int32
    (* The stream errors that the client's frames caused. See
     * {!client_errors}. *)
  ; mutable client_errors : int
    (* The streams that the server reset while the client could still send,
     * with what the stream's window still allowed it then, the first reset
     * first: see {!data_after_reset}. *)
  ; reset_streams : (Stream_identifier.t, int32 ref) Hashtbl.t
  ; reset_order : Stream_identifier.t Queue.t
    (* From RFC7540§4.3:
     *   Header compression is stateful. One compression context and one
     *   decompression context are used for the entire connection. *)
  ; hpack_encoder : Hpack.Encoder.t
  ; hpack_decoder : Hpack.Decoder.t
  }

let is_closed t = Reader.is_closed t.reader && Writer.is_closed t.writer
let client_errors t = t.client_errors
let client_error t = t.client_errors <- t.client_errors + 1
let pending_output_bytes t = Writer.pending_bytes t.writer
let wakeup_writer t = Writer.wakeup t.writer
let shutdown_reader t = Reader.force_close t.reader

let shutdown_writer t =
  Writer.close t.writer;
  wakeup_writer t

let shutdown t =
  shutdown_reader t;
  shutdown_writer t

(* Handling frames against closed streams is hard. See:
 * https://docs.google.com/presentation/d/1iG_U2bKTc9CnKr0jPTrNfmxyLufx_cK2nNh9VjrKH6s
 *)
let was_closed_or_implicitly_closed t stream_id =
  if Stream_identifier.is_request stream_id
  then Stream_identifier.(stream_id <= t.max_client_stream_id)
  else Stream_identifier.(stream_id <= t.max_pushed_stream_id)

(* TODO: currently connection-level errors are not reported to the error
 * handler because it is assumed that an error handler will produce a response,
 * and since HTTP/2 is multiplexed, there's no matching response for a
 * connection error. We should do something about it. *)
let report_error t = function
  | Error.ConnectionError (error, data) ->
    if not t.did_send_go_away
    then (
      (* From RFC7540§5.4.1:
       *   An endpoint that encounters a connection error SHOULD first send a
       *   GOAWAY frame (Section 6.8) with the stream identifier of the last
       *   stream that it successfully received from its peer. The GOAWAY frame
       *   includes an error code that indicates why the connection is
       *   terminating. After sending the GOAWAY frame for an error condition,
       *   the endpoint MUST close the TCP connection. *)
      let debug_data =
        if String.length data = 0
        then Bigstringaf.empty
        else Bigstringaf.of_string ~off:0 ~len:(String.length data) data
      in
      let frame_info = Writer.make_frame_info Stream_identifier.connection in
      let last_stream_id =
        Option.value t.goaway_last_stream_id ~default:t.max_client_stream_id
      in
      (* TODO: Only write if not already shutdown. *)
      Writer.write_go_away t.writer frame_info ~debug_data ~last_stream_id error;
      Writer.flush t.writer (fun _reason ->
        (* XXX: We need to allow lower numbered streams to complete before
         * shutting down. *)
        shutdown t);
      t.did_send_go_away <- true;
      (* From RFC7540§5.4.1:
       *   A connection error is any error that prevents further processing
       *   of the frame layer or corrupts any connection state.
       *
       * The frames that follow, in the bytes already read, are not
       * processed: the reader closes now, not once the GOAWAY frame is
       * written. *)
      Reader.stop t.reader;
      if error <> Error_code.NoError
      then
        (* The streams still open get no more frames: they fail too, or their
         * request bodies would wait for ever. *)
        Scheduler.iter
          ~f:(fun (Scheduler.Stream { descriptor; _ }) ->
            match descriptor.Stream.state with
            | Active (Open (FullHeaders | ActiveMessage _), _)
            | Active (HalfClosed _, _) ->
              let failure =
                if error = Error_code.InternalError
                then `Internal_server_error
                else `Bad_request
              in
              Reqd.report_error descriptor failure error
            | Idle | Reserved _ | Closed _
            | Active (Open (WaitingForPeer | PartialHeaders _), _) ->
              ())
          t.streams;
      wakeup_writer t)
  | StreamError (stream_id, error) ->
    (match Scheduler.find t.streams stream_id with
    | Some { state = Closed _; _ } ->
      (* The stream is closed, but still tracked: handle as if no longer
       * tracked, so the outcome does not depend on how many reads ago it was
       * closed. *)
      ()
    | Some { state = Idle; _ } | None ->
      if not (was_closed_or_implicitly_closed t stream_id)
      then (
        (* Possible if the stream is in the Idle state (e.g. a PRIORITY frame
         * with a FRAME_SIZE_ERROR or self-dependency). Sending RST_STREAM
         * without transitioning an Idle stream to Closed avoids leaving a
         * Closed entry with id > max_client_stream_id whose state would flip
         * back to Idle once TTL expires. *)
        let frame_info = Writer.make_frame_info stream_id in
        client_error t;
        Writer.write_rst_stream t.writer frame_info error)
    | Some reqd ->
      client_error t;
      Stream.reset_stream reqd error);
    wakeup_writer t

let report_connection_error t ?(reason = "") error =
  report_error t (ConnectionError (error, reason))

let report_stream_error t stream_id error =
  report_error t (StreamError (stream_id, error))

let goaway ?(error = Error_code.NoError) ?(reason = "") t =
  match error with
  | Error_code.NoError ->
    if (not t.draining) && not t.did_send_go_away
    then (
      t.draining <- true;
      t.goaway_last_stream_id <- Some t.max_client_stream_id;
      let frame_info =
        Writer.make_frame_info
          ~max_frame_size:t.settings.max_frame_size
          Stream_identifier.connection
      in
      let debug_data =
        Bigstringaf.of_string ~off:0 ~len:(String.length reason) reason
      in
      Writer.write_go_away
        t.writer
        frame_info
        ~debug_data
        ~last_stream_id:t.max_client_stream_id
        Error_code.NoError;
      if t.current_client_streams = 0
      then Writer.flush t.writer (fun _reason -> shutdown t);
      wakeup_writer t)
  | _ -> report_connection_error t ~reason error

(* The client may not have seen the GOAWAY or SETTINGS frame yet that makes the
 * server refuse its stream: this is not one of the [client_errors]. *)
let refuse_stream t reqd =
  Stream.reset_stream reqd Error_code.RefusedStream;
  wakeup_writer t

let set_error_and_handle ?request t stream error error_code =
  assert (request = None);
  client_error t;
  Reqd.report_error stream error error_code;
  wakeup_writer t

let report_exn t exn =
  if not (is_closed t)
  then
    let reason = Printexc.to_string exn in
    report_connection_error t ~reason Error_code.InternalError

let send_window_update : type a.
  t -> a Scheduler.PriorityTreeNode.node -> int32 -> unit
  =
 fun t stream n ->
  let send_window_update_frame stream_id n =
    let valid_inflow = Scheduler.add_inflow stream n in
    assert valid_inflow;
    let frame_info = Writer.make_frame_info stream_id in
    Writer.write_window_update t.writer frame_info n
  in
  if Int32.compare n 0l > 0
  then (
    let max_window_size = Settings.WindowSize.max_window_size in
    let stream_id = Scheduler.stream_id stream in
    let rec loop n =
      if n > max_window_size
      then (
        send_window_update_frame stream_id max_window_size;
        loop (Int32.sub n max_window_size))
      else send_window_update_frame stream_id n
    in
    loop n;
    wakeup_writer t)

(* The credit kept back before a WINDOW_UPDATE for a window of [window]
 * bytes: half of it, up to 1 MiB. A WINDOW_UPDATE for each chunk read costs
 * two frames per chunk; held back up to half the window, the credit still
 * leaves the client half the window to send in. For the connection, [window]
 * is the configured size, even when it is below HTTP/2's initial window, which
 * the connection's window keeps: a smaller threshold only sends sooner. *)
let update_threshold window =
  max 1l (min 0x100000l (Int32.shift_right_logical window 1))

(* [give_back t pending node ~window len] adds [len] bytes, read by the
 * application, to the credit [pending] held for [node], and sends it in a
 * WINDOW_UPDATE once it reaches the threshold for a window of [window] bytes.
 * Returns the credit still held. *)
let give_back t pending node ~window len =
  let pending = Int32.add pending len in
  if Int32.compare pending (update_threshold window) >= 0
  then (
    send_window_update t node pending;
    0l)
  else pending

(* The streams remembered in [reset_streams], at most. *)
let max_reset_streams = 1024

(* The server resets a stream while the client may still send on it: the
 * client's DATA frames already on their way are not its error. From
 * RFC7540§6.4:
 *   [...] after sending the RST_STREAM, the sending endpoint MUST be
 *   prepared to receive and process additional frames sent on the stream
 *   that might have been sent by the peer prior to the arrival of the
 *   RST_STREAM.
 * What the stream's window allows is what may be on its way. *)
let remember_reset t id =
  match Scheduler.get_node t.streams id with
  | Some (Stream { inflow; _ }) when Int32.compare inflow 0l > 0 ->
    if Queue.length t.reset_order >= max_reset_streams
    then Hashtbl.remove t.reset_streams (Queue.pop t.reset_order);
    Hashtbl.replace t.reset_streams id (ref inflow);
    Queue.push id t.reset_order
  | Some _ | None -> ()

(* Whether a DATA frame of [len] bytes for a stream that is closed was on its
 * way when the server reset the stream, within the stream's window. Past it,
 * the stream stays remembered, with nothing left, so that its next frames are
 * the client's errors too. *)
let data_after_reset t id len =
  match Hashtbl.find_opt t.reset_streams id with
  | Some allowed when Int32.compare len !allowed <= 0 ->
    allowed := Int32.sub !allowed len;
    true
  | Some allowed ->
    allowed := 0l;
    false
  | None -> false

let on_close_stream t id ~active:_ (closed : Stream.closed) =
  let counted = ref false in
  (match Scheduler.find t.streams id with
  | Some reqd ->
    (match reqd.state with
    | Active ((Open (FullHeaders | ActiveMessage _) | HalfClosed _), _)
      when Stream_identifier.is_request id ->
      counted := true
    | _ -> ());
    (match reqd.state, closed.reason with
    | Active (Open (FullHeaders | ActiveMessage _), _), ResetByUs _
      when Stream_identifier.is_request id ->
      remember_reset t id
    | _ -> ());
    (* Give unread queued request-body bytes back to the connection flow-control
     * window: once the stream is closed, [done_reading] no longer credits it.
     * On [Finished], keep the bytes readable in case the handler reads after
     * completing its response; on reset, close and drain the reader too. *)
    let dropped =
      match closed.reason with
      | Finished -> Reqd.pending_request_body_bytes reqd
      | ResetByUs _ | ResetByThem _ -> Reqd.close_and_drain_request_body reqd
    in
    if dropped > 0 && not (Writer.is_closed t.writer)
    then send_window_update t t.streams (Int32.of_int dropped)
  | None -> ());
  if !counted
  then (
    (* From RFC7540§5.1.2:
     *   Streams that are in the "open" state or in either of the "half-closed"
     *   states count toward the maximum number of streams that an endpoint is
     *   permitted to open. *)
    t.current_client_streams <- t.current_client_streams - 1;
    if t.draining && t.current_client_streams = 0
    then (
      Writer.flush t.writer (fun _reason -> shutdown t);
      wakeup_writer t));
  Scheduler.mark_for_removal t.streams id closed

let create_push_stream t parent_stream_id =
  let candidate_push_stream_id = Int32.add t.max_pushed_stream_id 2l in
  if not t.settings.enable_push
  then
    (* From RFC7540§6.6:
     *   PUSH_PROMISE MUST NOT be sent if the SETTINGS_ENABLE_PUSH setting of
     *   the peer endpoint is set to 0. *)
    Error `Push_disabled
  else if Stream_identifier.(candidate_push_stream_id > max_stream_id)
  then (
    (* From RFC7540§5.1:
     *   Stream identifiers cannot be reused. Long-lived connections can result
     *   in an endpoint exhausting the available range of stream identifiers.
     *   [...] A server that is unable to establish a new stream identifier can
     *   send a GOAWAY frame so that the client is forced to open a new
     *   connection for new streams. *)
    report_connection_error t Error_code.NoError;
    Error `Stream_ids_exhausted)
  else
    let pushed_stream_id = candidate_push_stream_id in
    t.max_pushed_stream_id <- pushed_stream_id;
    let reqd =
      Stream.create
        pushed_stream_id
        ~max_frame_size:t.settings.max_frame_size
        t.writer
        t.error_handler
        (on_close_stream t pushed_stream_id)
    in
    (* From RFC7540§5.3.5:
     *   All streams are initially assigned a non-exclusive dependency on
     *   stream 0x0. Pushed streams (Section 8.2) initially depend on their
     *   associated stream. In both cases, streams are assigned a default
     *   weight of 16. *)
    let _stream : Scheduler.nonroot Scheduler.node =
      Scheduler.add
        t.streams
        ~priority:
          { Priority.default_priority with
            stream_dependency = parent_stream_id
          }
        ~initial_send_window_size:t.settings.initial_window_size
        ~initial_recv_window_size:t.config.initial_window_size
        reqd
    in
    Ok reqd

let handle_headers t ~end_stream stream active_stream headers =
  let (Scheduler.Stream { descriptor = reqd; _ }) = stream in
  (* From RFC7540§5.1.2:
   *   Endpoints MUST NOT exceed the limit set by their peer. An endpoint that
   *   receives a HEADERS frame that causes its advertised concurrent stream
   *   limit to be exceeded MUST treat this as a stream error (Section 5.4.2)
   *   of type PROTOCOL_ERROR or REFUSED_STREAM. *)
  if
    Int32.(
      compare
        (of_int (t.current_client_streams + 1))
        t.config.max_concurrent_streams)
    > 0
  then
    if t.unacked_settings > 0
    then
      (* From RFC7540§8.1.4:
       *   The REFUSED_STREAM error code can be included in a RST_STREAM frame
       *   to indicate that the stream is being closed prior to any processing
       *   having occurred. Any request that was sent on the reset stream can
       *   be safely retried.
       *
       * Note: if there are pending SETTINGS to acknowledge, assume there was a
       * race condition and let the client retry. *)
      refuse_stream t reqd
    else report_stream_error t reqd.Stream.id Error_code.ProtocolError
  else (
    reqd.state <- Active (Open FullHeaders, active_stream);
    (* From RFC7540§5.1.2:
     *   Streams that are in the "open" state or in either of the "half-closed"
     *   states count toward the maximum number of streams that an endpoint is
     *   permitted to open. *)
    t.current_client_streams <- t.current_client_streams + 1;
    match
      match headers with
      | Ok headers ->
        (match Headers.method_path_and_scheme_or_malformed headers with
        | `Malformed -> `Malformed
        | `Valid request -> `Valid (headers, request))
      | Error `Too_large -> `Too_large
    with
    | `Too_large ->
      (* From RFC9113§10.5.1:
       *   A server that receives a larger field section than it is willing to
       *   handle can send an HTTP 431 (Request Header Fields Too Large)
       *   status code *)
      set_error_and_handle
        t
        reqd
        `Request_header_fields_too_large
        EnhanceYourCalm
    | `Malformed ->
      (* From RFC7540§8.1.2.6:
       *   For malformed requests, a server MAY send an HTTP response prior to
       *   closing or resetting the stream. *)
      set_error_and_handle t reqd `Bad_request ProtocolError
    | `Valid (headers, (meth, path, scheme)) ->
      (* From RFC9113§8.1.1:
       *   A request or response is also malformed if the value of a
       *   content-length header field does not equal the sum of the DATA frame
       *   payload lengths that form the content, unless the message is defined
       *   as having no content. *)
      (match Message.body_length headers with
      | `Error e -> set_error_and_handle t reqd e ProtocolError
      | `Fixed len when end_stream && Int64.compare len 0L > 0 ->
        set_error_and_handle t reqd `Bad_request ProtocolError
      | `Fixed _ | `Unknown ->
        let request =
          Request.create
            ~scheme
            ~headers
            (Httpun_types.Method.of_string meth)
            path
        in
        let request_body =
          if end_stream
          then Body.Reader.empty
          else
            let stream_credit = ref 0l in
            Body.Reader.create ~done_reading:(fun len ->
              let len = Int32.of_int len in
              (* From RFC7540§6.9.1:
               *   The receiver of a frame sends a WINDOW_UPDATE frame as it
               *   consumes data and frees up space in flow-control windows.
               *   Separate WINDOW_UPDATE frames are sent for the stream- and
               *   connection-level flow-control windows. *)
              match reqd.state with
              | Active _ ->
                t.connection_credit <-
                  give_back
                    t
                    t.connection_credit
                    t.streams
                    ~window:(Config.connection_window_size t.config)
                    len;
                stream_credit :=
                  give_back
                    t
                    !stream_credit
                    stream
                    ~window:t.config.initial_window_size
                    len
              | Idle | Reserved _ | Closed _ -> ())
        in
        let request_info = Reqd.create_active_request request request_body in
        if end_stream
        then (
          (* From RFC7540§5.1:
           *   [...] an endpoint receiving an END_STREAM flag causes the stream
           *   state to become "half-closed (remote)". *)
          reqd.state <- Active (HalfClosed request_info, active_stream);
          (* Deliver EOF to the request body, as the handler might be waiting
           * on it to produce a response. *)
          Body.Reader.close request_body)
        else
          reqd.state <- Active (Open (ActiveMessage request_info), active_stream);
        t.request_handler reqd;
        wakeup_writer t))

let deliver_decoded_headers
      t
      ~is_trailers
      ~end_stream
      stream
      active_stream
      headers
  =
  let (Scheduler.Stream { descriptor = reqd; _ }) = stream in
  if not is_trailers
  then (
    (* Always advance [max_client_stream_id], even while draining, so a
     * refused stream cannot flip back to Idle once its Closed TTL expires.
     * [goaway_last_stream_id] freezes the value advertised in GOAWAY. *)
    t.max_client_stream_id <- reqd.Stream.id;
    if t.draining
    then refuse_stream t reqd
    else
      (* `handle_headers` will take care of transitioning the stream state *)
      handle_headers t ~end_stream stream active_stream headers)
  else
    match headers with
    | Error `Too_large ->
      set_error_and_handle
        t
        reqd
        `Request_header_fields_too_large
        EnhanceYourCalm
    | Ok headers when Headers.trailers_valid headers ->
      active_stream.Reqd.trailers_parser <- None;
      (match reqd.state with
      | Active (Open (ActiveMessage request_info), active_stream) ->
        let short_body =
          match Message.body_length request_info.request.headers with
          | `Fixed len -> Int64.compare request_info.request_body_bytes len < 0
          | `Unknown | `Error _ -> false
        in
        if short_body
        then set_error_and_handle t reqd `Bad_request ProtocolError
        else (
          Reqd.deliver_trailer_headers reqd headers;
          let request_body = Reqd.request_body reqd in
          if Reqd.requires_output reqd
          then reqd.state <- Active (HalfClosed request_info, active_stream)
          else Stream.finish_stream reqd Finished;
          Body.Reader.close request_body)
      | _ -> ())
    | Ok _ ->
      (* From RFC7540§8.1.2.1:
       *   Pseudo-header fields MUST NOT appear in trailers. Endpoints MUST
       *   treat a request or response that contains undefined or invalid
       *   pseudo-header fields as malformed (Section 8.1.2.6). *)
      set_error_and_handle t reqd `Bad_request ProtocolError

(* The headers of a block, or that they are over the limit: that is an error of
 * the stream only, as the block was decoded to its end. *)
let within_limit headers = Result.map_error (fun _ -> `Too_large) headers

let handle_headers_block
      t
      ?(is_trailers = false)
      stream
      active_stream
      partial_headers
      flags
      headers_block
  =
  let open AB in
  let end_headers = Flags.test_end_header flags in
  (* From RFC7540§6.10:
   *   An endpoint receiving HEADERS, PUSH_PROMISE, or CONTINUATION
   *   frames needs to reassemble header blocks and perform decompression
   *   even if the frames are to be discarded *)
  let parse_state' =
    AB.feed partial_headers.Stream.parse_state (`Bigstring headers_block)
  in
  if end_headers
  then (
    t.receiving_headers_for_stream <- None;
    let parse_state' = AB.feed parse_state' `Eof in
    match parse_state' with
    | Done (_, ((Ok _ | Error Hpack.Header_list_too_large) as headers)) ->
      deliver_decoded_headers
        t
        ~is_trailers
        ~end_stream:partial_headers.end_stream
        stream
        active_stream
        (within_limit headers)
    (* From RFC7540§4.3:
     *   A decoding error in a header block MUST be treated as a connection
     *   error (Section 5.4.1) of type COMPRESSION_ERROR. *)
    | Done (_, Error Hpack.Decoding_error) | Partial _ ->
      report_connection_error t Error_code.CompressionError
    | Fail (_, _, message) ->
      report_connection_error t ~reason:message Error_code.CompressionError)
  else partial_headers.parse_state <- parse_state'

let handle_trailer_headers = handle_headers_block ~is_trailers:true

let open_stream t ~priority stream_id =
  if not Stream_identifier.(stream_id > t.max_client_stream_id)
  then (
    (* From RFC7540§5.1.1:
     *   [...] The identifier of a newly established stream MUST be numerically
     *   greater than all streams that the initiating endpoint has opened or
     *   reserved. [...] An endpoint that receives an unexpected stream
     *   identifier MUST respond with a connection error (Section 5.4.1) of
     *   type PROTOCOL_ERROR. *)
    report_connection_error t Error_code.ProtocolError;
    None)
  else
    (* From RFC7540§6.2:
     *   The HEADERS frame (type=0x1) is used to open a stream (Section 5.1),
     *   and additionally carries a header block fragment. HEADERS frames can
     *   be sent on a stream in the "idle", "reserved (local)", "open", or
     *   "half-closed (remote)" state. *)
    match Scheduler.get_node t.streams stream_id with
    | None ->
      let reqd =
        Stream.create
          stream_id
          ~max_frame_size:t.settings.max_frame_size
          t.writer
          t.error_handler
          (on_close_stream t stream_id)
      in
      let stream : Scheduler.nonroot Scheduler.node =
        Scheduler.add
          t.streams
          ~priority
          ~initial_send_window_size:t.settings.initial_window_size
          ~initial_recv_window_size:t.config.initial_window_size
          reqd
      in
      Some stream
    | Some (Scheduler.Stream node as stream) ->
      (* From RFC7540§6.9.2:
       *   Both endpoints can adjust the initial window size for new streams
       *   by including a value for SETTINGS_INITIAL_WINDOW_SIZE in the
       *   SETTINGS frame.
       *
       * Note: we already have the stream in the priority tree, and the
       * default initial window size for new streams could have changed
       * between adding the (idle) stream and opening it.
       *
       * Note: `inflow` doesn't change, that's set by us statically via config.
       *)
      node.flow <- t.settings.initial_window_size;
      Some stream

let process_first_headers_block t frame_header stream headers_block =
  let (Scheduler.Stream { descriptor = reqd; _ }) = stream in
  let { Frame.stream_id; flags; _ } = frame_header in
  let end_headers = Flags.test_end_header flags in
  let active_stream =
    Reqd.create_active_stream
      t.hpack_encoder
      t.config.response_body_buffer_size
      (create_push_stream t)
  in
  if end_headers
  then (
    reqd.Stream.state <- Active (Open WaitingForPeer, active_stream);
    match
      Hpack.Decoder.decode_headers_bigstring t.hpack_decoder headers_block
    with
    | (Ok _ | Error Hpack.Header_list_too_large) as headers ->
      deliver_decoded_headers
        t
        ~is_trailers:false
        ~end_stream:(Flags.test_end_stream flags)
        stream
        active_stream
        (within_limit headers)
    | Error Hpack.Decoding_error ->
      report_connection_error t Error_code.CompressionError)
  else
    let headers_block_length = Bigstringaf.length headers_block in
    (* Conservative estimate that there's only going to be one CONTINUATION
     * frame. The fragment in the HEADERS frame can be empty; Angstrom wants a
     * buffer of at least two bytes to grow it. *)
    let initial_buffer_size = max 2 (2 * headers_block_length) in
    let partial_headers =
      { Stream.parse_state =
          AB.parse
            ~initial_buffer_size
            (Hpack.Decoder.decode_headers t.hpack_decoder)
      ; end_stream = Flags.test_end_stream flags
      }
    in
    reqd.Stream.state <-
      Active (Open (PartialHeaders partial_headers), active_stream);
    t.receiving_headers_for_stream <- Some stream_id;
    handle_headers_block
      t
      stream
      active_stream
      partial_headers
      flags
      headers_block

(* The size of the buffer in which a block of trailers is decoded, from the
 * fragment in the HEADERS frame, as for the first block: Angstrom's default
 * is 4 KiB. The fragment can be empty, the block coming in CONTINUATION
 * frames; Angstrom wants a buffer of at least one byte, and cannot grow a
 * buffer of one byte, as it multiplies its size by 3/2. *)
let trailers_buffer_size flags headers_block =
  let len = Bigstringaf.length headers_block in
  max 2 (if Flags.test_end_header flags then len else 2 * len)

let process_trailer_headers t stream active_stream frame_header headers_block =
  let { Frame.stream_id; flags; _ } = frame_header in
  let end_stream = Flags.test_end_stream flags in
  if not end_stream
  then
    (* From RFC9113§8.1 & §4.3:
     *   A HEADERS frame (and associated CONTINUATION frames) can only appear
     *   at the start or end of a stream. Because we do not decompress the
     *   header block here, treat it as a connection error of type
     *   PROTOCOL_ERROR so the HPACK decoder state cannot desynchronize. *)
    report_connection_error t Error_code.ProtocolError
  else if Flags.test_end_header flags
  then
    match
      Hpack.Decoder.decode_headers_bigstring t.hpack_decoder headers_block
    with
    | (Ok _ | Error Hpack.Header_list_too_large) as headers ->
      deliver_decoded_headers
        t
        ~is_trailers:true
        ~end_stream
        stream
        active_stream
        (within_limit headers)
    | Error Hpack.Decoding_error ->
      report_connection_error t Error_code.CompressionError
  else
    let partial_headers =
      { Stream.parse_state =
          AB.parse
            ~initial_buffer_size:(trailers_buffer_size flags headers_block)
            (Hpack.Decoder.decode_headers t.hpack_decoder)
          (* obviously true at this point. *)
      ; end_stream
      }
    in
    active_stream.Reqd.trailers_parser <- Some partial_headers;
    t.receiving_headers_for_stream <- Some stream_id;
    (* trailer headers: RFC7230§4.4 *)
    handle_trailer_headers
      t
      stream
      active_stream
      partial_headers
      flags
      headers_block

let process_headers_frame t { Frame.frame_header; _ } ~priority headers_block =
  let { Frame.stream_id; _ } = frame_header in
  let { Priority.stream_dependency; _ } = priority in
  if not Stream_identifier.(is_request stream_id)
  then
    (* From RFC7540§5.1.1:
     *   Streams initiated by a client MUST use odd-numbered stream
     *   identifiers. [...] An endpoint that receives an unexpected
     *   stream identifier MUST respond with a connection error
     *   (Section 5.4.1) of type PROTOCOL_ERROR. *)
    report_connection_error t Error_code.ProtocolError
  else if Stream_identifier.(stream_dependency === stream_id)
  then
    (* From RFC7540§5.3.1:
     *   A stream cannot depend on itself. An endpoint MUST treat this as a
     *   stream error (Section 5.4.2) of type PROTOCOL_ERROR. *)
    report_stream_error t stream_id Error_code.ProtocolError
  else
    match Scheduler.get_node t.streams stream_id with
    | None ->
      (match open_stream t ~priority stream_id with
      | Some reqd ->
        process_first_headers_block t frame_header reqd headers_block
      | None -> ())
    | Some (Scheduler.Stream { descriptor = reqd; _ } as stream) ->
      (match reqd.state with
      | Idle ->
        (* From RFC7540§6.2:
         *   HEADERS frames can be sent on a stream in the "idle", "reserved
         *   (local)", "open", or "half-closed (remote)" state. *)
        (match open_stream t ~priority stream_id with
        | Some reqd ->
          process_first_headers_block t frame_header reqd headers_block
        | None -> ())
      | Active (Open (WaitingForPeer | PartialHeaders _), _) ->
        (* This case is unreachable because we check that partial HEADERS
         * states must be followed by CONTINUATION frames elsewhere. *)
        assert false
      (* if we're getting a HEADERS frame at this point, they must be
       * trailers, and the END_STREAM flag needs to be set. *)
      | Active (Open (ActiveMessage _), active_stream) ->
        process_trailer_headers
          t
          stream
          active_stream
          frame_header
          headers_block
      | Active (HalfClosed _, _)
      | Active (Open FullHeaders, _)
      | Reserved _ | Closed _ ->
        (* From RFC9113§5.1 & §4.3:
         *   Receiving a HEADERS frame on a half-closed (remote) or closed
         *   stream is a STREAM_CLOSED error. Because the header block is not
         *   decompressed here, treat it as a connection error (Section 5.4.1)
         *   so the HPACK decoder state cannot desynchronize. *)
        report_connection_error t Error_code.StreamClosed)

let process_data_frame
      t
      { Frame.frame_header; _ }
      { Httpun_types.IOVec.buffer; off; len }
  =
  let open Scheduler in
  let { Frame.flags; stream_id; payload_length; _ } = frame_header in
  if not (Stream_identifier.is_request stream_id)
  then
    (* From RFC7540§5.1.1:
     *   Streams initiated by a client MUST use odd-numbered stream
     *   identifiers. [...] An endpoint that receives an unexpected stream
     *   identifier MUST respond with a connection error (Section 5.4.1) of
     *   type PROTOCOL_ERROR. *)
    report_connection_error t Error_code.ProtocolError
  else
    let payload_len32 = Int32.of_int payload_length in
    let node = Scheduler.get_node t.streams stream_id in
    (* First, calculate whether we're allowed to receive this frame based on
     * the _current_ inflow, as the client does: a frame that uses up exactly
     * the space available in the windows is allowed.
     *
     * From RFC7540§6.9.1:
     *   A sender MUST NOT send a flow-controlled frame with a length that
     *   exceeds the space available in either of the flow-control windows
     *   advertised by the receiver. *)
    let allowed_to_receive =
      match node with
      | Some (Stream _ as stream) ->
        Scheduler.allowed_to_receive t.streams stream payload_len32
      | None -> false
    in
    (* From RFC7540§6.9:
     *   A receiver that receives a flow-controlled frame MUST always account
     *   for its contribution against the connection flow-control window,
     *   unless the receiver treats this as a connection error (Section 5.4.1).
     *   This is necessary even if the frame is in error. *)
    Scheduler.deduct_inflow t.streams payload_len32;
    match node with
    | Some (Stream { descriptor; _ } as stream) ->
      (match descriptor.state with
      | Active (Open (ActiveMessage request_info), active_stream) ->
        let request_body = Reqd.request_body descriptor in
        request_info.request_body_bytes <-
          Int64.(add request_info.request_body_bytes (of_int len));
        let request = request_info.request in
        if not allowed_to_receive
        then (
          (* From RFC7540§6.9:
           *  A receiver MAY respond with a stream error (Section 5.4.2) or
           *  connection error (Section 5.4.1) of type FLOW_CONTROL_ERROR if it
           *  is unable to accept a frame. *)
          send_window_update t t.streams payload_len32;
          report_stream_error t stream_id Error_code.FlowControlError)
        else (
          Scheduler.deduct_inflow stream payload_len32;
          let end_stream = Flags.test_end_stream flags in
          match Message.body_length request.headers with
          | `Fixed len
          (* Getting more or (at END_STREAM) less than the client declared *)
            when Int64.compare request_info.request_body_bytes len > 0
                 || (end_stream
                    && Int64.compare request_info.request_body_bytes len < 0) ->
            (* Give back connection-level flow-controlled bytes (we use payload
             * length to include any padding bytes that the frame might have
             * included - which were ignored at parse time). *)
            send_window_update t t.streams payload_len32;
            (* From RFC9113§8.1.1:
             *   A request or response is also malformed if the value of a
             *   content-length header field does not equal the sum of the
             *   DATA frame payload lengths that form the content. *)
            set_error_and_handle t descriptor `Bad_request ProtocolError
          | _ ->
            if end_stream
            then
              (* From RFC7540§6.1:
               * When set, bit 0 indicates that this frame is the last that
               * the endpoint will send for the identified stream. Setting
               * this flag causes the stream to enter one of the
               * "half-closed" states or the "closed" state
               * (Section 5.1). *)
              if Reqd.requires_output descriptor
              then
                (* There's a potential race condition here if the request
                 * handler completes the response right after. *)
                descriptor.state <-
                  Active (HalfClosed request_info, active_stream)
              else (
                Stream.finish_stream descriptor Finished;
                if len > 0 && not (Writer.is_closed t.writer)
                then send_window_update t t.streams (Int32.of_int len));
            (* From RFC7540§6.1 & §6.9:
             *   Padding (including the Pad Length field) counts against both
             *   flow-control windows, but is stripped during frame parsing and
             *   never delivered to the application's `done_reading` callback.
             *   Credit those bytes back immediately so padded DATA frames do
             *   not permanently drain the connection or stream receive
             *   windows. *)
            let padding_len = payload_length - len in
            if padding_len > 0 && not (Writer.is_closed t.writer)
            then (
              let padding_len32 = Int32.of_int padding_len in
              send_window_update t t.streams padding_len32;
              if not end_stream then send_window_update t stream padding_len32);
            (* From RFC7540§6.9.1:
             *   The receiver of a frame sends a WINDOW_UPDATE frame as it
             *   consumes data and frees up space in flow-control windows.
             *   Separate WINDOW_UPDATE frames are sent for the stream- and
             *   connection-level flow-control windows.
             *
             * Note: we send these WINDOW_UPDATE frames once the body bytes
             * have been surfaced to the application. This is done in the
             * record field `done_reading` of `Body.t`. *)
            if not (Body.Reader.is_closed request_body)
            then (
              (try
                 Body.Reader.write_from_input request_body ~off ~len buffer
               with
              | exn -> Reqd.report_exn descriptor exn);
              if end_stream then Body.Reader.close request_body);
            Reqd.flush_request_body descriptor)
      | Active (Open FullHeaders, _) when allowed_to_receive ->
        (* The request was refused at its headers, and has no body, but the
         * client may have begun to send it. The error handler may still be
         * preparing the response: resetting the stream would lose it. The
         * stream gets no more credit, so that the client cannot send more than
         * its window. *)
        Scheduler.deduct_inflow stream payload_len32;
        send_window_update t t.streams payload_len32
      | Idle ->
        (* From RFC7540§5.1:
         *   idle: [...] Receiving any frame other than HEADERS or PRIORITY on
         *   a stream in this state MUST be treated as a connection error
         *   (Section 5.4.1) of type PROTOCOL_ERROR. *)
        report_connection_error t Error_code.ProtocolError
      (* This is technically in the half-closed (local) state *)
      | Closed { reason = ResetByUs _; _ }
        when (* Past the stream's window, the client's error. *)
             let known = Hashtbl.mem t.reset_streams stream_id in
             data_after_reset t stream_id payload_len32 || not known ->
        (* From RFC7540§6.9:
         *   A receiver that receives a flow-controlled frame MUST always
         *   account for its contribution against the connection flow-control
         *   window, unless the receiver treats this as a connection error
         *   (Section 5.4.1). This is necessary even if the frame is in
         *   error. *)
        send_window_update t t.streams payload_len32
      | Closed _ ->
        send_window_update t t.streams payload_len32;
        let frame_info = Writer.make_frame_info stream_id in
        client_error t;
        Writer.write_rst_stream t.writer frame_info Error_code.StreamClosed;
        wakeup_writer t
      (* From RFC7540§6.4:
       *   [...] after sending the RST_STREAM, the sending endpoint MUST be
       *   prepared to receive and process additional frames sent on the
       *   stream that might have been sent by the peer prior to the arrival
       *   of the RST_STREAM.
       *
       * Note: after some writer yields / wake ups, we will have stopped
       * keeping state information for the stream. This functions effectively
       * as a way of only accepting frames after an RST_STREAM from us up to
       * a time limit. *)
      | _ ->
        send_window_update t t.streams payload_len32;
        (* From RFC7540§6.1:
         *   If a DATA frame is received whose stream is not in "open" or
         *   "half-closed (local)" state, the recipient MUST respond with a
         *   stream error (Section 5.4.2) of type STREAM_CLOSED. *)
        report_stream_error t stream_id Error_code.StreamClosed)
    | None ->
      if not (was_closed_or_implicitly_closed t stream_id)
      then
        (* From RFC7540§5.1:
         *   idle: [...] Receiving any frame other than HEADERS or PRIORITY on
         *   a stream in this state MUST be treated as a connection error
         *   (Section 5.4.1) of type PROTOCOL_ERROR. *)
        report_connection_error t Error_code.ProtocolError
      else if data_after_reset t stream_id payload_len32
      then
        (* On its way when the server reset the stream, which it no longer
         * tracks: not the client's error. *)
        send_window_update t t.streams payload_len32
      else (
        send_window_update t t.streams payload_len32;
        let frame_info = Writer.make_frame_info stream_id in
        client_error t;
        Writer.write_rst_stream t.writer frame_info Error_code.StreamClosed;
        wakeup_writer t)

let process_priority_frame t { Frame.frame_header; _ } priority =
  let { Frame.stream_id; _ } = frame_header in
  let { Priority.stream_dependency; _ } = priority in
  if not (Stream_identifier.is_request stream_id)
  then
    (* From RFC7540§5.1.1:
     *   Streams initiated by a client MUST use odd-numbered stream
     *   identifiers. [...] An endpoint that receives an unexpected stream
     *   identifier MUST respond with a connection error (Section 5.4.1) of
     *   type PROTOCOL_ERROR. *)
    report_connection_error t Error_code.ProtocolError
  else if Stream_identifier.(stream_id === stream_dependency)
  then
    (* From RFC7540§5.3.1:
     *   A stream cannot depend on itself. An endpoint MUST treat this as a
     *   stream error (Section 5.4.2) of type PROTOCOL_ERROR. *)
    report_stream_error t stream_id Error_code.ProtocolError
  else
    match Scheduler.get_node t.streams stream_id with
    | Some stream -> Scheduler.reprioritize_stream t.streams ~priority stream
    | None ->
      (* From RFC7540§5.1.1:
       *   Endpoints SHOULD process PRIORITY frames, though they can be ignored
       *   if the stream has been removed from the dependency tree (see Section
       *   5.3.4).
       *
       * Note:
       *   if we're receiving a PRIORITY frame for a stream that we already
       *   removed from the tree (i.e. can't be found in the hash table, and
       *   for which the stream ID is smaller then or equal to the max stream
       *   id that the client has opened), don't bother processing it. *)
      if not (was_closed_or_implicitly_closed t stream_id)
      then
        let reqd =
          Stream.create
            stream_id
            ~max_frame_size:t.settings.max_frame_size
            t.writer
            t.error_handler
            (on_close_stream t stream_id)
        in
        let _stream : Scheduler.nonroot Scheduler.node =
          Scheduler.add
            t.streams
            ~priority
            ~initial_send_window_size:t.settings.initial_window_size
            ~initial_recv_window_size:t.config.initial_window_size
            reqd
        in
        ()

let process_rst_stream_frame t { Frame.frame_header; _ } error_code =
  let { Frame.stream_id; _ } = frame_header in
  if not (Stream_identifier.is_request stream_id)
  then
    (* From RFC7540§5.1.1:
     *   Streams initiated by a client MUST use odd-numbered stream
     *   identifiers. [...] An endpoint that receives an unexpected stream
     *   identifier MUST respond with a connection error (Section 5.4.1) of
     *   type PROTOCOL_ERROR. *)
    report_connection_error t Error_code.ProtocolError
  else
    match Scheduler.find t.streams stream_id with
    | Some reqd ->
      (match reqd.state with
      | Idle ->
        (* From RFC7540§6.4:
         *   RST_STREAM frames MUST NOT be sent for a stream in the "idle"
         *   state. If a RST_STREAM frame identifying an idle stream is
         *   received, the recipient MUST treat this as a connection error
         *   (Section 5.4.1) of type PROTOCOL_ERROR. *)
        report_connection_error t Error_code.ProtocolError
      | _ ->
        (* From RFC7540§6.4:
         *   The RST_STREAM frame fully terminates the referenced stream and
         *   causes it to enter the "closed" state. After receiving a
         *   RST_STREAM on a stream, the receiver MUST NOT send additional
         *   frames for that stream, with the exception of PRIORITY.
         *
         * Note:
         *   This match branch also accepts streams in the `Closed` state. We
         *   do that to comply with the following:
         *
         * From RFC7540§6.4:
         *   [...] after sending the RST_STREAM, the sending endpoint MUST be
         *   prepared to receive and process additional frames sent on the
         *   stream that might have been sent by the peer prior to the arrival
         *   of the RST_STREAM. *)
        Stream.finish_stream reqd (ResetByThem error_code))
    | None ->
      (* We might have removed the stream from the hash table. If its stream
       * id is smaller than or equal to the max client stream id we've seen,
       * then it must have been closed. *)
      if not (was_closed_or_implicitly_closed t stream_id)
      then
        (* From RFC7540§6.4:
         *   RST_STREAM frames MUST NOT be sent for a stream in the "idle"
         *   state. If a RST_STREAM frame identifying an idle stream is
         *   received, the recipient MUST treat this as a connection error
         *   (Section 5.4.1) of type PROTOCOL_ERROR.
         *
         * Note:
         *   If we didn't find the stream in the hash table it must be
         *   "idle". *)
        report_connection_error t Error_code.ProtocolError

let apply_settings_list t settings =
  let open Scheduler in
  (* From RFC7540§6.5:
   *   Each parameter in a SETTINGS frame replaces any existing value for
   *   that parameter. Parameters are processed in the order in which they
   *   appear, and a receiver of a SETTINGS frame does not need to maintain
   *   any state other than the current value of its parameters. *)
  let new_settings =
    List.fold_left
      (fun (acc : Settings.t) item ->
         match item with
         | Settings.HeaderTableSize x ->
           (* From RFC7540§6.5.2:
            *   Allows the sender to inform the remote endpoint of the maximum
            *   size of the header compression table used to decode header
            *   blocks, in octets. *)
           Hpack.Encoder.set_capacity t.hpack_encoder x;
           { acc with header_table_size = x }
         | EnablePush x ->
           (* We've already verified that this setting is either 0 or 1 in the
            * call to `Settings.check_settings_list` above. *)
           { acc with enable_push = x = 1 }
         | MaxConcurrentStreams x -> { acc with max_concurrent_streams = x }
         | InitialWindowSize new_val ->
           (* From RFC7540§6.9.2:
            *   [...] a SETTINGS frame can alter the initial flow-control
            *   window size for streams with active flow-control windows (that
            *   is, streams in the "open" or "half-closed (remote)" state).
            *   When the value of SETTINGS_INITIAL_WINDOW_SIZE changes, a
            *   receiver MUST adjust the size of all stream flow-control
            *   windows that it maintains by the difference between the new
            *   value and the old value. *)
           let old_val = acc.initial_window_size in
           let growth = Int32.sub new_val old_val in
           let exception Local in
           (match
              Scheduler.iter
                ~f:(fun (Scheduler.Stream { descriptor; _ } as stream) ->
                  (* From RFC7540§6.9.2:
                   *   An endpoint MUST treat a change to
                   *   SETTINGS_INITIAL_WINDOW_SIZE that causes any
                   *   flow-control window to exceed the maximum size as a
                   *   connection error (Section 5.4.1) of type
                   *   FLOW_CONTROL_ERROR. *)
                  (* A closed stream keeps no window: it stays in the table for a while,
                   * and how long depends on the reads (see
                   * [Scheduler.tick_closed_streams]). *)
                  if
                    (not (Stream.is_closed descriptor))
                    && not (Scheduler.add_flow stream growth)
                  then raise Local)
                t.streams
            with
           | () -> ()
           | exception Local ->
             report_connection_error
               t
               ~reason:
                 (Format.sprintf
                    "Window size for stream would exceed %ld"
                    Settings.WindowSize.max_window_size)
               Error_code.FlowControlError);
           { acc with initial_window_size = new_val }
         | MaxFrameSize x ->
           (* XXX: We're probably not abiding entirely by this. If we get a
            * MAX_FRAME_SIZE setting we'd need to reallocate the read buffer?
            * This will need support from the I/O runtimes. *)
           Scheduler.iter
             ~f:(fun (Stream { descriptor; _ }) ->
               if Reqd.requires_output descriptor
               then descriptor.max_frame_size <- x)
             t.streams;
           { acc with max_frame_size = x }
         | MaxHeaderListSize x -> { acc with max_header_list_size = Some x })
      t.settings
      settings
  in
  t.settings <- new_settings

let write_settings_frame t ~ack settings =
  let flags =
    if ack then Flags.(set_ack default_flags) else Flags.default_flags
  in
  let frame_info = Writer.make_frame_info ~flags Stream_identifier.connection in
  Writer.write_settings t.writer frame_info settings;
  if not ack
  then
    (* Don't expected our acknowledgements to be acknowledged... *)
    t.unacked_settings <- t.unacked_settings + 1

let process_settings_frame t { Frame.frame_header; _ } settings =
  let { Frame.flags; _ } = frame_header in
  (* We already checked that an acked SETTINGS is empty. Don't need to do
   * anything else in that case *)
  if Flags.(test_ack flags)
  then (
    t.unacked_settings <- t.unacked_settings - 1;
    if t.unacked_settings < 0
    then
      report_connection_error
        t
        ~reason:"Received unexpected SETTINGS frame with acknowledgement"
        Error_code.ProtocolError)
  else
    match Settings.check_settings_list settings with
    | Ok () ->
      apply_settings_list t settings;
      (* From RFC7540§6.5.2:
       *   Once all values have been processed, the recipient MUST immediately
       *   emit a SETTINGS frame with the ACK flag set.
       *
       * From RFC7540§6.5:
       *   ACK (0x1): [...] When this bit is set, the payload of the SETTINGS
       *   frame MUST be empty. *)
      write_settings_frame t ~ack:true [];
      wakeup_writer t
    | Error error -> report_error t error

let process_ping_frame t { Frame.frame_header; _ } payload =
  let { Frame.flags; _ } = frame_header in
  (* From RFC7540§6.7:
   *   ACK (0x1): When set, bit 0 indicates that this PING frame is a PING
   *   response. [...] An endpoint MUST NOT respond to PING frames containing
   *   this flag. *)
  if not (Flags.test_ack flags)
  then (
    (* From RFC7540§6.7:
     *   Receivers of a PING frame that does not include an ACK flag MUST send
     *   a PING frame with the ACK flag set in response, with an identical
     *   payload. PING responses SHOULD be given higher priority than any other
     *   frame. *)
    let frame_info =
      Writer.make_frame_info
      (* From RFC7540§6.7:
       *   ACK (0x1): When set, bit 0 indicates that this PING frame is a
       *   PING response. An endpoint MUST set this flag in PING
       *   responses. *)
        ~flags:Flags.(set_ack default_flags)
        Stream_identifier.connection
    in
    (* From RFC7540§6.7:
     *   Receivers of a PING frame that does not include an ACK flag MUST send
     *   a PING frame with the ACK flag set in response, with an identical
     *   payload. *)
    Writer.write_ping t.writer frame_info payload;
    wakeup_writer t)

let process_goaway_frame t _frame ~last_stream_id:_ ~data error =
  match error with
  | Error_code.NoError ->
    (* From RFC9113§6.8:
     *   Activity on streams numbered lower than or equal to the last stream
     *   identifier might still complete successfully. The sender of a GOAWAY
     *   frame might gracefully shut down a connection by sending a GOAWAY
     *   frame, maintaining the connection in an "open" state until all
     *   in-progress streams complete.
     *
     * The client opens no more streams, and waits for the responses to its
     * requests: the connection closes after them, as when the server starts
     * the graceful shutdown. *)
    goaway t
  | _ ->
    let reason =
      match Bigstringaf.length data with
      | 0 -> None
      | len -> Some (Bigstringaf.substring data ~off:0 ~len)
    in
    report_connection_error t ?reason error

let add_window_increment : type a.
  t -> a Scheduler.PriorityTreeNode.node -> int32 -> unit
  =
 fun t stream increment ->
  let open Scheduler in
  let did_add = Scheduler.add_flow stream increment in
  let stream_id = Scheduler.stream_id stream in
  let new_flow =
    match stream with
    | Connection { flow; _ } -> flow
    | Stream { flow; _ } -> flow
  in
  if did_add
  then (
    if Int32.compare new_flow 0l > 0
    then
      (* Don't bother waking up the writer if the new flow doesn't allow
       * the stream to write. *)
      wakeup_writer t)
  else if Stream_identifier.is_connection stream_id
  then
    report_connection_error
      t
      ~reason:
        (Printf.sprintf
           "Window size for stream would exceed %ld"
           Settings.WindowSize.max_window_size)
      Error_code.FlowControlError
  else report_stream_error t stream_id Error_code.FlowControlError

let process_window_update_frame t { Frame.frame_header; _ } window_increment =
  let open Scheduler in
  let { Frame.stream_id; _ } = frame_header in
  (* From RFC7540§6.9:
   *   The WINDOW_UPDATE frame can be specific to a stream or to the entire
   *   connection. In the former case, the frame's stream identifier indicates
   *   the affected stream; in the latter, the value "0" indicates that the
   *   entire connection is the subject of the frame. *)
  if Stream_identifier.is_connection stream_id
  then add_window_increment t t.streams window_increment
  else
    match Scheduler.get_node t.streams stream_id with
    | Some (Stream { descriptor; _ } as stream_node) ->
      (match descriptor.state with
      | Idle ->
        (* From RFC7540§5.1:
         *   idle: [...] Receiving any frame other than HEADERS or PRIORITY on
         *   a stream in this state MUST be treated as a connection error
         *   (Section 5.4.1) of type PROTOCOL_ERROR. *)
        report_connection_error t Error_code.ProtocolError
      | Active _
      (* From RFC7540§5.1:
       *   reserved (local): [...] A PRIORITY or WINDOW_UPDATE frame MAY be
       *   received in this state. *)
      | Reserved _ ->
        add_window_increment t stream_node window_increment
      | Closed _ ->
        (* From RFC7540§6.9:
         *   [...] a receiver could receive a WINDOW_UPDATE frame on a
         *   "half-closed (remote)" or "closed" stream. A receiver MUST NOT
         *   treat this as an error (see Section 5.1). *)
        (* From RFC7540§5.1:
         *   Endpoints MUST ignore WINDOW_UPDATE or RST_STREAM frames received
         *   in this state, though endpoints MAY choose to treat frames that
         *   arrive a significant time after sending END_STREAM as a connection
         *   error (Section 5.4.1) of type PROTOCOL_ERROR. *)
        ())
    | None ->
      if not (was_closed_or_implicitly_closed t stream_id)
      then
        (* From RFC7540§5.1:
         *   idle: [...] Receiving any frame other than HEADERS or PRIORITY on
         *   a stream in this state MUST be treated as a connection error
         *   (Section 5.4.1) of type PROTOCOL_ERROR. *)
        report_connection_error t Error_code.ProtocolError

let process_continuation_frame t { Frame.frame_header; _ } headers_block =
  let { Frame.stream_id; flags; _ } = frame_header in
  if not (Stream_identifier.is_request stream_id)
  then
    (* From RFC7540§5.1.1:
     *   Streams initiated by a client MUST use odd-numbered stream
     *   identifiers. [...] An endpoint that receives an unexpected stream
     *   identifier MUST respond with a connection error (Section 5.4.1) of
     *   type PROTOCOL_ERROR. *)
    report_connection_error t Error_code.ProtocolError
  else
    match Scheduler.get_node t.streams stream_id with
    | Some (Scheduler.Stream { descriptor; _ } as stream) ->
      (match descriptor.state with
      | Active (Open (PartialHeaders partial_headers), active_stream) ->
        handle_headers_block
          t
          stream
          active_stream
          partial_headers
          flags
          headers_block
      | Active
          ( Open (ActiveMessage _)
          , ({ trailers_parser = Some partial_headers; _ } as active_stream) )
        ->
        handle_trailer_headers
          t
          stream
          active_stream
          partial_headers
          flags
          headers_block
      | _ ->
        (* TODO: maybe need to handle the case where the stream has been closed
         * due to a stream error. *)
        (* From RFC7540§6.10:
         *   A RST_STREAM is the last frame that an endpoint can send on a
         *   stream. The peer that sends the RST_STREAM frame MUST be prepared
         *   to receive any frames that were sent or enqueued for sending by
         *   the remote peer. These frames can be ignored, except where they
         *   modify connection state (such as the state maintained for header
         *   compression (Section 4.3) or flow control). *)
        report_connection_error t Error_code.ProtocolError)
    | None ->
      (* From RFC7540§6.10:
       *   A CONTINUATION frame MUST be preceded by a HEADERS, PUSH_PROMISE or
       *   CONTINUATION frame without the END_HEADERS flag set. A recipient
       *   that observes violation of this rule MUST respond with a connection
       *   error (Section 5.4.1) of type PROTOCOL_ERROR. *)
      report_connection_error t Error_code.ProtocolError

let default_error_handler ?request:_ error handle =
  let message =
    match error with
    | `Exn exn -> Printexc.to_string exn
    | (#Status.client_error | #Status.server_error) as error ->
      Status.to_string error
  in
  let body = handle Headers.empty in
  Body.Writer.write_string body message;
  Body.Writer.close body

let write_connection_preface t =
  (* Check if the settings for the connection are different than the default
   * HTTP/2 settings. In the event that they are, we need to send a non-empty
   * SETTINGS frame advertising our configuration. *)
  let settings = Settings.settings_for_the_connection t.settings in
  (* XXX(anmonteiro): same as in the client. Revert
   * [t.settings.initial_window_size] to the spec-default value until we
   * receive a setting for it. The same for [t.settings.max_frame_size], the
   * largest frame that the server may send, whatever the largest frame that
   * it accepts ([read_buffer_size]). *)
  t.settings <-
    { t.settings with
      initial_window_size = Settings.default.initial_window_size
    ; max_frame_size = Settings.default.max_frame_size
    ; max_header_list_size = Settings.default.max_header_list_size
    };
  (* Now send the connection preface, including our settings for the
   * connection.
   *
   * From RFC7540§3.5:
   *   The server connection preface consists of a potentially empty
   *   SETTINGS frame (Section 6.5) that MUST be the first frame the
   *   server sends in the HTTP/2 connection. *)
  write_settings_frame ~ack:false t settings;
  (* If a higher value for the connection's window is configured (by default,
   * the initial window size), add more tokens to the connection (we have no
   * streams at this point). *)
  let connection_window_size = Config.connection_window_size t.config in
  if connection_window_size > Settings.default.initial_window_size
  then
    let diff =
      Int32.sub connection_window_size Settings.default.initial_window_size
    in
    send_window_update t t.streams diff

let create_generic ~h2c ~config ~error_handler request_handler =
  let settings = Config.to_settings config in
  (* Size the writer buffer above Scheduler.write_budget (64 KiB) plus frame
   * headers and queued control/HEADERS frames so flushing DATA frames does not
   * overflow Faraday's buffer and allocate fresh Bigstrings. *)
  let writer = Writer.create (max 0x4000 (settings.max_frame_size + 9)) in
  let rec connection_preface_handler recv_frame settings_list =
    let t = Lazy.force t in
    (* If this connection is `h2c` (HTTP/2 over TCP), we have already written
     * the server connection preface. This is only necessary if we're
     * responding to a client-initiated connection, but in `h2c` the server
     * writes the preface first (handled below in `create_h2c`) *)
    if not h2c then write_connection_preface t;
    (* Now process the client's SETTINGS frame. `process_settings_frame` will
     * take care of calling `wakeup_writer`. *)
    process_settings_frame t recv_frame settings_list
  and frame_handler r =
    let t = Lazy.force t in
    match r with
    | _ when Reader.is_closed t.reader ->
      (* After a connection error: see [report_error]. *)
      ()
    | Error e -> report_error t e
    | Ok ({ Frame.frame_payload; frame_header } as frame) ->
      (match t.receiving_headers_for_stream with
      | Some stream_id
        when (not Stream_identifier.(stream_id === frame_header.stream_id))
             || frame_header.frame_type <> Continuation ->
        (* From RFC7540§6.2:
         *   A HEADERS frame without the END_HEADERS flag set MUST be followed
         *   by a CONTINUATION frame for the same stream. A receiver MUST treat
         *   the receipt of any other type of frame or a frame on a different
         *   stream as a connection error (Section 5.4.1) of type
         *   PROTOCOL_ERROR. *)
        report_connection_error
          t
          ~reason:
            "HEADERS or PUSH_PROMISE without the END_HEADERS flag set must be \
             followed by a CONTINUATION frame for the same stream"
          Error_code.ProtocolError
      | _ ->
        (match frame_payload with
        | Headers (priority, headers_block) ->
          process_headers_frame t frame ~priority headers_block
        | Data payload -> process_data_frame t frame payload
        | Priority priority -> process_priority_frame t frame priority
        | RSTStream error_code -> process_rst_stream_frame t frame error_code
        | Settings settings -> process_settings_frame t frame settings
        | PushPromise _ ->
          (* From RFC7540§8.2:
           *   A client cannot push. Thus, servers MUST treat the receipt of a
           *   PUSH_PROMISE frame as a connection error (Section 5.4.1) of type
           *   PROTOCOL_ERROR. *)
          report_connection_error
            t
            ~reason:"Client cannot push"
            Error_code.ProtocolError
        | Ping data -> process_ping_frame t frame data
        | GoAway (last_stream_id, error, data) ->
          process_goaway_frame t frame ~last_stream_id ~data error
        | WindowUpdate window_size ->
          process_window_update_frame t frame window_size
        | Continuation _ when t.receiving_headers_for_stream = None ->
          (* From RFC9113§6.10:
           *   A CONTINUATION frame MUST be preceded by a HEADERS, PUSH_PROMISE
           *   or CONTINUATION frame without the END_HEADERS flag set. A
           *   recipient that observes violation of this rule MUST respond with
           *   a connection error (Section 5.4.1) of type PROTOCOL_ERROR.
           *
           * The stream may still have the parser of its last header block:
           * running it again would decode the block twice, and leave the HPACK
           * decoder's table out of step. *)
          report_connection_error t Error_code.ProtocolError
        | Continuation headers_block ->
          process_continuation_frame t frame headers_block
        | Unknown _ ->
          (* TODO: in the future we can expose a hook for handling unknown
           * frames, e.g. the ALTSVC frame defined in RFC7838§4
           * (https://tools.ietf.org/html/rfc7838#section-4) *)
          (* From RFC7540§5.1:
           *   Frames of unknown types are ignored. *)
          ()))
  and t =
    lazy
      { settings
      ; reader =
          Reader.server_frames
            ~max_frame_size:settings.max_frame_size
            connection_preface_handler
            frame_handler
      ; writer
      ; config
      ; request_handler
      ; error_handler
      ; streams = Scheduler.make_root ()
      ; current_client_streams = 0
      ; max_client_stream_id = 0l
      ; max_pushed_stream_id = 0l
      ; receiving_headers_for_stream = None
      ; draining = false
      ; goaway_last_stream_id = None
      ; did_send_go_away = false
      ; unacked_settings = 0
      ; connection_credit = 0l
      ; client_errors = 0
      ; reset_streams = Hashtbl.create 16
      ; reset_order = Queue.create ()
      ; hpack_encoder = Hpack.Encoder.(create settings.header_table_size)
      ; hpack_decoder =
          Hpack.Decoder.create
            ?max_header_list_size:config.max_header_list_size
            settings.header_table_size
      }
  in
  Lazy.force t

let create
      ?(config = Config.default)
      ?(error_handler = default_error_handler)
      request_handler
  =
  (* `h2c` false = direct *)
  create_generic ~h2c:false ~config ~error_handler request_handler

let handle_h2c_request t headers request_body_iovecs =
  (* From RFC7540§3.2:
   *   The HTTP/1.1 request that is sent prior to upgrade is assigned a stream
   *   identifier of 1 (see Section 5.1.1) with default priority values
   *   (Section 5.3.5). *)
  match open_stream ~priority:Priority.default_priority t 1l with
  | Some (Scheduler.Stream { descriptor = reqd; _ } as stream) ->
    let active_stream =
      Reqd.create_active_stream
        t.hpack_encoder
        t.config.response_body_buffer_size
        (create_push_stream t)
    in
    t.max_client_stream_id <- reqd.Stream.id;
    let lengthv = Httpun_types.IOVec.lengthv request_body_iovecs in
    let end_stream = lengthv = 0 in
    handle_headers t ~end_stream stream active_stream (Ok headers);
    let request = Reqd.request reqd in
    let request_body = Reqd.request_body reqd in
    let request_info = Reqd.create_active_request request request_body in
    request_info.request_body_bytes <-
      Int64.(add request_info.request_body_bytes (of_int lengthv));
    (* From RFC7540§3.2:
     *   Stream 1 is implicitly "half-closed" from the client toward the server
     *   (see Section 5.1), since the request is completed as an HTTP/1.1
     *   request. After commencing the HTTP/2 connection, stream 1 is used for
     *   the response. *)
    reqd.state <- Active (HalfClosed request_info, active_stream);
    if not end_stream
    then
      if not (Body.Reader.is_closed request_body)
      then (
        List.iter
          (fun { Httpun_types.IOVec.buffer; off; len } ->
             Body.Reader.schedule_bigstring request_body ~off ~len buffer)
          request_body_iovecs;
        (* Close the request body, we're not expecting more input. *)
        Body.Reader.close request_body)
  | None -> ()

(* This function is meant to be called inside an HTTP/1.1 upgrade handler.
 *
 * It's useful to have the request body on the server because a single request
 * handler may process both upgraded (h2c) and direct connections. Given the
 * following, application code that calls this function needs to buffer the
 * entire request body in memory if it wants, so we can just get a
 * `Bigstringaf.t IOVec.t list`
 *
 *
 * From RFC7540§3.2:
 *   Requests that contain a payload body MUST be sent in their
 *   entirety before the client can send HTTP/2 frames. This means
 *   that a large request can block the use of the connection until
 *   it is completely sent. *)
let create_h2c
      ?(config = Config.default)
      ?(error_handler = default_error_handler)
      ~headers
      ~target
      ~meth
      ?(request_body = [])
      request_handler
  =
  (* From RFC7540§3.2.1:
   *   A request that upgrades from HTTP/1.1 to HTTP/2 MUST include exactly one
   *   HTTP2-Settings header field.
   *
   *   [...] A server MUST NOT upgrade the connection to HTTP/2 if this header
   *   field is not present or if more than one is present. A server MUST NOT
   *   send this header field. *)
  match
    Httpun_types.Headers.(
      get_multi headers "http2-settings", get_multi headers "connection")
  with
  | [ settings ], [ connection ] when Headers.is_valid_h2c_connection connection
    ->
    (* From RFC7540§3.2.1:
     *   The content of the HTTP2-Settings header field is the payload of a
     *   SETTINGS frame (Section 6.5), encoded as a base64url string (that is,
     *   the URL- and filename-safe Base64 encoding described in Section 5 of
     *   [RFC4648], with any trailing '=' characters omitted).
     *
     *   [...] A server decodes and interprets these values as it would any
     *   other SETTINGS frame. Explicit acknowledgement of these settings
     *   (Section 6.5.3) is not necessary, since a 101 response serves as
     *   implicit acknowledgement. *)
    (match Headers.of_http1 ~headers ~target ~meth with
    | Ok h2_headers ->
      (match Settings.of_base64 settings with
      | Ok upgrade_settings ->
        let settings_list =
          Settings.settings_for_the_connection upgrade_settings
        in
        (match Settings.check_settings_list settings_list with
        | Ok () ->
          let t =
            create_generic ~h2c:true ~config ~error_handler request_handler
          in
          apply_settings_list t settings_list;
          (* From RFC7540§3.5:
           *   The first HTTP/2 frame sent by the server MUST be a server
           *   connection preface (Section 3.5) consisting of a SETTINGS
           *   frame (Section 6.5).
           *
           *   Note: as opposed to a connection started by a client, in h2c
           *   we're upgrading from HTTP/1.1 so the server is reponsible for
           *   writing the HTTP/2 connection preface to the wire first. We
           *   also configure the connection with `~h2c:true` above to not
           *   send it a second time. *)
          write_connection_preface t;
          (* From RFC7540§3.2:
           *   A server that supports HTTP/2 accepts the upgrade with a 101
           *   (Switching Protocols) response. After the empty line that
           *   terminates the 101 response, the server can begin sending
           *   HTTP/2 frames. These frames MUST include a response to the
           *   request that initiated the upgrade *)
          handle_h2c_request t h2_headers request_body;
          Ok t
        | Error error -> Error (Error.message error))
      | Error msg -> Error msg)
    | Error msg -> Error msg)
  | _ ->
    Error
      "A request that upgrades from HTTP/1.1 to HTTP/2 MUST include exactly \
       one HTTP2-Settings header field and HTTP2-Settings as a connection \
       option in the Connection header field."

let next_read_operation t =
  Scheduler.tick_closed_streams t.streams;
  if Reader.is_closed t.reader then shutdown_reader t;
  match Reader.next t.reader with
  | (`Read | `Close) as operation -> operation
  | `Error e ->
    report_error t e;
    (match e with
    | ConnectionError _ ->
      (* From RFC7540§5.4.1:
       *   A connection error is any error that prevents further processing
       *   of the frame layer or corrupts any connection state. *)
      `Close
    | StreamError _ ->
      (* From RFC7540§5.4.2:
       *   A stream error is an error related to a specific stream that does
       *   not affect processing of other streams. *)
      if Reader.is_closed t.reader then `Close else `Read)

let read t bs ~off ~len = Reader.read_with_more t.reader bs ~off ~len Incomplete

let read_eof t bs ~off ~len =
  Reader.read_with_more t.reader bs ~off ~len Complete

(* XXX(anmonteiro): this function is here to please the Gluten `RUNTIME`
 * interface.
 *
 * We don't expect this function to ever be called. H2 never issues `Yield`
 * commands because the connection is multiplexed, and it's therefore always
 * looking to read frames from the peer. *)
let yield_reader _t k = k ()

let next_write_operation t =
  let max_frame = t.settings.max_frame_size + 9 in
  let budget = Writer.data_budget t.writer ~max_frame in
  if budget > 0
  then
    Scheduler.flush
      ~budget
      t.streams
      (t.max_client_stream_id, t.max_pushed_stream_id);
  Writer.next t.writer

let report_write_result t result = Writer.report_result t.writer result
let yield_writer t k = Writer.on_wakeup_writer t.writer k
