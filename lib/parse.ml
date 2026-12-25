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

open Angstrom

let default_frame_header =
  { Frame.payload_length = 0
  ; flags = Flags.default_flags
  ; stream_id = -1l
  ; frame_type = Unknown (-1)
  }

type parse_context =
  { mutable frame_header : Frame.frame_header
  ; mutable remaining_bytes_to_skip : int
  ; mutable did_report_stream_error : bool
  ; (* TODO: This should change as new settings frames arrive, but we don't yet
     * resize the read buffer. *)
    max_frame_size : int
  }

let connection_error error_code msg =
  Error Error.(ConnectionError (error_code, msg))

let stream_error error_code stream_id =
  Error Error.(StreamError (stream_id, error_code))

let parse_uint24 o1 o2 o3 = (o1 lsl 16) lor (o2 lsl 8) lor o3

let frame_length =
  (* From RFC7540§4.1:
   *   Length: The length of the frame payload expressed as an unsigned 24-bit
   *   integer. *)
  lift3 parse_uint24 any_uint8 any_uint8 any_uint8

let frame_type =
  (* From RFC7540§4.1:
   *   Type: The 8-bit type of the frame. The frame type determines the format
   *   and semantics of the frame. Implementations MUST ignore and discard any
   *   frame that has a type that is unknown. *)
  lift Frame.FrameType.parse any_uint8

let flags =
  (* From RFC7540§4.1:
   *   Flags: An 8-bit field reserved for boolean flags specific to the frame
   *   type. *)
  any_uint8

let parse_stream_identifier n =
  (* From RFC7540§4.1:
   *   Stream Identifier: A stream identifier (see Section 5.1.1) expressed as
   *   an unsigned 31-bit integer. The value 0x0 is reserved for frames that
   *   are associated with the connection as a whole as opposed to an
   *   individual stream. *)
  Int32.(logand n (sub (shift_left 1l 31) 1l))

let stream_identifier = lift parse_stream_identifier BE.any_int32

let parse_frame_header =
  lift4
    (fun payload_length frame_type flags stream_id ->
       { Frame.flags; payload_length; stream_id; frame_type })
    frame_length
    frame_type
    flags
    stream_identifier
  <?> "frame_header"
  (* The parser commits after parsing the frame header so that the entire
   * underlying buffer can be used to store the payload length. This matters
   * because the size of the buffer that gets allocated is the maximum frame
   * payload negotiated by the HTTP/2 settings synchronization. The 9 octets
   * that make up the frame header are, therefore, very important in order for
   * h2 not to return a FRAME_SIZE_ERROR. *)
  <* commit

let frame_header_length = 9

(* The frame header at [off] in [bs], which holds at least
 * [frame_header_length] octets from there, as [parse_frame_header] reads
 * it. *)
let read_frame_header bs off =
  let byte i = Char.code (Bigstringaf.unsafe_get bs (off + i)) in
  { Frame.payload_length = parse_uint24 (byte 0) (byte 1) (byte 2)
  ; frame_type = Frame.FrameType.parse (byte 3)
  ; flags = byte 4
  ; stream_id =
      parse_stream_identifier (Bigstringaf.unsafe_get_int32_be bs (off + 5))
  }

let parse_padded_payload { Frame.payload_length; flags; _ } parser =
  if Flags.test_padded flags
  then
    if payload_length = 0
    then
      return
        (connection_error
           FrameSizeError
           "Padded frame must be at least 1 octet")
    else
      any_uint8 >>= fun pad_length ->
      (* From RFC7540§6.1:
       *   Pad Length: An 8-bit field containing the length of the frame
       *   padding in units of octets.
       *
       *   Data: Application data. The amount of data is the remainder of the
       *   frame payload after subtracting the length of the other fields that
       *   are present.
       *
       *   Padding: Padding octets that contain no application semantic
       *   value. *)
      if pad_length >= payload_length
      then
        (* From RFC7540§6.1:
         *   If the length of the padding is the length of the frame payload or
         *   greater, the recipient MUST treat this as a connection error
         *   (Section 5.4.1) of type PROTOCOL_ERROR. *)
        advance (payload_length - 1) >>| fun () ->
        connection_error ProtocolError "Padding size exceeds payload size"
      else
        (* Subtract the octet that contains the length of padding, and the
         * padding octets. *)
        let relevant_length = payload_length - 1 - pad_length in
        parser relevant_length <* advance pad_length
  else parser payload_length

let parse_data_frame ({ Frame.stream_id; payload_length; _ } as frame_header) =
  if Stream_identifier.is_connection stream_id
  then
    (* From RFC7540§6.1:
     *   DATA frames MUST be associated with a stream. If a DATA frame is
     *   received whose stream identifier field is 0x0, the recipient MUST
     *   respond with a connection error (Section 5.4.1) of type
     *   PROTOCOL_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error
      ProtocolError
      "Data frames must be associated with a stream"
  else
    (* The payload is a view of the input, not a copy: the connection copies
     * it if it keeps it. It is valid only until the frame has been handled,
     * which is right after it is parsed, while the input is the same. With
     * padding, the view is taken once the padding too is in the input: were
     * the parser to stop for the padding, the input could be another buffer
     * by the time the frame is handled. *)
    let view length buffer ~off ~len:_ =
      Ok (Frame.Data { Httpun_types.IOVec.buffer; off; len = length })
    in
    let parse_data length =
      if Flags.test_padded frame_header.flags
      then Unsafe.peek (payload_length - 1) (view length) <* advance length
      else Unsafe.take length (view length)
    in
    parse_padded_payload frame_header parse_data

let parse_priority =
  lift2
    (fun stream_dependency weight ->
       let e = Priority.test_exclusive stream_dependency in
       { Priority.exclusive =
           e
           (* From RFC7540§6.3:
            *   An unsigned 8-bit integer representing a priority weight for the
            *   stream (see Section 5.3). Add one to the value to obtain a
            *   weight between 1 and 256. *)
       ; weight = weight + 1
       ; stream_dependency = parse_stream_identifier stream_dependency
       })
    BE.any_int32
    any_uint8

let parse_headers_frame frame_header =
  let { Frame.payload_length; stream_id; flags; _ } = frame_header in
  if Stream_identifier.is_connection stream_id
  then
    (* From RFC7540§6.2:
     *   HEADERS frames MUST be associated with a stream. If a HEADERS frame is
     *   received whose stream identifier field is 0x0, the recipient MUST
     *   respond with a connection error (Section 5.4.1) of type
     *   PROTOCOL_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error ProtocolError "HEADERS must be associated with a stream"
  else
    let parse_headers length =
      if Flags.test_priority flags
      then
        if length < 5
        then
          let err =
            if Flags.test_padded flags
            then
              connection_error ProtocolError "Padding size exceeds payload size"
            else
              connection_error
                FrameSizeError
                "HEADERS with PRIORITY must be at least 5 octets"
          in
          advance length >>| fun () -> err
        else
          lift2
            (fun priority headers -> Ok (Frame.Headers (priority, headers)))
            parse_priority
            (* See RFC7540§6.3:
             *   Stream Dependency (4 octets) + Weight (1 octet). *)
            (take_bigstring (length - 5))
      else
        lift
          (fun headers_block ->
             Ok (Frame.Headers (Priority.default_priority, headers_block)))
          (take_bigstring length)
    in
    parse_padded_payload frame_header parse_headers

let parse_priority_frame { Frame.payload_length; stream_id; _ } =
  if Stream_identifier.is_connection stream_id
  then
    (* From RFC7540§6.3:
     *   The PRIORITY frame always identifies a stream. If a PRIORITY frame is
     *   received with a stream identifier of 0x0, the recipient MUST respond
     *   with a connection error (Section 5.4.1) of type PROTOCOL_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error ProtocolError "PRIORITY must be associated with a stream"
  else if payload_length <> 5
  then
    (* From RFC7540§6.3:
     *   A PRIORITY frame with a length other than 5 octets MUST be treated as
     *   a stream error (Section 5.4.2) of type FRAME_SIZE_ERROR. *)
    advance payload_length >>| fun () -> stream_error FrameSizeError stream_id
  else lift (fun priority -> Ok (Frame.Priority priority)) parse_priority

let parse_error_code = lift Error_code.parse BE.any_int32

let parse_rst_stream_frame { Frame.payload_length; stream_id; _ } =
  if Stream_identifier.is_connection stream_id
  then
    (* From RFC7540§6.4:
     *   RST_STREAM frames MUST be associated with a stream. If a RST_STREAM
     *   frame is received with a stream identifier of 0x0, the recipient MUST
     *   treat this as a connection error (Section 5.4.1) of type
     *   PROTOCOL_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error ProtocolError "RST_STREAM must be associated with a stream"
  else if payload_length <> 4
  then
    (* From RFC7540§6.4:
     *   A RST_STREAM frame with a length other than 4 octets MUST be treated
     *   as a connection error (Section 5.4.1) of type FRAME_SIZE_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error
      FrameSizeError
      "RST_STREAM payload must be 4 octets in length"
  else lift (fun error_code -> Ok (Frame.RSTStream error_code)) parse_error_code

let parse_settings_frame { Frame.payload_length; stream_id; flags; _ } =
  if not (Stream_identifier.is_connection stream_id)
  then
    (* From RFC7540§6.5:
     *   If an endpoint receives a SETTINGS frame whose stream identifier field
     *   is anything other than 0x0, the endpoint MUST respond with a
     *   connection error (Section 5.4.1) of type PROTOCOL_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error
      ProtocolError
      "SETTINGS must be associated with stream id 0x0"
  else if payload_length mod 6 <> 0
  then
    (* From RFC7540§6.5:
     *   A SETTINGS frame with a length other than a multiple of 6 octets MUST
     *   be treated as a connection error (Section 5.4.1) of type
     *   FRAME_SIZE_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error
      FrameSizeError
      "SETTINGS payload size must be a multiple of 6"
  else if Flags.test_ack flags && payload_length <> 0
  then
    (* From RFC7540§6.5:
     *   Receipt of a SETTINGS frame with the ACK flag set and a length field
     *   value other than 0 MUST be treated as a connection error
     *   (Section 5.4.1) of type FRAME_SIZE_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error FrameSizeError "SETTINGS with ACK must be empty"
  else
    let num_settings = payload_length / Settings.octets_per_setting in
    Settings.parse_settings_payload num_settings >>| fun xs ->
    Ok (Frame.Settings xs)

let parse_push_promise_frame frame_header =
  let { Frame.payload_length; stream_id; flags; _ } = frame_header in
  if Stream_identifier.is_connection stream_id
  then
    (* From RFC7540§6.6:
     *   The stream identifier of a PUSH_PROMISE frame indicates the
     *   stream it is associated with. If the stream identifier field
     *   specifies the value 0x0, a recipient MUST respond with a
     *   connection error (Section 5.4.1) of type PROTOCOL_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error ProtocolError "PUSH must be associated with a stream"
  else
    let parse_push_promise length =
      if length < 4
      then
        let err =
          if Flags.test_padded flags
          then
            connection_error ProtocolError "Padding size exceeds payload size"
          else
            connection_error
              FrameSizeError
              "PUSH_PROMISE must be at least 4 octets"
        in
        advance length >>| fun () -> err
      else
        lift2
          (fun promised_stream_id fragment ->
             if Stream_identifier.is_connection promised_stream_id
             then
               (* From RFC7540§6.6:
                *   A receiver MUST treat the receipt of a PUSH_PROMISE that
                *   promises an illegal stream identifier (Section 5.1.1) as a
                *   connection error (Section 5.4.1) of type PROTOCOL_ERROR. *)
               connection_error
                 ProtocolError
                 "PUSH must not promise stream id 0x0"
             else if Stream_identifier.is_request promised_stream_id
             then
               (* From RFC7540§6.6:
                *   A receiver MUST treat the receipt of a PUSH_PROMISE that
                *   promises an illegal stream identifier (Section 5.1.1) as a
                *   connection error (Section 5.4.1) of type PROTOCOL_ERROR.
                *
                * Note: An odd-numbered stream is an invalid stream identifier for
                * the server, and only the server can send PUSH_PROMISE frames:
                *
                * From RFC7540§8.2.1:
                *   PUSH_PROMISE frames MUST NOT be sent by the client. *)
               connection_error
                 ProtocolError
                 "PUSH must be associated with an even-numbered stream id"
             else Ok Frame.(PushPromise (promised_stream_id, fragment)))
          stream_identifier
          (* From RFC7540§6.6:
           *   The PUSH_PROMISE frame includes the unsigned 31-bit identifier of
           *   the stream the endpoint plans to create along with a set of
           *   headers that provide additional context for the stream. *)
          (take_bigstring (length - 4))
    in
    parse_padded_payload frame_header parse_push_promise

let parse_ping_frame { Frame.payload_length; stream_id; _ } =
  if not (Stream_identifier.is_connection stream_id)
  then
    (* From RFC7540§6.7:
     *   PING frames are not associated with any individual stream. If a PING
     *   frame is received with a stream identifier field value other than
     *   0x0, the recipient MUST respond with a connection error
     *   (Section 5.4.1) of type PROTOCOL_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error ProtocolError "PING must be associated with stream id 0x0"
  else if payload_length <> 8
  then
    (* From RFC7540§6.7:
     *   Receipt of a PING frame with a length field value other than 8 MUST
     *   be treated as a connection error (Section 5.4.1) of type
     *   FRAME_SIZE_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error FrameSizeError "PING payload must be 8 octets in length"
  else lift (fun bs -> Ok (Frame.Ping bs)) (take_bigstring payload_length)

let parse_go_away_frame { Frame.payload_length; stream_id; _ } =
  if not (Stream_identifier.is_connection stream_id)
  then
    (* From RFC7540§6.8:
     *   The GOAWAY frame applies to the connection, not a specific stream. An
     *   endpoint MUST treat a GOAWAY frame with a stream identifier other than
     *   0x0 as a connection error (Section 5.4.1) of type PROTOCOL_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error
      ProtocolError
      "GOAWAY must be associated with stream id 0x0"
  else
    lift3
      (fun last_stream_id err debug_data ->
         Ok (Frame.GoAway (last_stream_id, err, debug_data)))
      stream_identifier
      parse_error_code
      (take_bigstring (payload_length - 8))

let window_update_payload stream_id uint =
  (* From RFC7540§6.9:
   *   The frame payload of a WINDOW_UPDATE frame is one reserved bit plus an
   *   unsigned 31-bit integer indicating the number of octets that the sender
   *   can transmit in addition to the existing flow-control window. *)
  let window_size_increment = Util.clear_bit_int32 uint 31 in
  if Int32.equal window_size_increment 0l
  then
    if
      (* From RFC7540§6.9:
       * A receiver MUST treat the receipt of a WINDOW_UPDATE frame with an
       * flow-control window increment of 0 as a stream error (Section 5.4.2)
       * of type PROTOCOL_ERROR; errors on the connection flow-control window
       * MUST be treated as a connection error (Section 5.4.1). *)
      Stream_identifier.is_connection stream_id
    then connection_error ProtocolError "Window update must not be 0"
    else stream_error ProtocolError stream_id
  else Ok (Frame.WindowUpdate window_size_increment)

let parse_window_update_frame { Frame.stream_id; payload_length; _ } =
  (* From RFC7540§6.9:
   *   A WINDOW_UPDATE frame with a length other than 4 octets MUST be treated
   *   as a connection error (Section 5.4.1) of type FRAME_SIZE_ERROR. *)
  if payload_length <> 4
  then
    advance payload_length >>| fun () ->
    connection_error
      FrameSizeError
      "WINDOW_UPDATE payload must be 4 octets in length"
  else lift (window_update_payload stream_id) BE.any_int32

let parse_continuation_frame { Frame.payload_length; stream_id; _ } =
  if Stream_identifier.is_connection stream_id
  then
    (* From RFC7540§6.10:
     *   CONTINUATION frames MUST be associated with a stream. If a
     *   CONTINUATION frame is received whose stream identifier field is 0x0,
     *   the recipient MUST respond with a connection error (Section 5.4.1) of
     *   type PROTOCOL_ERROR. *)
    advance payload_length >>| fun () ->
    connection_error
      ProtocolError
      "CONTINUATION must be associated with a stream"
  else
    lift
      (fun block_fragment -> Ok (Frame.Continuation block_fragment))
      (take_bigstring payload_length)

let parse_unknown_frame typ { Frame.payload_length; _ } =
  lift
    (fun bigstring -> Ok (Frame.Unknown (typ, bigstring)))
    (take_bigstring payload_length)

let parse_frame_payload ({ Frame.frame_type; _ } as frame_header) =
  (match frame_type with
    | Frame.FrameType.Data -> parse_data_frame frame_header
    | Headers -> parse_headers_frame frame_header
    | Priority -> parse_priority_frame frame_header
    | RSTStream -> parse_rst_stream_frame frame_header
    | Settings -> parse_settings_frame frame_header
    | PushPromise -> parse_push_promise_frame frame_header
    | Ping -> parse_ping_frame frame_header
    | GoAway -> parse_go_away_frame frame_header
    | WindowUpdate -> parse_window_update_frame frame_header
    | Continuation -> parse_continuation_frame frame_header
    | Unknown typ -> parse_unknown_frame typ frame_header)
  <?> "frame_payload"

(* Records the frame whose header was just read, and says whether it is
 * larger than allowed. *)
let frame_too_large parse_context ({ Frame.payload_length; _ } as frame_header) =
  (* If we're parsing a new frame, we didn't yet send a stream error on it *)
  parse_context.did_report_stream_error <- false;
  parse_context.frame_header <- frame_header;
  if payload_length > parse_context.max_frame_size
  then (
    (* From RFC7540§4.2:
     *   An endpoint MUST send an error code of FRAME_SIZE_ERROR if a frame
     *   exceeds the size defined in SETTINGS_MAX_FRAME_SIZE [...]
     *
     * h2 does unbuffered parsing, and the buffer the input comes in may be
     * smaller than the frame: reading stops at the frame header, whatever
     * the buffer holds, and the reader skips the payload, in as many reads
     * as it takes (see [Reader.read_with_more]). The header counts as read
     * (in [parse_frame], it is committed, so that the failure is not taken
     * back), and the reader starts skipping after it. *)
    parse_context.remaining_bytes_to_skip <- payload_length;
    true)
  else false

let frame_of_payload frame_header = function
  | Ok frame_payload -> Ok { Frame.frame_header; frame_payload }
  | Error e -> Error e

let parse_frame parse_context =
  parse_frame_header >>= fun frame_header ->
  if frame_too_large parse_context frame_header
  then commit *> fail "frame size"
  else lift (frame_of_payload frame_header) (parse_frame_payload frame_header)

let can_read_frame_payload
      { Frame.frame_type; flags; stream_id; payload_length }
  =
  match frame_type with
  | Frame.FrameType.Data ->
    (not (Stream_identifier.is_connection stream_id))
    && not (Flags.test_padded flags)
  | Headers ->
    (not (Stream_identifier.is_connection stream_id))
    && (not (Flags.test_padded flags))
    && not (Flags.test_priority flags)
  | WindowUpdate -> payload_length = 4
  | _ -> false

(* The frames that a connection carries the most of, read without Angstrom
 * when their payload is all in [bs] from [off]; [None] for the others, which
 * go through [parse_frame_payload]. *)
let read_frame_payload
      ({ Frame.frame_type; flags; stream_id; payload_length } as frame_header)
      bs
      ~off
  =
  match frame_type with
  | Frame.FrameType.Data
    when (not (Stream_identifier.is_connection stream_id))
         && not (Flags.test_padded flags) ->
    Some
      (Ok
         { Frame.frame_header
         ; frame_payload =
             (* A view, as [parse_data_frame] gives: the frame is handled
              * before [bs] changes. *)
             Data { Httpun_types.IOVec.buffer = bs; off; len = payload_length }
         })
  | Headers
    when (not (Stream_identifier.is_connection stream_id))
         && (not (Flags.test_padded flags))
         && not (Flags.test_priority flags) ->
    Some
      (Ok
         { Frame.frame_header
         ; frame_payload =
             Headers
               ( Priority.default_priority
               , Bigstringaf.copy bs ~off ~len:payload_length )
         })
  | WindowUpdate when payload_length = 4 ->
    Some
      (frame_of_payload
         frame_header
         (window_update_payload
            stream_id
            (Bigstringaf.unsafe_get_int32_be bs off)))
  | _ -> None

(* This is the client connection preface. *)
let connection_preface =
  (* From RFC7540§3.5:
   *   In HTTP/2, each endpoint is required to send a connection preface as a
   *   final confirmation of the protocol in use and to establish the initial
   *   settings for the HTTP/2 connection. *)
  string Frame.connection_preface <?> "connection preface"

module Reader = struct
  module AU = Angstrom.Unbuffered

  type parse_error =
    (* Parse error reported by Angstrom *)
    [ `Parse of string list * string
    | (* Full error information *)
      `Error of Error.t
    | (* Just the error code, need to puzzle back connection or stream info *)
      `Error_code of Error_code.t
    ]

  type 'error parse_state =
    | Initial
    | Fail of 'error
    | Partial of
        (Bigstringaf.t
         -> off:int
         -> len:int
         -> AU.more
         -> (unit, 'error) result AU.state)

  type 'error t =
    { parser : (unit, 'error) result Angstrom.t
    ; frame_handler : (Frame.t, Error.t) result -> unit
      (* Called on each frame after the connection preface. *)
    ; mutable started : bool
      (* Whether the connection preface was read: the frames that follow are
       * read by [read_frames]. *)
    ; mutable parse_state : 'error parse_state
      (* The state of the parse for the current request *)
    ; mutable closed : bool
      (* Whether the input source has left the building, indicating that no
         further input will be received. *)
    ; mutable stopped : bool
      (* Set on a connection error: the parse errors that follow it, in the
         bytes already read, are not reported, and the reader asks for no more
         input. *)
    ; parse_context : parse_context
      (* The current stream identifier being processed, in order to discern
         whether the error that needs to be assembled is a stream or connection
         error. *)
    }

  type frame = parse_error t

  let create parser frame_handler parse_context =
    { parser
    ; frame_handler
    ; started = false
    ; parse_state = Initial
    ; closed = false
    ; stopped = false
    ; parse_context
    }

  let create_parse_context max_frame_size =
    { frame_header = default_frame_header
    ; remaining_bytes_to_skip = 0
    ; did_report_stream_error = false
    ; max_frame_size
    }

  let settings_preface parse_context =
    (* From RFC7540§3.5:
     *   [...] the connection preface starts with the string
     *   PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n). This sequence MUST be followed by
     *   a SETTINGS frame (Section 6.5), which MAY be empty. *)
    parse_frame parse_context >>| function
    | Ok ({ frame_payload = Frame.Settings settings_list; _ } as frame) ->
      Ok (frame, settings_list)
    | Ok { frame_payload = Frame.GoAway (_, error_code, debug_data); _ } ->
      (* From RFC7540§9.2.1:
       *   An endpoint MAY immediately terminate an HTTP/2 connection that does
       *   not meet these TLS requirements with a connection error (Section
       *   5.4.1) of type INADEQUATE_SECURITY.
       *
       *   Note: we are liberal on purpose in this branch instead of only
       *   accepting an error of type `INADEQUATE_SECURITY`. If an endpoint is
       *   sending us a `GOAWAY` frame we probably did something wrong and
       *   deserve to know what that is. *)
      Error
        (`Error
            Error.(
              ConnectionError (error_code, Bigstringaf.to_string debug_data)))
    | Ok _ ->
      (* From RFC7540§3.5:
       *   Clients and servers MUST treat an invalid connection preface as a
       *   connection error (Section 5.4.1) of type PROTOCOL_ERROR. A GOAWAY
       *   frame (Section 6.8) MAY be omitted in this case, since an invalid
       *   preface indicates that the peer is not using HTTP/2. *)
      Error
        (`Error
            Error.(
              ConnectionError (ProtocolError, "Invalid connection preface")))
    | Error e -> Error (`Error e)

  let connection_preface_and_frames
        ~max_frame_size
        preface_parser
        preface_handler
        frame_handler
    =
    let parse_context = create_parse_context max_frame_size in
    let parser =
      preface_parser parse_context <* commit >>| function
      | Ok (frame, settings_list) ->
        preface_handler frame settings_list;
        (* After having received a valid connection preface, we can start
         * reading other frames now. *)
        Ok ()
      | Error _ as error -> error
    in
    create parser frame_handler parse_context

  let client_frames preface_handler frame_handler =
    connection_preface_and_frames
      (* From RFC7540§3.5:
       *   The server connection preface consists of a potentially empty
       *   SETTINGS frame (Section 6.5) that MUST be the first frame the server
       *   sends in the HTTP/2 connection. *)
      settings_preface
      preface_handler
      frame_handler

  let server_frames ~max_frame_size preface_handler frame_handler =
    connection_preface_and_frames
      ~max_frame_size
      (fun parse_context ->
         (* From RFC7540§3.5:
          *   The client connection preface starts with a sequence of 24 octets,
          *   which in hex notation is:
          *
          *     0x505249202a20485454502f322e300d0a0d0a534d0d0a0d0a
          *   That is, the connection preface starts with the string
          *   PRI * HTTP/2.0\r\n\r\nSM\r\n\r\n). This sequence MUST be followed
          *   by a SETTINGS frame (Section 6.5), which MAY be empty. *)
         connection_preface *> settings_preface parse_context)
      preface_handler
      frame_handler

  let is_closed t = t.closed

  let transition t state =
    match state with
    | AU.Done (consumed, Ok ()) ->
      t.parse_state <- Initial;
      consumed
    | Done (consumed, Error error) ->
      t.parse_state <- Fail error;
      consumed
    | Fail (consumed, marks, msg) ->
      (* If we have bytes to skip over, the parser stopped at the header of a
       * frame too large (see [parse_frame]). *)
      if t.parse_context.remaining_bytes_to_skip > 0
      then t.parse_state <- Fail (`Error_code Error_code.FrameSizeError)
      else t.parse_state <- Fail (`Parse (marks, msg));
      consumed
    | Partial { committed; continue } ->
      t.parse_state <- Partial continue;
      committed

  let start t state =
    match state with
    | AU.Done _ -> failwith "h2.Parse.Reader.unable to start parser"
    | Fail (0, marks, msg) -> t.parse_state <- Fail (`Parse (marks, msg))
    | Partial { committed = 0; continue } -> t.parse_state <- Partial continue
    | Partial _ | Fail _ -> assert false

  (* The payload of a frame, from the input that follows its header, with
   * Angstrom: the number of octets read, and the state of the reader as
   * [transition] leaves it. *)
  let read_payload t frame_header bs ~off ~len more =
    let parser =
      parse_frame_payload frame_header >>| fun payload ->
      t.frame_handler (frame_of_payload frame_header payload);
      Ok ()
    in
    match AU.parse parser with
    | AU.Partial { continue; _ } -> transition t (continue bs ~off ~len more)
    | state -> transition t state

  (* The frames after the connection preface, from a frame boundary in
   * [Initial]: returns [consumed] plus the number of octets read. Frame
   * headers are read here, and the payloads that [read_frame_payload] reads
   * when they are all in the input; the others go to Angstrom
   * ([read_payload]). Reading stops at the end of the input or of a frame
   * header (in [Initial]), at a frame larger than allowed ([Fail]), or where
   * Angstrom needs more input ([Partial]) or fails ([Fail]). *)
  let rec read_frames t bs ~off ~len more consumed =
    if len < frame_header_length
    then consumed
    else
      let frame_header = read_frame_header bs off in
      if frame_too_large t.parse_context frame_header
      then (
        t.parse_state <- Fail (`Error_code Error_code.FrameSizeError);
        consumed + frame_header_length)
      else
        let payload_length = frame_header.payload_length in
        let body_len = len - frame_header_length in
        if
          payload_length > body_len
          && more = AU.Incomplete
          && Bigstringaf.length bs >= frame_header_length + payload_length
          && can_read_frame_payload frame_header
        then (
          (* Leave the incomplete frame header and partial payload in the
           * caller's buffer so the next read delivers the whole frame
           * directly through [read_frame_payload] without Angstrom or an
           * intermediate buffer copy. *)
          t.parse_context.frame_header <- default_frame_header;
          consumed)
        else
          let consumed = consumed + frame_header_length in
          let off = off + frame_header_length in
          let frame =
            if payload_length <= body_len
            then read_frame_payload frame_header bs ~off
            else None
          in
          match frame with
          | Some frame ->
            t.frame_handler frame;
            read_frames
              t
              bs
              ~off:(off + payload_length)
              ~len:(body_len - payload_length)
              more
              (consumed + payload_length)
          | None ->
            let read = read_payload t frame_header bs ~off ~len:body_len more in
            (match t.parse_state with
            | Initial ->
              read_frames
                t
                bs
                ~off:(off + read)
                ~len:(body_len - read)
                more
                (consumed + read)
            | Fail _ | Partial _ -> consumed + read)

  let rec read_with_more t bs ~off ~len more =
    let consumed =
      match t.parse_state with
      | Fail _ ->
        let parser_ctx = t.parse_context in
        let remaining_bytes = parser_ctx.remaining_bytes_to_skip in
        (* Just skip input if we need to *)
        if remaining_bytes > len
        then (
          parser_ctx.remaining_bytes_to_skip <- remaining_bytes - len;
          len)
        else if remaining_bytes > 0
        then (
          (* The payload ends in this input: the frames that follow it are
           * read. *)
          parser_ctx.remaining_bytes_to_skip <- 0;
          t.parse_state <- Initial;
          remaining_bytes
          + read_with_more
              t
              bs
              ~off:(off + remaining_bytes)
              ~len:(len - remaining_bytes)
              more)
        else 0
      | Initial when t.started -> read_frames t bs ~off ~len more 0
      | Initial ->
        start t (AU.parse t.parser);
        t.started <- true;
        read_with_more t bs ~off ~len more
      | Partial continue ->
        let consumed = transition t (continue bs more ~off ~len) in
        (match t.parse_state with
        | Initial ->
          (* The connection preface, or the payload of a frame, ends in this
           * input: the frames that follow it are read. *)
          read_frames
            t
            bs
            ~off:(off + consumed)
            ~len:(len - consumed)
            more
            consumed
        | Fail _ | Partial _ -> consumed)
    in
    (match more with Complete -> t.closed <- true | Incomplete -> ());
    consumed

  let force_close t = t.closed <- true

  let stop t =
    t.closed <- true;
    t.stopped <- true

  let fail_to_string marks err = String.concat " > " marks ^ ": " ^ err

  let next_from_error t ?(msg = "") error_code =
    if t.parse_context.frame_header == default_frame_header
    then `Error Error.(ConnectionError (error_code, msg))
    else
      match t.parse_context, error_code with
      | ( { frame_header =
              { frame_type =
                  ( Data | Headers | RSTStream | Settings | PushPromise | Ping
                  | GoAway | WindowUpdate | Continuation | Unknown _ )
              ; _
              }
          ; _
          }
        , Error_code.FrameSizeError )
      | { frame_header = { Frame.stream_id = 0x0l; _ }; _ }, _ ->
        (* From RFC7540§4.2:
         *   A frame size error in a frame that could alter the state of the
         *   entire connection MUST be treated as a connection error (Section
         *   5.4.1); this includes any frame carrying a header block (Section
         *   4.3) (that is, HEADERS, PUSH_PROMISE, and CONTINUATION), SETTINGS,
         *   and any frame with a stream identifier of 0.
         *
         * DATA counts in the connection's flow-control window, and the
         * payload of a frame too large is skipped without being counted. The
         * sections on RST_STREAM and WINDOW_UPDATE ask for a connection error
         * for any wrong length, and those on PING and GOAWAY for any stream
         * other than 0. This leaves PRIORITY, whose wrong length is a stream
         * error (RFC7540§6.3). *)
        `Error Error.(ConnectionError (error_code, msg))
      | { did_report_stream_error = true; _ }, _ ->
        (* If the parser is in a `Fail` state and would report a stream error,
         * just issue a `Read` operation if we've already reported that error. *)
        if t.closed then `Close else `Read
      | { frame_header = { Frame.stream_id; _ }; _ }, _ ->
        t.parse_context.did_report_stream_error <- true;
        `Error Error.(StreamError (stream_id, error_code))

  let next t =
    match t.parse_state with
    | _ when t.stopped -> `Close
    | Fail error ->
      (match error with
      | `Error e -> `Error e
      | `Error_code error_code -> next_from_error t error_code
      | `Parse (marks, msg) ->
        let error_code =
          match marks, msg with
          | [ "frame_payload" ], "not enough input" ->
            (* From RFC7540§4.2:
             *   An endpoint MUST send an error code of FRAME_SIZE_ERROR if a
             *   frame exceeds the size defined in SETTINGS_MAX_FRAME_SIZE,
             *   exceeds any limit defined for the frame type, or is too small
             *   to contain mandatory frame data. *)
            Error_code.FrameSizeError
          | _ -> Error_code.ProtocolError
        in
        next_from_error t ~msg:(fail_to_string marks msg) error_code)
    | _ when t.closed -> `Close
    | Partial _ -> `Read
    | Initial -> if t.closed then `Close else `Read
end
