(*----------------------------------------------------------------------------
 *  Copyright (c) 2019 António Nuno Monteiro
 *
 *  All rights reserved.
 *
 *  Redistribution and use in source and binary forms, with or without
 *  modification, are permitted provided that the following conditions are met:
 *
 *  1. Redistributions of source code must retain the above copyright notice,
 *  this list of conditions and the following disclaimer.
 *
 *  2. Redistributions in binary form must reproduce the above copyright
 *  notice, this list of conditions and the following disclaimer in the
 *  documentation and/or other materials provided with the distribution.
 *
 *  3. Neither the name of the copyright holder nor the names of its
 *  contributors may be used to endorse or promote products derived from this
 *  software without specific prior written permission.
 *
 *  THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
 *  AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
 *  IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE
 *  ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE
 *  LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 *  CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 *  SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 *  INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
 *  CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
 *  ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
 *  POSSIBILITY OF SUCH DAMAGE.
 *---------------------------------------------------------------------------*)

(* TODO(anmonteiro): think about whether we wanna expose this module. it might
 * be helpful to expose a way to reset streams, and I think we'd need a
 * reference to the Respd *)

module Writer = Serialize.Writer

type error =
  [ `Malformed_response of string
  | `Invalid_response_body_length of Response.t
  | `Protocol_error of Error_code.t * string
  | `Exn of exn
  ]

type error_handler = error -> unit
type response_handler = Response.t -> Body.Reader.t -> unit

type response_info =
  { response : Response.t
  ; response_body : Body.Reader.t
  ; mutable response_body_bytes : int64
  ; expected_body_length : int64 option
    (* From Content-Length, unless the response has no body: the response to a
       HEAD request, 204 and 304 *)
  ; mutable trailers_parser : Stream.partial_headers option
  ; mutable end_stream_received : bool
  }

type trailers_handler = Headers.t -> unit

type active_request =
  { request : Request.t
  ; request_body : Body.Writer.t
  ; response_handler : response_handler
  ; trailers_handler : trailers_handler
  }

type active_state =
  (response_info, response_info Stream.remote_state) Stream.active_state

type state =
  ( active_state
    , active_request
    , active_request Stream.remote_state )
    Stream.state

type t = (state, error, error_handler) Stream.t

let create_active_response ?expected_body_length response response_body =
  Stream.ActiveMessage
    { response
    ; response_body
    ; response_body_bytes = Int64.zero
    ; expected_body_length
    ; trailers_parser = None
    ; end_stream_received = false
    }

(* From RFC9113§8.1.1:
 *   A request or response is also malformed if the value of a
 *   content-length header field does not equal the sum of the DATA frame
 *   payload lengths that form the content, unless the message is defined as
 *   having no content. *)
let body_shorter_than_its_length
      { response_body_bytes; expected_body_length; _ }
  =
  match expected_body_length with
  | Some len -> Int64.compare response_body_bytes len < 0
  | None -> false

let response_body_exn (t : t) =
  match t.state with
  | Idle | Reserved _ ->
    failwith "h2.Respd.response_exn: response has not arrived"
  | Active
      ( ( Open (ActiveMessage { response_body; _ })
        | HalfClosed (ActiveMessage { response_body; _ }) )
      , _ ) ->
    response_body
  | Active ((Open _ | HalfClosed _), _) ->
    failwith "h2.Respd.response_exn: response has not arrived"
  | Closed _ -> failwith "h2.Respd.response_exn: stream already closed"

let close_stream (t : t) =
  (* TODO: reserved *)
  match t.state with
  | Active (HalfClosed _, _) ->
    (* easy case, just transition to the closed state. *)
    Stream.finish_stream t Finished
  | Active (Open (ActiveMessage response_info), _) ->
    (* Still sending the request: the stream is "half-closed (remote)", and
     * closes when the request body ends, see {!flush_request_body}. *)
    response_info.end_stream_received <- true
  | _ -> ()

(* The connection ends after the response was received in full, while the
 * request body had not ended: the response stands, and the request body can
 * no longer be sent, which the response did not need. *)
let finish_after_response (t : t) =
  match t.state with
  | Active (Open (ActiveMessage { end_stream_received = true; _ }), s) ->
    Body.Writer.close_and_drain s.request_body;
    Stream.finish_stream t Finished
  | _ -> ()

let _report_error (t : t) ?response_body (error : error) error_code =
  match t.error_code with
  | No_error ->
    t.error_code <- Stream.error_to_code error error_code;
    (* The error handler first: closing the body calls the [on_eof] of a read
     * that waits, which would otherwise see a body that ended well. *)
    t.error_handler error;
    (match response_body with
    | Some response_body -> Body.Reader.close response_body
    | None -> ())
  | Exn _ | Other _ ->
    (* Already handling error.
     * TODO(anmonteiro): Log a message when we add Logs support *)
    ()

let report_error (t : t) error error_code =
  match t.state with
  | Active
      ( ( Open (ActiveMessage { response_body; _ })
        | HalfClosed (ActiveMessage { response_body; _ }) )
      , s ) ->
    Body.Writer.close s.request_body;
    _report_error t ~response_body error error_code;
    Stream.reset_stream t error_code
  | Reserved (ActiveMessage s) | Active (_, s) ->
    Body.Writer.close s.request_body;
    _report_error t error error_code;
    Stream.reset_stream t error_code
  | Reserved _ ->
    (* Streams in the reserved state don't yet have a stream-level error
     * handler registered with them *)
    ()
  | Closed { reason = Finished; _ } ->
    (* The response was received in full. A frame that arrives for the stream
     * while it is still tracked is an error of the peer's, not of the
     * request. As in [Reqd.report_error], the error handler isn't called:
     * whether it was would depend on how long the stream stays tracked. *)
    ()
  | Idle | Closed _ ->
    (* Not allowed to send RST_STREAM frames in these states *)
    ignore (_report_error t error error_code)

(* Closes the bodies of an active stream: drops what the request body holds
 * (pending flushes get [`Closed]) and the unread part of the response body,
 * whose scheduled read gets [on_eof]. Returns the number of response body
 * bytes dropped, which the connection's flow-control window has to get back. *)
let close_and_drain_bodies (t : t) =
  match t.state with
  | Active (active_state, { request_body; _ }) ->
    Body.Writer.close_and_drain request_body;
    (match active_state with
    | Open (ActiveMessage { response_body; _ })
    | HalfClosed (ActiveMessage { response_body; _ }) ->
      Body.Reader.close_and_drain response_body
    | Open (WaitingForPeer | PartialHeaders _ | FullHeaders) | HalfClosed _ -> 0)
  | Idle | Reserved _ | Closed _ -> 0

let requires_output (t : t) =
  match t.state with
  | Idle -> true
  | Reserved _ -> false
  | Active (Open _, _) -> true
  | Active (HalfClosed _, _) -> false
  | Closed _ -> false

(* Whether [flush_request_body] has something to write: bytes, or the end of
 * the request. Flow control is not taken into account, so that a stream
 * blocked by its window stays in the scheduler's queue. *)
let has_output (t : t) =
  match t.state with
  | Active (Open _, { request_body; _ }) ->
    Body.Writer.has_pending_output request_body
    || Body.Writer.is_closed request_body
  | Idle | Reserved _ | Active (HalfClosed _, _) | Closed _ -> false

let flush_request_body (t : t) ~max_bytes =
  match t.state with
  | Active (Open active_state, ({ request_body; _ } as s)) ->
    if Body.Writer.has_pending_output request_body && max_bytes > 0
    then
      Body.Writer.transfer_to_writer
        request_body
        t.writer
        ~max_frame_size:t.max_frame_size
        ~max_bytes
        t.id
    else if
      Body.Writer.is_closed request_body
      && not (Body.Writer.has_pending_output request_body)
    then (
      (* closed and no pending output *)
      (* From RFC7540§6.9.1:
       *   Frames with zero length with the END_STREAM flag set (that is, an
       *   empty DATA frame) MAY be sent if there is no available space in
       *   either flow-control window. *)
      let frame_info =
        Writer.make_frame_info
          ~max_frame_size:t.max_frame_size
          ~flags:Flags.(set_end_stream default_flags)
          t.id
      in
      Writer.schedule_data t.writer frame_info ~len:0 Bigstringaf.empty;
      (match active_state with
      | ActiveMessage { end_stream_received = true; _ } ->
        (* From RFC7540§5.1:
         *   half-closed (remote): [...] A stream can transition from this
         *   state to "closed" by sending a frame that contains an END_STREAM
         *   flag [...]. *)
        Stream.finish_stream t Finished
      | _ -> t.state <- Active (HalfClosed active_state, s));
      0)
    else (* not closed and no pending output *)
      0
  | _ -> 0

let deliver_trailer_headers (t : t) headers =
  match t.state with
  | Active
      ( (Open (ActiveMessage _) | HalfClosed (ActiveMessage _))
      , { trailers_handler; _ } ) ->
    trailers_handler headers
  | _ -> assert false

let flush_response_body (t : t) =
  match t.state with
  | Active
      ( ( Open (ActiveMessage { response_body; _ })
        | HalfClosed (ActiveMessage { response_body; _ }) )
      , _ ) ->
    if Body.Reader.has_pending_output response_body
    then (
      try Body.Reader.execute_read response_body with
      | exn -> report_error t (`Exn exn) InternalError)
  | _ -> ()
