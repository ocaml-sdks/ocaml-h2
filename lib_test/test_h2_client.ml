open Test_common
open H2
open H2__
module Writer = Serialize.Writer

module Client_connection_tests = struct
  open Client_connection

  module Read_operation = struct
    type t =
      [ `Read
      | `Close
      | `Error of Error.t
      ]

    let pp_hum fmt t =
      let str =
        match t with
        | `Read -> "Read"
        | `Error (Error.ConnectionError (e, msg)) ->
          Format.sprintf "ConnectionError: %ld %S" (Error_code.serialize e) msg
        | `Error (Error.StreamError (stream_id, e)) ->
          Format.sprintf
            "StreamError on %ld: %ld"
            stream_id
            (Error_code.serialize e)
        | `Close -> "Close"
      in
      Format.pp_print_string fmt str
  end

  module Write_operation = struct
    type t =
      [ `Write of Bigstringaf.t IOVec.t list
      | `Yield
      | `Close of int
      ]

    let iovecs_to_string iovecs =
      let len = IOVec.lengthv iovecs in
      let bytes = Bytes.create len in
      let dst_off = ref 0 in
      List.iter
        (fun { IOVec.buffer; off = src_off; len } ->
           Bigstringaf.unsafe_blit_to_bytes
             buffer
             ~src_off
             bytes
             ~dst_off:!dst_off
             ~len;
           dst_off := !dst_off + len)
        iovecs;
      Bytes.unsafe_to_string bytes

    let pp_hum fmt t =
      match t with
      | `Write iovecs ->
        Format.fprintf fmt "Write %S" (iovecs_to_string iovecs |> hex_of_string)
      | `Yield -> Format.pp_print_string fmt "Yield"
      | `Close len -> Format.fprintf fmt "Close %i" len

    let to_write_as_string t =
      match t with
      | `Write iovecs -> Some (iovecs_to_string iovecs)
      | `Close _ | `Yield -> None
  end

  let read_operation = Alcotest.of_pp Read_operation.pp_hum
  let write_operation = Alcotest.of_pp Write_operation.pp_hum

  let ready_to_read t =
    Alcotest.check
      read_operation
      "Reader wants to read"
      `Read
      (next_read_operation t)

  let reader_closed ?(msg = "Reader closed") t =
    Alcotest.(check read_operation) msg `Close (next_read_operation t)

  let default_error_handler _ = assert false

  let test_initial_reader_state () =
    let t = create ~error_handler:default_error_handler () in
    Alcotest.(check read_operation)
      "A new reader wants input"
      `Read
      (next_read_operation t)

  let test_reader_is_closed_after_eof () =
    let t = create ~error_handler:default_error_handler () in
    let c = read_eof t Bigstringaf.empty ~off:0 ~len:0 in
    Alcotest.(check int) "read_eof with no input returns 0" 0 c;
    reader_closed ~msg:"Shutting down a reader closes it" t;
    let t = create ~error_handler:default_error_handler () in
    let c = read t Bigstringaf.empty ~off:0 ~len:0 in
    Alcotest.(check int) "read with no input returns 0" 0 c;
    let c = read_eof t Bigstringaf.empty ~off:0 ~len:0 in
    Alcotest.(check int) "read_eof with no input returns 0" 0 c;
    reader_closed ~msg:"Shutting down a reader closes it" t

  let preface ~settings =
    let writer = Writer.create 0x400 in
    let frame_info = Writer.make_frame_info 0l in
    Writer.write_settings writer frame_info settings;
    Faraday.serialize_to_string (Serialize.Writer.faraday writer)

  let read_frames conn frames =
    List.iter
      (fun frame ->
         let frame_wire = Test_common.serialize_frame frame in
         let frame_length = Bigstringaf.length frame_wire in
         let read_frame = read conn ~off:0 ~len:frame_length frame_wire in
         Alcotest.(check int) "Read the entire frame" frame_length read_frame)
      frames

  let read_response
        t
        hpack_encoder
        ?(stream_id = 1l)
        ?(flags = Flags.(default_flags |> set_end_stream |> set_end_header))
        response
    =
    let writer = Writer.create 4096 in
    let frame_info = Writer.make_frame_info ~flags stream_id in
    Writer.write_response_headers writer hpack_encoder frame_info response;
    let headers_wire = Faraday.serialize_to_bigstring (Writer.faraday writer) in
    let headers_length = Bigstringaf.length headers_wire in
    let read_headers = read t ~off:0 ~len:headers_length headers_wire in
    Alcotest.(check int)
      "Read the entire HEADERS frame of the response"
      headers_length
      read_headers

  let read_response_body
        t
        ?(stream_id = 1l)
        ?(flags = Flags.(default_flags |> set_end_stream))
        s
    =
    let writer = Writer.create 4096 in
    let frame_info = Writer.make_frame_info ~flags stream_id in
    Writer.write_data writer frame_info s;
    let data_wire = Faraday.serialize_to_bigstring (Writer.faraday writer) in
    let data_length = Bigstringaf.length data_wire in
    let read_data = read t ~off:0 ~len:data_length data_wire in
    Alcotest.(check int)
      "Read the entire DATA frame of the response body"
      data_length
      read_data

  let flush_pending_writes t =
    match next_write_operation t with
    | `Write iovecs ->
      let lenv = IOVec.lengthv iovecs in
      Alcotest.(check bool) "Writev length > 0" true (lenv > 0);
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      frames, lenv
    | `Yield | `Close _ ->
      Alcotest.fail "Expected client connection to issue a `Write operation"

  let writer_yielded t =
    Alcotest.(check write_operation)
      "Writer yields"
      `Yield
      (next_write_operation t)

  let flush_request t =
    let _, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    writer_yielded t

  let write_eof t = report_write_result t `Closed

  let writer_closed ?(unread = 0) t =
    Alcotest.(check write_operation)
      "Next operation should be `Close"
      (`Close unread)
      (next_write_operation t)

  (* Well-formed HEADERS + CONTINUATION frames. *)
  let header_and_continuation_frames =
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let headers =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.(set_end_stream default_flags)
          ; frame_type = Headers
          }
      ; frame_payload =
          Frame.Headers
            ( Priority.default_priority
            , encode_headers
                hpack_encoder
                Headers.(of_list [ ":status", "200" ]) )
      }
    in
    let continuation =
      { Frame.frame_header =
          { headers.frame_header with
            flags = Flags.(default_flags |> set_end_header)
          ; frame_type = Continuation
          }
      ; frame_payload =
          Frame.Continuation
            (encode_headers hpack_encoder Headers.(of_list [ "baz", "qux" ]))
      }
    in
    headers, continuation

  let handle_preface ?(settings = []) t =
    let preface = preface ~settings in
    let preface_len = String.length preface in
    let preface = read t (bs_of_string preface) ~off:0 ~len:preface_len in
    Alcotest.(check int)
      "read preface returns preface length"
      preface_len
      preface;
    let _, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv)

  let test_set_up_connection () =
    let t =
      create
        ?config:None
        ?push_handler:None
        ~error_handler:default_error_handler
        ()
    in
    handle_preface t

  let create_and_handle_preface
        ?settings
        ?config
        ?push_handler
        ?(error_handler = default_error_handler)
        ()
    =
    let t = create ?config ?push_handler ~error_handler () in
    handle_preface ?settings t;
    t

  (* The frames written next, as one line each: frame type, stream identifier,
   * payload and END_STREAM flag. *)
  let frame_summary frames =
    List.map
      (fun { Frame.frame_header; frame_payload } ->
         let { Frame.frame_type; stream_id; flags; _ } = frame_header in
         let payload =
           match frame_payload with
           | Frame.RSTStream e -> Format.asprintf " %a" Error_code.pp_hum e
           | WindowUpdate n -> Printf.sprintf " +%ld" n
           | Data bs -> Printf.sprintf " %S" (payload_view_to_string bs)
           | GoAway (last_stream_id, e, _) ->
             Format.asprintf " last %ld %a" last_stream_id Error_code.pp_hum e
           | _ -> ""
         in
         let end_stream =
           match frame_type with
           | (Data | Headers) when Flags.test_end_stream flags -> " END_STREAM"
           | _ -> ""
         in
         Printf.sprintf
           "%d on %ld%s%s"
           (Frame.FrameType.serialize frame_type)
           stream_id
           payload
           end_stream)
      frames

  let written_frames t =
    let frames, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    frame_summary frames

  let check_frames msg expected t =
    Alcotest.(check (list string)) msg expected (written_frames t)

  let data_frame ?(stream_id = 1l) ?(end_stream = false) s =
    Printf.sprintf
      "%d on %ld %S%s"
      (Frame.FrameType.serialize Data)
      stream_id
      s
      (if end_stream then " END_STREAM" else "")

  let rst_stream_frame ?(stream_id = 1l) error_code =
    Format.asprintf
      "%d on %ld %a"
      (Frame.FrameType.serialize RSTStream)
      stream_id
      Error_code.pp_hum
      error_code

  let window_update_frame ?(stream_id = 0l) n =
    Printf.sprintf
      "%d on %ld +%d"
      (Frame.FrameType.serialize WindowUpdate)
      stream_id
      n

  let test_invalid_preface () =
    let error_handler_called = ref false in
    let error_handler error =
      error_handler_called := true;
      match error with
      | `Protocol_error _ ->
        Alcotest.(check pass)
          "Error handler is called with a protocol error"
          ()
          ()
      | _ ->
        Alcotest.fail "Expected error handler to be called with protocol error"
    in
    let t = create ~error_handler () in
    let _, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    let headers, _ = header_and_continuation_frames in
    read_frames t [ headers ];
    Alcotest.check
      read_operation
      "There was a connection error of type PROTOCOL_ERROR"
      (`Error
          Error.(ConnectionError (ProtocolError, "Invalid connection preface")))
      (Reader.next t.reader);
    reader_closed t;
    Alcotest.(check bool) "Error handler got called" true !error_handler_called

  let test_inadequate_security () =
    let error_handler_called = ref false in
    let error_handler error =
      error_handler_called := true;
      match error with
      | `Protocol_error _ ->
        Alcotest.(check pass)
          "Error handler is called with a protocol error"
          ()
          ()
      | _ ->
        Alcotest.fail "Expected error handler to be called with protocol error"
    in
    let t = create ~error_handler () in
    let _, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    let goaway_frame =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 0l
          ; flags = Flags.default_flags
          ; frame_type = GoAway
          }
      ; frame_payload =
          Frame.GoAway
            (0l, InadequateSecurity, Bigstringaf.of_string ~off:0 ~len:4 "fail")
      }
    in
    read_frames t [ goaway_frame ];
    Alcotest.check
      read_operation
      "There was a connection error of type InadequateSecurity"
      (`Error Error.(ConnectionError (InadequateSecurity, "fail")))
      (Reader.next t.reader);
    reader_closed t;
    Alcotest.(check bool) "Error handler got called" true !error_handler_called

  (* From RFC7541§4.2: a change of the size of the dynamic table is signaled at
     the start of the next header block; if the size changed more than once, the
     smallest size is signaled, then the final one. *)
  let test_header_table_size_update () =
    let t = create_and_handle_preface ~settings:[ HeaderTableSize 0 ] () in
    let settings s =
      let frame = preface ~settings:s in
      let len = String.length frame in
      Alcotest.(check int)
        "read the SETTINGS frame"
        len
        (read t (bs_of_string frame) ~off:0 ~len);
      (* The acknowledgment. *)
      let _, lenv = flush_pending_writes t in
      report_write_result t (`Ok lenv)
    in
    let block_start msg expected =
      let request = Request.create ~scheme:"http" `GET "/" in
      let request_body =
        Client_connection.request
          t
          request
          ~flush_headers_immediately:true
          ~error_handler:default_error_handler
          ~response_handler:(fun _ _ -> ())
      in
      Body.Writer.close request_body;
      let frames, lenv = flush_pending_writes t in
      report_write_result t (`Ok lenv);
      match (List.hd frames).Frame.frame_payload with
      | Headers (_, block) ->
        let n = String.length expected in
        Alcotest.(check string)
          msg
          (Hex.show (Hex.of_string expected))
          (Hex.show (Hex.of_string (Bigstringaf.substring block ~off:0 ~len:n)))
      | _ -> Alcotest.fail "Expected a HEADERS frame"
    in
    (* The first byte of a block without a size update: an indexed field. *)
    block_start "a size update to 0" "\x20\x82";
    block_start "no size update" "\x82";
    settings [ HeaderTableSize 100 ];
    block_start "a size update to 100" "\x3f\x45\x82";
    settings [ HeaderTableSize 65536 ];
    block_start "a size update to 4096, no more" "\x3f\xe1\x1f\x82";
    settings [ HeaderTableSize 0 ];
    settings [ HeaderTableSize 4096 ];
    block_start "a size update to 0, then to 4096" "\x20\x3f\xe1\x1f\x82"

  let test_simple_get_request () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let handler_called = ref false in
    let response_handler _response _response_body = handler_called := true in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      (Frame.FrameType.serialize Data)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    report_write_result t (`Ok lenv);
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `OK);
    Alcotest.(check bool) "Response handler called" true !handler_called

  let test_interim_responses () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let statuses = ref [] in
    let response_handler (response : Response.t) _response_body =
      statuses := Status.to_code response.status :: !statuses
    in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let _frames, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let headers_only = Flags.(default_flags |> set_end_header) in
    read_response
      t
      hpack_encoder
      ~flags:headers_only
      (Response.create `Continue);
    read_response
      t
      hpack_encoder
      ~flags:headers_only
      (Response.create (Status.of_code 103));
    Alcotest.(check (list int)) "Interim responses dropped" [] !statuses;
    read_response t hpack_encoder (Response.create `OK);
    Alcotest.(check (list int)) "The final response" [ 200 ] !statuses

  let test_interim_response_ending_the_stream () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let error = ref None in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun e -> error := Some e)
        ~response_handler:(fun _ _ ->
          Alcotest.fail "No response handler for an interim response")
    in
    flush_request t;
    Body.Writer.close request_body;
    let _frames, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `Continue);
    Alcotest.(check bool)
      "Malformed response"
      true
      (match !error with Some (`Malformed_response _) -> true | _ -> false)

  let test_data_larger_than_reported () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_handler _response _response_body = () in
    let error_handler_called = ref false in
    let stream_level_error_handler error =
      error_handler_called := true;
      match error with
      | `Invalid_response_body_length _response ->
        Alcotest.(check pass)
          "Stream error handler gets an invalid response body length"
          true
          true
      | _ -> Alcotest.fail "Expected stream error handler to pass"
    in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:stream_level_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      (Frame.FrameType.serialize Data)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    report_write_result t (`Ok lenv);
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK ~headers:(Headers.of_list [ "content-length", "2" ]));
    read_response_body t "foo";
    Alcotest.(check bool)
      "Stream level error handler called"
      true
      !error_handler_called

  let test_continuation_frame () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let handler_called = ref false in
    let response_handler _response _response_body = handler_called := true in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      (Frame.FrameType.serialize Data)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    let second_handler_called = ref false in
    let second_response_handler _response _response_body =
      second_handler_called := true
    in
    let second_request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:second_response_handler
    in
    flush_request t;
    Body.Writer.close second_request_body;
    let _, _ = flush_pending_writes t in
    let headers, continuation = header_and_continuation_frames in
    read_frames t [ headers; continuation ];
    Alcotest.(check bool) "Response handler called" true !handler_called;
    let new_headers =
      { headers with
        frame_header =
          { headers.frame_header with
            stream_id = 3l
          ; flags = Flags.(set_end_header default_flags)
          }
      }
    in
    read_frames t [ new_headers ];
    Alcotest.(check bool)
      "Second Response handler called"
      true
      !second_handler_called

  let test_continuation_frame_other_stream () =
    let error_handler_called = ref false in
    let error_handler _ = error_handler_called := true in
    let t = create_and_handle_preface ~error_handler () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let handler_called = ref false in
    let response_handler _response _response_body = handler_called := true in
    let request_failed = ref false in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun _ -> request_failed := true)
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      (Frame.FrameType.serialize Data)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    report_write_result t (`Ok lenv);
    let headers, continuation = header_and_continuation_frames in
    let continuation =
      { continuation (* continuation header on a different stream *) with
        frame_header = { continuation.frame_header with stream_id = 3l }
      }
    in
    read_frames t [ headers; continuation ];
    Alcotest.(check bool) "Error handler called" true !error_handler_called;
    Alcotest.(check bool) "Request failed" true !request_failed;
    let frames, _ = flush_pending_writes t in
    let frame = List.hd frames in
    Alcotest.(check bool)
      "Issues a GoAway frame of type ProtocolError"
      true
      Frame.FrameType.(
        serialize frame.frame_header.frame_type = serialize GoAway)

  (* Trailers in a HEADERS frame followed by a CONTINUATION frame. *)
  let test_trailers_continuation_frame () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let trailers = ref None in
    let data = Buffer.create 16
    and eof = ref false in
    let response_handler _response response_body =
      let rec read () =
        Body.Reader.schedule_read
          response_body
          ~on_eof:(fun () -> eof := true)
          ~on_read:(fun bs ~off ~len ->
            Buffer.add_string data (Bigstringaf.substring bs ~off ~len);
            read ())
      in
      read ()
    in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~trailers_handler:(fun headers -> trailers := Some headers)
        ~error_handler:default_error_handler
        ~response_handler
    in
    Body.Writer.close request_body;
    let _ = written_frames t in
    let stream = opt_exn (Scheduler.find t.streams 1l) in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    read_response_body t ~flags:Flags.default_flags "body";
    let trailers_frame =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream)
          ; frame_type = Headers
          }
      ; frame_payload =
          Frame.Headers
            ( Priority.default_priority
            , encode_headers
                hpack_encoder
                Headers.(of_list [ "grpc-status", "0" ]) )
      }
    in
    let continuation =
      { Frame.frame_header =
          { trailers_frame.frame_header with
            flags = Flags.(default_flags |> set_end_header)
          ; frame_type = Continuation
          }
      ; frame_payload =
          Frame.Continuation
            (encode_headers
               hpack_encoder
               Headers.(of_list [ "grpc-message", "fine" ]))
      }
    in
    read_frames t [ trailers_frame ];
    Alcotest.(check bool) "No trailers yet" true (!trailers = None);
    Alcotest.(check bool) "The response body has not ended" false !eof;
    read_frames t [ continuation ];
    ready_to_read t;
    Alcotest.(check (option (list (pair string string))))
      "The trailers"
      (Some [ "grpc-status", "0"; "grpc-message", "fine" ])
      (Option.map Headers.to_list !trailers);
    Alcotest.(check string) "The response body" "body" (Buffer.contents data);
    Alcotest.(check bool) "The response body has ended" true !eof;
    Alcotest.(check bool)
      "The stream is closed"
      true
      (match stream.Stream.state with
      | Closed { reason = Finished; _ } -> true
      | _ -> false)

  (* The trailers are complete, but the request's body is not: the stream is
   * still there when the server sends a CONTINUATION frame too many. *)
  let test_continuation_after_trailers () =
    let t = create_and_handle_preface ~error_handler:ignore () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let trailers = ref 0 in
    let _request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~trailers_handler:(fun _ -> incr trailers)
        ~error_handler:(fun _ -> ())
        ~response_handler:(fun _ _ -> ())
    in
    let _ = written_frames t in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    let trailers_frame =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream)
          ; frame_type = Headers
          }
      ; frame_payload =
          Frame.Headers
            ( Priority.default_priority
            , encode_headers
                hpack_encoder
                Headers.(of_list [ "grpc-status", "0" ]) )
      }
    in
    let continuation headers =
      { Frame.frame_header =
          { trailers_frame.frame_header with
            flags = Flags.(default_flags |> set_end_header)
          ; frame_type = Continuation
          }
      ; frame_payload =
          Frame.Continuation (encode_headers hpack_encoder headers)
      }
    in
    read_frames
      t
      [ trailers_frame; continuation Headers.(of_list [ "a", "b" ]) ];
    Alcotest.(check int) "The trailers" 1 !trailers;
    read_frames t [ continuation Headers.(of_list [ "c", "d" ]) ];
    Alcotest.(check int) "The trailers are not given again" 1 !trailers;
    let frames, _ = flush_pending_writes t in
    Alcotest.(check bool)
      "A connection error"
      true
      (List.exists
         (fun { Frame.frame_payload; _ } ->
            match frame_payload with
            | Frame.GoAway (_, Error_code.ProtocolError, _) -> true
            | _ -> false)
         frames)

  let test_push_handler_success () =
    let push_handler_called = ref false in
    let push_response_handler_called = ref false in
    let push_handler _request =
      push_handler_called := true;
      Ok (fun _response _response_body -> push_response_handler_called := true)
    in
    let t = create_and_handle_preface ~push_handler () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let handler_called = ref false in
    let response_handler _response _response_body = handler_called := true in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      (Frame.FrameType.serialize Data)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    report_write_result t (`Ok lenv);
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    Alcotest.(check bool) "Response handler called" true !handler_called;
    let request =
      Request.create
        ~scheme:"http"
        `GET
        "/"
        ~headers:(Headers.of_list [ ":authority", "foo.com" ])
    in
    let writer = Writer.create 4096 in
    let frame_info =
      Writer.make_frame_info ~flags:Flags.(default_flags |> set_end_header) 1l
    in
    Writer.write_push_promise
      writer
      hpack_encoder
      frame_info
      ~promised_id:2l
      request;
    let push_wire = Faraday.serialize_to_bigstring (Writer.faraday writer) in
    let push_length = Bigstringaf.length push_wire in
    let read_push = read t ~off:0 ~len:push_length push_wire in
    Alcotest.(check int) "Read the entire push frame" push_length read_push;
    Alcotest.(check bool) "Push handler called" true !push_handler_called;
    let (Stream pushed_stream) = opt_exn (Scheduler.get_node t.streams 2l) in
    Alcotest.(check int32)
      "Pushed stream has a stream dependency on the parent stream"
      1l
      pushed_stream.priority.stream_dependency;
    read_response
      t
      hpack_encoder
      ~stream_id:2l
      ~flags:Flags.(default_flags |> set_end_header |> set_end_stream)
      (Response.create `OK);
    Alcotest.(check bool)
      "Push response handler called"
      true
      !push_response_handler_called

  let test_push_handler_cancel () =
    let push_handler_called = ref false in
    let push_handler _request =
      push_handler_called := true;
      Error ()
    in
    let t = create_and_handle_preface ~push_handler () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let handler_called = ref false in
    let response_handler _response _response_body = handler_called := true in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      (Frame.FrameType.serialize Data)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    report_write_result t (`Ok lenv);
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    Alcotest.(check bool) "Response handler called" true !handler_called;
    let request =
      Request.create
        ~scheme:"http"
        `GET
        "/"
        ~headers:(Headers.of_list [ ":authority", "foo.com" ])
    in
    let writer = Writer.create 4096 in
    let frame_info =
      Writer.make_frame_info ~flags:Flags.(default_flags |> set_end_header) 1l
    in
    Writer.write_push_promise
      writer
      hpack_encoder
      frame_info
      ~promised_id:2l
      request;
    let push_wire = Faraday.serialize_to_bigstring (Writer.faraday writer) in
    let push_length = Bigstringaf.length push_wire in
    let read_push = read t ~off:0 ~len:push_length push_wire in
    Alcotest.(check int) "Read the entire push frame" push_length read_push;
    Alcotest.(check bool) "Push handler called" true !push_handler_called;
    let frames, _ = flush_pending_writes t in
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an RST_STREAM frame with the Cancel error"
      (Frame.FrameType.serialize RSTStream)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an RST_STREAM frame with the Cancel error"
      true
      (Frame.RSTStream Error_code.Cancel = frame.frame_payload)

  let test_stream_error_on_idle_stream () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let error_handler_called = ref false in
    let stream_level_error_handler error =
      error_handler_called := true;
      match error with
      | `Protocol_error _ ->
        Alcotest.(check pass) "Stream error handler gets a protocol error" () ()
      | _ -> Alcotest.fail "Expected stream error handler to pass"
    in
    let response_handler _response _response_body = () in
    let _request_body =
      Client_connection.request
        t
        request
        ~error_handler:stream_level_error_handler
        ~response_handler
    in
    let frame_info = Writer.make_frame_info 1l in
    (* depend on itself *)
    let priority = { Priority.default_priority with stream_dependency = 1l } in
    let writer = Writer.create 256 in
    Writer.write_priority writer frame_info priority;
    let wire = Faraday.serialize_to_bigstring (Writer.faraday writer) in
    let wire_length = Bigstringaf.length wire in
    let read_priority = read t ~off:0 ~len:wire_length wire in
    Alcotest.(check int)
      "Read the entire PRIORITY frame"
      wire_length
      read_priority;
    Alcotest.(check bool)
      "Stream error handler called"
      true
      !error_handler_called

  let test_invalid_status () =
    List.iter
      (fun status ->
         let t = create_and_handle_preface () in
         let request = Request.create ~scheme:"http" `GET "/" in
         let error = ref None in
         let error_handler e = error := Some e in
         let response_handler _response _response_body =
           Alcotest.failf "Response handler called for status %S" status
         in
         let request_body =
           Client_connection.request
             t
             request
             ~flush_headers_immediately:true
             ~error_handler
             ~response_handler
         in
         Body.Writer.close request_body;
         flush_request t;
         let hpack_encoder = Hpack.Encoder.create 4096 in
         read_frames
           t
           [ { Frame.frame_header =
                 { payload_length = 0
                 ; stream_id = 1l
                 ; flags =
                     Flags.(default_flags |> set_end_stream |> set_end_header)
                 ; frame_type = Headers
                 }
             ; frame_payload =
                 Frame.Headers
                   ( Priority.default_priority
                   , encode_headers
                       hpack_encoder
                       Headers.(of_list [ ":status", status ]) )
             }
           ];
         Alcotest.(check bool)
           (Printf.sprintf "Status %S: the response is malformed" status)
           true
           (match !error with
           | Some (`Malformed_response _) -> true
           | _ -> false))
      [ "2"; "20"; "2000"; "000"; "099"; "abc"; "0x64"; "+20"; "2_0" ]

  let test_large_settings_values () =
    (* Serialized as 0xffffffff, the largest value a setting can have. *)
    let largest = Int32.to_int 0xffff_ffffl in
    let t =
      create_and_handle_preface
        ~settings:
          Settings.[ HeaderTableSize largest; MaxHeaderListSize largest ]
        ()
    in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_received = ref false in
    let response_handler _response _response_body = response_received := true in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    Body.Writer.close request_body;
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `OK);
    Alcotest.(check bool) "Response received" true !response_received

  let test_frame_on_finished_stream () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let error_handler _ =
      Alcotest.fail "Error handler called after the response ended"
    in
    let body_ended = ref false in
    let response_handler _response response_body =
      Body.Reader.schedule_read
        response_body
        ~on_eof:(fun () -> body_ended := true)
        ~on_read:(fun _ ~off:_ ~len:_ -> ())
    in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler
        ~response_handler
    in
    Body.Writer.close request_body;
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `OK);
    Alcotest.(check bool) "Response body ended" true !body_ended;
    Alcotest.(check bool)
      "The closed stream is still tracked"
      true
      (match Scheduler.find t.streams 1l with Some _ -> true | None -> false);
    (* From RFC9113§6.1:
     *   If a DATA frame is received whose stream is not in the "open" or
     *   "half-closed (local)" state, the recipient MUST respond with a
     *   stream error (Section 5.4.2) of type STREAM_CLOSED. *)
    read_response_body t "late";
    Alcotest.(check read_operation)
      "The connection goes on"
      `Read
      (next_read_operation t)

  let test_stream_transitions_state () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let handler_called = ref false in
    let response_handler _response _response_body = handler_called := true in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    let stream = opt_exn (Scheduler.find t.streams 1l) in
    Alcotest.(check bool)
      "Stream is in the open state"
      true
      (Stream.is_open stream);
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      (Frame.FrameType.serialize Data)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    report_write_result t (`Ok lenv);
    Alcotest.(check bool)
      "Stream is in the half-closed (local) state after closing the request \
       body"
      true
      (not (Stream.is_open stream));
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `OK);
    Alcotest.(check bool) "Response handler called" true !handler_called;
    Alcotest.(check bool)
      "Stream transitions to the closed state once the response has been \
       received"
      true
      (match stream.Stream.state with Closed _ -> true | _ -> false)

  let test_closed_stream_cleanup_without_write_poll () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_handler _response _response_body = () in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    let stream = opt_exn (Scheduler.find t.streams 1l) in
    Body.Writer.close request_body;
    let _, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `OK);
    let polls_needed =
      match stream.Stream.state with
      | Closed closed -> closed.ttl + 1
      | _ ->
        Alcotest.fail "Expected stream to be closed after END_STREAM response"
    in
    Alcotest.(check bool)
      "Closed stream is initially still tracked"
      true
      (match Scheduler.find t.streams 1l with Some _ -> true | None -> false);
    for _ = 1 to polls_needed do
      Alcotest.(check read_operation)
        "Read polling remains active"
        `Read
        (next_read_operation t)
    done;
    Alcotest.(check bool)
      "Closed stream is reaped without write polling"
      true
      (match Scheduler.find t.streams 1l with Some _ -> false | None -> true)

  let read_trailers t hpack_encoder ?(stream_id = 1l) trailers =
    let writer = Writer.create 4096 in
    Writer.write_response_trailers
      writer
      hpack_encoder
      (Writer.make_frame_info
         ~flags:Flags.(default_flags |> set_end_stream |> set_end_header)
         stream_id)
      trailers;
    let wire = Faraday.serialize_to_bigstring (Writer.faraday writer) in
    let len = Bigstringaf.length wire in
    Alcotest.(check int) "Read the trailers" len (read t wire ~off:0 ~len)

  (* The response ends while the request body is still open: the stream is
   * closed once the request body ends too. *)
  let test_response_ends_before_request ~response_end () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let trailers = ref None in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~trailers_handler:(fun headers -> trailers := Some headers)
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ -> ())
    in
    flush_request t;
    let stream = opt_exn (Scheduler.find t.streams 1l) in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    (match response_end with
    | `Headers -> read_response t hpack_encoder (Response.create `OK)
    | `Data ->
      read_response
        t
        hpack_encoder
        ~flags:Flags.(default_flags |> set_end_header)
        (Response.create `OK);
      read_response_body t "response"
    | `Trailers ->
      read_response
        t
        hpack_encoder
        ~flags:Flags.(default_flags |> set_end_header)
        (Response.create `OK);
      read_response_body t ~flags:Flags.default_flags "response";
      read_trailers t hpack_encoder (Headers.of_list [ "grpc-status", "0" ]);
      Alcotest.(check bool)
        "The trailers handler is called"
        true
        (!trailers <> None));
    ready_to_read t;
    Alcotest.(check bool)
      "The stream is still open: the request body has not ended"
      true
      (match stream.Stream.state with Active _ -> true | _ -> false);
    Body.Writer.write_string request_body "request";
    Body.Writer.close request_body;
    let frames = written_frames t in
    let frames =
      if List.length frames = 1 then frames @ written_frames t else frames
    in
    Alcotest.(check (list string))
      "The request body, then END_STREAM"
      [ data_frame "request"; data_frame ~end_stream:true "" ]
      frames;
    Alcotest.(check bool)
      "The stream is closed"
      true
      (match stream.Stream.state with
      | Closed { reason = Finished; _ } -> true
      | _ -> false);
    writer_yielded t

  (* The response ends while the request body is still open, then the
   * connection ends: the response and its body stand. *)
  let test_eof_after_response () =
    (* The connection's own error: it ended without a GOAWAY frame. *)
    let t = create_and_handle_preface ~error_handler:ignore () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let errors = ref 0 in
    let body = Buffer.create 16 in
    let eof = ref false in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun _ -> incr errors)
        ~response_handler:(fun _ response_body ->
          let rec read () =
            Body.Reader.schedule_read
              response_body
              ~on_eof:(fun () -> eof := true)
              ~on_read:(fun bs ~off ~len ->
                Buffer.add_string body (Bigstringaf.substring bs ~off ~len);
                read ())
          in
          read ())
    in
    flush_request t;
    let stream = opt_exn (Scheduler.find t.streams 1l) in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    read_response_body t "response";
    ignore (read_eof t Bigstringaf.empty ~off:0 ~len:0 : int);
    Alcotest.(check int) "No error for the request" 0 !errors;
    Alcotest.(check string) "The body" "response" (Buffer.contents body);
    Alcotest.(check bool) "The body's end" true !eof;
    Alcotest.(check bool)
      "The request body is closed"
      true
      (Body.Writer.is_closed request_body);
    Alcotest.(check bool)
      "The stream is closed"
      true
      (match stream.Stream.state with
      | Closed { reason = Finished; _ } -> true
      | _ -> false)

  (* A DATA frame after the response ended, while the request body is still
   * open: a stream error. *)
  let test_data_after_response_end () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let errors = ref [] in
    let _request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun e -> errors := e :: !errors)
        ~response_handler:(fun _ _ -> ())
    in
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `OK);
    read_response_body t "late";
    ready_to_read t;
    Alcotest.(check bool)
      "The error handler is called with STREAM_CLOSED"
      true
      (match !errors with
      | [ `Protocol_error (Error_code.StreamClosed, _) ] -> true
      | _ -> false);
    check_frames
      "The bytes go back to the connection's window, then RST_STREAM"
      [ window_update_frame 4; rst_stream_frame Error_code.StreamClosed ]
      t;
    writer_yielded t

  let test_ping () =
    let t = create_and_handle_preface () in
    let ping_handler1_called = ref false in
    let ping_handler2_called = ref false in
    let ping_handler ref _ = ref := true in
    ping t (ping_handler ping_handler1_called);
    ping t (ping_handler ping_handler2_called);
    let writer = Writer.create 256 in
    let frame_info =
      Writer.make_frame_info ~flags:Flags.(set_ack default_flags) 0l
    in
    Writer.write_ping writer frame_info Serialize.default_ping_payload;
    let ping_wire = Faraday.serialize_to_bigstring (Writer.faraday writer) in
    let ping_length = Bigstringaf.length ping_wire in
    let read_ping = read t ~off:0 ~len:ping_length ping_wire in
    Alcotest.(check int)
      "Read the entire ping frame of the response"
      ping_length
      read_ping;
    Alcotest.(check bool) "First ping handler called" true !ping_handler1_called;
    Alcotest.(check bool)
      "Only the first ping handler called"
      false
      !ping_handler2_called;
    let read_ping = read t ~off:0 ~len:ping_length ping_wire in
    Alcotest.(check int)
      "Read the entire ping frame of the response"
      ping_length
      read_ping;
    Alcotest.(check bool)
      "Second ping handler called"
      true
      !ping_handler2_called

  (* A PING frame is not acknowledged before the connection shuts down: its
   * callback gets an error. *)
  let test_ping_on_shutdown () =
    let t = create_and_handle_preface () in
    let ping_result = ref None in
    ping t (fun r -> ping_result := Some r);
    flush_request t;
    shutdown t;
    let _, lenv = flush_pending_writes t in
    Alcotest.(check bool) "Not called yet" true (!ping_result = None);
    report_write_result t (`Ok lenv);
    Alcotest.(check bool)
      "The PING callback gets an error"
      true
      (!ping_result = Some (Error `EOF));
    writer_closed t;
    reader_closed t

  (* Same, on a connection error. *)
  let test_ping_on_connection_error () =
    let t = create_and_handle_preface ~error_handler:ignore () in
    let ping_result = ref None in
    ping t (fun r -> ping_result := Some r);
    flush_request t;
    (* A DATA frame on an idle stream: a connection error. *)
    read_frames
      t
      [ { Frame.frame_header =
            { payload_length = 0
            ; stream_id = 1l
            ; flags = Flags.default_flags
            ; frame_type = Data
            }
        ; frame_payload = Frame.Data (payload_view_of_string "hi")
        }
      ];
    let _, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    Alcotest.(check bool)
      "The PING callback gets an error"
      true
      (!ping_result = Some (Error `EOF));
    writer_closed t;
    reader_closed t

  let test_error_handler_rst_stream () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_handler _response _response_body = () in
    let error_handler_called = ref false in
    let stream_level_error_handler error =
      error_handler_called := true;
      match error with
      | `Protocol_error _ ->
        Alcotest.(check pass) "Stream error handler gets a protocol error" () ()
      | _ -> Alcotest.fail "Expected stream error handler to pass"
    in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:stream_level_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      (Frame.FrameType.serialize Data)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    report_write_result t (`Ok lenv);
    let rst_stream =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = RSTStream
          }
      ; frame_payload = Frame.RSTStream Error_code.ProtocolError
      }
    in
    read_frames t [ rst_stream ];
    Alcotest.(check bool)
      "Stream level error handler called"
      true
      !error_handler_called;
    (* Don't loop *)
    Alcotest.(check write_operation)
      "Writer yields, i.e. don't send an RST_STREAM frame in response to one"
      `Yield
      (next_write_operation t)

  let test_error_handler_double_rst_stream () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_handler _response _response_body = () in
    let error_handler_called = ref false in
    let stream_level_error_handler error =
      error_handler_called := true;
      match error with
      | `Protocol_error _ ->
        Alcotest.(check pass) "Stream error handler gets a protocol error" () ()
      | _ -> Alcotest.fail "Expected stream error handler to pass"
    in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:stream_level_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      (Frame.FrameType.serialize Data)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    report_write_result t (`Ok lenv);
    let rst_stream =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = RSTStream
          }
      ; frame_payload = Frame.RSTStream Error_code.ProtocolError
      }
    in
    read_frames t [ rst_stream; rst_stream ];
    Alcotest.(check bool)
      "Stream level error handler called"
      true
      !error_handler_called;
    (* Don't loop *)
    Alcotest.(check write_operation)
      "Writer yields, i.e. don't send an RST_STREAM frame in response to one"
      `Yield
      (next_write_operation t)

  let test_error_handler_double_rst_stream_no_error () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_handler _response _response_body = () in
    let stream_level_error_handler _error =
      Alcotest.fail "didn't expect error handler to be called"
    in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:stream_level_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      (Frame.FrameType.serialize Data)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    report_write_result t (`Ok lenv);
    let rst_stream =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = RSTStream
          }
      ; frame_payload = Frame.RSTStream Error_code.NoError
      }
    in
    read_frames t [ rst_stream; rst_stream ];
    (* Don't loop *)
    Alcotest.(check write_operation)
      "Writer yields, i.e. don't send an RST_STREAM frame in response to one"
      `Yield
      (next_write_operation t)

  let test_h2c () =
    let settings_payload = Settings.[ EnablePush 0; MaxConcurrentStreams 2l ] in
    let f = Faraday.create 100 in
    Settings.write_settings_payload f settings_payload;
    let serialized_settings = Faraday.serialize_to_string f in
    let response_handler_called = ref false in
    match
      create_h2c
        ~meth:`GET
        ~target:"/"
        ~headers:
          (Httpun_types.Headers.of_list
             [ "Connection", "Upgrade, HTTP2-Settings"
             ; "Upgrade", "h2c"
             ; ( "HTTP2-Settings"
               , Base64.(
                   encode_string ~alphabet:uri_safe_alphabet serialized_settings)
               )
             ; "Host", "localhost"
             ])
        ~error_handler:default_error_handler
        ((fun _ _ -> response_handler_called := true), fun _ -> assert false)
    with
    | Ok t ->
      handle_preface t;
      let hpack_encoder = Hpack.Encoder.create 4096 in
      read_response t hpack_encoder (Response.create `OK);
      Alcotest.(check bool)
        "Response handler called"
        true
        !response_handler_called
    | Error msg -> Alcotest.fail msg

  (* A response whose content-length is not the length of its body is malformed,
     but for those defined to have no content: the response to a HEAD request,
     204 and 304 (RFC9113§8.1.1). [body] is the DATA frame that ends the stream,
     if any. *)
  let test_content_length () =
    let response_with ?(meth = `GET) ?(status = `OK) ?body headers =
      let t = create_and_handle_preface () in
      let request = Request.create ~scheme:"http" meth "/" in
      let handler_called = ref false in
      let error = ref None in
      let response_handler _response response_body =
        handler_called := true;
        let rec read () =
          Body.Reader.schedule_read
            response_body
            ~on_eof:ignore
            ~on_read:(fun _ ~off:_ ~len:_ -> read ())
        in
        read ()
      in
      let request_body =
        Client_connection.request
          t
          request
          ~flush_headers_immediately:true
          ~error_handler:(fun e -> error := Some e)
          ~response_handler
      in
      flush_request t;
      Body.Writer.close request_body;
      let _, lenv = flush_pending_writes t in
      report_write_result t (`Ok lenv);
      let hpack_encoder = Hpack.Encoder.create 4096 in
      let response =
        Response.create ~headers:(Headers.of_list headers) status
      in
      (match body with
      | None -> read_response t hpack_encoder response
      | Some body ->
        read_response
          t
          hpack_encoder
          ~flags:Flags.(default_flags |> set_end_header)
          response;
        read_response_body t body);
      match !error with
      | Some (`Invalid_response_body_length _) -> "invalid length"
      | Some _ -> "another error"
      | None -> if !handler_called then "accepted" else "nothing"
    in
    List.iter
      (fun (what, result, expected) ->
         Alcotest.(check string) what expected result)
      [ ( "GET, no DATA, content-length: 1234"
        , response_with [ "content-length", "1234" ]
        , "invalid length" )
      ; ( "HEAD, no DATA, content-length: 1234"
        , response_with ~meth:`HEAD [ "content-length", "1234" ]
        , "accepted" )
      ; ( "304, no DATA, content-length: 1234"
        , response_with ~status:`Not_modified [ "content-length", "1234" ]
        , "accepted" )
      ; ( "204, no DATA, content-length: 1234"
        , response_with ~status:`No_content [ "content-length", "1234" ]
        , "accepted" )
      ; ( "GET, no DATA, content-length: 0"
        , response_with [ "content-length", "0" ]
        , "accepted" )
      ; ( "GET, 2 bytes, content-length: 5"
        , response_with ~body:"ok" [ "content-length", "5" ]
        , "invalid length" )
      ; ( "GET, 2 bytes, content-length: 2"
        , response_with ~body:"ok" [ "content-length", "2" ]
        , "accepted" )
      ; ( "content-length: 0x2"
        , response_with ~body:"ok" [ "content-length", "0x2" ]
        , "invalid length" )
      ; ( "content-length: +2"
        , response_with ~body:"ok" [ "content-length", "+2" ]
        , "invalid length" )
      ; ( "two content-lengths that differ"
        , response_with
            ~body:"ok"
            [ "content-length", "2"; "content-length", "3" ]
        , "invalid length" )
      ; ( "two content-lengths that are the same"
        , response_with
            ~body:"ok"
            [ "content-length", "2"; "content-length", "2" ]
        , "accepted" )
      ]

  (* Invalid trailers make the response malformed, and the error says what is
     wrong with them. *)
  let test_invalid_trailers () =
    let trailers_error trailers =
      let t = create_and_handle_preface () in
      let request = Request.create ~scheme:"http" `GET "/" in
      let error = ref None in
      let request_body =
        Client_connection.request
          t
          request
          ~flush_headers_immediately:true
          ~error_handler:(fun e -> error := Some e)
          ~response_handler:(fun _ _ -> ())
      in
      flush_request t;
      Body.Writer.close request_body;
      let _, lenv = flush_pending_writes t in
      report_write_result t (`Ok lenv);
      let hpack_encoder = Hpack.Encoder.create 4096 in
      read_response
        t
        hpack_encoder
        ~flags:Flags.(default_flags |> set_end_header)
        (Response.create `OK);
      let writer = Writer.create 4096 in
      let frame_info =
        Writer.make_frame_info
          ~flags:Flags.(default_flags |> set_end_stream |> set_end_header)
          1l
      in
      Writer.write_response_trailers
        writer
        hpack_encoder
        frame_info
        (Headers.of_list trailers);
      let wire = Faraday.serialize_to_bigstring (Writer.faraday writer) in
      ignore (read t ~off:0 ~len:(Bigstringaf.length wire) wire : int);
      match !error with
      | Some (`Malformed_response m) -> m
      | Some _ -> "another error"
      | None -> "accepted"
    in
    List.iter
      (fun (what, trailers, expected) ->
         Alcotest.(check string) what expected (trailers_error trailers))
      [ "valid trailers", [ "grpc-status", "0" ], "accepted"
      ; ( "a pseudo-header field"
        , [ ":status", "200" ]
        , "Pseudo-header fields must not appear in trailers" )
      ; ( "an uppercase name"
        , [ "Grpc-Status", "0" ]
        , "Invalid field name in trailers" )
      ; ( "a name that is not a token"
        , [ "grpc{status", "0" ]
        , "Invalid field name in trailers" )
      ; ( "CR and LF in a value"
        , [ "grpc-message", "a\r\nb" ]
        , "Invalid field value in trailers" )
      ]

  (* Headers that RFC9113§8.2 makes malformed: the response handler is not
     called, and the error handler gets [`Malformed_response]. *)
  let test_invalid_response_headers () =
    let response_with headers =
      let t = create_and_handle_preface () in
      let request = Request.create ~scheme:"http" `GET "/" in
      let handler_called = ref false in
      let error = ref None in
      let request_body =
        Client_connection.request
          t
          request
          ~flush_headers_immediately:true
          ~error_handler:(fun e -> error := Some e)
          ~response_handler:(fun _ _ -> handler_called := true)
      in
      flush_request t;
      Body.Writer.close request_body;
      let _, lenv = flush_pending_writes t in
      report_write_result t (`Ok lenv);
      let hpack_encoder = Hpack.Encoder.create 4096 in
      read_response
        t
        hpack_encoder
        (Response.create ~headers:(Headers.of_list headers) `OK);
      match !error with
      | Some (`Malformed_response _) when not !handler_called -> "malformed"
      | Some _ -> "another error"
      | None -> if !handler_called then "accepted" else "nothing"
    in
    List.iter
      (fun (what, headers, expected) ->
         Alcotest.(check string) what expected (response_with headers))
      [ "a value with CR and LF", [ "x-a", "b\r\nx-b: c" ], "malformed"
      ; "a value with NUL", [ "x-a", "b\000c" ], "malformed"
      ; "an uppercase name", [ "X-A", "b" ], "malformed"
      ; "a name with a space", [ "x a", "b" ], "malformed"
      ; "an empty name", [ "", "b" ], "malformed"
      ; "a name with a colon", [ "x:a", "b" ], "malformed"
      ; "a name with a brace", [ "x-{", "b" ], "malformed"
      ; "a name with a double quote", [ "x\"a", "b" ], "malformed"
      ; ( "a name with all the other token characters"
        , [ "!#$%&'*+-.^_`|~09", "b" ]
        , "accepted" )
      ; "keep-alive", [ "keep-alive", "timeout=5" ], "malformed"
      ; "transfer-encoding", [ "transfer-encoding", "chunked" ], "malformed"
      ; "upgrade", [ "upgrade", "h2c" ], "malformed"
      ; "bytes from 0x80 in a value", [ "x-a", "caf\xc3\xa9" ], "accepted"
      ; "a tab in a value", [ "x-a", "b\tc" ], "accepted"
      ]

  let test_unexpected_eof () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_handler _response _response_body = () in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let _, lenv = flush_pending_writes t in
    write_eof t;
    writer_closed t ~unread:lenv

  let test_request_rst_stream_no_error () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let handler_called = ref false in
    let response_handler _response _response_body = handler_called := true in
    let error_handler_called = ref false in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun _ ->
          error_handler_called := true;
          Alcotest.fail "Didn't expect error handler to be called.")
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    let frame = List.hd frames in
    Alcotest.(check int)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      (Frame.FrameType.serialize Data)
      Frame.(frame.frame_header.frame_type |> FrameType.serialize);
    Alcotest.(check bool)
      "Next write operation is an empty DATA frame with the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    report_write_result t (`Ok lenv);
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK ~headers:(Headers.of_list [ "content-length", "3" ]));
    read_response_body t "foo";
    let rst_stream =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = RSTStream
          }
      ; frame_payload = Frame.RSTStream Error_code.NoError
      }
    in
    read_frames t [ rst_stream ];
    Alcotest.(check bool) "Response handler called" true !handler_called;
    Alcotest.(check bool) "error handler not called" false !error_handler_called

  let test_request_body_rst_stream_no_error () =
    let t = create_and_handle_preface () in
    let request =
      Request.create
        ~scheme:"http"
        ~headers:(Headers.of_list [ "content-length", "5" ])
        `GET
        "/"
    in
    let handler_called = ref false in
    let response_handler _response _response_body = handler_called := true in
    let error_handler_called = ref false in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun _ ->
          error_handler_called := true;
          Alcotest.fail "Didn't expect error handler to be called.")
        ~response_handler
    in
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK ~headers:(Headers.of_list [ "content-length", "3" ]));
    read_response_body t "foo";
    let rst_stream =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = RSTStream
          }
      ; frame_payload = Frame.RSTStream Error_code.NoError
      }
    in
    read_frames t [ rst_stream ];
    Alcotest.(check bool) "Response handler called" true !handler_called;
    Alcotest.(check bool) "error handler not called" false !error_handler_called;
    (* Send the rest of the request body. *)
    Body.Writer.write_string request_body "hello";
    Body.Writer.close request_body;
    writer_yielded t

  let test_connection_shutdown () =
    let t = create_and_handle_preface () in
    let request =
      Request.create
        ~scheme:"http"
        ~headers:(Headers.of_list [ "content-length", "5" ])
        `GET
        "/"
    in
    let handler_called = ref false in
    let response_handler _response _response_body = handler_called := true in
    let error_handler_called = ref false in
    let body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun _ ->
          error_handler_called := true;
          Alcotest.fail "Didn't expect error handler to be called.")
        ~response_handler
    in
    flush_request t;
    Body.Writer.close body;
    let _frames, lenv = flush_pending_writes t in
    Alcotest.(check int) "Writer issues a zero-payload DATA frame" 9 lenv;
    report_write_result t (`Ok lenv);
    writer_yielded t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK ~headers:(Headers.of_list [ "content-length", "3" ]));
    shutdown t;
    let frames, lenv = flush_pending_writes t in
    let frame = List.hd frames in
    Alcotest.(check bool)
      "Issues a GoAway frame of type ProtocolError"
      true
      Frame.FrameType.(
        serialize frame.frame_header.frame_type = serialize GoAway);
    report_write_result t (`Ok lenv);
    writer_closed t;
    reader_closed t

  let goaway_frame ?(debug_data = "") last_stream_id error_code =
    { Frame.frame_header =
        { payload_length = 0
        ; stream_id = 0l
        ; flags = Flags.default_flags
        ; frame_type = GoAway
        }
    ; frame_payload =
        Frame.GoAway
          ( last_stream_id
          , error_code
          , Bigstringaf.of_string
              ~off:0
              ~len:(String.length debug_data)
              debug_data )
    }

  let goaway_frame_written last_stream_id error_code =
    Format.asprintf
      "%d on 0 last %ld %a"
      (Frame.FrameType.serialize GoAway)
      last_stream_id
      Error_code.pp_hum
      error_code

  let error_testable =
    Alcotest.of_pp (fun fmt (e : Client_connection.error) ->
      match e with
      | `Protocol_error (code, msg) ->
        Format.fprintf fmt "Protocol_error (%a, %S)" Error_code.pp_hum code msg
      | `Malformed_response msg ->
        Format.fprintf fmt "Malformed_response %S" msg
      | `Invalid_response_body_length _ ->
        Format.pp_print_string fmt "Invalid_response_body_length"
      | `Exn exn -> Format.fprintf fmt "Exn %s" (Printexc.to_string exn))

  (* A POST request whose stream errors are recorded in [errors]. *)
  let post t errors =
    let request = Request.create ~scheme:"http" `POST "/" in
    let responses = ref [] in
    let body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun e -> errors := e :: !errors)
        ~response_handler:(fun response body ->
          responses := (response, body) :: !responses)
    in
    body, responses

  let read_body body =
    let data = Buffer.create 16
    and eof = ref false in
    let rec read () =
      Body.Reader.schedule_read
        body
        ~on_eof:(fun () -> eof := true)
        ~on_read:(fun bs ~off ~len ->
          Buffer.add_string data (Bigstringaf.substring bs ~off ~len);
          read ())
    in
    read ();
    data, eof

  let refused =
    `Protocol_error
      (Error_code.RefusedStream, "stream not processed before GOAWAY")

  let test_goaway_no_error () =
    (* Windows small enough that the bytes read reach the threshold of the
     * WINDOW_UPDATE frames, half of each window. *)
    let config =
      { Config.default with
        initial_window_size = 16l
      ; initial_connection_window_size = Some 16l
      }
    in
    let t = create_and_handle_preface ~config () in
    let errors1 = ref []
    and errors3 = ref [] in
    let body1, responses1 = post t errors1 in
    let body3, _ = post t errors3 in
    let _ = written_frames t in
    Alcotest.(check bool) "Not going away" false (is_going_away t);
    read_frames t [ goaway_frame 1l Error_code.NoError ];
    Alcotest.(check bool) "Going away" true (is_going_away t);
    Alcotest.(check (list error_testable))
      "Stream 3 was not processed"
      [ refused ]
      !errors3;
    Alcotest.(check bool)
      "Stream 3's body is closed"
      true
      (Body.Writer.is_closed body3);
    Alcotest.(check (list error_testable)) "Stream 1 goes on" [] !errors1;
    ready_to_read t;
    writer_yielded t;
    (* No new stream. *)
    let errors5 = ref [] in
    let body5, _ = post t errors5 in
    Alcotest.(check (list error_testable))
      "A new request is refused"
      [ `Protocol_error (Error_code.RefusedStream, "connection going away") ]
      !errors5;
    Alcotest.(check bool)
      "Its body is closed"
      true
      (Body.Writer.is_closed body5);
    writer_yielded t;
    (* Stream 1 completes. *)
    Body.Writer.write_string body1 "request";
    Body.Writer.close body1;
    check_frames "Stream 1's request body" [ data_frame "request" ] t;
    check_frames "Stream 1's END_STREAM" [ data_frame ~end_stream:true "" ] t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    let data, eof =
      match !responses1 with
      | [ (_, body) ] -> read_body body
      | _ -> Alcotest.fail "Expected a response on stream 1"
    in
    ready_to_read t;
    read_response_body t "response";
    Alcotest.(check string)
      "Stream 1's response"
      "response"
      (Buffer.contents data);
    Alcotest.(check bool) "Stream 1's response ended" true !eof;
    Alcotest.(check (list error_testable)) "Stream 1 completed" [] !errors1;
    (* The last stream completed: the connection shuts down. *)
    ready_to_read t;
    check_frames
      "WINDOW_UPDATE, then GOAWAY"
      [ window_update_frame 8
      ; window_update_frame ~stream_id:1l 8
      ; goaway_frame_written 0l Error_code.NoError
      ]
      t;
    writer_closed t;
    reader_closed t

  (* After [shutdown], a new request is refused. *)
  let test_request_after_shutdown () =
    let t = create_and_handle_preface () in
    shutdown t;
    Alcotest.(check bool) "Going away" true (is_going_away t);
    let errors = ref [] in
    let body, _ = post t errors in
    Alcotest.(check (list error_testable))
      "The request is refused"
      [ `Protocol_error (Error_code.RefusedStream, "connection going away") ]
      !errors;
    Alcotest.(check bool) "Its body is closed" true (Body.Writer.is_closed body);
    check_frames "GOAWAY only" [ goaway_frame_written 0l Error_code.NoError ] t;
    writer_closed t;
    reader_closed t

  (* The client's GOAWAY frame has the identifier of the last stream that the
   * server pushed. *)
  let test_shutdown_after_push () =
    let push_handler _ = Ok (fun _ _ -> ()) in
    let t = create_and_handle_preface ~push_handler () in
    let errors = ref [] in
    let _body, _ = post t errors in
    let _ = written_frames t in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    let request =
      Request.create
        ~scheme:"http"
        `GET
        "/pushed"
        ~headers:(Headers.of_list [ ":authority", "foo.com" ])
    in
    let writer = Writer.create 4096 in
    Writer.write_push_promise
      writer
      hpack_encoder
      (Writer.make_frame_info ~flags:Flags.(set_end_header default_flags) 1l)
      ~promised_id:2l
      request;
    let wire = Faraday.serialize_to_bigstring (Writer.faraday writer) in
    let len = Bigstringaf.length wire in
    Alcotest.(check int)
      "Read the PUSH_PROMISE frame"
      len
      (read t wire ~off:0 ~len);
    shutdown t;
    check_frames "GOAWAY" [ goaway_frame_written 2l Error_code.NoError ] t;
    writer_closed t;
    reader_closed t

  (* After GOAWAY, the response of the last stream ends before its request
   * body: the connection shuts down once the request body ends too. *)
  let test_goaway_response_ends_first () =
    let t = create_and_handle_preface () in
    let errors1 = ref [] in
    let body1, responses1 = post t errors1 in
    let _ = written_frames t in
    read_frames t [ goaway_frame 1l Error_code.NoError ];
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    read_response_body t "response";
    Alcotest.(check int) "Stream 1's response" 1 (List.length !responses1);
    ready_to_read t;
    writer_yielded t;
    Body.Writer.close body1;
    check_frames "Stream 1's END_STREAM" [ data_frame ~end_stream:true "" ] t;
    check_frames
      "The connection shuts down"
      [ goaway_frame_written 0l Error_code.NoError ]
      t;
    writer_closed t;
    reader_closed t;
    Alcotest.(check (list error_testable)) "Stream 1 completed" [] !errors1

  let test_goaway_no_error_no_stream_left () =
    let t = create_and_handle_preface () in
    let errors1 = ref [] in
    let _body1, _ = post t errors1 in
    let _ = written_frames t in
    read_frames t [ goaway_frame 0l Error_code.NoError ];
    Alcotest.(check (list error_testable))
      "Stream 1 was not processed"
      [ refused ]
      !errors1;
    check_frames "GOAWAY" [ goaway_frame_written 0l Error_code.NoError ] t;
    writer_closed t;
    reader_closed t

  let test_goaway_idle_connection () =
    let t = create_and_handle_preface () in
    read_frames t [ goaway_frame 0l Error_code.NoError ];
    check_frames "GOAWAY" [ goaway_frame_written 0l Error_code.NoError ] t;
    writer_closed t;
    reader_closed t

  let test_goaway_error () =
    let connection_errors = ref [] in
    let t =
      create_and_handle_preface
        ~error_handler:(fun e -> connection_errors := e :: !connection_errors)
        ()
    in
    let errors1 = ref []
    and errors3 = ref [] in
    let body1, _ = post t errors1 in
    let _body3, _ = post t errors3 in
    let _ = written_frames t in
    read_frames
      t
      [ goaway_frame ~debug_data:"debug" 1l Error_code.InternalError ];
    Alcotest.(check (list error_testable))
      "The connection error handler is called"
      [ `Protocol_error (Error_code.InternalError, "debug") ]
      !connection_errors;
    Alcotest.(check (list error_testable))
      "Stream 3 was not processed"
      [ refused ]
      !errors3;
    Alcotest.(check (list error_testable))
      "Stream 1 fails with the error code"
      [ `Protocol_error (Error_code.InternalError, "debug") ]
      !errors1;
    Alcotest.(check bool)
      "Stream 1's body is closed"
      true
      (Body.Writer.is_closed body1);
    check_frames "GOAWAY" [ goaway_frame_written 0l Error_code.InternalError ] t;
    writer_closed t;
    reader_closed t

  let test_goaway_twice () =
    let t = create_and_handle_preface () in
    let errors1 = ref []
    and errors3 = ref [] in
    let body1, _ = post t errors1 in
    let _body3, _ = post t errors3 in
    let _ = written_frames t in
    (* From RFC7540§6.8:
     *   A server that is attempting to gracefully shut down a connection
     *   SHOULD send an initial GOAWAY frame with the last stream identifier
     *   set to 2^31-1 and a NO_ERROR code. *)
    read_frames t [ goaway_frame Stream_identifier.max_stream_id NoError ];
    Alcotest.(check (list error_testable)) "Stream 1 goes on" [] !errors1;
    Alcotest.(check (list error_testable)) "Stream 3 goes on" [] !errors3;
    let errors5 = ref [] in
    let _body5, _ = post t errors5 in
    Alcotest.(check int) "A new request is refused" 1 (List.length !errors5);
    ready_to_read t;
    writer_yielded t;
    read_frames t [ goaway_frame 1l NoError ];
    Alcotest.(check (list error_testable)) "Stream 1 goes on" [] !errors1;
    Alcotest.(check (list error_testable))
      "Stream 3 was not processed"
      [ refused ]
      !errors3;
    (* The last stream identifier can't increase. *)
    read_frames t [ goaway_frame 3l NoError ];
    ready_to_read t;
    writer_yielded t;
    Body.Writer.close body1;
    check_frames "Stream 1's END_STREAM" [ data_frame ~end_stream:true "" ] t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `OK);
    ready_to_read t;
    check_frames "GOAWAY" [ goaway_frame_written 0l Error_code.NoError ] t;
    writer_closed t;
    reader_closed t;
    Alcotest.(check (list error_testable)) "Stream 1 completed" [] !errors1

  (* A stream fails on GOAWAY while a DATA frame of its request body is being
   * written. *)
  let test_goaway_with_data_in_flight () =
    let t = create_and_handle_preface () in
    let errors1 = ref []
    and errors3 = ref [] in
    let _body1, _ = post t errors1 in
    let body3, _ = post t errors3 in
    let _ = written_frames t in
    Body.Writer.write_string body3 "hello";
    let flushed = ref None in
    Body.Writer.flush body3 (fun r -> flushed := Some r);
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check (list string))
      "DATA frame being written"
      [ data_frame ~stream_id:3l "hello" ]
      (frame_summary frames);
    read_frames t [ goaway_frame 1l Error_code.NoError ];
    Alcotest.(check (list error_testable))
      "Stream 3 was not processed"
      [ refused ]
      !errors3;
    Alcotest.(check bool)
      "The pending flush is called with `Closed"
      true
      (!flushed = Some `Closed);
    report_write_result t (`Ok lenv);
    writer_yielded t

  (* A stream fails on GOAWAY with response bytes not read yet: they go back
   * to the connection's flow-control window. *)
  let test_goaway_error_unread_response_body () =
    let t = create_and_handle_preface ~error_handler:ignore () in
    let errors1 = ref [] in
    let _body1, responses1 = post t errors1 in
    let _ = written_frames t in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    read_response_body t ~flags:Flags.default_flags "unread";
    Alcotest.(check int) "Stream 1's response" 1 (List.length !responses1);
    read_frames t [ goaway_frame 1l Error_code.InternalError ];
    Alcotest.(check (list error_testable))
      "Stream 1 fails with the error code"
      [ `Protocol_error (Error_code.InternalError, "") ]
      !errors1;
    let eof = ref false in
    (match !responses1 with
    | [ (_, body) ] ->
      Body.Reader.schedule_read
        body
        ~on_eof:(fun () -> eof := true)
        ~on_read:(fun _ ~off:_ ~len:_ -> Alcotest.fail "Expected no data")
    | _ -> assert false);
    Alcotest.(check bool) "The response body is at EOF" true !eof;
    check_frames
      "GOAWAY, then the unread bytes go back to the connection's window"
      [ goaway_frame_written 0l Error_code.InternalError
      ; window_update_frame 6
      ]
      t

  let test_reading_response_body () =
    let t = create_and_handle_preface () in
    let request =
      Request.create
        ~scheme:"http"
        ~headers:(Headers.of_list [ "content-length", "5" ])
        `GET
        "/"
    in
    let body_read_called = ref false in
    let body_eof_called = ref false in
    let response_handler _response response_body =
      Body.Reader.schedule_read
        response_body
        ~on_eof:ignore
        ~on_read:(fun _bs ~off:_ ~len:_ ->
          body_read_called := true;
          Alcotest.(check bool)
            "Response body isn't closed (yet) when reading"
            false
            (Body.Reader.is_closed response_body);
          Body.Reader.schedule_read
            ~on_read:(fun _ ~off:_ ~len:_ ->
              Body.Reader.schedule_read
                ~on_read:(fun _ ~off:_ ~len:_ -> ())
                ~on_eof:(fun () -> body_eof_called := true)
                response_body)
            ~on_eof:ignore
            response_body)
    in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let _, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    writer_yielded t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK ~headers:(Headers.of_list [ "content-length", "6" ]));
    read_response_body t "foo" ~flags:Flags.(default_flags);
    read_response_body t "bar";
    Alcotest.(check bool)
      "Response body read handler called"
      true
      !body_read_called;
    Alcotest.(check bool)
      "Response body EOF handler called"
      true
      !body_eof_called

  (* Sends a GET request and reads the response's HEADERS; the response body
     comes back, with no read scheduled. *)
  let response_body_of_get ?(error_handler = default_error_handler) t =
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_body = ref None in
    let response_handler _response body = response_body := Some body in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler
        ~response_handler
    in
    Body.Writer.close request_body;
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    Option.get !response_body

  (* The bytes of a DATA frame of stream 1 with payload [s]. *)
  let data_frame_wire ?(flags = Flags.default_flags) ?padding s =
    let writer = Writer.create 4096 in
    let frame_info = Writer.make_frame_info ~flags ?padding 1l in
    Writer.write_data writer frame_info s;
    Faraday.serialize_to_string (Writer.faraday writer)

  (* Reads [wire] whole, from a buffer of its own, which is returned. *)
  let read_wire t wire =
    let len = String.length wire in
    let buffer = bs_of_string wire in
    Alcotest.(check int) "Read the entire input" len (read t buffer ~off:0 ~len);
    buffer

  (* What the runtime does to its buffer once [read] has returned. *)
  let scribble buffer =
    for i = 0 to Bigstringaf.length buffer - 1 do
      Bigstringaf.set buffer i 'X'
    done

  let test_kept_response_body_chunk () =
    let t = create_and_handle_preface () in
    let body = response_body_of_get t in
    let kept = ref None in
    Body.Reader.schedule_read body ~on_eof:ignore ~on_read:(fun bs ~off ~len ->
      kept := Some (bs, off, len));
    read_response_body t "foo" ~flags:Flags.default_flags;
    (* The application keeps the chunk and reads again later, after more of the
       body has come. *)
    read_response_body t "bar";
    let bs, off, len = Option.get !kept in
    Alcotest.(check string)
      "The chunk kept is intact"
      "foo"
      (Bigstringaf.substring bs ~off ~len);
    let second = ref "" in
    Body.Reader.schedule_read body ~on_eof:ignore ~on_read:(fun bs ~off ~len ->
      second := Bigstringaf.substring bs ~off ~len);
    Alcotest.(check string) "Second chunk" "bar" !second

  let test_padded_data_split schedule_read () =
    let t = create_and_handle_preface () in
    let body = response_body_of_get t in
    let chunks = ref [] in
    let rec on_read bs ~off ~len =
      chunks := Bigstringaf.substring bs ~off ~len :: !chunks;
      schedule_read body ~on_eof:ignore ~on_read
    in
    schedule_read body ~on_eof:ignore ~on_read;
    let padding = Bigstringaf.of_string ~off:0 ~len:8 "PPPPPPPP" in
    let wire =
      data_frame_wire
        ~flags:Flags.(default_flags |> set_end_stream)
        ~padding
        "foo"
    in
    let wire_len = String.length wire in
    (* The first read has the payload but not all of the padding: at most the
       frame header is consumed. The runtime then hands the rest over again, in
       another buffer, and reuses the first one. *)
    let first = bs_of_string (String.sub wire 0 (wire_len - 2)) in
    let consumed = read t first ~off:0 ~len:(wire_len - 2) in
    Alcotest.(check bool) "The payload is not consumed" true (consumed <= 9);
    scribble first;
    let rest = wire_len - consumed in
    let read_rest = read t (bs_of_string wire) ~off:consumed ~len:rest in
    Alcotest.(check int) "The rest of the frame is read" rest read_rest;
    Alcotest.(check (list string)) "Body" [ "foo" ] (List.rev !chunks)

  let test_read_in_place () =
    let t = create_and_handle_preface () in
    let body = response_body_of_get t in
    let chunks = ref [] in
    Body.Reader.schedule_read_in_place
      body
      ~on_eof:ignore
      ~on_read:(fun bs ~off ~len ->
        chunks := (bs, off, Bigstringaf.substring bs ~off ~len) :: !chunks);
    let input = read_wire t (data_frame_wire "foo") in
    match !chunks with
    | [ (bs, off, s) ] ->
      Alcotest.(check bool) "The chunk is in the input" true (bs == input);
      Alcotest.(check int) "After the frame header" 9 off;
      Alcotest.(check string) "Chunk" "foo" s
    | _ -> Alcotest.fail "Expected one chunk"

  let test_read_in_place_after_data () =
    let t = create_and_handle_preface () in
    let body = response_body_of_get t in
    let input = read_wire t (data_frame_wire "foo") in
    (* No read was scheduled: the runtime's buffer can be reused. *)
    scribble input;
    let chunk = ref "" in
    Body.Reader.schedule_read_in_place
      body
      ~on_eof:ignore
      ~on_read:(fun bs ~off ~len ->
        Alcotest.(check bool) "A copy" false (bs == input);
        chunk := Bigstringaf.substring bs ~off ~len);
    Alcotest.(check string) "Chunk" "foo" !chunk

  (* Two DATA frames in one read: the second one waits, as a copy, unless
     [on_read] reads again. *)
  let test_read_in_place_two_frames ~again () =
    let t = create_and_handle_preface () in
    let body = response_body_of_get t in
    let chunks = ref [] in
    let rec on_read bs ~off ~len =
      chunks := (bs, Bigstringaf.substring bs ~off ~len) :: !chunks;
      if again
      then Body.Reader.schedule_read_in_place body ~on_eof:ignore ~on_read
    in
    Body.Reader.schedule_read_in_place body ~on_eof:ignore ~on_read;
    let input = read_wire t (data_frame_wire "foo" ^ data_frame_wire "bar") in
    scribble input;
    if not again
    then Body.Reader.schedule_read_in_place body ~on_eof:ignore ~on_read;
    let chunks = List.rev !chunks in
    Alcotest.(check (list string))
      "Chunks"
      [ "foo"; "bar" ]
      (List.map (fun (_, s) -> s) chunks);
    Alcotest.(check (list bool))
      "Chunks in the input"
      [ true; again ]
      (List.map (fun (bs, _) -> bs == input) chunks)

  (* The body's end, in the same read as its last bytes: with END_STREAM on the
     DATA frame, or with trailers. *)
  let test_read_in_place_end ~trailers () =
    let t = create_and_handle_preface () in
    let body = response_body_of_get t in
    let events = ref [] in
    let rec on_read bs ~off ~len =
      events := Bigstringaf.substring bs ~off ~len :: !events;
      Body.Reader.schedule_read_in_place body ~on_read ~on_eof:(fun () ->
        events := "eof" :: !events)
    in
    Body.Reader.schedule_read_in_place body ~on_eof:ignore ~on_read;
    let wire =
      if trailers
      then (
        let writer = Writer.create 4096 in
        let frame_info =
          Writer.make_frame_info
            ~flags:Flags.(default_flags |> set_end_stream |> set_end_header)
            1l
        in
        Writer.write_response_trailers
          writer
          (Hpack.Encoder.create 4096)
          frame_info
          (Headers.of_list [ "grpc-status", "0" ]);
        data_frame_wire "foo"
        ^ Faraday.serialize_to_string (Writer.faraday writer))
      else data_frame_wire ~flags:Flags.(default_flags |> set_end_stream) "foo"
    in
    ignore (read_wire t wire : Bigstringaf.t);
    Alcotest.(check (list string)) "Events" [ "foo"; "eof" ] (List.rev !events)

  (* The window updates do not depend on how the body is read. *)
  let test_read_in_place_window_updates () =
    let window_updates schedule_read =
      (* A window small enough that the four frames below get credit back, if
         the credit is held back until it reaches half the window. *)
      let config = { Config.default with initial_window_size = 65535l } in
      let t = create_and_handle_preface ~config () in
      let body = response_body_of_get t in
      let rec on_read _ ~off:_ ~len:_ =
        schedule_read body ~on_eof:ignore ~on_read
      in
      schedule_read body ~on_eof:ignore ~on_read;
      let padding = Bigstringaf.of_string ~off:0 ~len:4 "PPPP" in
      List.concat_map
        (fun _ ->
           ignore
             (read_wire t (data_frame_wire ~padding (String.make 16000 'a'))
              : Bigstringaf.t);
           match next_write_operation t with
           | `Write iovecs ->
             report_write_result t (`Ok (IOVec.lengthv iovecs));
             List.map
               (fun { Frame.frame_header; frame_payload } ->
                  match frame_payload with
                  | Frame.WindowUpdate n -> frame_header.stream_id, n
                  | _ -> Alcotest.fail "Expected WINDOW_UPDATE frames only")
               (parse_frames (Write_operation.iovecs_to_string iovecs))
           | `Yield -> []
           | `Close _ -> Alcotest.fail "Expected the writer to go on")
        [ 1; 2; 3; 4 ]
    in
    let expected = window_updates Body.Reader.schedule_read in
    Alcotest.(check bool) "Some WINDOW_UPDATE frames" true (expected <> []);
    Alcotest.(check (list (pair int32 int32)))
      "Same WINDOW_UPDATE frames"
      expected
      (window_updates Body.Reader.schedule_read_in_place)

  (* The application closes the body from [on_read]: the rest of it is
     dropped. *)
  let test_read_in_place_close () =
    let t = create_and_handle_preface () in
    let body = response_body_of_get t in
    let chunks = ref [] in
    Body.Reader.schedule_read_in_place
      body
      ~on_eof:ignore
      ~on_read:(fun bs ~off ~len ->
        chunks := Bigstringaf.substring bs ~off ~len :: !chunks;
        Body.Reader.close body);
    ignore
      (read_wire t (data_frame_wire "foo" ^ data_frame_wire "bar")
       : Bigstringaf.t);
    Alcotest.(check (list string)) "Chunks" [ "foo" ] !chunks;
    Alcotest.(check bool) "Body closed" true (Body.Reader.is_closed body)

  (* [on_read] raises: the stream fails, the connection goes on. *)
  let test_read_in_place_raises () =
    let t = create_and_handle_preface () in
    let error = ref None in
    let error_handler e = error := Some e in
    let body = response_body_of_get ~error_handler t in
    Body.Reader.schedule_read_in_place
      body
      ~on_eof:ignore
      ~on_read:(fun _ ~off:_ ~len:_ -> failwith "on_read");
    ignore (read_wire t (data_frame_wire "foo") : Bigstringaf.t);
    (match !error with
    | Some (`Exn (Failure _)) -> ()
    | _ -> Alcotest.fail "Expected the error handler to get the exception");
    let frames, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    Alcotest.(check bool)
      "The stream is reset"
      true
      (List.exists
         (fun { Frame.frame_payload; _ } ->
            match frame_payload with
            | Frame.RSTStream Error_code.InternalError -> true
            | _ -> false)
         frames);
    ready_to_read t

  let test_flow_control () =
    (* Windows small enough that the bytes read reach the threshold of the
     * WINDOW_UPDATE frames, half of each window. *)
    let config =
      { Config.default with
        initial_window_size = 6l
      ; initial_connection_window_size = Some 6l
      }
    in
    let t = create_and_handle_preface ~config () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let body_read_called = ref false in
    let response_handler _response response_body =
      Body.Reader.schedule_read
        response_body
        ~on_eof:ignore
        ~on_read:(fun _bs ~off:_ ~len:_ -> body_read_called := true)
    in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK ~headers:(Headers.of_list [ "content-length", "3" ]));
    read_response_body t "foo";
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check (list int))
      "Only writes are WINDOW_UPDATE frames"
      (List.map
         Frame.FrameType.serialize
         Frame.FrameType.[ WindowUpdate; WindowUpdate ])
      (List.map
         (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
            Frame.FrameType.serialize frame_type)
         frames);
    report_write_result t (`Ok lenv);
    Alcotest.(check bool) "Response handler called" true !body_read_called

  let test_flow_control_can_send_empty_data_frame () =
    let t =
      create_and_handle_preface ~settings:Settings.[ InitialWindowSize 5l ] ()
    in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_handler _response _response_body = () in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.write_string request_body "hello";
    flush_request t;
    Body.Writer.flush request_body (function
      | `Closed -> assert false
      | `Written -> Body.Writer.close request_body);
    let frames, _lenv = flush_pending_writes t in
    Alcotest.(check (list int))
      "Writes empty DATA frame"
      (List.map Frame.FrameType.serialize Frame.FrameType.[ Data ])
      (List.map
         (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
            Frame.FrameType.serialize frame_type)
         frames)

  (* A request body larger than the stream's flow-control window, closed right
   * after it is written: END_STREAM waits for the rest of the body. *)
  let test_flow_control_body_closed_with_bytes_pending () =
    let t =
      create_and_handle_preface ~settings:Settings.[ InitialWindowSize 5l ] ()
    in
    let request = Request.create ~scheme:"http" `POST "/" in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ -> ())
    in
    flush_request t;
    Body.Writer.write_string request_body "helloworld";
    Body.Writer.close request_body;
    check_frames "The first 5 bytes, no END_STREAM" [ data_frame "hello" ] t;
    writer_yielded t;
    read_frames
      t
      [ { Frame.frame_header =
            { payload_length = 0
            ; stream_id = 1l
            ; flags = Flags.default_flags
            ; frame_type = WindowUpdate
            }
        ; frame_payload = Frame.WindowUpdate 5l
        }
      ];
    check_frames "The next 5 bytes" [ data_frame "world" ] t;
    check_frames "END_STREAM" [ data_frame ~end_stream:true "" ] t;
    writer_yielded t

  let test_dont_flush_headers_immediately () =
    let t =
      create_and_handle_preface ~settings:Settings.[ InitialWindowSize 5l ] ()
    in
    let request =
      Request.create
        ~scheme:"http"
        `GET
        "/"
        ~headers:Headers.(of_list [ "content-length", "5" ])
    in
    let response_handler _response _response_body = () in
    let request_body =
      Client_connection.request
        ~flush_headers_immediately:false
        t
        request
        ~error_handler:default_error_handler
        ~response_handler
    in
    (* Writer yields when `~flush_headers_immediately` is false *)
    writer_yielded t;
    (* Write to the body *)
    Body.Writer.write_string request_body "Hello";
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check (list int))
      "Batches headers and data frames together"
      (List.map Frame.FrameType.serialize Frame.FrameType.[ Headers; Data ])
      (List.map
         (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
            Frame.FrameType.serialize frame_type)
         frames);
    report_write_result t (`Ok lenv);
    Body.Writer.close request_body;
    let frames, _lenv = flush_pending_writes t in
    Alcotest.(check (list int))
      "Writes empty DATA frame"
      (List.map Frame.FrameType.serialize Frame.FrameType.[ Data ])
      (List.map
         (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
            Frame.FrameType.serialize frame_type)
         frames)

  let test_fragmented_request_body_chunking () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let response_handler _response _response_body = () in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    (* Flush request HEADERS first so subsequent writes only contain DATA frames
       from the body. *)
    flush_request t;

    let expected = Buffer.create 0x10000 in
    for i = 0 to 2999 do
      let len = (i mod 17) + 1 in
      let c = Char.chr (97 + (i mod 26)) in
      let fragment = String.make len c in
      Body.Writer.write_string request_body fragment;
      Buffer.add_string expected fragment
    done;
    Body.Writer.close request_body;

    let frames, lenv = flush_pending_writes t in
    let data_frames =
      List.filter_map
        (fun Frame.{ frame_payload; _ } ->
           match frame_payload with
           | Frame.Data payload -> Some (payload_view_to_string payload)
           | _ -> None)
        frames
    in
    Alcotest.(check bool)
      "Body is split into multiple DATA frames"
      true
      (List.length data_frames > 1);
    Alcotest.(check string)
      "Concatenated DATA payload matches original fragmented body"
      (Buffer.contents expected)
      (String.concat "" data_frames);
    report_write_result t (`Ok lenv)

  (* The sizes of the DATA frames of a 40000-byte request body. *)
  let request_body_frame_sizes ?settings config =
    let t = create_and_handle_preface ?settings ~config () in
    let request_body =
      Client_connection.request
        t
        (Request.create ~scheme:"http" `POST "/")
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ -> ())
    in
    flush_request t;
    Body.Writer.write_string request_body (String.make 40000 'x');
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    List.filter_map
      (fun Frame.{ frame_payload; _ } ->
         match frame_payload with
         | Frame.Data { len; _ } -> Some len
         | _ -> None)
      frames

  let test_peer_max_frame_size () =
    (* From RFC7540§4.2:
     *   An endpoint MUST send an error code of FRAME_SIZE_ERROR if a frame
     *   exceeds the size defined in SETTINGS_MAX_FRAME_SIZE [...].
     *
     * [read_buffer_size] is the largest frame that the client accepts. The
     * largest frame it may send is the server's SETTINGS_MAX_FRAME_SIZE:
     * 16,384 octets until the server says otherwise. *)
    let config = { Config.default with read_buffer_size = 65536 } in
    let largest sizes = List.fold_left max 0 sizes in
    Alcotest.(check int)
      "The server's SETTINGS don't set it"
      16384
      (largest (request_body_frame_sizes config));
    Alcotest.(check int)
      "The server's SETTINGS set it"
      32768
      (largest
         (request_body_frame_sizes
            ~settings:Settings.[ MaxFrameSize 32768 ]
            config))

  let test_frames_after_connection_error () =
    (* From RFC7540§5.4.1:
     *   A connection error is any error that prevents further processing of
     *   the frame layer or corrupts any connection state.
     *
     * A PING on a stream, a connection error, then the response, in the same
     * read: the response is not processed. *)
    let t = create_and_handle_preface ~error_handler:(fun _ -> ()) () in
    let handler_called = ref false in
    let body =
      Client_connection.request
        t
        (Request.create ~scheme:"http" `GET "/")
        ~flush_headers_immediately:true
        ~error_handler:(fun _ -> ())
        ~response_handler:(fun _ _ -> handler_called := true)
    in
    Body.Writer.close body;
    flush_request t;
    let writer = Writer.create 4096 in
    Writer.write_response_headers
      writer
      (Hpack.Encoder.create 4096)
      (Writer.make_frame_info
         ~flags:Flags.(default_flags |> set_end_stream |> set_end_header)
         1l)
      (Response.create `OK);
    let wire =
      "\x00\x00\x08\x06\x00\x00\x00\x00\x01"
      ^ String.make 8 'p'
      ^ Faraday.serialize_to_string (Writer.faraday writer)
    in
    ignore (read t (bs_of_string wire) ~off:0 ~len:(String.length wire) : int);
    Alcotest.(check bool)
      "No response after the connection error"
      false
      !handler_called

  let test_frame_cut_after_connection_error () =
    (* A PING on a stream, a connection error, then a frame cut short by the
     * end of the input, all read at once: the frame that failed to parse
     * after the connection error is not reported, and the reader closes. *)
    let t = create_and_handle_preface ~error_handler:(fun _ -> ()) () in
    let stream_errors = ref 0 in
    let body =
      Client_connection.request
        t
        (Request.create ~scheme:"http" `GET "/")
        ~flush_headers_immediately:true
        ~error_handler:(fun _ -> incr stream_errors)
        ~response_handler:(fun _ _ -> ())
    in
    Body.Writer.close body;
    flush_request t;
    let wire =
      "\x00\x00\x08\x06\x00\x00\x00\x00\x01"
      ^ String.make 8 'p'
      ^ "\x00\x00\x0a\x00\x00\x00\x00\x00\x01"
      ^ "short"
    in
    let len = String.length wire in
    ignore (read_eof t (bs_of_string wire) ~off:0 ~len : int);
    reader_closed t;
    Alcotest.(check int)
      "The stream fails once, with the connection"
      1
      !stream_errors

  let test_empty_headers_frame () =
    (* An empty HEADERS frame, the header block in a CONTINUATION frame. *)
    let t = create_and_handle_preface ~error_handler:(fun _ -> ()) () in
    let status = ref None in
    let body =
      Client_connection.request
        t
        (Request.create ~scheme:"http" `GET "/")
        ~flush_headers_immediately:true
        ~error_handler:(fun _ -> ())
        ~response_handler:(fun response _ -> status := Some response.status)
    in
    Body.Writer.close body;
    flush_request t;
    let wire =
      "\x00\x00\x00\x01\x01\x00\x00\x00\x01"
      ^ "\x00\x00\x01\x09\x04\x00\x00\x00\x01\x88"
    in
    ignore (read t (bs_of_string wire) ~off:0 ~len:(String.length wire) : int);
    Alcotest.(check bool) "Response handled" true (!status = Some `OK)

  let test_connection_error_fails_streams () =
    (* A response head, then a connection error: the request fails, where its
     * body waited for ever. *)
    let t = create_and_handle_preface ~error_handler:(fun _ -> ()) () in
    let request_error = ref None in
    let body =
      Client_connection.request
        t
        (Request.create ~scheme:"http" `GET "/")
        ~flush_headers_immediately:true
        ~error_handler:(fun e -> request_error := Some e)
        ~response_handler:(fun _ body ->
          Body.Reader.schedule_read
            body
            ~on_eof:ignore
            ~on_read:(fun _ ~off:_ ~len:_ -> ()))
    in
    Body.Writer.close body;
    flush_request t;
    let writer = Writer.create 4096 in
    Writer.write_response_headers
      writer
      (Hpack.Encoder.create 4096)
      (Writer.make_frame_info ~flags:Flags.(default_flags |> set_end_header) 1l)
      (Response.create `OK);
    let wire =
      Faraday.serialize_to_string (Writer.faraday writer)
      ^ "\x00\x00\x08\x06\x00\x00\x00\x00\x01"
      ^ String.make 8 'p'
    in
    ignore (read t (bs_of_string wire) ~off:0 ~len:(String.length wire) : int);
    Alcotest.(check bool)
      "The request failed"
      true
      (match !request_error with
      | Some (`Protocol_error (Error_code.ProtocolError, _)) -> true
      | _ -> false)

  let test_frames_after_drained_goaway () =
    (* GOAWAY, which refuses the only stream, then a frame in error, in the same
     * read: the connection shuts down without an error, as when the frame comes
     * later. *)
    let connection_error = ref false in
    let t =
      create_and_handle_preface
        ~error_handler:(fun _ -> connection_error := true)
        ()
    in
    let request_error = ref false in
    let body =
      Client_connection.request
        t
        (Request.create ~scheme:"http" `GET "/")
        ~flush_headers_immediately:true
        ~error_handler:(fun _ -> request_error := true)
        ~response_handler:(fun _ _ -> ())
    in
    Body.Writer.close body;
    flush_request t;
    let wire =
      "\x00\x00\x08\x07\x00\x00\x00\x00\x00"
      ^ String.make 8 '\x00'
      ^ "\x00\x00\x00\x00\x00\x00\x00\x00\x00"
    in
    ignore (read t (bs_of_string wire) ~off:0 ~len:(String.length wire) : int);
    Alcotest.(check bool) "The request is refused" true !request_error;
    Alcotest.(check bool) "No connection error" false !connection_error

  let test_stream_error_drains_after_goaway () =
    (* GOAWAY, which lets the only stream go on, then a PRIORITY frame on it
     * larger than the maximum frame size, of which only a few bytes come,
     * all in one read, then the end of the connection. The stream error
     * ends the last stream; the end of the connection, and the frame it cuts
     * short, are then no connection error, as when the bytes come one at a
     * time and our GOAWAY is written in between. *)
    let connection_error = ref false in
    let t =
      create_and_handle_preface
        ~error_handler:(fun _ -> connection_error := true)
        ()
    in
    let request_error = ref false in
    let body =
      Client_connection.request
        t
        (Request.create ~scheme:"http" `GET "/")
        ~flush_headers_immediately:true
        ~error_handler:(fun _ -> request_error := true)
        ~response_handler:(fun _ _ -> ())
    in
    Body.Writer.close body;
    flush_request t;
    let wire =
      "\x00\x00\x08\x07\x00\x00\x00\x00\x00"
      ^ "\x00\x00\x00\x01\x00\x00\x00\x00"
      ^ "\x04\x01\x00\x02\x00\x00\x00\x00\x01"
      ^ String.make 40 '\x00'
    in
    ignore (read t (bs_of_string wire) ~off:0 ~len:(String.length wire) : int);
    Alcotest.(check read_operation)
      "The stream error is reported"
      `Read
      (next_read_operation t);
    ignore (read_eof t Bigstringaf.empty ~off:0 ~len:0 : int);
    Alcotest.(check read_operation)
      "The connection shuts down"
      `Close
      (next_read_operation t);
    Alcotest.(check bool) "The request fails" true !request_error;
    Alcotest.(check bool) "No connection error" false !connection_error

  let test_header_buffer_sharing () =
    let t = create_and_handle_preface () in
    let request1 =
      Request.create
        ~scheme:"http"
        `GET
        "/"
        ~headers:
          Headers.(
            of_list
              [ "headerA", "valueA"; "headerB", "valueB"; "headerC", "valueC" ])
    in
    let request2 =
      Request.create
        ~scheme:"http"
        `GET
        "/"
        ~headers:
          Headers.(
            of_list
              [ "headerD", "valueD"; "headerE", "valueE"; "headerF", "valueF" ])
    in
    let response_handler _response _response_body = assert false in
    let do_request req =
      Client_connection.request
        ~flush_headers_immediately:false
        t
        req
        ~error_handler:default_error_handler
        ~response_handler
    in
    let req1_body = do_request request1 in
    let req2_body = do_request request2 in
    (* Writer yields when `~flush_headers_immediately` is false *)
    writer_yielded t;
    (* Write to the body *)
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check (list int))
      "Batches both header frames together"
      (List.map Frame.FrameType.serialize Frame.FrameType.[ Headers; Headers ])
      (List.map
         (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
            Frame.FrameType.serialize frame_type)
         frames);

    let[@ocaml.warning "-8"] [ headers1; headers2 ] = frames in
    (match headers1.frame_payload, headers2.frame_payload with
    | Headers (_, block1), Headers (_, block2) ->
      let headers1 = decode_headers t.hpack_decoder block1 in
      let headers2 = decode_headers t.hpack_decoder block2 in
      let headers_testable = Alcotest.of_pp Headers.pp_hum in
      Alcotest.(check headers_testable)
        "Headers block 1 matches"
        (Headers.of_list
           [ ":method", "GET"
           ; ":path", "/"
           ; ":scheme", "http"
           ; "headerA", "valueA"
           ; "headerB", "valueB"
           ; "headerC", "valueC"
           ])
        headers1;

      Alcotest.(check headers_testable)
        "Headers block 2 matches"
        (Headers.of_list
           [ ":method", "GET"
           ; ":path", "/"
           ; ":scheme", "http"
           ; "headerD", "valueD"
           ; "headerE", "valueE"
           ; "headerF", "valueF"
           ])
        headers2
    | _ -> Alcotest.fail "expected both frame payloads to be header blocks");

    Body.Writer.close req1_body;
    Body.Writer.close req2_body;
    report_write_result t (`Ok lenv);
    let frames, _lenv = flush_pending_writes t in
    Alcotest.(check (list int))
      "Writes empty DATA frames for the two requests"
      (List.map Frame.FrameType.serialize Frame.FrameType.[ Data; Data ])
      (List.map
         (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
            Frame.FrameType.serialize frame_type)
         frames)

  let test_request_body_rst_stream_no_double_error () =
    let t = create_and_handle_preface () in
    let request =
      Request.create
        ~scheme:"http"
        ~headers:(Headers.of_list [ "content-length", "5" ])
        `GET
        "/"
    in
    let handler_called = ref false in
    let response_handler _response _response_body = handler_called := true in
    let error_handler_called = ref false in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun _ -> error_handler_called := true)
        ~response_handler
    in
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK ~headers:(Headers.of_list [ "content-length", "6" ]));
    read_response_body t "foo";
    let rst_stream =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = RSTStream
          }
      ; frame_payload = Frame.RSTStream Error_code.ProtocolError
      }
    in
    read_frames t [ rst_stream ];
    (* Read DATA frame after an RST_STREAM, not allowed by the protocol. We
     * shouldn't crash if we're already handling the RST_STREAM error. *)
    read_response_body t "foo";
    Alcotest.(check bool) "Response handler called" true !handler_called;
    Alcotest.(check bool)
      "error handler called called"
      true
      !error_handler_called;
    (* Send the rest of the request body. *)
    Body.Writer.write_string request_body "hello";
    Body.Writer.close request_body

  let connection_inflow t =
    let (Scheduler.Connection { inflow; _ }) = t.streams in
    inflow

  let headers_frame ?(stream_id = 1l) ?(end_stream = false) ~end_header block =
    let flags = Flags.default_flags in
    let flags = if end_stream then Flags.set_end_stream flags else flags in
    let flags = if end_header then Flags.set_end_header flags else flags in
    { Frame.frame_header =
        { payload_length = 0; stream_id; flags; frame_type = Headers }
    ; frame_payload = Frame.Headers (Priority.default_priority, block)
    }

  let continuation_frame ?(stream_id = 1l) block =
    { Frame.frame_header =
        { payload_length = 0
        ; stream_id
        ; flags = Flags.(set_end_header default_flags)
        ; frame_type = Continuation
        }
    ; frame_payload = Frame.Continuation block
    }

  (* Requests on streams 1 and 3. The client resets stream 1, as the server's
   * response on it has no `:status`. Then the server's frames that were in
   * flight for stream 1 arrive. *)
  let with_stream_1_reset ?push_handler ?(cleanup = false) f =
    let t = create_and_handle_preface ?push_handler () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let errors = ref [] in
    let _body1 =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun e -> errors := e :: !errors)
        ~response_handler:(fun _ _ -> Alcotest.fail "Unexpected response")
    in
    let responses = ref [] in
    let _body3 =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun response body ->
          responses := (response, body) :: !responses)
    in
    Alcotest.(check int)
      "HEADERS for both requests"
      2
      (List.length (written_frames t));
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_frames
      t
      [ headers_frame
          ~end_header:true
          (encode_headers hpack_encoder (Headers.of_list [ "x-no", "status" ]))
      ];
    Alcotest.(check bool)
      "Stream 1's error handler is called"
      true
      (match !errors with [ `Malformed_response _ ] -> true | _ -> false);
    check_frames
      "RST_STREAM on stream 1"
      [ rst_stream_frame Error_code.ProtocolError ]
      t;
    writer_yielded t;
    if cleanup
    then (
      for _ = 1 to Stream.initial_ttl + 1 do
        ready_to_read t
      done;
      Alcotest.(check bool)
        "Stream 1 is no longer tracked"
        true
        (Scheduler.find t.streams 1l = None));
    f t hpack_encoder;
    (* The response on stream 3 uses entries of the dynamic table that the
     * server added while encoding the frames for stream 1. *)
    let response_headers = Headers.of_list [ "x-late", "header" ] in
    read_response
      t
      hpack_encoder
      ~stream_id:3l
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create ~headers:response_headers `OK);
    ready_to_read t;
    match !responses with
    | [ (response, _body) ] ->
      Alcotest.(check (list (pair string string)))
        "Stream 3's response headers are decoded right"
        [ ":status", "200"; "x-late", "header" ]
        (Headers.to_list response.Response.headers)
    | _ -> Alcotest.fail "Expected a response on stream 3"

  let test_late_frames_after_reset ~cleanup () =
    with_stream_1_reset ~cleanup (fun t hpack_encoder ->
      let inflow = connection_inflow t in
      read_response_body t ~flags:Flags.default_flags "late";
      ready_to_read t;
      check_frames
        "The bytes of the DATA frame go back to the connection's window"
        [ window_update_frame 4 ]
        t;
      Alcotest.(check int32)
        "The connection's window is what it was"
        inflow
        (connection_inflow t);
      (* In this order: the encoder's dynamic table changes. *)
      let block1 =
        encode_headers hpack_encoder (Headers.of_list [ "x-late", "header" ])
      in
      let block2 =
        encode_headers hpack_encoder (Headers.of_list [ "x-other", "header" ])
      in
      read_frames
        t
        [ headers_frame ~end_stream:true ~end_header:false block1
        ; continuation_frame block2
        ];
      ready_to_read t;
      writer_yielded t)

  let test_headers_after_reset_by_server () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let errors = ref [] in
    let _body1 =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun e -> errors := e :: !errors)
        ~response_handler:(fun _ _ -> Alcotest.fail "Unexpected response")
    in
    let response = ref None in
    let _body3 =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun r _ -> response := Some r)
    in
    let _ = written_frames t in
    read_frames
      t
      [ { Frame.frame_header =
            { payload_length = 0
            ; stream_id = 1l
            ; flags = Flags.default_flags
            ; frame_type = RSTStream
            }
        ; frame_payload = Frame.RSTStream Error_code.InternalError
        }
      ];
    Alcotest.(check int)
      "Stream 1's error handler is called"
      1
      (List.length !errors);
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_frames
      t
      [ headers_frame
          ~end_header:true
          (encode_headers
             hpack_encoder
             (Headers.of_list [ ":status", "200"; "x-late", "header" ]))
      ];
    ready_to_read t;
    read_response
      t
      hpack_encoder
      ~stream_id:3l
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create ~headers:(Headers.of_list [ "x-late", "header" ]) `OK);
    ready_to_read t;
    Alcotest.(check (option (list (pair string string))))
      "Stream 3's response headers are decoded right"
      (Some [ ":status", "200"; "x-late", "header" ])
      (Option.map (fun r -> Headers.to_list r.Response.headers) !response)

  (* Trailers without END_STREAM make the response on stream 1 malformed. Their
   * block, in a HEADERS frame and a CONTINUATION frame, is decoded all the
   * same: the headers of stream 3's response, which the encoder gives as
   * entries of its dynamic table, decode right. *)
  let test_trailers_without_end_stream_decoded () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let errors = ref [] in
    let _body1 =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun e -> errors := e :: !errors)
        ~response_handler:(fun _ _ -> ())
    in
    let response = ref None in
    let _body3 =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun r _ -> response := Some r)
    in
    let _ = written_frames t in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_frames
      t
      [ headers_frame
          ~end_header:true
          (encode_headers hpack_encoder (Headers.of_list [ ":status", "200" ]))
      ];
    let block1 =
      encode_headers hpack_encoder (Headers.of_list [ "x-trailer", "one" ])
    in
    let block2 =
      encode_headers hpack_encoder (Headers.of_list [ "x-other", "two" ])
    in
    read_frames
      t
      [ headers_frame ~end_header:false block1; continuation_frame block2 ];
    Alcotest.(check int)
      "Stream 1's error handler is called"
      1
      (List.length !errors);
    read_frames
      t
      [ headers_frame
          ~stream_id:3l
          ~end_stream:true
          ~end_header:true
          (encode_headers
             hpack_encoder
             (Headers.of_list
                [ ":status", "200"; "x-trailer", "one"; "x-other", "two" ]))
      ];
    Alcotest.(check (option (list (pair string string))))
      "Stream 3's response headers are decoded right"
      (Some [ ":status", "200"; "x-trailer", "one"; "x-other", "two" ])
      (Option.map (fun r -> Headers.to_list r.Response.headers) !response)

  let test_push_promise_after_reset ~cleanup () =
    let push_handler _ = Alcotest.fail "Unexpected push" in
    with_stream_1_reset ~push_handler ~cleanup (fun t hpack_encoder ->
      let request =
        Request.create
          ~scheme:"http"
          `GET
          "/pushed"
          ~headers:
            (Headers.of_list [ ":authority", "foo.com"; "x-late", "header" ])
      in
      let writer = Writer.create 4096 in
      Writer.write_push_promise
        writer
        hpack_encoder
        (Writer.make_frame_info ~flags:Flags.(set_end_header default_flags) 1l)
        ~promised_id:2l
        request;
      let wire = Faraday.serialize_to_bigstring (Writer.faraday writer) in
      let len = Bigstringaf.length wire in
      Alcotest.(check int)
        "Read the PUSH_PROMISE frame"
        len
        (read t wire ~off:0 ~len);
      ready_to_read t;
      check_frames
        "The promised stream is reset"
        [ rst_stream_frame ~stream_id:2l Error_code.Cancel ]
        t;
      read_response_body t ~stream_id:2l ~flags:Flags.default_flags "pushed";
      ready_to_read t;
      check_frames
        "The bytes of a DATA frame on the promised stream go back to the \
         connection's window"
        [ window_update_frame 6 ]
        t)

  (* Requests on streams 1 and 3. Stream 1 gets its whole response and is
   * closed; then the server sends more frames for it. The outcome must be the
   * same whether the closed stream is still tracked or not. *)
  let with_stream_1_finished ?push_handler ~cleanup f =
    let t = create_and_handle_preface ?push_handler () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let body1_ended = ref false in
    let body1 =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun _ ->
          Alcotest.fail "Stream 1's error handler called after its response")
        ~response_handler:(fun _ body ->
          Body.Reader.schedule_read
            body
            ~on_eof:(fun () -> body1_ended := true)
            ~on_read:(fun _ ~off:_ ~len:_ -> ()))
    in
    Body.Writer.close body1;
    let responses = ref [] in
    let _body3 =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun response body ->
          responses := (response, body) :: !responses)
    in
    let _ = written_frames t in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `OK);
    Alcotest.(check bool) "Stream 1's response ended" true !body1_ended;
    Alcotest.(check bool)
      "Stream 1 is closed"
      true
      (match Scheduler.find t.streams 1l with
      | Some { Stream.state = Closed { reason = Finished; _ }; _ } -> true
      | _ -> false);
    if cleanup
    then (
      for _ = 1 to Stream.initial_ttl + 1 do
        ready_to_read t
      done;
      Alcotest.(check bool)
        "Stream 1 is no longer tracked"
        true
        (Scheduler.find t.streams 1l = None));
    f t hpack_encoder;
    let response_headers = Headers.of_list [ "x-late", "header" ] in
    read_response
      t
      hpack_encoder
      ~stream_id:3l
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create ~headers:response_headers `OK);
    ready_to_read t;
    match !responses with
    | [ (response, _body) ] ->
      Alcotest.(check (list (pair string string)))
        "Stream 3's response headers are decoded right"
        [ ":status", "200"; "x-late", "header" ]
        (Headers.to_list response.Response.headers)
    | _ -> Alcotest.fail "Expected a response on stream 3"

  let test_late_frames_after_end ~cleanup () =
    with_stream_1_finished ~cleanup (fun t hpack_encoder ->
      read_response_body t ~flags:Flags.default_flags "late";
      ready_to_read t;
      check_frames
        "The bytes of the DATA frame go back to the connection's window"
        [ window_update_frame 4 ]
        t;
      let block1 =
        encode_headers hpack_encoder (Headers.of_list [ "x-late", "header" ])
      in
      let block2 =
        encode_headers hpack_encoder (Headers.of_list [ "x-other", "header" ])
      in
      read_frames
        t
        [ headers_frame ~end_stream:true ~end_header:false block1
        ; continuation_frame block2
        ];
      ready_to_read t;
      writer_yielded t)

  let test_push_promise_after_end ~cleanup () =
    let push_handler _ = Alcotest.fail "Unexpected push" in
    with_stream_1_finished ~push_handler ~cleanup (fun t hpack_encoder ->
      let request =
        Request.create
          ~scheme:"http"
          `GET
          "/pushed"
          ~headers:
            (Headers.of_list [ ":authority", "foo.com"; "x-late", "header" ])
      in
      let writer = Writer.create 4096 in
      Writer.write_push_promise
        writer
        hpack_encoder
        (Writer.make_frame_info ~flags:Flags.(set_end_header default_flags) 1l)
        ~promised_id:2l
        request;
      let wire = Faraday.serialize_to_bigstring (Writer.faraday writer) in
      let len = Bigstringaf.length wire in
      Alcotest.(check int)
        "Read the PUSH_PROMISE frame"
        len
        (read t wire ~off:0 ~len);
      ready_to_read t;
      check_frames
        "The promised stream is reset"
        [ rst_stream_frame ~stream_id:2l Error_code.Cancel ]
        t)

  (* The response body is reset after some of it arrived: reading it gives
   * the bytes back to the connection's window, not to the stream's. *)
  let test_read_after_reset () =
    (* A connection window small enough that the bytes read reach the
     * threshold of its WINDOW_UPDATE frames, half the window. *)
    let config =
      { Config.default with initial_connection_window_size = Some 4l }
    in
    let t = create_and_handle_preface ~config () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let errors = ref [] in
    let response_body = ref None in
    let _body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:(fun e -> errors := e :: !errors)
        ~response_handler:(fun _ body -> response_body := Some body)
    in
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create ~headers:(Headers.of_list [ "content-length", "4" ]) `OK);
    read_response_body t ~flags:Flags.default_flags "ab";
    read_response_body t ~flags:Flags.default_flags "cdefg";
    Alcotest.(check bool)
      "The error handler is called"
      true
      (match !errors with
      | [ `Invalid_response_body_length _ ] -> true
      | _ -> false);
    check_frames
      "RST_STREAM"
      [ window_update_frame 5; rst_stream_frame Error_code.ProtocolError ]
      t;
    let data = Buffer.create 4
    and eof = ref false in
    let rec read () =
      Body.Reader.schedule_read
        (opt_exn !response_body)
        ~on_eof:(fun () -> eof := true)
        ~on_read:(fun bs ~off ~len ->
          Buffer.add_string data (Bigstringaf.substring bs ~off ~len);
          read ())
    in
    read ();
    Alcotest.(check string) "The bytes received" "ab" (Buffer.contents data);
    Alcotest.(check bool) "EOF" true !eof;
    check_frames
      "WINDOW_UPDATE on the connection only"
      [ window_update_frame 2 ]
      t;
    writer_yielded t

  let test_schedule_read_with_data_available () =
    let t = create_and_handle_preface () in
    let request =
      Request.create
        ~scheme:"http"
        ~headers:(Headers.of_list [ "content-length", "5" ])
        `GET
        "/"
    in
    let body = ref None in
    let response_handler _response response_body = body := Some response_body in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let _, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    writer_yielded t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK ~headers:(Headers.of_list [ "content-length", "6" ]));
    let body = Option.get !body in
    let schedule_read expected =
      let did_read = ref false in
      Body.Reader.schedule_read
        body
        ~on_read:(fun buf ~off ~len ->
          let actual = Bigstringaf.substring buf ~off ~len in
          Format.eprintf "antonio %S@." actual;
          did_read := true;
          Alcotest.(check string) "Body" expected actual)
        ~on_eof:(fun () -> assert false);
      Alcotest.(check bool) "on_read called" true !did_read
    in
    read_response_body t "foo" ~flags:Flags.(default_flags);
    schedule_read "foo";
    read_response_body t "bar";
    schedule_read "bar";
    let did_eof = ref false in
    Body.Reader.schedule_read
      body
      ~on_read:(fun _ ~off:_ ~len:_ -> Alcotest.fail "Expected eof")
      ~on_eof:(fun () -> did_eof := true);
    Alcotest.(check bool) "on_eof called" true !did_eof

  (* Two requests, on streams 1 and 3; stream 1's error handler must not be
   * called. *)
  let two_requests t =
    let request = Request.create ~scheme:"http" `GET "/" in
    let responses = ref [] in
    let response_handler id response body =
      responses := (id, response, body) :: !responses
    in
    let body1 =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(response_handler 1)
    in
    let body3 =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(response_handler 3)
    in
    Alcotest.(check int)
      "HEADERS for both requests"
      2
      (List.length (written_frames t));
    writer_yielded t;
    body1, body3, responses

  let read_all body =
    let data = Buffer.create 16
    and eof = ref false in
    let rec read () =
      Body.Reader.schedule_read
        body
        ~on_eof:(fun () -> eof := true)
        ~on_read:(fun bs ~off ~len ->
          Buffer.add_string data (Bigstringaf.substring bs ~off ~len);
          read ())
    in
    read ();
    data, eof

  (* A response on stream 3, after the server sent frames for stream 1 that
   * the client discarded: its headers use the encoder's dynamic table, filled
   * by the discarded HEADERS frame. *)
  let check_stream_3_after_discarded_frames t hpack_encoder responses =
    let response_headers = Headers.of_list [ "x-late", "header" ] in
    read_response
      t
      hpack_encoder
      ~stream_id:3l
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create ~headers:response_headers `OK);
    ready_to_read t;
    match !responses with
    | (3, response, body) :: _ ->
      Alcotest.(check (list (pair string string)))
        "Stream 3's response headers are decoded right"
        [ ":status", "200"; "x-late", "header" ]
        (Headers.to_list response.Response.headers);
      let data, eof = read_all body in
      read_response_body t ~stream_id:3l "body of 3";
      Alcotest.(check string)
        "Stream 3's response body"
        "body of 3"
        (Buffer.contents data);
      Alcotest.(check bool) "Stream 3's response body ended" true !eof
    | _ -> Alcotest.fail "Expected a response on stream 3"

  let check_reset_by_us t =
    match Scheduler.find t.streams 1l with
    | Some { Stream.state = Closed { reason = ResetByUs Cancel; _ }; _ } -> ()
    | _ -> Alcotest.fail "Expected stream 1 to be reset by the client"

  let test_cancel_request () =
    let t = create_and_handle_preface () in
    let body1, _body3, responses = two_requests t in
    Body.Writer.write_string body1 "unsent";
    let flushed = ref None in
    Body.Writer.flush body1 (fun r -> flushed := Some r);
    cancel_request t body1;
    Alcotest.(check bool)
      "The pending flush is called with `Closed"
      true
      (!flushed = Some `Closed);
    Alcotest.(check bool)
      "The request body is closed"
      true
      (Body.Writer.is_closed body1);
    check_frames
      "RST_STREAM CANCEL on stream 1, and no DATA"
      [ rst_stream_frame Error_code.Cancel ]
      t;
    writer_yielded t;
    check_reset_by_us t;
    (* A second call does nothing. *)
    cancel_request t body1;
    writer_yielded t;
    (* The server sent a response before it got the RST_STREAM frame. *)
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create ~headers:(Headers.of_list [ "x-late", "header" ]) `OK);
    ready_to_read t;
    Alcotest.(check int) "No response handler called" 0 (List.length !responses);
    read_response_body t ~flags:Flags.default_flags "late";
    ready_to_read t;
    check_frames
      "The bytes of the DATA frame go back to the connection's window"
      [ window_update_frame 4 ]
      t;
    read_frames
      t
      [ { Frame.frame_header =
            { payload_length = 0
            ; stream_id = 1l
            ; flags = Flags.default_flags
            ; frame_type = RSTStream
            }
        ; frame_payload = Frame.RSTStream Error_code.Cancel
        }
      ];
    ready_to_read t;
    writer_yielded t;
    check_stream_3_after_discarded_frames t hpack_encoder responses

  (* [cancel_request] does nothing with a request body from another
   * connection. *)
  let test_cancel_request_other_connection () =
    let t1 = create_and_handle_preface () in
    let t2 = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let body1 =
      Client_connection.request
        t1
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ -> ())
    in
    flush_request t1;
    let _body2 =
      Client_connection.request
        t2
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ -> ())
    in
    flush_request t2;
    cancel_request t2 body1;
    writer_yielded t2;
    Alcotest.(check bool)
      "The request body is open"
      false
      (Body.Writer.is_closed body1);
    Alcotest.(check bool)
      "The stream of the other connection is open"
      true
      (match Scheduler.find t2.streams 1l with
      | Some { Stream.state = Active _; _ } -> true
      | _ -> false)

  let test_cancel_request_in_continuation () =
    let t = create_and_handle_preface () in
    let body1, _body3, responses = two_requests t in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let block1 =
      encode_headers hpack_encoder Headers.(of_list [ ":status", "200" ])
    in
    let block2 =
      encode_headers hpack_encoder Headers.(of_list [ "x-late", "header" ])
    in
    let headers =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = Headers
          }
      ; frame_payload = Frame.Headers (Priority.default_priority, block1)
      }
    in
    let continuation =
      { Frame.frame_header =
          { headers.frame_header with
            flags = Flags.(default_flags |> set_end_header)
          ; frame_type = Continuation
          }
      ; frame_payload = Frame.Continuation block2
      }
    in
    read_frames t [ headers ];
    cancel_request t body1;
    read_frames t [ continuation ];
    ready_to_read t;
    Alcotest.(check int) "No response handler called" 0 (List.length !responses);
    check_frames
      "RST_STREAM CANCEL on stream 1"
      [ rst_stream_frame Error_code.Cancel ]
      t;
    check_stream_3_after_discarded_frames t hpack_encoder responses

  let test_cancel_request_with_data_in_flight () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ -> assert false)
    in
    flush_request t;
    Body.Writer.write_string body "hello";
    let flushed = ref None in
    Body.Writer.flush body (fun r -> flushed := Some r);
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check (list string))
      "DATA frame being written"
      [ data_frame "hello" ]
      (frame_summary frames);
    cancel_request t body;
    Alcotest.(check bool)
      "The pending flush is called with `Closed"
      true
      (!flushed = Some `Closed);
    report_write_result t (`Ok lenv);
    check_frames
      "RST_STREAM CANCEL on stream 1"
      [ rst_stream_frame Error_code.Cancel ]
      t;
    writer_yielded t

  let test_cancel_request_unread_response_body () =
    let t = create_and_handle_preface () in
    let body1, _body3, responses = two_requests t in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    read_response_body t ~flags:Flags.default_flags "unread";
    let response_body =
      match !responses with
      | [ (1, _, body) ] -> body
      | _ -> Alcotest.fail "Expected a response on stream 1"
    in
    let eof = ref false in
    cancel_request t body1 ~error_code:Error_code.InternalError;
    check_frames
      "The unread bytes go back to the connection's window, then RST_STREAM"
      [ window_update_frame 6; rst_stream_frame Error_code.InternalError ]
      t;
    Body.Reader.schedule_read
      response_body
      ~on_eof:(fun () -> eof := true)
      ~on_read:(fun _ ~off:_ ~len:_ -> Alcotest.fail "Expected no data");
    Alcotest.(check bool) "The response body is closed" true !eof;
    check_stream_3_after_discarded_frames t hpack_encoder responses

  let test_cancel_request_scheduled_read () =
    (* Windows small enough that the bytes read reach the threshold of the
     * WINDOW_UPDATE frames, half of each window. *)
    let config =
      { Config.default with
        initial_window_size = 8l
      ; initial_connection_window_size = Some 8l
      }
    in
    let t = create_and_handle_preface ~config () in
    let body1, _body3, responses = two_requests t in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    let data, eof =
      match !responses with
      | [ (1, _, body) ] -> read_all body
      | _ -> Alcotest.fail "Expected a response on stream 1"
    in
    read_response_body t ~flags:Flags.default_flags "read";
    Alcotest.(check string) "The data was read" "read" (Buffer.contents data);
    check_frames
      "WINDOW_UPDATE frames for the bytes read"
      [ window_update_frame 4; window_update_frame ~stream_id:1l 4 ]
      t;
    cancel_request t body1;
    Alcotest.(check bool) "The scheduled read gets EOF" true !eof;
    check_frames
      "RST_STREAM CANCEL on stream 1"
      [ rst_stream_frame Error_code.Cancel ]
      t

  let test_cancel_request_headers_not_flushed () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:false
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ -> ())
    in
    cancel_request t body;
    check_frames
      "The HEADERS frame goes out, then RST_STREAM"
      [ Printf.sprintf "%d on 1" (Frame.FrameType.serialize Headers)
      ; rst_stream_frame Error_code.Cancel
      ]
      t;
    writer_yielded t

  let test_cancel_request_in_trailers_handler () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let body = ref None in
    let trailers_handler _ = cancel_request t (opt_exn !body) in
    body :=
      Some
        (Client_connection.request
           t
           request
           ~flush_headers_immediately:true
           ~trailers_handler
           ~error_handler:default_error_handler
           ~response_handler:(fun _ _ -> ()));
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    read_trailers t hpack_encoder (Headers.of_list [ "grpc-status", "0" ]);
    ready_to_read t;
    check_reset_by_us t;
    check_frames
      "RST_STREAM CANCEL on stream 1"
      [ rst_stream_frame Error_code.Cancel ]
      t;
    writer_yielded t

  let test_cancel_request_in_response_handler ~end_stream () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let body = ref None in
    let eof = ref false in
    let response_handler _ response_body =
      cancel_request t (opt_exn !body);
      Body.Reader.schedule_read
        response_body
        ~on_eof:(fun () -> eof := true)
        ~on_read:(fun _ ~off:_ ~len:_ -> Alcotest.fail "Expected EOF")
    in
    body :=
      Some
        (Client_connection.request
           t
           request
           ~flush_headers_immediately:true
           ~error_handler:default_error_handler
           ~response_handler);
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:
        (if end_stream
         then Flags.(default_flags |> set_end_stream |> set_end_header)
         else Flags.(default_flags |> set_end_header))
      (Response.create `OK);
    if not end_stream then read_response_body t "late";
    ready_to_read t;
    Alcotest.(check bool) "The response body is at EOF" true !eof;
    check_reset_by_us t;
    check_frames
      "RST_STREAM CANCEL on stream 1"
      (rst_stream_frame Error_code.Cancel
      :: (if end_stream then [] else [ window_update_frame 4 ]))
      t;
    writer_yielded t

  let test_cancel_request_in_read_callback () =
    (* A connection window small enough that the bytes read reach the
     * threshold of its WINDOW_UPDATE frames, half the window. *)
    let config =
      { Config.default with initial_connection_window_size = Some 16l }
    in
    let t = create_and_handle_preface ~config () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let body = ref None in
    let reads = ref [] in
    let response_handler _ response_body =
      Body.Reader.schedule_read
        response_body
        ~on_eof:(fun () -> reads := "eof" :: !reads)
        ~on_read:(fun bs ~off ~len ->
          reads := Bigstringaf.substring bs ~off ~len :: !reads;
          cancel_request t (opt_exn !body))
    in
    body :=
      Some
        (Client_connection.request
           t
           request
           ~flush_headers_immediately:true
           ~error_handler:default_error_handler
           ~response_handler);
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    read_response_body t "response";
    ready_to_read t;
    Alcotest.(check (list string))
      "The body was read, then cancelled"
      [ "response" ]
      (List.rev !reads);
    check_reset_by_us t;
    check_frames
      "RST_STREAM CANCEL on stream 1, then the bytes read go back to the \
       connection's window only"
      [ rst_stream_frame Error_code.Cancel; window_update_frame 8 ]
      t;
    writer_yielded t

  let test_cancel_request_after_end () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ -> ())
    in
    flush_request t;
    Body.Writer.close body;
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `OK);
    cancel_request t body;
    writer_yielded t

  (* The response ended, the request body is still open: cancelling stops
   * the request. *)
  let test_cancel_request_after_response_end () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ -> ())
    in
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `OK);
    ready_to_read t;
    cancel_request t body;
    check_frames
      "RST_STREAM CANCEL on stream 1"
      [ rst_stream_frame Error_code.Cancel ]
      t;
    check_reset_by_us t;
    writer_yielded t

  (* After GOAWAY, cancelling the last stream lets the connection close; a
   * refused request's body can be passed to [cancel_request]. *)
  let test_cancel_request_after_goaway () =
    let t = create_and_handle_preface () in
    let errors1 = ref [] in
    let body1, _ = post t errors1 in
    let _ = written_frames t in
    read_frames t [ goaway_frame Stream_identifier.max_stream_id NoError ];
    let errors3 = ref [] in
    let body3, _ = post t errors3 in
    Alcotest.(check int) "A new request is refused" 1 (List.length !errors3);
    cancel_request t body3;
    ready_to_read t;
    writer_yielded t;
    cancel_request t body1;
    check_frames
      "RST_STREAM, then GOAWAY"
      [ rst_stream_frame Error_code.Cancel
      ; goaway_frame_written 0l Error_code.NoError
      ]
      t;
    writer_closed t;
    reader_closed t;
    Alcotest.(check (list error_testable)) "No stream error" [] !errors1

  (* The frames that the client writes before it hears from the server, as
   * [frame_summary] describes them, and their bytes. *)
  let client_preface config =
    let t = create ~config ~error_handler:default_error_handler () in
    let rec loop acc =
      match next_write_operation t with
      | `Write iovecs ->
        let s = Write_operation.iovecs_to_string iovecs in
        report_write_result t (`Ok (String.length s));
        loop (acc ^ s)
      | `Yield | `Close _ -> acc
    in
    let s = loop "" in
    (* [parse_frames] reads frames only: skip the connection preface's
     * 24-octet sequence. *)
    let magic = 24 in
    ( frame_summary (parse_frames (String.sub s magic (String.length s - magic)))
    , s )

  let test_connection_window_at_start () =
    let check msg expected config =
      Alcotest.(check (list string))
        msg
        expected
        (List.filter
           (fun s -> String.sub s 0 1 = "8")
           (fst (client_preface config)))
    in
    check
      "Default: the initial window size"
      [ window_update_frame (134217728 - 65535) ]
      Config.default;
    check
      "None: the initial window size"
      [ window_update_frame (1048576 - 65535) ]
      { Config.default with
        initial_window_size = 1048576l
      ; initial_connection_window_size = None
      };
    check
      "A larger connection window"
      [ window_update_frame (4194304 - 65535) ]
      { Config.default with
        initial_window_size = 65535l
      ; initial_connection_window_size = Some 4194304l
      };
    check
      "The largest connection window"
      [ window_update_frame (Int32.to_int Int32.max_int - 65535) ]
      { Config.default with
        initial_connection_window_size = Some Int32.max_int
      };
    check
      "A smaller connection window"
      [ window_update_frame (65536 - 65535) ]
      { Config.default with initial_connection_window_size = Some 65536l };
    check
      "HTTP/2's initial connection window"
      []
      { Config.default with initial_connection_window_size = Some 65535l };
    check
      "Below HTTP/2's initial connection window"
      []
      { Config.default with initial_connection_window_size = Some 1024l };
    (* The bytes that the client writes by default, where the connection window
     * is the initial window size. *)
    Alcotest.(check string)
      "Default preface"
      "505249202A20485454502F322E300D0A0D0A534D0D0A0D0A00000C04000000000000020000000000040800000000000408000000000007FF0001"
      (hex_of_string (snd (client_preface Config.default)))

  let data_frame_of_length ~stream_id len =
    { Frame.frame_header =
        { payload_length = 0
        ; stream_id
        ; flags = Flags.default_flags
        ; frame_type = Data
        }
    ; frame_payload = Frame.Data (payload_view_of_string (String.make len 'a'))
    }

  (* [len] octets of DATA on [stream_id], in frames of at most 16384. *)
  let data_frames ~stream_id len =
    let rec loop len acc =
      if len <= 0
      then List.rev acc
      else
        let n = min len 16384 in
        loop (len - n) (data_frame_of_length ~stream_id n :: acc)
    in
    loop len []

  (* All the frames written until the writer yields. *)
  let rec all_written_frames t =
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      frame_summary frames @ all_written_frames t
    | `Yield | `Close _ -> []

  let credited frames stream_id =
    List.fold_left
      (fun acc s ->
         match String.split_on_char ' ' s with
         | [ "8"; "on"; id; n ] when id = Int32.to_string stream_id ->
           acc + int_of_string n
         | _ -> acc)
      0
      frames

  (* Reads [body] until nothing more is available: the bytes read, and
   * whether the end was reached. *)
  let read_whole_body body =
    let received = ref 0 in
    let eof = ref false in
    let rec loop () =
      Body.Reader.schedule_read
        body
        ~on_eof:(fun () -> eof := true)
        ~on_read:(fun _ ~off:_ ~len ->
          received := !received + len;
          loop ())
    in
    loop ();
    !received, !eof

  (* Two requests whose response bodies are not read; returns the bodies of
   * streams 1 and 3. *)
  let two_unread_responses config =
    let t = create_and_handle_preface ~config () in
    let bodies = ref [] in
    let response_handler _response body = bodies := body :: !bodies in
    let request () =
      let body =
        Client_connection.request
          t
          (Request.create ~scheme:"http" `GET "/")
          ~flush_headers_immediately:true
          ~error_handler:(fun _ -> ())
          ~response_handler
      in
      Body.Writer.close body
    in
    request ();
    request ();
    ignore (all_written_frames t : string list);
    let hpack_encoder = Hpack.Encoder.create 4096 in
    List.iter
      (fun stream_id ->
         read_response
           t
           hpack_encoder
           ~stream_id
           ~flags:Flags.(default_flags |> set_end_header)
           (Response.create `OK))
      [ 1l; 3l ];
    let body3, body1 =
      match !bodies with [ b3; b1 ] -> b3, b1 | _ -> assert false
    in
    t, body1, body3

  let test_connection_window_larger_than_streams () =
    (* From RFC7540§6.9.1:
     *   A sender MUST NOT send a flow-controlled frame with a length that
     *   exceeds the space available in either of the flow-control windows
     *   advertised by the receiver.
     *
     * A connection window larger than the streams': a stream that fills its
     * own window leaves room for the others. *)
    let config =
      { Config.default with
        initial_window_size = 65535l
      ; initial_connection_window_size = Some (Int32.of_int (4 * 65535))
      }
    in
    let t, _body1, body3 = two_unread_responses config in
    read_frames t (data_frames ~stream_id:1l 65535);
    Alcotest.(check (list string))
      "Stream 1's window is full"
      []
      (all_written_frames t);
    read_frames t (data_frames ~stream_id:3l 65535);
    Alcotest.(check (list string)) "Stream 3 goes on" [] (all_written_frames t);
    (* Stream 1's own window is still enforced. *)
    read_frames t [ data_frame_of_length ~stream_id:1l 1 ];
    Alcotest.(check (list string))
      "One byte over stream 1's window"
      [ window_update_frame 1; rst_stream_frame FlowControlError ]
      (all_written_frames t);
    (* Reading stream 3's body credits its window, once half of it is read.
     * The connection's credit is held back until it reaches half the
     * connection's window, 131070 bytes. *)
    let received, _ = read_whole_body body3 in
    Alcotest.(check int) "Stream 3's bytes" 65535 received;
    let frames = all_written_frames t in
    Alcotest.(check (pair int int))
      "Credited"
      (0, 65535)
      (credited frames 0l, credited frames 3l)

  let test_connection_window_equal_to_streams () =
    (* By default the connection window is as large as each stream's: a stream
     * that fills its window leaves no room for the others. *)
    let config = { Config.default with initial_window_size = 65535l } in
    let t, _body1, _body3 = two_unread_responses config in
    read_frames t (data_frames ~stream_id:1l 65535);
    Alcotest.(check (list string))
      "Stream 1's window is full"
      []
      (all_written_frames t);
    read_frames t [ data_frame_of_length ~stream_id:3l 16384 ];
    Alcotest.(check (list string))
      "Stream 3's DATA exceeds the connection window"
      [ window_update_frame 16384
      ; rst_stream_frame ~stream_id:3l FlowControlError
      ]
      (all_written_frames t)

  let test_window_updates_held_back () =
    (* A WINDOW_UPDATE frame waits until half the window is read, rather than
     * two frames for each chunk that the application reads. *)
    let config =
      { Config.default with
        initial_window_size = 65536l
      ; initial_connection_window_size = Some 131072l
      }
    in
    let t, _body1, body3 = two_unread_responses config in
    ignore (read_whole_body body3 : int * bool);
    let check what expected =
      read_frames t [ data_frame_of_length ~stream_id:3l 16384 ];
      Alcotest.(check (list string)) what expected (all_written_frames t)
    in
    check "16 KiB read" [];
    check
      "32 KiB read, half the stream's window"
      [ window_update_frame ~stream_id:3l 32768 ];
    check "48 KiB read" [];
    check
      "64 KiB read, half the connection's window"
      [ window_update_frame 65536; window_update_frame ~stream_id:3l 32768 ]

  let test_window_updates_small_connection_window () =
    (* A connection window smaller than the streams': the connection's credit
     * goes back once half of its own window is read. Held back until half
     * the stream's window, it would leave the server no room to send. *)
    let config =
      { Config.default with
        initial_window_size = 4194304l
      ; initial_connection_window_size = Some 65536l
      }
    in
    let t, _body1, body3 = two_unread_responses config in
    ignore (read_whole_body body3 : int * bool);
    read_frames t (data_frames ~stream_id:3l 32768);
    Alcotest.(check (list string))
      "Half the connection's window read"
      [ window_update_frame 32768 ]
      (all_written_frames t)

  let test_largest_connection_window_late_frames () =
    (* With a connection window of 2^31 - 1, the largest (RFC7540§6.9.1),
     * every octet given back to the connection must have been deducted from
     * it first: DATA frames on a reset or cancelled stream, and the unread
     * part of a cancelled response, bring the window back to its size and no
     * further. *)
    let config =
      { Config.default with
        initial_connection_window_size = Some Int32.max_int
      }
    in
    let t = create_and_handle_preface ~config () in
    let connection_window () =
      let (Scheduler.Connection root) = t.streams in
      root.inflow
    in
    let request () =
      let body =
        Client_connection.request
          t
          (Request.create ~scheme:"http" `GET "/")
          ~flush_headers_immediately:true
          ~error_handler:(fun _ -> ())
          ~response_handler:(fun _ _ -> ())
      in
      Body.Writer.close body;
      body
    in
    let _body1 = request () in
    let body3 = request () in
    ignore (all_written_frames t : string list);
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~stream_id:1l
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK ~headers:(Headers.of_list [ "content-length", "3" ]));
    read_response
      t
      hpack_encoder
      ~stream_id:3l
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    (* Stream 1: a body longer than its content-length, a stream error, then
     * a late DATA frame. *)
    read_frames t [ data_frame_of_length ~stream_id:1l 6 ];
    read_frames t [ data_frame_of_length ~stream_id:1l 10 ];
    (* Stream 3: 100 octets not read, the request cancelled, then a late DATA
     * frame. *)
    read_frames t [ data_frame_of_length ~stream_id:3l 100 ];
    Alcotest.(check int32)
      "Stream 3's unread octets are counted"
      (Int32.sub Int32.max_int 100l)
      (connection_window ());
    Client_connection.cancel_request t body3;
    read_frames t [ data_frame_of_length ~stream_id:3l 10 ];
    let frames = all_written_frames t in
    Alcotest.(check int) "Connection credited" 126 (credited frames 0l);
    Alcotest.(check int32)
      "The connection window is back to its size"
      Int32.max_int
      (connection_window ())

  (* Chunks that arrive before the application reads: each read takes the next
     one, in order, and the end of the body comes after the last. *)
  let test_read_many_waiting_chunks () =
    let t = create_and_handle_preface () in
    let n = 100 in
    let request = Request.create ~scheme:"http" `GET "/" in
    let body = ref None in
    let response_handler _response response_body = body := Some response_body in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let _, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    writer_yielded t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    for i = 1 to n do
      read_response_body
        t
        (Printf.sprintf "%03d" i)
        ~flags:
          (if i = n
           then Flags.(default_flags |> set_end_stream)
           else Flags.default_flags)
    done;
    let body = Option.get !body in
    Alcotest.(check bool)
      "closed, with chunks to read"
      true
      (Body.Reader.is_closed body);
    let read = Buffer.create (3 * n)
    and eof = ref false in
    let rec next () =
      Body.Reader.schedule_read
        body
        ~on_read:(fun buf ~off ~len ->
          Buffer.add_string read (Bigstringaf.substring buf ~off ~len);
          next ())
        ~on_eof:(fun () -> eof := true)
    in
    next ();
    Alcotest.(check string)
      "the chunks, in order"
      (String.concat "" (List.init n (fun i -> Printf.sprintf "%03d" (i + 1))))
      (Buffer.contents read);
    Alcotest.(check bool) "on_eof called" true !eof

  (* A PRIORITY frame larger than SETTINGS_MAX_FRAME_SIZE is a stream error, and
     the frames that follow it are read, however the input is cut: at once,
     header first, or a byte at a time. *)
  let test_frame_too_large () =
    let ping =
      Test_common.serialize_frame_string
        { Frame.frame_header =
            { payload_length = 8
            ; stream_id = 0l
            ; flags = Flags.default_flags
            ; frame_type = Ping
            }
        ; frame_payload =
            Frame.Ping (Bigstringaf.of_string ~off:0 ~len:8 "12345678")
        }
    in
    (* PRIORITY, 20,000 bytes on stream 1, past the default 16,384. *)
    let wire =
      "\x00\x4e\x20\x02\x00\x00\x00\x00\x01" ^ String.make 20_000 'a' ^ ping
    in
    let run pieces =
      let t = create_and_handle_preface ~error_handler:ignore () in
      let request_body =
        Client_connection.request
          t
          (Request.create ~scheme:"http" `GET "/")
          ~flush_headers_immediately:true
          ~error_handler:ignore
          ~response_handler:(fun _ _ -> ())
      in
      Body.Writer.close request_body;
      let _, lenv = flush_pending_writes t in
      report_write_result t (`Ok lenv);
      let pending = ref "" in
      let feed p =
        let s = !pending ^ p in
        let n = String.length s in
        let c = read t ~off:0 ~len:n (Bigstringaf.of_string ~off:0 ~len:n s) in
        pending := String.sub s c (n - c);
        (* As a runtime does after each read. *)
        ignore (next_read_operation t : [ `Read | `Close | `Yield ]);
        c
      in
      List.iter (fun p -> ignore (feed p : int)) pieces;
      (* What is left, read again as long as the reader takes some. *)
      while !pending <> "" && feed "" > 0 do
        ()
      done;
      let rec written acc =
        match next_write_operation t with
        | `Write iovecs ->
          let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
          report_write_result t (`Ok (IOVec.lengthv iovecs));
          written (acc @ frames)
        | _ -> acc
      in
      let written = written [] in
      List.filter_map
        (fun { Frame.frame_header = { stream_id; flags; _ }; frame_payload } ->
           match frame_payload with
           | Frame.RSTStream e ->
             Some
               (Printf.sprintf
                  "RST_STREAM %ld %s"
                  stream_id
                  (Error_code.to_string e))
           | Frame.Ping _ when Flags.test_ack flags -> Some "PING ack"
           | _ -> None)
        written
    in
    let expected = [ "RST_STREAM 1 FRAME_SIZE_ERROR (0x6)"; "PING ack" ] in
    let n = String.length wire in
    Alcotest.(check (list string)) "at once" expected (run [ wire ]);
    Alcotest.(check (list string))
      "header first"
      expected
      (run [ String.sub wire 0 9; String.sub wire 9 (n - 9) ]);
    Alcotest.(check (list string))
      "a byte at a time"
      expected
      (run (List.init n (fun i -> String.make 1 wire.[i])))

  (* A change of SETTINGS_INITIAL_WINDOW_SIZE adjusts the windows of the streams
     that are not closed: a closed stream, which stays in the table a while, has
     no window to overflow. *)
  let test_initial_window_size_closed_stream () =
    let error = ref None in
    let t =
      create_and_handle_preface ~error_handler:(fun e -> error := Some e) ()
    in
    let request_body =
      Client_connection.request
        t
        (Request.create ~scheme:"http" `GET "/")
        ~flush_headers_immediately:true
        ~error_handler:ignore
        ~response_handler:(fun _ _ -> ())
    in
    Body.Writer.close request_body;
    flush_request t;
    let frame frame_type stream_id payload_length frame_payload =
      { Frame.frame_header =
          { payload_length; stream_id; flags = Flags.default_flags; frame_type }
      ; frame_payload
      }
    in
    read_frames
      t
      [ frame WindowUpdate 1l 4 (Frame.WindowUpdate 1000l)
      ; frame RSTStream 1l 4 (Frame.RSTStream Error_code.Cancel)
      ; frame
          Settings
          0l
          6
          (Frame.Settings Settings.[ InitialWindowSize 0x7fffffffl ])
      ];
    Alcotest.(check bool) "No connection error" true (!error = None);
    let frames, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    Alcotest.(check bool)
      "No GOAWAY"
      false
      (List.exists
         (fun { Frame.frame_header = { frame_type; _ }; _ } ->
            frame_type = Frame.FrameType.GoAway)
         frames)

  (* Frame type, stream and END_STREAM flag of each frame. *)
  let stream_frames frames =
    List.map
      (fun Frame.{ frame_header = { frame_type; stream_id; flags; _ }; _ } ->
         ( Frame.FrameType.serialize frame_type
         , stream_id
         , Flags.test_end_stream flags ))
      frames

  let stream_frames_t = Alcotest.(list (triple int int32 bool))

  let write_stream_frames t =
    let frames, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    stream_frames frames

  let data_type = Frame.FrameType.(serialize Data)

  (* The scheduler's queue at the root: its priority queue, or, until a
   * stream has a priority of its own, its [ready] queue. *)
  let scheduler_queue_size t =
    let (Scheduler.Connection root) = t.streams in
    if root.prioritized
    then Scheduler.PriorityQueue.size root.children
    else Queue.length root.ready

  (* Streams with nothing to send are taken out of the scheduler's queue, and
   * put back when they write. A stream with data goes out whatever the
   * streams before it have to send (#162). *)
  let test_streams_with_nothing_to_send () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let bodies =
      List.init 10 (fun _ ->
        Client_connection.request
          t
          request
          ~flush_headers_immediately:true
          ~error_handler:default_error_handler
          ~response_handler:(fun _ _ -> ()))
    in
    flush_request t;
    writer_yielded t;
    Alcotest.(check int)
      "No stream left in the queue"
      0
      (scheduler_queue_size t);
    Body.Writer.write_string (List.nth bodies 9) "hello";
    Alcotest.(check int)
      "The stream that wrote is in the queue"
      1
      (scheduler_queue_size t);
    Alcotest.check
      stream_frames_t
      "DATA for the last stream"
      [ data_type, 19l, false ]
      (write_stream_frames t);
    writer_yielded t;
    Alcotest.(check int)
      "No stream left in the queue"
      0
      (scheduler_queue_size t);
    (* The first stream has been out of the queue since its HEADERS. *)
    let first = List.hd bodies in
    Body.Writer.write_string first "world";
    Body.Writer.close first;
    Alcotest.check
      stream_frames_t
      "DATA for the first stream"
      [ data_type, 1l, false ]
      (write_stream_frames t);
    Alcotest.check
      stream_frames_t
      "END_STREAM for the first stream"
      [ data_type, 1l, true ]
      (write_stream_frames t);
    writer_yielded t;
    Body.Writer.close (List.nth bodies 4);
    Alcotest.check
      stream_frames_t
      "END_STREAM for the fifth stream"
      [ data_type, 9l, true ]
      (write_stream_frames t);
    writer_yielded t;
    Alcotest.(check int)
      "No stream left in the queue"
      0
      (scheduler_queue_size t)

  (* A stream blocked by flow control stays in the queue, and goes on when the
   * window opens. *)
  let test_stream_blocked_by_flow_control () =
    let t =
      create_and_handle_preface ~settings:Settings.[ InitialWindowSize 5l ] ()
    in
    let request = Request.create ~scheme:"http" `POST "/" in
    let body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ -> ())
    in
    flush_request t;
    Body.Writer.write_string body "hello world";
    let frames, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    Alcotest.(check (list int))
      "5 bytes of DATA"
      [ 5 ]
      (List.map
         (fun Frame.{ frame_header = { payload_length; _ }; _ } ->
            payload_length)
         frames);
    writer_yielded t;
    writer_yielded t;
    Alcotest.(check int)
      "The blocked stream stays in the queue"
      1
      (scheduler_queue_size t);
    read_frames
      t
      [ { Frame.frame_header =
            { payload_length = 0
            ; stream_id = 1l
            ; flags = Flags.default_flags
            ; frame_type = WindowUpdate
            }
        ; frame_payload = Frame.WindowUpdate 6l
        }
      ];
    let frames, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    Alcotest.(check (list int))
      "The other 6 bytes of DATA"
      [ 6 ]
      (List.map
         (fun Frame.{ frame_header = { payload_length; _ }; _ } ->
            payload_length)
         frames);
    writer_yielded t

  (* Several streams with something to send go out in one write operation. *)
  let test_several_streams_in_one_write () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let bodies =
      List.init 3 (fun _ ->
        Client_connection.request
          t
          request
          ~flush_headers_immediately:true
          ~error_handler:default_error_handler
          ~response_handler:(fun _ _ -> ()))
    in
    flush_request t;
    List.iter (fun body -> Body.Writer.write_string body "hello") bodies;
    let frames, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    Alcotest.(check (list (pair int int32)))
      "DATA for the three streams"
      Frame.FrameType.
        [ serialize Data, 1l; serialize Data, 3l; serialize Data, 5l ]
      (List.map
         (fun Frame.{ frame_header = { frame_type; stream_id; _ }; _ } ->
            Frame.FrameType.serialize frame_type, stream_id)
         frames);
    writer_yielded t

  (* The request body's buffer comes from the configuration; a write larger
   * than the buffer still goes out whole. *)
  let test_request_body_larger_than_buffer () =
    let config = { Config.default with request_body_buffer_size = 16 } in
    let t = create_and_handle_preface ~config () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ -> ())
    in
    flush_request t;
    let payload =
      String.init 100 (fun i -> Char.chr (Char.code 'a' + (i mod 26)))
    in
    Body.Writer.write_string body payload;
    let frames, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    Alcotest.(check (list string))
      "The 100 bytes in one DATA frame"
      [ payload ]
      (List.map
         (function
           | { Frame.frame_payload = Frame.Data bs; _ } ->
             payload_view_to_string bs
           | _ -> Alcotest.fail "Expected a DATA frame")
         frames)

  (* Trailers are decoded in a buffer sized from their HEADERS frame. *)
  let test_trailers () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let trailers = ref None in
    let body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~trailers_handler:(fun headers -> trailers := Some headers)
        ~error_handler:default_error_handler
        ~response_handler:(fun _ body ->
          Body.Reader.schedule_read
            body
            ~on_eof:ignore
            ~on_read:(fun _ ~off:_ ~len:_ -> ()))
    in
    Body.Writer.close body;
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    read_frames
      t
      [ { Frame.frame_header =
            { payload_length = 0
            ; stream_id = 1l
            ; flags = Flags.(default_flags |> set_end_stream |> set_end_header)
            ; frame_type = Headers
            }
        ; frame_payload =
            Frame.Headers
              ( Priority.default_priority
              , encode_headers
                  hpack_encoder
                  (Headers.of_list [ "grpc-status", "0" ]) )
        }
      ];
    Alcotest.(check (option (list (pair string string))))
      "Trailers"
      (Some [ "grpc-status", "0" ])
      (Option.map Headers.to_list !trailers)

  (* Trailers whose HEADERS frame has an empty fragment, the block coming in a
   * CONTINUATION frame: their buffer, sized from the fragment, is not empty. *)
  let test_trailers_empty_fragment () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let trailers = ref None in
    let body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~trailers_handler:(fun headers -> trailers := Some headers)
        ~error_handler:default_error_handler
        ~response_handler:(fun _ body ->
          Body.Reader.schedule_read
            body
            ~on_eof:ignore
            ~on_read:(fun _ ~off:_ ~len:_ -> ()))
    in
    Body.Writer.close body;
    flush_request t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    read_frames
      t
      [ { Frame.frame_header =
            { payload_length = 0
            ; stream_id = 1l
            ; flags = Flags.(set_end_stream default_flags)
            ; frame_type = Headers
            }
        ; frame_payload =
            Frame.Headers (Priority.default_priority, Bigstringaf.empty)
        }
      ; { Frame.frame_header =
            { payload_length = 0
            ; stream_id = 1l
            ; flags = Flags.(set_end_header default_flags)
            ; frame_type = Continuation
            }
        ; frame_payload =
            Frame.Continuation
              (encode_headers
                 hpack_encoder
                 (Headers.of_list [ "grpc-status", "0" ]))
        }
      ];
    Alcotest.(check (option (list (pair string string))))
      "Trailers"
      (Some [ "grpc-status", "0" ])
      (Option.map Headers.to_list !trailers)

  (* Until a stream has a priority of its own, the streams with something
   * to send wait in a plain queue. When a PRIORITY frame comes, they move to
   * the priority tree, and all of them still write. *)
  let test_streams_waiting_when_priorities_start () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `POST "/" in
    let bodies =
      List.init 3 (fun _ ->
        Client_connection.request
          t
          request
          ~flush_headers_immediately:true
          ~error_handler:default_error_handler
          ~response_handler:(fun _ _ -> ()))
    in
    flush_request t;
    writer_yielded t;
    List.iter (fun body -> Body.Writer.write_string body "hello") bodies;
    Alcotest.(check int)
      "The three streams are in the queue"
      3
      (scheduler_queue_size t);
    read_frames
      t
      [ { Frame.frame_header =
            { payload_length = 0
            ; stream_id = 5l
            ; flags = Flags.default_flags
            ; frame_type = Priority
            }
        ; frame_payload =
            Frame.Priority
              { Priority.stream_dependency = 1l; exclusive = true; weight = 32 }
        }
      ];
    let (Scheduler.Connection root) = t.streams in
    Alcotest.(check bool) "The priority tree is used" true root.prioritized;
    let rec write_all acc =
      match next_write_operation t with
      | `Write iovecs ->
        let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
        report_write_result t (`Ok (IOVec.lengthv iovecs));
        write_all (acc @ stream_frames frames)
      | `Yield -> acc
      | `Close _ -> Alcotest.fail "Expected a write operation"
    in
    Alcotest.check
      stream_frames_t
      "DATA for each stream"
      [ data_type, 1l, false; data_type, 3l, false; data_type, 5l, false ]
      (List.sort compare (write_all []));
    Alcotest.(check int)
      "No stream left in the queue"
      0
      (scheduler_queue_size t)

  let frame_types frames =
    List.map
      (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
         Frame.FrameType.serialize frame_type)
      frames

  let test_request_end_stream () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_handler _response _response_body = () in
    let request_body =
      Client_connection.request
        t
        request
        ~end_stream:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    (* The HEADERS frame goes out although `~flush_headers_immediately` is
       false. *)
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check (list int))
      "A single HEADERS frame"
      (List.map Frame.FrameType.serialize Frame.FrameType.[ Headers ])
      (frame_types frames);
    let frame = List.hd frames in
    Alcotest.(check bool)
      "The HEADERS frame has the END_STREAM flag set"
      true
      (Flags.test_end_stream frame.frame_header.flags);
    Alcotest.(check bool)
      "The HEADERS frame has the END_HEADERS flag set"
      true
      (Flags.test_end_header frame.frame_header.flags);
    report_write_result t (`Ok lenv);
    writer_yielded t;
    let stream = opt_exn (Scheduler.find t.streams 1l) in
    Alcotest.(check bool)
      "Stream is in the half-closed (local) state"
      true
      (match stream.Stream.state with
      | Active (HalfClosed _, _) -> true
      | _ -> false);
    Alcotest.(check bool)
      "Request body is closed"
      true
      (Body.Writer.is_closed request_body);
    (* Writing to, flushing and closing the request body do nothing. *)
    Body.Writer.write_string request_body "hello";
    let flushed = ref false in
    Body.Writer.flush request_body (fun _ -> flushed := true);
    Body.Writer.close request_body;
    Alcotest.(check bool) "Flush callback called" true !flushed;
    writer_yielded t

  let test_request_end_stream_after_yield () =
    let t = create_and_handle_preface () in
    let response_handler _response _response_body = () in
    let _request_body1 : Body.Writer.t =
      Client_connection.request
        t
        (Request.create ~scheme:"http" `POST "/")
        ~flush_headers_immediately:false
        ~error_handler:default_error_handler
        ~response_handler
    in
    (* The writer yields after the first request, until its body is written to.
       The second request has no body to wake it up. *)
    let _request_body3 : Body.Writer.t =
      Client_connection.request
        t
        (Request.create ~scheme:"http" `GET "/")
        ~end_stream:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check (list (pair int (pair int32 bool))))
      "The HEADERS frames of both requests, END_STREAM on the second one"
      [ Frame.FrameType.serialize Headers, (1l, false)
      ; Frame.FrameType.serialize Headers, (3l, true)
      ]
      (List.map
         (fun Frame.{ frame_header = { frame_type; stream_id; flags; _ }; _ } ->
            ( Frame.FrameType.serialize frame_type
            , (stream_id, Flags.test_end_stream flags) ))
         frames);
    report_write_result t (`Ok lenv);
    writer_yielded t

  let test_request_end_stream_continuation () =
    let t = create_and_handle_preface () in
    let request =
      Request.create
        ~scheme:"http"
        ~headers:
          (Headers.of_list
             [ "x-large", String.init 40_000 (fun i -> Char.chr (i mod 256)) ])
        `GET
        "/"
    in
    let response_handler _response _response_body = () in
    let _request_body : Body.Writer.t =
      Client_connection.request
        t
        request
        ~end_stream:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check (list int))
      "A HEADERS frame and CONTINUATION frames"
      (List.map
         Frame.FrameType.serialize
         Frame.FrameType.[ Headers; Continuation; Continuation ])
      (frame_types frames);
    Alcotest.(check (list (pair bool bool)))
      "END_STREAM on the HEADERS frame, END_HEADERS on the last frame"
      [ true, false; false, false; false, true ]
      (List.map
         (fun Frame.{ frame_header = { flags; _ }; _ } ->
            Flags.test_end_stream flags, Flags.test_end_header flags)
         frames);
    report_write_result t (`Ok lenv);
    writer_yielded t

  let test_request_end_stream_exchange () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_status = ref None in
    let body = Buffer.create 8 in
    let body_eof = ref false in
    let trailers = ref None in
    let response_handler response response_body =
      response_status := Some response.Response.status;
      let rec read () =
        Body.Reader.schedule_read
          response_body
          ~on_eof:(fun () -> body_eof := true)
          ~on_read:(fun bs ~off ~len ->
            Buffer.add_string body (Bigstringaf.substring bs ~off ~len);
            read ())
      in
      read ()
    in
    let _request_body : Body.Writer.t =
      Client_connection.request
        t
        request
        ~end_stream:true
        ~trailers_handler:(fun headers -> trailers := Some headers)
        ~error_handler:default_error_handler
        ~response_handler
    in
    flush_request t;
    let stream = opt_exn (Scheduler.find t.streams 1l) in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    read_response_body t "foo" ~flags:Flags.default_flags;
    let writer = Writer.create 4096 in
    Writer.write_response_trailers
      writer
      hpack_encoder
      (Writer.make_frame_info
         ~flags:Flags.(default_flags |> set_end_stream |> set_end_header)
         1l)
      (Headers.of_list [ "foo", "bar" ]);
    let trailers_wire =
      Faraday.serialize_to_bigstring (Writer.faraday writer)
    in
    let trailers_length = Bigstringaf.length trailers_wire in
    Alcotest.(check int)
      "Read the entire HEADERS frame of the trailers"
      trailers_length
      (read t ~off:0 ~len:trailers_length trailers_wire);
    Alcotest.(check (option int))
      "Response handler called"
      (Some 200)
      (Option.map Status.to_code !response_status);
    Alcotest.(check string) "Response body read" "foo" (Buffer.contents body);
    Alcotest.(check bool) "Response body EOF" true !body_eof;
    Alcotest.(check (option (list (pair string string))))
      "Trailers handler called"
      (Some [ "foo", "bar" ])
      (Option.map Headers.to_list !trailers);
    Alcotest.(check bool)
      "Stream is closed"
      true
      (match stream.Stream.state with Closed _ -> true | _ -> false);
    (* At most WINDOW_UPDATE frames go out, for the response body. *)
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "Only WINDOW_UPDATE frames"
        (List.map (fun _ -> Frame.FrameType.serialize WindowUpdate) frames)
        (frame_types frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      writer_yielded t
    | `Yield -> ()
    | `Close _ -> Alcotest.fail "Didn't expect the writer to close"

  let test_request_end_stream_rst_stream () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_handler _response _response_body =
      Alcotest.fail "Didn't expect the response handler to be called"
    in
    let error = ref None in
    let error_handler e = error := Some e in
    let request_body =
      Client_connection.request
        t
        request
        ~end_stream:true
        ~error_handler
        ~response_handler
    in
    flush_request t;
    let stream = opt_exn (Scheduler.find t.streams 1l) in
    read_frames
      t
      [ { Frame.frame_header =
            { payload_length = 0
            ; stream_id = 1l
            ; flags = Flags.default_flags
            ; frame_type = RSTStream
            }
        ; frame_payload = Frame.RSTStream Error_code.RefusedStream
        }
      ];
    Alcotest.(check bool)
      "Stream level error handler called"
      true
      (match !error with
      | Some (`Protocol_error (Error_code.RefusedStream, _)) -> true
      | _ -> false);
    Alcotest.(check bool)
      "Stream is closed"
      true
      (match stream.Stream.state with Closed _ -> true | _ -> false);
    Body.Writer.close request_body;
    Alcotest.(check write_operation)
      "Writer yields, i.e. no RST_STREAM or DATA frame"
      `Yield
      (next_write_operation t)

  let test_request_no_end_stream_by_default () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response_handler _response _response_body = () in
    let request_body =
      Client_connection.request
        t
        request
        ~flush_headers_immediately:true
        ~error_handler:default_error_handler
        ~response_handler
    in
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check (list int))
      "A single HEADERS frame"
      (List.map Frame.FrameType.serialize Frame.FrameType.[ Headers ])
      (frame_types frames);
    Alcotest.(check bool)
      "The HEADERS frame doesn't have the END_STREAM flag set"
      false
      (Flags.test_end_stream (List.hd frames).frame_header.flags);
    report_write_result t (`Ok lenv);
    writer_yielded t;
    let stream = opt_exn (Scheduler.find t.streams 1l) in
    Alcotest.(check bool) "Stream is open" true (Stream.is_open stream);
    Body.Writer.close request_body;
    let frames, lenv = flush_pending_writes t in
    Alcotest.(check (list int))
      "An empty DATA frame ends the stream"
      (List.map Frame.FrameType.serialize Frame.FrameType.[ Data ])
      (frame_types frames);
    Alcotest.(check bool)
      "The DATA frame has the END_STREAM flag set"
      true
      (Flags.test_end_stream (List.hd frames).frame_header.flags);
    report_write_result t (`Ok lenv);
    Alcotest.(check bool)
      "Stream is in the half-closed (local) state"
      false
      (Stream.is_open stream)

  let test_request_end_stream_cancel () =
    let t = create_and_handle_preface () in
    let request = Request.create ~scheme:"http" `GET "/" in
    let body =
      Client_connection.request
        t
        request
        ~end_stream:true
        ~error_handler:default_error_handler
        ~response_handler:(fun _ _ ->
          Alcotest.fail "Didn't expect the response handler to be called")
    in
    Alcotest.(check int) "One active stream" 1 t.active_streams;
    check_frames
      "The HEADERS frame ends the stream"
      [ Printf.sprintf "%d on 1 END_STREAM" (Frame.FrameType.serialize Headers)
      ]
      t;
    cancel_request t body;
    check_frames
      "RST_STREAM CANCEL on stream 1, and no DATA"
      [ rst_stream_frame Error_code.Cancel ]
      t;
    writer_yielded t;
    check_reset_by_us t;
    Alcotest.(check int) "No active stream" 0 t.active_streams;
    (* A second call does nothing. *)
    cancel_request t body;
    writer_yielded t

  let test_request_end_stream_goaway () =
    let t = create_and_handle_preface () in
    let get () =
      let errors = ref []
      and responses = ref 0 in
      let _body : Body.Writer.t =
        Client_connection.request
          t
          (Request.create ~scheme:"http" `GET "/")
          ~end_stream:true
          ~error_handler:(fun e -> errors := e :: !errors)
          ~response_handler:(fun _ _ -> incr responses)
      in
      errors, responses
    in
    let errors1, responses1 = get () in
    let errors3, responses3 = get () in
    check_frames
      "The HEADERS frames end their streams"
      [ Printf.sprintf "%d on 1 END_STREAM" (Frame.FrameType.serialize Headers)
      ; Printf.sprintf "%d on 3 END_STREAM" (Frame.FrameType.serialize Headers)
      ]
      t;
    read_frames t [ goaway_frame 1l Error_code.NoError ];
    Alcotest.(check (list error_testable))
      "Stream 3 was not processed"
      [ refused ]
      !errors3;
    Alcotest.(check int) "No response on stream 3" 0 !responses3;
    writer_yielded t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response t hpack_encoder (Response.create `OK);
    Alcotest.(check int) "Stream 1's response" 1 !responses1;
    Alcotest.(check (list error_testable)) "Stream 1 completed" [] !errors1;
    check_frames
      "The connection shuts down"
      [ goaway_frame_written 0l Error_code.NoError ]
      t;
    writer_closed t;
    reader_closed t

  (* A frame in error for a stream that the server reset with NO_ERROR: the
     request gets the same outcome however the input is cut (at once, header
     first, or a byte at a time), whether the closed stream is still tracked
     when the frame arrives or not. A runtime asks for the next read operation
     after each read, which ages the closed streams. *)
  let test_stream_error_after_reset () =
    let frame stream_id frame_type frame_payload =
      Test_common.serialize_frame_string
        { Frame.frame_header =
            { payload_length = 0
            ; stream_id
            ; flags = Flags.default_flags
            ; frame_type
            }
        ; frame_payload
        }
    in
    (* RST_STREAM with NO_ERROR, then DATA, a stream error of type
     * STREAM_CLOSED (RFC9113§6.1). *)
    let wire =
      frame 1l RSTStream (Frame.RSTStream Error_code.NoError)
      ^ frame 1l Data (Frame.Data (payload_view_of_string "late"))
    in
    let run pieces =
      let errors = ref [] in
      let error_handler what = function
        | `Protocol_error (code, _) ->
          errors := (what ^ " " ^ Error_code.to_string code) :: !errors
        | _ -> errors := (what ^ " other error") :: !errors
      in
      let t =
        create_and_handle_preface ~error_handler:(error_handler "connection") ()
      in
      let request_body =
        Client_connection.request
          t
          (Request.create ~scheme:"http" `GET "/")
          ~flush_headers_immediately:true
          ~error_handler:(error_handler "stream")
          ~response_handler:(fun _ _ -> ())
      in
      Body.Writer.close request_body;
      let _, lenv = flush_pending_writes t in
      report_write_result t (`Ok lenv);
      let pending = ref "" in
      List.iter
        (fun p ->
           let s = !pending ^ p in
           let n = String.length s in
           let c =
             read t ~off:0 ~len:n (Bigstringaf.of_string ~off:0 ~len:n s)
           in
           pending := String.sub s c (n - c);
           (* As a runtime does after each read. *)
           ignore (next_read_operation t : [ `Read | `Close | `Yield ]))
        pieces;
      Alcotest.(check string) "All read" "" !pending;
      List.rev !errors
    in
    (* The request ended with the RST_STREAM frame: the DATA frame that
     * follows does not call its error handler. *)
    let expected = [] in
    let n = String.length wire in
    Alcotest.(check (list string)) "at once" expected (run [ wire ]);
    Alcotest.(check (list string))
      "header first"
      expected
      (run [ String.sub wire 0 9; String.sub wire 9 (n - 9) ]);
    Alcotest.(check (list string))
      "a byte at a time"
      expected
      (run (List.init n (fun i -> String.make 1 wire.[i])))

  (* The errors that the last bytes before the end of the input hold are the
     same however the input is cut: at once, header first, or a byte at a time.
     Here, two PRIORITY frames larger than SETTINGS_MAX_FRAME_SIZE, stream
     errors, then the header of a PING frame larger than it, a connection error,
     all before the end of the input; or a DATA frame cut short by the end of
     the input. As a runtime does, the bytes that a read leaves are read again,
     with the next ones or with the end of the input. *)
  let test_errors_before_eof () =
    let priority_too_large =
      (* PRIORITY, 20,000 bytes on stream 1, past the default 16,384. *)
      "\x00\x4e\x20\x02\x00\x00\x00\x00\x01" ^ String.make 20_000 'a'
    in
    (* PING, 20,000 bytes, which do not come. *)
    let ping_too_large = "\x00\x4e\x20\x06\x00\x00\x00\x00\x00" in
    let run pieces =
      let errors = ref [] in
      let error_handler what = function
        | `Protocol_error (code, _) ->
          errors := (what ^ " " ^ Error_code.to_string code) :: !errors
        | `Malformed_response m -> errors := (what ^ " " ^ m) :: !errors
        | _ -> errors := (what ^ " other error") :: !errors
      in
      let t =
        create_and_handle_preface ~error_handler:(error_handler "connection") ()
      in
      let request_body =
        Client_connection.request
          t
          (Request.create ~scheme:"http" `GET "/")
          ~flush_headers_immediately:true
          ~error_handler:(error_handler "stream")
          ~response_handler:(fun _ _ -> ())
      in
      Body.Writer.close request_body;
      let _, lenv = flush_pending_writes t in
      report_write_result t (`Ok lenv);
      let pending = ref "" in
      let input ~eof p =
        let s = !pending ^ p in
        let n = String.length s in
        let bs = Bigstringaf.of_string ~off:0 ~len:n s in
        let c =
          if eof then read_eof t bs ~off:0 ~len:n else read t bs ~off:0 ~len:n
        in
        pending := String.sub s c (n - c);
        ignore (next_read_operation t : [ `Read | `Close | `Yield ])
      in
      List.iter (input ~eof:false) pieces;
      input ~eof:true "";
      List.rev !errors
    in
    let check name wire expected =
      let n = String.length wire in
      Alcotest.(check (list string))
        (name ^ ", at once")
        expected
        (run [ wire ]);
      Alcotest.(check (list string))
        (name ^ ", header first")
        expected
        (run [ String.sub wire 0 9; String.sub wire 9 (n - 9) ]);
      Alcotest.(check (list string))
        (name ^ ", a byte at a time")
        expected
        (run (List.init n (fun i -> String.make 1 wire.[i])))
    in
    check
      "frames too large"
      (priority_too_large ^ priority_too_large ^ ping_too_large)
      [ "stream FRAME_SIZE_ERROR (0x6)"; "connection FRAME_SIZE_ERROR (0x6)" ];
    check
      "a frame cut short"
      (* DATA, 100 bytes on stream 1, of which 10 come. *)
      ("\x00\x00\x64\x00\x00\x00\x00\x00\x01" ^ String.make 10 'a')
      [ "stream unexpected eof"; "connection PROTOCOL_ERROR (0x1)" ]

  (* A stream error after the response's headers reaches the error handler
     before the end of the body reaches a read that waits: the body does not
     look as if it had ended well. Here, the trailers that come after a DATA
     frame do not end the stream, which makes the response malformed. *)
  let test_stream_error_before_body_end () =
    let t = create_and_handle_preface () in
    let events = ref [] in
    let event e = events := e :: !events in
    let body = ref None in
    let response_handler _response response_body = body := Some response_body in
    let request_body =
      Client_connection.request
        t
        (Request.create ~scheme:"http" `GET "/")
        ~flush_headers_immediately:true
        ~error_handler:(function
          | `Malformed_response _ -> event "error" | _ -> event "other error")
        ~response_handler
    in
    flush_request t;
    Body.Writer.close request_body;
    let _, lenv = flush_pending_writes t in
    report_write_result t (`Ok lenv);
    writer_yielded t;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create `OK);
    let body = Option.get !body in
    read_response_body t "foo" ~flags:Flags.default_flags;
    Body.Reader.schedule_read
      body
      ~on_read:(fun _ ~off:_ ~len:_ -> event "read")
      ~on_eof:(fun () -> event "eof");
    Body.Reader.schedule_read
      body
      ~on_read:(fun _ ~off:_ ~len:_ -> event "read")
      ~on_eof:(fun () -> event "eof");
    read_response
      t
      hpack_encoder
      ~flags:Flags.(default_flags |> set_end_header)
      (Response.create ~headers:(Headers.of_list [ "x-trailer", "1" ]) `OK);
    Alcotest.(check (list string))
      "The error comes before the end of the body"
      [ "read"; "error"; "eof" ]
      (List.rev !events)

  let suite =
    [ "initial reader state", `Quick, test_initial_reader_state
    ; "set up client connection", `Quick, test_set_up_connection
    ; "dynamic table size updates", `Quick, test_header_table_size_update
    ; "invalid connection preface from the server", `Quick, test_invalid_preface
    ; ( "invalid connection preface from the server in the form of goaway frame"
      , `Quick
      , test_inadequate_security )
    ; "simple GET request", `Quick, test_simple_get_request
    ; "interim responses", `Quick, test_interim_responses
    ; ( "interim response ending the stream"
      , `Quick
      , test_interim_response_ending_the_stream )
    ; "data larger than declared", `Quick, test_data_larger_than_reported
    ; "stream error on idle stream", `Quick, test_stream_error_on_idle_stream
    ; "continuation frame (success)", `Quick, test_continuation_frame
    ; "invalid :status", `Quick, test_invalid_status
    ; "settings of 0xffffffff", `Quick, test_large_settings_values
    ; ( "DATA frame on a stream whose response ended"
      , `Quick
      , test_frame_on_finished_stream )
    ; ( "stream correctly transitions state"
      , `Quick
      , test_stream_transitions_state )
    ; ( "closed stream cleanup does not depend on write polling"
      , `Quick
      , test_closed_stream_cleanup_without_write_poll )
    ; ( "response ends with HEADERS before the request"
      , `Quick
      , test_response_ends_before_request ~response_end:`Headers )
    ; ( "response ends with DATA before the request"
      , `Quick
      , test_response_ends_before_request ~response_end:`Data )
    ; ( "response ends with trailers before the request"
      , `Quick
      , test_response_ends_before_request ~response_end:`Trailers )
    ; "DATA after the response ended", `Quick, test_data_after_response_end
    ; ( "the connection ends after the response, before the request"
      , `Quick
      , test_eof_after_response )
    ; ( "continuation frame on another stream"
      , `Quick
      , test_continuation_frame_other_stream )
    ; ( "trailers in a HEADERS and a CONTINUATION frame"
      , `Quick
      , test_trailers_continuation_frame )
    ; ( "a CONTINUATION frame after the trailers"
      , `Quick
      , test_continuation_after_trailers )
    ; "push handler successful response", `Quick, test_push_handler_success
    ; "push handler cancels push", `Quick, test_push_handler_cancel
    ; "ping", `Quick, test_ping
    ; "ping, then shutdown", `Quick, test_ping_on_shutdown
    ; "ping, then a connection error", `Quick, test_ping_on_connection_error
    ; ( "stream level error handler called on RST_STREAM frames"
      , `Quick
      , test_error_handler_rst_stream )
    ; ( "stream level error handler called on two RST_STREAM frames"
      , `Quick
      , test_error_handler_double_rst_stream )
    ; ( "two RST_STREAM frames no error code"
      , `Quick
      , test_error_handler_double_rst_stream_no_error )
    ; ( "a stream error after RST_STREAM with NO_ERROR, however the input is cut"
      , `Quick
      , test_stream_error_after_reset )
    ; "starting an h2c connection", `Quick, test_h2c
    ; "content-length", `Quick, test_content_length
    ; "premature remote close with pending bytes", `Quick, test_unexpected_eof
    ; "invalid response headers", `Quick, test_invalid_response_headers
    ; "invalid trailers", `Quick, test_invalid_trailers
    ; ( "request, server sends RST_STREAM with NO_ERROR"
      , `Quick
      , test_request_rst_stream_no_error )
    ; ( "request, server sends RST_STREAM with NO_ERROR, has request body"
      , `Quick
      , test_request_body_rst_stream_no_error )
    ; "test connection shutdown", `Quick, test_connection_shutdown
    ; "GOAWAY with NO_ERROR", `Quick, test_goaway_no_error
    ; ( "GOAWAY, then the response ends first"
      , `Quick
      , test_goaway_response_ends_first )
    ; ( "GOAWAY with NO_ERROR, no stream left"
      , `Quick
      , test_goaway_no_error_no_stream_left )
    ; "GOAWAY on an idle connection", `Quick, test_goaway_idle_connection
    ; "GOAWAY with an error code", `Quick, test_goaway_error
    ; "GOAWAY twice", `Quick, test_goaway_twice
    ; "request after shutdown", `Quick, test_request_after_shutdown
    ; "GOAWAY sent after a push", `Quick, test_shutdown_after_push
    ; ( "GOAWAY with a DATA frame being written"
      , `Quick
      , test_goaway_with_data_in_flight )
    ; ( "GOAWAY with an error, response body not read"
      , `Quick
      , test_goaway_error_unread_response_body )
    ; ( "reading the response body as it arrives"
      , `Quick
      , test_reading_response_body )
    ; ( "a chunk of the response body kept after its read"
      , `Quick
      , test_kept_response_body_chunk )
    ; ( "padded DATA frame, its padding in a later read"
      , `Quick
      , test_padded_data_split Body.Reader.schedule_read )
    ; ( "padded DATA frame, its padding in a later read, read in place"
      , `Quick
      , test_padded_data_split Body.Reader.schedule_read_in_place )
    ; "response body read in place", `Quick, test_read_in_place
    ; ( "response body read in place, after it came"
      , `Quick
      , test_read_in_place_after_data )
    ; ( "response body read in place, two frames in one read"
      , `Quick
      , test_read_in_place_two_frames ~again:false )
    ; ( "response body read in place, two frames in one read, read again"
      , `Quick
      , test_read_in_place_two_frames ~again:true )
    ; ( "response body read in place, END_STREAM"
      , `Quick
      , test_read_in_place_end ~trailers:false )
    ; ( "response body read in place, trailers"
      , `Quick
      , test_read_in_place_end ~trailers:true )
    ; ( "response body read in place, window updates"
      , `Quick
      , test_read_in_place_window_updates )
    ; ( "response body read in place, closed by on_read"
      , `Quick
      , test_read_in_place_close )
    ; ( "response body read in place, on_read raises"
      , `Quick
      , test_read_in_place_raises )
    ; "flow control", `Quick, test_flow_control
    ; ( "flow control -- can send empty data frame"
      , `Quick
      , test_flow_control_can_send_empty_data_frame )
    ; ( "flow control -- request body closed with bytes pending"
      , `Quick
      , test_flow_control_body_closed_with_bytes_pending )
    ; ( "fragmented request body chunking"
      , `Quick
      , test_fragmented_request_body_chunking )
    ; "the server's SETTINGS_MAX_FRAME_SIZE", `Quick, test_peer_max_frame_size
    ; ( "frames after a connection error, in the same read"
      , `Quick
      , test_frames_after_connection_error )
    ; ( "a frame cut short after a connection error"
      , `Quick
      , test_frame_cut_after_connection_error )
    ; "an empty HEADERS frame", `Quick, test_empty_headers_frame
    ; ( "a connection error fails the open streams"
      , `Quick
      , test_connection_error_fails_streams )
    ; ( "don't flush headers immediately"
      , `Quick
      , test_dont_flush_headers_immediately )
    ; "headers blocks don't share buffers", `Quick, test_header_buffer_sharing
    ; ( "frames after a GOAWAY that left no stream"
      , `Quick
      , test_frames_after_drained_goaway )
    ; ( "a stream error that ends the last stream after a GOAWAY"
      , `Quick
      , test_stream_error_drains_after_goaway )
    ; ( "dont fail if already handling error"
      , `Quick
      , test_request_body_rst_stream_no_double_error )
    ; ( "late frames on a stream reset by the client"
      , `Quick
      , test_late_frames_after_reset ~cleanup:false )
    ; ( "late frames on a stream reset by the client, no longer tracked"
      , `Quick
      , test_late_frames_after_reset ~cleanup:true )
    ; ( "HEADERS on a stream reset by the server"
      , `Quick
      , test_headers_after_reset_by_server )
    ; ( "trailers without END_STREAM, decoded all the same"
      , `Quick
      , test_trailers_without_end_stream_decoded )
    ; ( "PUSH_PROMISE on a stream reset by the client"
      , `Quick
      , test_push_promise_after_reset ~cleanup:false )
    ; ( "PUSH_PROMISE on a stream reset by the client, no longer tracked"
      , `Quick
      , test_push_promise_after_reset ~cleanup:true )
    ; ( "late frames on a stream whose response ended"
      , `Quick
      , test_late_frames_after_end ~cleanup:false )
    ; ( "late frames on a stream whose response ended, no longer tracked"
      , `Quick
      , test_late_frames_after_end ~cleanup:true )
    ; ( "PUSH_PROMISE on a stream whose response ended"
      , `Quick
      , test_push_promise_after_end ~cleanup:false )
    ; ( "PUSH_PROMISE on a stream whose response ended, no longer tracked"
      , `Quick
      , test_push_promise_after_end ~cleanup:true )
    ; "reading a response body after a reset", `Quick, test_read_after_reset
    ; ( "schedule read when data is already available"
      , `Quick
      , test_schedule_read_with_data_available )
    ; ( "a stream error before the end of the body"
      , `Quick
      , test_stream_error_before_body_end )
    ; ( "chunks that wait before the first read"
      , `Quick
      , test_read_many_waiting_chunks )
    ; "cancel a request", `Quick, test_cancel_request
    ; ( "cancel a request of another connection"
      , `Quick
      , test_cancel_request_other_connection )
    ; ( "cancel a request while its response headers arrive"
      , `Quick
      , test_cancel_request_in_continuation )
    ; ( "cancel a request while its body is being written"
      , `Quick
      , test_cancel_request_with_data_in_flight )
    ; ( "cancel a request whose response body is not read"
      , `Quick
      , test_cancel_request_unread_response_body )
    ; ( "cancel a request with a read scheduled"
      , `Quick
      , test_cancel_request_scheduled_read )
    ; ( "cancel a request before its headers are flushed"
      , `Quick
      , test_cancel_request_headers_not_flushed )
    ; ( "cancel a request from its trailers handler"
      , `Quick
      , test_cancel_request_in_trailers_handler )
    ; ( "cancel a request from its response handler"
      , `Quick
      , test_cancel_request_in_response_handler ~end_stream:false )
    ; ( "cancel a request from its response handler, response ended"
      , `Quick
      , test_cancel_request_in_response_handler ~end_stream:true )
    ; ( "cancel a request from a read callback"
      , `Quick
      , test_cancel_request_in_read_callback )
    ; "cancel a request that has ended", `Quick, test_cancel_request_after_end
    ; ( "cancel a request whose response has ended"
      , `Quick
      , test_cancel_request_after_response_end )
    ; "cancel a request after GOAWAY", `Quick, test_cancel_request_after_goaway
    ; ( "connection window: WINDOW_UPDATE at start"
      , `Quick
      , test_connection_window_at_start )
    ; "WINDOW_UPDATE held back", `Quick, test_window_updates_held_back
    ; ( "WINDOW_UPDATE, connection window smaller than the streams'"
      , `Quick
      , test_window_updates_small_connection_window )
    ; ( "connection window larger than the streams'"
      , `Quick
      , test_connection_window_larger_than_streams )
    ; ( "connection window equal to the streams'"
      , `Quick
      , test_connection_window_equal_to_streams )
    ; ( "late frames with the largest connection window"
      , `Quick
      , test_largest_connection_window_late_frames )
    ; "a frame too large", `Quick, test_frame_too_large
    ; ( "errors before the end of the input, however it is cut"
      , `Quick
      , test_errors_before_eof )
    ; ( "a window size change and a closed stream"
      , `Quick
      , test_initial_window_size_closed_stream )
    ; ( "streams with nothing to send leave the queue"
      , `Quick
      , test_streams_with_nothing_to_send )
    ; ( "stream blocked by flow control"
      , `Quick
      , test_stream_blocked_by_flow_control )
    ; ( "streams waiting when priorities start"
      , `Quick
      , test_streams_waiting_when_priorities_start )
    ; ( "several streams in one write operation"
      , `Quick
      , test_several_streams_in_one_write )
    ; ( "request body larger than its buffer"
      , `Quick
      , test_request_body_larger_than_buffer )
    ; "trailers", `Quick, test_trailers
    ; ( "trailers in a CONTINUATION frame, empty HEADERS fragment"
      , `Quick
      , test_trailers_empty_fragment )
    ; "request with END_STREAM on HEADERS", `Quick, test_request_end_stream
    ; ( "request with END_STREAM on HEADERS after a request that yields"
      , `Quick
      , test_request_end_stream_after_yield )
    ; ( "request with END_STREAM on HEADERS and CONTINUATION frames"
      , `Quick
      , test_request_end_stream_continuation )
    ; ( "request with END_STREAM on HEADERS, full exchange"
      , `Quick
      , test_request_end_stream_exchange )
    ; ( "request with END_STREAM on HEADERS, server sends RST_STREAM"
      , `Quick
      , test_request_end_stream_rst_stream )
    ; ( "request without END_STREAM on HEADERS by default"
      , `Quick
      , test_request_no_end_stream_by_default )
    ; ( "request with END_STREAM on HEADERS, cancelled"
      , `Quick
      , test_request_end_stream_cancel )
    ; ( "request with END_STREAM on HEADERS, GOAWAY"
      , `Quick
      , test_request_end_stream_goaway )
    ]
end

let () =
  Alcotest.run
    "ocaml-h2 unit tests"
    [ "client_connection", Client_connection_tests.suite ]
