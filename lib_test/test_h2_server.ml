open Test_common
open H2
open H2__

module Server_connection_tests = struct
  open Server_connection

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

  let default_request_handler reqd =
    Reqd.respond_with_string reqd (Response.create `OK) ""

  let test_initial_reader_state () =
    let t = create default_request_handler in
    Alcotest.(check read_operation)
      "A new reader wants input"
      `Read
      (next_read_operation t)

  let test_reader_is_closed_after_eof () =
    let t = create default_request_handler in
    let c = read_eof t Bigstringaf.empty ~off:0 ~len:0 in
    Alcotest.(check int) "read_eof with no input returns 0" 0 c;
    Alcotest.(check read_operation)
      "Shutting down a reader closes it"
      `Close
      (next_read_operation t);
    let t = create default_request_handler in
    let c = read t Bigstringaf.empty ~off:0 ~len:0 in
    Alcotest.(check int) "read with no input returns 0" 0 c;
    let c = read_eof t Bigstringaf.empty ~off:0 ~len:0 in
    Alcotest.(check int) "read_eof with no input returns 0" 0 c;
    Alcotest.(check read_operation)
      "Shutting down a reader closes it"
      `Close
      (next_read_operation t)

  let preface ?(settings = []) () =
    let writer = Serialize.Writer.create 0x400 in
    Serialize.Writer.write_connection_preface writer settings;
    Faraday.serialize_to_string (Serialize.Writer.faraday writer)

  let empty_preface = preface ()

  let handle_preface ?settings t =
    let preface = preface ?settings () in
    let preface_len = String.length preface in
    let preface = read t (bs_of_string preface) ~off:0 ~len:preface_len in
    Alcotest.(check int)
      "read preface returns preface length"
      preface_len
      preface;
    match next_write_operation t with
    | `Write iovecs ->
      let iovec_len = IOVec.lengthv iovecs in
      Alcotest.(check bool "Write more than 0" true (iovec_len > 0));
      report_write_result t (`Ok iovec_len)
    | _ ->
      Alcotest.fail
        "Expected state machine to issue a write operation after seeing the \
         connection preface."

  let create_and_handle_preface ?settings ?error_handler ?config request_handler
    =
    let t = create ?config ?error_handler request_handler in
    handle_preface ?settings t;
    t

  let read_string t str =
    let len = String.length str in
    let input = Bigstringaf.of_string str ~off:0 ~len in
    let c = read t input ~off:0 ~len in
    Alcotest.(check int) "read consumes all input" len c

  let request_to_string ?body request =
    let has_body = match body with None -> false | Some _ -> true in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let writer = Serialize.Writer.create 0x400 in
    let frame_info =
      Writer.make_frame_info
        ~flags:
          (if has_body
           then Flags.default_flags
           else Flags.(default_flags |> set_end_stream))
        1l
    in
    Serialize.Writer.write_request_headers
      writer
      hpack_encoder
      ~priority:Priority.default_priority
      frame_info
      request;
    Faraday.serialize_to_string (Serialize.Writer.faraday writer)

  let read_request ?body t request =
    let request_string = request_to_string ?body request in
    read_string t request_string

  let response_to_string t ?body response =
    let has_body = match body with None -> false | Some _ -> true in
    let writer = Serialize.Writer.create 0x400 in
    let frame_info =
      Writer.make_frame_info
        ~flags:
          (if has_body
           then Flags.default_flags
           else Flags.(default_flags |> set_end_stream))
        1l
    in
    Serialize.Writer.write_response_headers
      writer
      t.hpack_encoder
      frame_info
      response;
    (match body with
    | None -> ()
    | Some body ->
      Serialize.Writer.write_data
        writer
        { frame_info with flags = Flags.(default_flags |> set_end_stream) }
        body);
    Faraday.serialize_to_string (Serialize.Writer.faraday writer)

  let write_string t ?(msg = "frames written") str =
    let len = String.length str in
    Alcotest.(check (option string))
      msg
      (Some (str |> hex_of_string))
      (next_write_operation t
      |> Write_operation.to_write_as_string
      |> Option.map hex_of_string);
    report_write_result t (`Ok len)

  let write_response t ?body response =
    let response_string = response_to_string t ?body response in
    write_string t ~msg:"Response written" response_string

  let write_eof t = report_write_result t `Closed

  let ready_to_read t =
    Alcotest.check
      read_operation
      "Reader wants to read"
      `Read
      (next_read_operation t)

  let writer_yields t =
    Alcotest.check
      write_operation
      "Writer yields"
      `Yield
      (next_write_operation t)

  let writer_closed ?(unread = 0) t =
    Alcotest.(check write_operation)
      "Next operation should be `Close"
      (`Close unread)
      (next_write_operation t)

  let error_handler ?request:_ error handle =
    let message =
      match error with
      | `Exn exn -> Printexc.to_string exn
      | (#Status.client_error | #Status.server_error) as error ->
        Status.to_string error
    in
    let body = handle Headers.empty in
    Body.Writer.write_string body message;
    Body.Writer.close body

  let test_reading_malformed_frame ?(is_failure = false) wire () =
    let t = create_and_handle_preface ~error_handler default_request_handler in
    let len = String.length wire in
    let bs = Bigstringaf.of_string ~off:0 ~len wire in
    let c = read_eof t bs ~off:0 ~len in
    if is_failure
    then (
      Alcotest.(check int)
        "read_eof with a frame too large reads its header"
        9
        c;
      match Reader.next t.reader with
      | `Error _ ->
        Alcotest.(check pass)
          "bad input triggers an `Error` in the parser state"
          ()
          ()
      | _ -> Alcotest.fail "expected parser to be in an error state")
    else (
      Alcotest.(check int) "read_eof with invalid reads the whole frame" len c;
      Alcotest.check
        read_operation
        "Shutting down a reader closes it"
        `Close
        (Reader.next t.reader))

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
                Headers.(
                  of_list [ ":method", "GET"; ":scheme", "https"; ":path", "/" ])
            )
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

  let test_send_frame_after_padded_frame () =
    let t = create_and_handle_preface ~error_handler default_request_handler in
    let headers, continuation = header_and_continuation_frames in
    let padding = Bigstringaf.of_string ~off:0 ~len:10 "0123456789" in
    let headers_wire = Test_common.serialize_frame ~padding headers in
    let headers_length = Bigstringaf.length headers_wire in
    let continuation_wire = Test_common.serialize_frame continuation in
    let continuation_length = Bigstringaf.length continuation_wire in
    let read_headers = read t ~off:0 ~len:headers_length headers_wire in
    Alcotest.(check int)
      "Read the entire first frame"
      headers_length
      read_headers;
    let read_continuation =
      read t ~off:0 ~len:continuation_length continuation_wire
    in
    Alcotest.(check int)
      "Read the entire second frame"
      continuation_length
      read_continuation

  let read_frames conn frames =
    List.iter
      (fun frame ->
         let frame_wire = Test_common.serialize_frame frame in
         let frame_length = Bigstringaf.length frame_wire in
         let read_frame = read conn ~off:0 ~len:frame_length frame_wire in
         Alcotest.(check int) "Read the entire frame" frame_length read_frame)
      frames

  let check_response conn =
    match next_write_operation conn with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      let frame = List.hd frames in
      Alcotest.(check int)
        "Next write operation is a HEADERS frame"
        (Frame.FrameType.serialize Headers)
        Frame.(frame.frame_header.frame_type |> FrameType.serialize);
      let iovec_len = IOVec.lengthv iovecs in
      report_write_result conn (`Ok iovec_len);
      writer_yields conn;
      ready_to_read conn
    | _ ->
      Alcotest.fail
        "Expected state machine to issue a write operation after seeing \
         headers."

  let test_continuation_frame () =
    let t = create_and_handle_preface ~error_handler default_request_handler in
    let headers, continuation = header_and_continuation_frames in
    read_frames t [ headers; continuation ];
    write_response t (Response.create `OK);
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
    check_response t

  let test_continuation_frame_another_stream () =
    let t = create_and_handle_preface ~error_handler default_request_handler in
    let headers, continuation = header_and_continuation_frames in
    let continuation =
      { continuation (* continuation header on a different stream *) with
        frame_header = { continuation.frame_header with stream_id = 3l }
      }
    in
    read_frames t [ headers; continuation ];
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      let frame = List.hd frames in
      Alcotest.(check int)
        "Next write operation is a GOAWAY frame"
        (Frame.FrameType.serialize GoAway)
        Frame.(frame.frame_header.frame_type |> FrameType.serialize);
      let iovec_len = IOVec.lengthv iovecs in
      report_write_result t (`Ok iovec_len);
      writer_closed t;
      Alcotest.(check bool) "Connection is shutdown" true (is_closed t)
    | _ ->
      Alcotest.fail
        "Expected state machine to issue a write operation after seeing a \
         malformed CONTINUATION frame."

  let test_read_frame_size_error () =
    let max_length = String.length (preface ()) in
    let config = { Config.default with read_buffer_size = max_length } in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let headers =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = Headers
          }
      ; frame_payload =
          Frame.Headers
            ( Priority.default_priority
            , encode_headers
                hpack_encoder
                Headers.(
                  of_list
                    [ ":method", "GET"
                    ; ":scheme", "https"
                    ; ":path", "/"
                    ; ( "some_really_long_header_name"
                      , "some_really_long_header_value" )
                    ]) )
      }
    in
    let frame_wire = Test_common.serialize_frame headers in
    let frame_length = Bigstringaf.length frame_wire in
    Alcotest.(check bool)
      "Frame payload is surely over the max length"
      true
      (frame_length > max_length);
    let t =
      create_and_handle_preface ~config ~error_handler default_request_handler
    in
    let read1 = read t ~off:0 ~len:max_length frame_wire in
    Alcotest.(check int) "only read the frame header" 9 read1;
    let read2 = read t ~off:9 ~len:(max_length - 9) frame_wire in
    Alcotest.(check int) "advances over fed input" (max_length - 9) read2;
    let read3 =
      read t ~off:(read1 + read2) ~len:(frame_length - max_length) frame_wire
    in
    Alcotest.(check int)
      "advances over more input"
      (frame_length - max_length)
      read3;
    Alcotest.check
      read_operation
      "Reader wants to read"
      `Read
      (Reader.next t.reader);
    (* #2 *)
    let t =
      create_and_handle_preface ~config ~error_handler default_request_handler
    in
    let read1 = read t ~off:0 ~len:max_length frame_wire in
    Alcotest.(check int) "only read the frame header" 9 read1;
    let read2 = read t ~off:9 ~len:(max_length - 9) frame_wire in
    Alcotest.(check int) "advances over fed input" (max_length - 9) read2;
    (* Read buffer advanced, contents are not the same anymore. *)
    let read3 =
      read_eof
        t
        ~off:(read1 + read2)
        ~len:
          (frame_length
          - max_length
          -
          (* random *)
          5)
        frame_wire
    in
    Alcotest.(check int)
      "advances over more input"
      (frame_length
      - max_length
      -
      (* random *)
      5)
      read3;
    Alcotest.check
      read_operation
      "There was a connection error of type FRAME_SIZE_ERROR"
      (`Error Error.(ConnectionError (FrameSizeError, "")))
      (Reader.next t.reader)

  let test_read_frame_size_error_priority_frame () =
    let max_length = String.length empty_preface in
    let config = { Config.default with read_buffer_size = max_length } in
    let t =
      create_and_handle_preface ~config ~error_handler default_request_handler
    in
    let frame_header_wire =
      "000025020000000001" |> string_of_hex |> bs_of_string
    in
    let frame_payload_wire =
      "6365727461696E6C7900000000000000000000000000000000000000000000000000000000"
      |> string_of_hex
      |> bs_of_string
    in
    let frame_payload_length = Bigstringaf.length frame_payload_wire in
    Alcotest.(check bool)
      "Frame payload is surely over the max length"
      true
      (frame_payload_length > max_length);
    let read1 = read t ~off:0 ~len:9 frame_header_wire in
    Alcotest.(check int) "read only the frame header" 9 read1;
    Alcotest.check
      read_operation
      "There was a stream error of type FRAME_SIZE_ERROR"
      (`Error Error.(StreamError (1l, FrameSizeError)))
      (Reader.next t.reader);
    (* payload length declared in the frame header *)
    let bytes_to_skip = ref 0x25 in
    let read2 = read t ~off:0 ~len:max_length frame_payload_wire in
    Alcotest.(check int)
      "keeps advancing over bad input (payload length)"
      max_length
      read2;
    bytes_to_skip := !bytes_to_skip - read2;
    let read3 = read t ~off:read2 ~len:!bytes_to_skip frame_payload_wire in
    Alcotest.(check int) "Read last bytes of payload" !bytes_to_skip read3;
    bytes_to_skip := !bytes_to_skip - read3;
    Alcotest.(check int) "No more to read" 0 !bytes_to_skip;
    Alcotest.check
      read_operation
      "Stream Error is not reported again, reader wants to read now"
      `Read
      (Reader.next t.reader)

  let test_preface_read_with_more_frames () =
    let t = create ~error_handler default_request_handler in
    let headers, _ = header_and_continuation_frames in
    let frame_wire = Test_common.serialize_frame headers in
    let frame_length = Bigstringaf.length frame_wire in
    let preface_length = String.length empty_preface in
    let preface_and_headers =
      Bigstringaf.create (frame_length + preface_length)
    in
    let preface_headers_length = Bigstringaf.length preface_and_headers in
    Bigstringaf.blit_from_string
      empty_preface
      ~src_off:0
      preface_and_headers
      ~dst_off:0
      ~len:preface_length;
    Bigstringaf.blit
      frame_wire
      ~src_off:0
      preface_and_headers
      ~dst_off:preface_length
      ~len:frame_length;
    let read_preface =
      read t preface_and_headers ~off:0 ~len:preface_headers_length
    in
    Alcotest.(check int)
      "read preface returns preface length"
      (preface_length + frame_length)
      read_preface;
    Alcotest.check
      read_operation
      "Reader wants to read"
      `Read
      (next_read_operation t)

  let test_settings_frame_unsigned () =
    let settings =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 0l
          ; flags = Flags.default_flags
          ; frame_type = Settings
          }
      ; frame_payload =
          Frame.Settings Settings.[ InitialWindowSize (Int32.shift_left 1l 31) ]
      }
    in
    let frame_wire = Test_common.serialize_frame settings in
    match parse_frames_bigstring frame_wire with
    | [ { Frame.frame_payload = Settings [ Settings.InitialWindowSize v ]; _ } ]
      ->
      (* The protocol says it should read a uint32 here, but because the
       * largest value it accepts is 2^31 - 1 we work around that by checking
       * for negative numbers (that have overflown). We avoid adding a new
       * dependency this way, but if we ever want to support it at least we
       * have this test. *)
      Alcotest.(check int32)
        "Window Size value roundtrips in a signed fashion"
        (Int32.shift_left (-1l) 31)
        v
    | _ -> Alcotest.fail "Expected frame to parse successfully."

  let test_large_settings_values () =
    (* Serialized as 0xffffffff, the largest value a setting can have. *)
    let largest = Int32.to_int 0xffff_ffffl in
    let handled = ref false in
    let t =
      create_and_handle_preface
        ~settings:
          Settings.[ HeaderTableSize largest; MaxHeaderListSize largest ]
        (fun reqd ->
           handled := true;
           default_request_handler reqd)
    in
    read_request t (Request.create ~scheme:"http" `GET "/");
    Alcotest.(check bool) "Request handled" true !handled;
    match next_write_operation t with
    | `Write _ -> ()
    | _ -> Alcotest.fail "Expected the response to be written"

  (* The streams in the scheduler's queue at the root: its priority queue,
   * or, until a stream has a priority of its own, its [ready] queue. *)
  let root_queue t =
    let open Scheduler in
    let (Connection root) = t.streams in
    if root.prioritized
    then PriorityQueue.to_list root.children
    else
      Queue.fold (fun acc node -> (stream_id node, node) :: acc) [] root.ready
      |> List.rev

  let test_open_existing_stream () =
    let t = create_and_handle_preface ~error_handler default_request_handler in
    let priority =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = Priority
          }
      ; frame_payload = Frame.Priority Priority.default_priority
      }
    in
    read_frames t [ priority ];
    let open Scheduler in
    let root_children = root_queue t in
    Alcotest.(check (list int32))
      "Stream has been added to the priority tree"
      [ 1l ]
      (List.map fst root_children);
    let (Stream { descriptor = old_reqd; _ }) =
      root_children |> List.hd |> snd
    in
    let headers, _ = header_and_continuation_frames in
    let headers =
      { headers with
        Frame.frame_header =
          { headers.frame_header with
            flags = Flags.(default_flags |> set_end_header |> set_end_stream)
          }
      }
    in
    read_frames t [ headers ];
    let open Scheduler in
    let new_root_children = root_queue t in
    let (Stream { descriptor; _ }) = new_root_children |> List.hd |> snd in
    Alcotest.(check (list int32))
      "Priority tree still only contains one stream"
      [ 1l ]
      (new_root_children |> List.map fst);
    Alcotest.(check bool) "Reqd is the same" true (old_reqd == descriptor)

  let data_request_handler reqd =
    Reqd.respond_with_string reqd (Response.create `OK) "Some data"

  (* The lengths of the DATA frames in [wire], read from the frame headers
   * alone: a frame larger than SETTINGS_MAX_FRAME_SIZE would not parse. *)
  let data_frame_lengths wire =
    let rec go off acc =
      if off + 9 > String.length wire
      then List.rev acc
      else
        let len =
          (Char.code wire.[off] lsl 16)
          lor (Char.code wire.[off + 1] lsl 8)
          lor Char.code wire.[off + 2]
        in
        let acc = if Char.code wire.[off + 3] = 0 then len :: acc else acc in
        go (off + 9 + len) acc
    in
    go 0 []

  let test_peer_max_frame_size () =
    (* From RFC7540§4.2:
     *   An endpoint MUST send an error code of FRAME_SIZE_ERROR if a frame
     *   exceeds the size defined in SETTINGS_MAX_FRAME_SIZE [...].
     *
     * [read_buffer_size] is the largest frame that the server accepts. The
     * largest frame it may send is the client's SETTINGS_MAX_FRAME_SIZE:
     * 16,384 octets until the client says otherwise. *)
    let config = { Config.default with read_buffer_size = 65536 } in
    let largest settings =
      let t =
        create_and_handle_preface ?settings ~error_handler ~config (fun reqd ->
          Reqd.respond_with_string
            reqd
            (Response.create `OK)
            (String.make 40000 'x'))
      in
      read_request t (Request.create ~scheme:"http" `GET "/");
      let rec written acc =
        match next_write_operation t with
        | `Write iovecs ->
          Server_connection.report_write_result t (`Ok (IOVec.lengthv iovecs));
          written (acc ^ Write_operation.iovecs_to_string iovecs)
        | `Yield | `Close _ -> acc
      in
      List.fold_left max 0 (data_frame_lengths (written ""))
    in
    Alcotest.(check int)
      "The client's SETTINGS don't set it"
      16384
      (largest None);
    Alcotest.(check int)
      "The client's SETTINGS set it"
      32768
      (largest (Some Settings.[ MaxFrameSize 32768 ]))

  let test_frames_after_connection_error () =
    (* A PING on a stream, a connection error, then a request, in the same
     * read: the request is not processed (RFC7540§5.4.1). *)
    let handler_called = ref false in
    let t =
      create_and_handle_preface ~error_handler (fun _ -> handler_called := true)
    in
    read_string
      t
      ("\x00\x00\x08\x06\x00\x00\x00\x00\x01"
      ^ String.make 8 'p'
      ^ request_to_string (Request.create ~scheme:"http" `GET "/"));
    Alcotest.(check bool)
      "No request after the connection error"
      false
      !handler_called

  let test_frame_cut_after_connection_error () =
    (* A PING on a stream, a connection error, then a frame cut short by the
     * end of the input, all read at once: the reader closes. *)
    let t = create_and_handle_preface ~error_handler default_request_handler in
    let wire =
      "\x00\x00\x08\x06\x00\x00\x00\x00\x01"
      ^ String.make 8 'p'
      ^ "\x00\x00\x0a\x00\x00\x00\x00\x00\x01"
      ^ "short"
    in
    let len = String.length wire in
    ignore
      (read_eof t (Bigstringaf.of_string wire ~off:0 ~len) ~off:0 ~len : int);
    Alcotest.(check read_operation)
      "Reader closed"
      `Close
      (next_read_operation t)

  let test_empty_headers_frame () =
    (* An empty HEADERS frame, the header block in a CONTINUATION frame. *)
    let handler_called = ref false in
    let t =
      create_and_handle_preface ~error_handler (fun _ -> handler_called := true)
    in
    read_string
      t
      ("\x00\x00\x00\x01\x01\x00\x00\x00\x01"
      ^ "\x00\x00\x03\x09\x04\x00\x00\x00\x01\x82\x86\x84");
    Alcotest.(check bool) "Request handled" true !handler_called

  let test_connection_error_fails_streams () =
    (* A request whose body has not ended, then a connection error: the request
     * fails, and its body ends, where it waited for ever. *)
    let failure = ref None in
    let body_ended = ref false in
    let error_handler ?request:_ error handle =
      failure := Some error;
      Body.Writer.close (handle Headers.empty)
    in
    let request_handler reqd =
      Body.Reader.schedule_read
        (Reqd.request_body reqd)
        ~on_eof:(fun () -> body_ended := true)
        ~on_read:(fun _ ~off:_ ~len:_ -> ())
    in
    let t = create_and_handle_preface ~error_handler request_handler in
    read_string
      t
      (request_to_string ~body:"" (Request.create ~scheme:"http" `POST "/")
      ^ "\x00\x00\x08\x06\x00\x00\x00\x00\x01"
      ^ String.make 8 'p');
    Alcotest.(check bool)
      "The request failed"
      true
      (match !failure with Some `Bad_request -> true | _ -> false);
    Alcotest.(check bool) "Its body ended" true !body_ended

  let test_dependent_stream () =
    let t = create_and_handle_preface ~error_handler data_request_handler in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let headers =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_header |> set_end_stream)
          ; frame_type = Headers
          }
      ; frame_payload =
          Frame.Headers
            ( Priority.default_priority
            , encode_headers
                hpack_encoder
                Headers.(
                  of_list [ ":method", "GET"; ":scheme", "https"; ":path", "/" ])
            )
      }
    in
    let second_headers =
      { Frame.frame_header = { headers.frame_header with stream_id = 3l }
      ; frame_payload =
          Frame.Headers
            ( { Priority.default_priority with stream_dependency = 1l }
            , encode_headers
                hpack_encoder
                Headers.(
                  of_list [ ":method", "GET"; ":scheme", "https"; ":path", "/" ])
            )
      }
    in
    read_frames t [ headers; second_headers ];
    let open Scheduler in
    let (Stream first_stream) = Scheduler.get_node t.streams 1l |> opt_exn in
    let first_stream_children =
      first_stream.children |> PriorityQueue.to_list
    in
    Alcotest.(check (list int32))
      "Stream 3 has been added to the priority tree"
      [ 3l ]
      (List.map fst first_stream_children);
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "HEADERS frames are flushed immediately, along with DATA for stream 1"
        Frame.FrameType.(List.map serialize [ Headers; Headers; Data ])
        (frames
        |> List.map (fun { Frame.frame_header; _ } ->
          Frame.(frame_header.frame_type |> FrameType.serialize)));
      let data_frame = List.nth frames 2 in
      Alcotest.(check int32)
        "The emitted DATA frame belongs to stream 1"
        1l
        data_frame.frame_header.stream_id;
      Server_connection.report_write_result t (`Ok (IOVec.lengthv iovecs));
      (match next_write_operation t with
      | `Write iovecs ->
        let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
        Alcotest.(check (list int))
          "DATA for stream 3 is flushed next"
          Frame.FrameType.[ serialize Data ]
          (frames
          |> List.map (fun { Frame.frame_header; _ } ->
            Frame.(frame_header.frame_type |> FrameType.serialize)));
        let data_frame = List.hd frames in
        Alcotest.(check int32)
          "The emitted DATA frame belongs to stream 3"
          3l
          data_frame.frame_header.stream_id
      | _ ->
        Alcotest.fail
          "Expected state machine to issue a write operation after seeing \
           headers.")
    | _ ->
      Alcotest.fail
        "Expected state machine to issue a write operation after seeing \
         headers."

  let server_push_request_handler reqd =
    let request = Request.create `GET ~scheme:"http" "/main.css" in
    let pushed_reqd =
      match Reqd.push reqd request with
      | Ok reqd -> reqd
      | Error _ -> Alcotest.fail "Expected `push` to succeed"
    in
    let response = Response.create `OK in
    (* Send the response for / *)
    Reqd.respond_with_string reqd response "Hello";
    (* Send the response for /main.css *)
    Reqd.respond_with_string pushed_reqd response "Hello"

  let test_server_push () =
    let t =
      create_and_handle_preface ~error_handler server_push_request_handler
    in
    let request = Request.create ~scheme:"https" `GET "/" in
    (* This calls the request handler. We then expect to receive at least 3
     * frames: 1 HEADERS frame for the response, a PUSH_PROMISE frame for the
     * pushed request and its respective HEADERS frame. *)
    read_request t request;
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "Next write operation surfaces writes for the PUSH_PROMISE frame and \
         HEADERS / DATA"
        List.(
          map
            (fun { Frame.frame_header; _ } ->
               Frame.FrameType.serialize frame_header.frame_type)
            frames)
        List.(
          map
            Frame.FrameType.serialize
            Frame.FrameType.[ PushPromise; Headers; Headers; Data ]);
      let (Stream pushed_stream) = opt_exn (Scheduler.get_node t.streams 2l) in
      Alcotest.(check int32)
        "Pushed stream has a stream dependency on the parent stream"
        1l
        pushed_stream.priority.stream_dependency;
      let iovec_len = IOVec.lengthv iovecs in
      report_write_result t (`Ok iovec_len);
      (match next_write_operation t with
      | `Write iovecs ->
        let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
        let frame = List.hd frames in
        Alcotest.(check int)
          "Next write operation surfaces the last DATA frame"
          Frame.FrameType.(serialize frame.frame_header.frame_type)
          Frame.FrameType.(serialize Data);
        Alcotest.(check int32)
          "The last DATA frame is for the server-pushed stream"
          2l
          frame.frame_header.stream_id;
        let iovec_len = IOVec.lengthv iovecs in
        report_write_result t (`Ok iovec_len);
        writer_yields t;
        ready_to_read t
      | _ ->
        Alcotest.fail
          "Expected state machine to issue a write operation after seeing \
           headers.")
    | _ ->
      Alcotest.fail
        "Expected state machine to issue a write operation after seeing \
         headers."

  (* data frame with invalid amount of padding *)
  let w = string_of_hex "00000400080000000104AAAAAA"

  (* data frame with frame size error *)
  let w2 =
    string_of_hex "0080000008000000020648656C6C6F2C20776F726C6421686F77647921"

  (* priority frame with (stream error of) frame size error - header declares 4
   * bytes of payload, not yet totally available on the buffer. *)
  let w3 = string_of_hex "0000040200000000018000"

  (* Testing for https://github.com/inhabitedtype/angstrom/pull/166 *)
  let test_reading_just_header wire () =
    let t = create_and_handle_preface ~error_handler default_request_handler in
    let wire = bs_of_string wire in
    let wire_length = Bigstringaf.length wire in
    let c = read t wire ~off:0 ~len:wire_length in
    Alcotest.(check int) "read with invalid payload reads only the header" 9 c;
    Alcotest.check
      read_operation
      "Reader wants more input to advance and report the stream error"
      `Read
      (Reader.next t.reader);
    let t = create_and_handle_preface ~error_handler default_request_handler in
    let c = read_eof t wire ~off:0 ~len:wire_length in
    (* Difference between this test and the one above is `read_eof` vs `read` *)
    Alcotest.(check int)
      "read_eof with invalid payload reads only the header"
      9
      c;
    Alcotest.check
      read_operation
      "Shutting down a reader closes it"
      (`Error Error.(StreamError (1l, FrameSizeError)))
      (Reader.next t.reader)

  let test_connect () =
    let error_handler_called = ref false in
    let error_handler ?request:_ error handle =
      error_handler_called := true;
      Alcotest.(check bool) "request was malformed" true (error = `Bad_request);
      let body = handle Headers.empty in
      Body.Writer.write_string body "";
      Body.Writer.close body
    in
    let t = create_and_handle_preface ~error_handler default_request_handler in
    let request =
      Request.create
        ~headers:Headers.(of_list [ ":authority", "foo.com:8080" ])
        ~scheme:"https"
        `CONNECT
        "/"
    in
    read_request t request;
    write_response t (Response.create `OK);
    writer_yields t;
    Alcotest.(check bool)
      "error handler was not called"
      false
      !error_handler_called

  (* Requests with headers that RFC9113§8.2 makes malformed reach the error
     handler, not the request handler. *)
  let test_invalid_request_headers () =
    List.iter
      (fun (what, headers, malformed) ->
         let error_handler_called = ref false in
         let request_handler_called = ref false in
         let error_handler ?request:_ error handle =
           error_handler_called := true;
           Alcotest.(check bool)
             "request was malformed"
             true
             (error = `Bad_request);
           let body = handle Headers.empty in
           Body.Writer.close body
         in
         let request_handler reqd =
           request_handler_called := true;
           Reqd.respond_with_string reqd (Response.create `OK) ""
         in
         let t = create_and_handle_preface ~error_handler request_handler in
         read_request
           t
           (Request.create
              ~headers:(Headers.of_list headers)
              ~scheme:"https"
              `GET
              "/");
         Alcotest.(check (pair bool bool))
           what
           (malformed, not malformed)
           (!error_handler_called, !request_handler_called))
      [ "a value with CR and LF", [ "x-a", "b\r\nx-b: c" ], true
      ; "a value with NUL", [ "x-a", "b\000c" ], true
      ; "a name with a space", [ "x a", "b" ], true
      ; "upgrade", [ "upgrade", "websocket" ], true
      ; "bytes from 0x80 in a value", [ "x-a", "caf\xc3\xa9" ], false
      ]

  let test_connect_malformed () =
    let error_handler_called = ref false in
    let error_handler ?request:_ error handle =
      error_handler_called := true;
      Alcotest.(check bool) "request was malformed" true (error = `Bad_request);
      let body = handle Headers.empty in
      Body.Writer.write_string body "";
      Body.Writer.close body
    in
    let t = create_and_handle_preface ~error_handler default_request_handler in
    (* CONNECT is malformed if it doesn't include the `:authority`
     * pseudo-header. Additionally, the `:scheme` and `:path` pseudo-headers
     * must be omitted, but we take care of that when serializing. See
     * RFC7540§8.3. *)
    let request = Request.create ~scheme:"https" `CONNECT "/" in
    read_request t request;
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      let frame = List.hd frames in
      Alcotest.(check int)
        "Next write operation is a HEADERS frame"
        (Frame.FrameType.serialize Headers)
        Frame.(frame.frame_header.frame_type |> FrameType.serialize);
      let iovec_len = IOVec.lengthv iovecs in
      report_write_result t (`Ok iovec_len);
      Alcotest.(check bool)
        "error handler was called"
        true
        !error_handler_called
    | _ ->
      Alcotest.fail
        "Expected state machine to issue a write operation after seeing \
         headers."

  let test_client_max_concurrent_streams () =
    (* From RFC7540§5.1.2: [...] clients specify the maximum number of
     * concurrent streams the server can initiate, and servers specify the
     * maximum number of concurrent streams the client can initiate.
     *
     * Note: in this test, the client is saying the server is not allowed to
     * initiate streams. The client, however, is. *)
    let t =
      create_and_handle_preface
        ~settings:[ MaxConcurrentStreams 0l ]
        ~error_handler
        default_request_handler
    in
    let request = Request.create ~scheme:"https" `GET "/" in
    read_request t request;
    write_response t (Response.create `OK)

  let streaming_handler ?(flush = false) response writes reqd =
    let request_body = Reqd.request_body reqd in
    Body.Reader.close request_body;
    let body =
      Reqd.respond_with_streaming ~flush_headers_immediately:flush reqd response
    in
    let rec write writes =
      match writes with
      | [] -> Body.Writer.close body
      | w :: ws ->
        Body.Writer.write_string body w;
        Body.Writer.flush body (function
          | `Closed -> assert false
          | `Written -> write ws)
    in
    write writes

  let test_empty_fixed_streaming_response () =
    let request = Request.create ~scheme:"http" `GET "/" in
    let response =
      Response.create `OK ~headers:(Headers.of_list [ "content-length", "0" ])
    in
    let t =
      create_and_handle_preface ~error_handler (streaming_handler response [])
    in
    read_request t request;
    write_response t ~body:"" response;
    writer_yields t

  let test_h2c () =
    let settings_payload = Settings.[ EnablePush 0; MaxConcurrentStreams 2l ] in
    let f = Faraday.create 100 in
    Settings.write_settings_payload f settings_payload;
    let serialized_settings = Faraday.serialize_to_string f in
    let request_handler_called = ref false in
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
        (fun _ -> request_handler_called := true)
    with
    | Ok t ->
      Alcotest.(check bool)
        "Request handler called"
        true
        !request_handler_called;
      Alcotest.(check bool)
        "Connection settings were set as per the incoming settings"
        true
        (t.settings
        = { Settings.default with
            enable_push = false
          ; max_concurrent_streams = 2l
          });
      (match next_write_operation t with
      | `Write iovecs ->
        let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
        let frame = List.hd frames in
        Alcotest.(check int)
          "Next write operation is a SETTINGS frame (server connection preface)"
          (Frame.FrameType.serialize Settings)
          Frame.(frame.frame_header.frame_type |> FrameType.serialize)
      | _ ->
        Alcotest.fail
          "Expected state machine to issue a write operation after seeing \
           headers.")
    | Error msg -> Alcotest.fail msg

  let test_nonzero_content_length_no_data_frames () =
    let error_called = ref false in
    let error_handler ?request:_ error start_response =
      error_called := true;
      Alcotest.(check bool) "bad request" true (error = `Bad_request);
      let body = start_response Headers.empty in
      Body.Writer.close body
    in
    let request =
      Request.create
        ~headers:(Headers.of_list [ "content-length", "1234" ])
        ~scheme:"http"
        `GET
        "/"
    in
    let t =
      create_and_handle_preface ~error_handler (fun _ ->
        Alcotest.fail "should reject request")
    in
    read_request t request;
    Alcotest.(check bool) "error handler called" true !error_called;
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "400 response and RST_STREAM sent"
        Frame.FrameType.
          [ serialize Headers; serialize Data; serialize RSTStream ]
        (List.map
           (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
              Frame.FrameType.serialize frame_type)
           frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      writer_yields t
    | _ -> Alcotest.fail "Expected error response write"

  let test_unexpected_eof () =
    let t = create_and_handle_preface ~error_handler default_request_handler in
    let request = Request.create ~scheme:"http" `GET "/" in
    read_request t request;
    write_eof t;
    writer_closed t ~unread:10

  let test_read_frame_size_error_unknown_frame () =
    (* Enough for a frame header *)
    let max_length = String.length (preface ()) in
    let config = { Config.default with read_buffer_size = max_length } in
    let t =
      create_and_handle_preface ~config ~error_handler default_request_handler
    in
    let frame =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = Unknown 80
          }
      ; frame_payload =
          Frame.Unknown
            (80, Bigstringaf.of_string ~off:0 ~len:40 (String.make 40 'a'))
      }
    in
    let frame_wire = Test_common.serialize_frame frame in
    let frame_length = Bigstringaf.length frame_wire in
    Alcotest.(check bool)
      "Frame payload is surely over the max length"
      true
      (frame_length > max_length);
    let read1 = read t ~off:0 ~len:max_length frame_wire in
    Alcotest.(check int) "only read the frame header" 9 read1;
    let read2 = read t ~off:9 ~len:(max_length - 9) frame_wire in
    Alcotest.(check int) "advances over fed input" (max_length - 9) read2;
    let read3 =
      read t ~off:(read1 + read2) ~len:(frame_length - max_length) frame_wire
    in
    Alcotest.(check int)
      "advances over more input"
      (frame_length - max_length)
      read3;
    Alcotest.check
      read_operation
      "Reader wants to read, unknown frame type is ignored"
      `Read
      (Reader.next t.reader)

  (* A frame larger than SETTINGS_MAX_FRAME_SIZE is a connection error, on a
     stream too, but for PRIORITY. *)
  let test_frame_too_large () =
    List.iter
      (fun (name, frame_type, stream_id, expected) ->
         let t =
           create_and_handle_preface ~error_handler default_request_handler
         in
         let header = Bytes.make 9 '\000' in
         (* 16,385 bytes, one more than the default. *)
         Bytes.set header 1 '\x40';
         Bytes.set header 2 '\x01';
         Bytes.set header 3 (Char.chr frame_type);
         Bytes.set header 8 (Char.chr stream_id);
         let header = bs_of_string (Bytes.to_string header) in
         let read = read t header ~off:0 ~len:9 in
         Alcotest.(check int) (name ^ ": the header is read") 9 read;
         Alcotest.check
           read_operation
           (name ^ ": the error")
           (`Error expected)
           (Reader.next t.reader))
      (let connection = Error.(ConnectionError (FrameSizeError, "")) in
       [ "DATA", 0, 1, connection
       ; "HEADERS", 1, 1, connection
       ; ("PRIORITY", 2, 1, Error.(StreamError (1l, FrameSizeError)))
       ; "PRIORITY on stream 0", 2, 0, connection
       ; "RST_STREAM", 3, 1, connection
       ; "SETTINGS", 4, 0, connection
       ; "PUSH_PROMISE", 5, 1, connection
       ; "PING", 6, 0, connection
       ; "PING on stream 1", 6, 1, connection
       ; "GOAWAY", 7, 0, connection
       ; "GOAWAY on stream 1", 7, 1, connection
       ; "WINDOW_UPDATE", 8, 0, connection
       ; "WINDOW_UPDATE on stream 1", 8, 1, connection
       ; "CONTINUATION", 9, 1, connection
       ; "an unknown type", 80, 1, connection
       ])

  let test_reading_request_body () =
    let body_read_called = ref false in
    let body_eof_called = ref false in
    let request = Request.create ~scheme:"http" `GET "/" in
    let response =
      Response.create `OK ~headers:(Headers.of_list [ "content-length", "0" ])
    in
    let request_handler reqd =
      let request_body = Reqd.request_body reqd in
      Body.Reader.schedule_read
        request_body
        ~on_eof:ignore
        ~on_read:(fun _bs ~off:_ ~len:_ ->
          body_read_called := true;
          Alcotest.(check bool)
            "Response body isn't closed (yet) when reading"
            false
            (Body.Reader.is_closed request_body);
          Body.Reader.schedule_read
            ~on_read:(fun _ ~off:_ ~len:_ ->
              Body.Reader.schedule_read
                ~on_read:(fun _ ~off:_ ~len:_ -> ())
                ~on_eof:(fun () ->
                  body_eof_called := true;
                  Reqd.respond_with_string reqd response "")
                request_body)
            ~on_eof:ignore
            request_body)
    in
    let t = create_and_handle_preface ~error_handler request_handler in
    read_request ~body:"request body" t request;
    let data_frame =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = Data
          }
      ; frame_payload = Frame.Data (payload_view_of_string "foo")
      }
    in
    read_frames t [ data_frame ];
    read_frames
      t
      [ { data_frame with
          frame_header =
            { data_frame.frame_header with
              flags = Flags.(default_flags |> set_end_stream)
            }
        }
      ];
    let window_update_and_response_frames =
      next_write_operation t |> Write_operation.to_write_as_string |> Option.get
    in
    report_write_result
      t
      (`Ok (String.length window_update_and_response_frames));
    writer_yields t;
    Alcotest.(check bool)
      "Response body read handler called"
      true
      !body_read_called;
    Alcotest.(check bool)
      "Response body EOF handler called"
      true
      !body_eof_called

  let test_reading_request_body_in_place () =
    let chunks = ref [] in
    let input = ref Bigstringaf.empty in
    let response =
      Response.create `OK ~headers:(Headers.of_list [ "content-length", "0" ])
    in
    let request_handler reqd =
      let request_body = Reqd.request_body reqd in
      let rec on_read bs ~off ~len =
        chunks := (bs == !input, Bigstringaf.substring bs ~off ~len) :: !chunks;
        Body.Reader.schedule_read_in_place request_body ~on_read ~on_eof
      and on_eof () = Reqd.respond_with_string reqd response "" in
      Body.Reader.schedule_read_in_place request_body ~on_eof ~on_read
    in
    let t = create_and_handle_preface ~error_handler request_handler in
    read_request ~body:"foo" t (Request.create ~scheme:"http" `POST "/");
    let wire =
      serialize_frame
        { Frame.frame_header =
            { payload_length = 0
            ; stream_id = 1l
            ; flags = Flags.(default_flags |> set_end_stream)
            ; frame_type = Data
            }
        ; frame_payload = Frame.Data (payload_view_of_string "foo")
        }
    in
    input := wire;
    let len = Bigstringaf.length wire in
    Alcotest.(check int) "Read the entire frame" len (read t wire ~off:0 ~len);
    Alcotest.(check (list (pair bool string)))
      "The chunk, in the input"
      [ true, "foo" ]
      !chunks;
    let window_update_and_response_frames =
      next_write_operation t |> Write_operation.to_write_as_string |> Option.get
    in
    report_write_result
      t
      (`Ok (String.length window_update_and_response_frames));
    writer_yields t

  let test_rst_stream_frames () =
    let t = create_and_handle_preface default_request_handler in
    let request = Request.create ~scheme:"http" `GET "/" in
    read_request ~body:"request body" t request;
    let data_frame =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = Data
          }
      ; frame_payload = Frame.Data (payload_view_of_string "foo")
      }
    in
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
    read_frames t [ data_frame; rst_stream; rst_stream ];
    let window_update_and_response_frames =
      next_write_operation t |> Write_operation.to_write_as_string |> Option.get
    in
    report_write_result
      t
      (`Ok (String.length window_update_and_response_frames));
    writer_yields t

  (* The client resets the stream while the request handler works on it:
   * the handler's response, which comes later, is dropped. *)
  let test_respond_after_reset ~streaming () =
    let reqd = ref None in
    let t = create_and_handle_preface (fun r -> reqd := Some r) in
    read_request t (Request.create ~scheme:"http" `GET "/");
    let rst_stream =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = RSTStream
          }
      ; frame_payload = Frame.RSTStream Error_code.Cancel
      }
    in
    read_frames t [ rst_stream ];
    (match next_write_operation t with
    | `Write iovecs -> report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> ());
    let reqd = Option.get !reqd in
    if streaming
    then (
      let body = Reqd.respond_with_streaming reqd (Response.create `OK) in
      Alcotest.(check bool)
        "The body is closed"
        true
        (Body.Writer.is_closed body);
      Body.Writer.write_string body "dropped";
      Reqd.schedule_trailers reqd (Headers.of_list [ "grpc-status", "0" ]);
      Body.Writer.close body)
    else Reqd.respond_with_string reqd (Response.create `OK) "dropped";
    writer_yields t

  (* A second response, once the first is sent and the stream finished, is an
   * error, as it is while the stream is open. *)
  let test_respond_twice_after_finish () =
    let reqd = ref None in
    let t =
      create_and_handle_preface (fun r ->
        reqd := Some r;
        Reqd.respond_with_string r (Response.create `OK) "")
    in
    read_request t (Request.create ~scheme:"http" `GET "/");
    (match next_write_operation t with
    | `Write iovecs -> report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> Alcotest.fail "Expected the response to be written");
    writer_yields t;
    Alcotest.check_raises
      "A second response fails"
      (Failure "h2.Reqd.respond_with_*: response already complete")
      (fun () ->
         Reqd.respond_with_string (Option.get !reqd) (Response.create `OK) "")

  let test_flow_control () =
    let body_read_called = ref false in
    let request = Request.create ~scheme:"http" `GET "/" in
    let request_handler reqd =
      let request_body = Reqd.request_body reqd in
      Body.Reader.schedule_read
        request_body
        ~on_eof:ignore
        ~on_read:(fun _bs ~off:_ ~len:_ -> body_read_called := true)
    in
    (* A window small enough that the bytes read reach the threshold of the
     * WINDOW_UPDATE frames, half the window. *)
    let config = { Config.default with initial_window_size = 6l } in
    let t = create_and_handle_preface ~config ~error_handler request_handler in
    read_request ~body:"request body" t request;
    let data_frame =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream)
          ; frame_type = Data
          }
      ; frame_payload = Frame.Data (payload_view_of_string "foo")
      }
    in
    read_frames t [ data_frame ];
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "Only writes are WINDOW_UPDATE frames"
        (List.map
           Frame.FrameType.serialize
           Frame.FrameType.[ WindowUpdate; WindowUpdate ])
        (List.map
           (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
              Frame.FrameType.serialize frame_type)
           frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      Alcotest.(check bool) "Response handler called" true !body_read_called;
      writer_yields t
    | _ -> assert false

  let test_flow_control_can_send_empty_data_frame () =
    let request = Request.create ~scheme:"http" `GET "/" in
    let request_handler reqd =
      let response = Response.create `OK in
      let response_body = Reqd.respond_with_streaming reqd response in
      Body.Writer.write_string response_body "hello";
      Body.Writer.flush response_body (function
        | `Closed -> assert false
        | `Written -> Body.Writer.close response_body)
    in
    let t =
      create_and_handle_preface
        ~settings:Settings.[ InitialWindowSize 5l ]
        ~error_handler
        request_handler
    in
    read_request ~body:"request body" t request;
    let data_frame =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream)
          ; frame_type = Data
          }
      ; frame_payload = Frame.Data (payload_view_of_string "foo")
      }
    in
    read_frames t [ data_frame ];
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "Response written"
        (List.map Frame.FrameType.serialize Frame.FrameType.[ Headers; Data ])
        (List.map
           (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
              Frame.FrameType.serialize frame_type)
           frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      (match next_write_operation t with
      | `Write iovecs ->
        let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
        Alcotest.(check (list int))
          "Final 0-length DATA frame is not subject to flow control"
          (List.map Frame.FrameType.serialize Frame.FrameType.[ Data ])
          (List.map
             (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
                Frame.FrameType.serialize frame_type)
             frames);
        report_write_result t (`Ok (IOVec.lengthv iovecs));
        (match next_write_operation t with
        | `Write iovecs ->
          let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
          Alcotest.(check (list int))
            "Unread 3-byte request body refunded on stream close"
            [ Frame.FrameType.serialize WindowUpdate ]
            (List.map
               (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
                  Frame.FrameType.serialize frame_type)
               frames);
          report_write_result t (`Ok (IOVec.lengthv iovecs))
        | _ -> assert false);
        writer_yields t
      | _ -> assert false)
    | _ -> assert false

  (* A response body larger than the stream's flow-control window, closed
   * right after it is written: END_STREAM must wait for the rest of the
   * body. *)
  let test_flow_control_body_closed_with_bytes_pending () =
    let request = Request.create ~scheme:"http" `GET "/" in
    let request_handler reqd =
      let response = Response.create `OK in
      let response_body =
        Reqd.respond_with_streaming
          ~flush_headers_immediately:true
          reqd
          response
      in
      Body.Writer.write_string response_body "helloworld";
      Body.Writer.close response_body
    in
    let t =
      create_and_handle_preface
        ~settings:Settings.[ InitialWindowSize 5l ]
        ~error_handler
        request_handler
    in
    read_request t request;
    let next_frames () =
      match next_write_operation t with
      | `Write iovecs ->
        let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
        report_write_result t (`Ok (IOVec.lengthv iovecs));
        List.map
          (fun { Frame.frame_header; frame_payload } ->
             let { Frame.frame_type; flags; _ } = frame_header in
             Printf.sprintf
               "%d%s%s"
               (Frame.FrameType.serialize frame_type)
               (match frame_payload with
               | Frame.Data bs ->
                 Printf.sprintf " %S" (payload_view_to_string bs)
               | _ -> "")
               (if Flags.test_end_stream flags then " END_STREAM" else ""))
          frames
      | `Yield | `Close _ -> []
    in
    let data ?(end_stream = false) s =
      Printf.sprintf
        "%d %S%s"
        (Frame.FrameType.serialize Data)
        s
        (if end_stream then " END_STREAM" else "")
    in
    Alcotest.(check (list string))
      "The response headers and the first 5 bytes"
      [ string_of_int (Frame.FrameType.serialize Headers); data "hello" ]
      (next_frames ());
    writer_yields t;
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
    Alcotest.(check (list string))
      "The next 5 bytes"
      [ data "world" ]
      (next_frames ());
    Alcotest.(check (list string))
      "END_STREAM"
      [ data ~end_stream:true "" ]
      (next_frames ());
    writer_yields t

  let trailers_request_handler reqd =
    let response = Response.create `OK in
    (* Send the response for / *)
    let response_body = Reqd.respond_with_streaming reqd response in
    Body.Writer.write_string response_body "somedata";
    Body.Writer.flush response_body (function
      | `Closed -> assert false
      | `Written ->
        Reqd.schedule_trailers reqd Headers.(add empty "foo" "bar");
        Body.Writer.close response_body)

  let test_trailers () =
    let t = create ~error_handler trailers_request_handler in
    handle_preface t;
    let headers, _ = header_and_continuation_frames in
    let headers =
      { headers with
        Frame.frame_header =
          { headers.frame_header with
            flags = Flags.(default_flags |> set_end_header |> set_end_stream)
          }
      }
    in
    read_frames t [ headers ];
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      List.iter2
        (fun { Frame.frame_header; _ } (label, frame_type, flags) ->
           Alcotest.(check int)
             ("Next write operation surfaces writes for " ^ label)
             (Frame.FrameType.serialize frame_header.frame_type)
             (Frame.FrameType.serialize frame_type);
           Alcotest.(check int)
             "Correct flags are used"
             frame_header.flags
             flags)
        frames
        Frame.FrameType.
          [ ("HEADERS", Headers, Flags.(set_end_header default_flags))
          ; "DATA", Data, Flags.default_flags
          ];
      let iovec_len = IOVec.lengthv iovecs in
      report_write_result t (`Ok iovec_len);
      (match next_write_operation t with
      | `Write iovecs ->
        let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
        let frame = List.hd frames in
        Alcotest.(check int)
          "Next write operation surfaces the trailers HEADERS frame"
          Frame.FrameType.(serialize Headers)
          Frame.FrameType.(serialize frame.frame_header.frame_type);
        Alcotest.(check int)
          "Last HEADERS frame has END_STREAM and END_HEADERS flag"
          frame.frame_header.flags
          Flags.(set_end_stream (set_end_header default_flags));
        let iovec_len = IOVec.lengthv iovecs in
        report_write_result t (`Ok iovec_len);
        Alcotest.check
          write_operation
          "Writer yields"
          `Yield
          (next_write_operation t);
        Alcotest.check
          read_operation
          "Reader wants to read"
          `Read
          (next_read_operation t)
      | _ ->
        Alcotest.fail
          "Expected state machine to issue a write operation after seeing \
           headers.")
    | _ ->
      Alcotest.fail
        "Expected state machine to issue a write operation after seeing \
         headers."

  let test_reset_stream () =
    let request = Request.create ~scheme:"http" `GET "/" in
    let request_handler reqd =
      Reqd.respond_with_string
        reqd
        (Response.create `Internal_server_error)
        "An error occurred";
      Reqd.report_exn reqd Not_found
    in
    let t = create_and_handle_preface ~error_handler request_handler in
    read_request ~body:"request body" t request;
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "Doesn't send DATA frames after RST_STREAM frames"
        (List.map
           Frame.FrameType.serialize
           Frame.FrameType.[ Headers; RSTStream ])
        (List.map
           (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
              Frame.FrameType.serialize frame_type)
           frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      writer_yields t
    | _ -> assert false

  let test_reset_stream_streaming_response () =
    (* CONNECT is malformed if it doesn't include the `:authority`
     * pseudo-header. Additionally, the `:scheme` and `:path` pseudo-headers
     * must be omitted, but we take care of that when serializing. See
     * RFC7540§8.3. *)
    let request = Request.create ~scheme:"https" `CONNECT "/" in
    let error_handler ?request:_ error handle =
      Alcotest.(check bool) "request was malformed" true (error = `Bad_request);
      let body = handle Headers.empty in
      Body.Writer.write_string body "hi";
      Body.Writer.close body
    in

    let t = create_and_handle_preface ~error_handler default_request_handler in
    read_request ~body:"request body" t request;
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "Doesn't send RST_STREAM frames if the error is `Bad_request"
        (List.map Frame.FrameType.serialize Frame.FrameType.[ Headers; Data ])
        (List.map
           (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
              Frame.FrameType.serialize frame_type)
           frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> assert false

  (* Helpers for tests with several streams and flow control. *)
  let request_on_stream ?(end_stream = false) stream_id request =
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let writer = Serialize.Writer.create 0x400 in
    let flags =
      if end_stream
      then Flags.(set_end_stream default_flags)
      else Flags.default_flags
    in
    Serialize.Writer.write_request_headers
      writer
      hpack_encoder
      ~priority:Priority.default_priority
      (Writer.make_frame_info ~flags stream_id)
      request;
    Faraday.serialize_to_string (Serialize.Writer.faraday writer)

  let data_frame ?(end_stream = false) stream_id len =
    { Frame.frame_header =
        { payload_length = 0
        ; stream_id
        ; flags =
            (if end_stream
             then Flags.(set_end_stream default_flags)
             else Flags.default_flags)
        ; frame_type = Data
        }
    ; frame_payload = Frame.Data (payload_view_of_string (String.make len 'a'))
    }

  let frame_summary frames =
    List.map
      (fun { Frame.frame_header = { frame_type; stream_id; flags; _ }
           ; frame_payload
           } ->
         let end_stream =
           if Flags.test_end_stream flags then " END_STREAM" else ""
         in
         match frame_payload with
         | Frame.RSTStream e ->
           Printf.sprintf
             "RST_STREAM %ld %ld"
             stream_id
             (Error_code.serialize e)
         | Frame.WindowUpdate n ->
           Printf.sprintf "WINDOW_UPDATE %ld %ld" stream_id n
         | Frame.Headers _ ->
           Printf.sprintf "HEADERS %ld%s" stream_id end_stream
         | Frame.Data { len; _ } ->
           Printf.sprintf "DATA %ld %d%s" stream_id len end_stream
         | _ ->
           Printf.sprintf
             "%d %ld"
             (Frame.FrameType.serialize frame_type)
             stream_id)
      frames

  (* The frames written, as [frame_summary] describes them; [] if the writer
   * yields. *)
  let written_frames t =
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      frame_summary frames
    | `Yield | `Close _ -> []

  (* The sum of the WINDOW_UPDATE increments for [stream_id] in [frames]. *)
  let credited frames stream_id =
    List.fold_left
      (fun acc s ->
         match String.split_on_char ' ' s with
         | [ "WINDOW_UPDATE"; id; n ] when id = Int32.to_string stream_id ->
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

  (* A request handler that keeps the request bodies, newest first, and does
   * not read them. *)
  let unread_bodies () =
    let bodies = ref [] in
    let request_handler reqd = bodies := Reqd.request_body reqd :: !bodies in
    bodies, request_handler

  (* The frames that the server writes after the client's connection
   * preface, as [frame_summary] describes them, and their bytes. *)
  let server_preface config =
    let t = create ~config default_request_handler in
    read_string t (preface ());
    match next_write_operation t with
    | `Write iovecs ->
      let s = Write_operation.iovecs_to_string iovecs in
      report_write_result t (`Ok (String.length s));
      frame_summary (parse_frames s), s
    | `Yield | `Close _ -> Alcotest.fail "Expected the server preface"

  let test_connection_window_at_start () =
    let check msg expected config =
      Alcotest.(check (list string))
        msg
        expected
        (List.filter
           (fun s -> String.sub s 0 3 = "WIN")
           (fst (server_preface config)))
    in
    check
      "Default: the initial window size"
      [ Printf.sprintf "WINDOW_UPDATE 0 %d" (134217728 - 65535) ]
      Config.default;
    check
      "None: the initial window size"
      [ Printf.sprintf "WINDOW_UPDATE 0 %d" (1048576 - 65535) ]
      { Config.default with
        initial_window_size = 1048576l
      ; initial_connection_window_size = None
      };
    check
      "A larger connection window"
      [ Printf.sprintf "WINDOW_UPDATE 0 %d" (4194304 - 65535) ]
      { Config.default with
        initial_window_size = 65535l
      ; initial_connection_window_size = Some 4194304l
      };
    check
      "The largest connection window"
      [ Printf.sprintf "WINDOW_UPDATE 0 %ld" (Int32.sub Int32.max_int 65535l) ]
      { Config.default with
        initial_connection_window_size = Some Int32.max_int
      };
    check
      "HTTP/2's initial connection window"
      []
      { Config.default with initial_connection_window_size = Some 65535l };
    check
      "Below HTTP/2's initial connection window"
      []
      { Config.default with initial_connection_window_size = Some 1024l };
    (* The bytes that the server writes by default, where the connection window
     * is the initial window size. *)
    Alcotest.(check string)
      "Default preface"
      "00000604000000000000040800000000000408000000000007FF0001000000040100000000"
      (hex_of_string (snd (server_preface Config.default)))

  (* [len] octets of DATA on [stream_id], in frames of at most 16384. *)
  let split_data stream_id len =
    let rec loop len acc =
      if len <= 0
      then List.rev acc
      else
        let n = min len 16384 in
        loop (len - n) (data_frame stream_id n :: acc)
    in
    loop len []

  let test_connection_window_larger_than_streams () =
    (* A connection window larger than the streams': a stream that fills its
     * own window leaves room for the others. *)
    let bodies, request_handler = unread_bodies () in
    let config =
      { Config.default with
        initial_window_size = 65535l
      ; initial_connection_window_size = Some (Int32.of_int (4 * 65535))
      }
    in
    let t = create_and_handle_preface ~config ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_string t (request_on_stream 1l request);
    read_string t (request_on_stream 3l request);
    read_frames t (split_data 1l 65535);
    Alcotest.(check (list string))
      "Stream 1's window is full"
      []
      (written_frames t);
    read_frames t (split_data 3l 65535);
    Alcotest.(check (list string)) "Stream 3 goes on" [] (written_frames t);
    (* Stream 1's own window is still enforced. *)
    read_frames t [ data_frame 1l 1 ];
    Alcotest.(check (list string))
      "One byte over stream 1's window"
      [ "WINDOW_UPDATE 0 1"; "RST_STREAM 1 3"; "WINDOW_UPDATE 0 65535" ]
      (written_frames t);
    (* Reading stream 3's body credits its window, once half of it is read.
     * The connection's credit is held back until it reaches half the
     * connection's window, 131070 bytes. *)
    let received, _ = read_whole_body (List.hd !bodies) in
    Alcotest.(check int) "Stream 3's bytes" 65535 received;
    let frames = written_frames t in
    Alcotest.(check (pair int int))
      "Credited"
      (0, 65535)
      (credited frames 0l, credited frames 3l)

  let test_data_frames_fill_connection_window () =
    (* From RFC7540§6.9.1:
     *   A sender MUST NOT send a flow-controlled frame with a length that
     *   exceeds the space available in either of the flow-control windows
     *   advertised by the receiver.
     *
     * Frames that use up exactly the space available are accepted. *)
    let bodies, request_handler = unread_bodies () in
    let config = { Config.default with initial_window_size = 65535l } in
    let t = create_and_handle_preface ~config ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_string t (request_on_stream 1l request);
    read_frames t [ data_frame 1l 16384; data_frame 1l 16384 ];
    read_string t (request_on_stream 3l request);
    read_frames t [ data_frame 3l 16384; data_frame 3l 16383 ];
    Alcotest.(check (list string))
      "The connection window is full: no error"
      []
      (written_frames t);
    (* One more byte exceeds the connection window (stream 3's own window has
     * room): the stream is reset, and the byte credited back to the
     * connection. *)
    read_frames t [ data_frame 3l 1 ];
    Alcotest.(check (list string))
      "One byte over the connection window"
      [ "WINDOW_UPDATE 0 1"; "RST_STREAM 3 3"; "WINDOW_UPDATE 0 32767" ]
      (written_frames t);
    (* Stream 1 is unaffected. *)
    read_frames t [ data_frame ~end_stream:true 1l 0 ];
    let received, eof = read_whole_body (List.nth !bodies 1) in
    Alcotest.(check int) "Stream 1's bytes" 32768 received;
    Alcotest.(check bool) "Stream 1's body ends" true eof;
    let frames = written_frames t in
    Alcotest.(check int) "Connection credited" 32768 (credited frames 0l);
    Alcotest.(check (list string))
      "No RST_STREAM"
      []
      (List.filter (fun s -> String.sub s 0 3 = "RST") frames)

  let test_data_frames_fill_stream_window () =
    (* A stream window (16384 octets) smaller than the connection's. *)
    let _bodies, request_handler = unread_bodies () in
    let config = { Config.default with initial_window_size = 16384l } in
    let t = create_and_handle_preface ~config ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_string t (request_on_stream 1l request);
    read_frames t [ data_frame 1l 16384 ];
    Alcotest.(check (list string))
      "The stream window is full: no error"
      []
      (written_frames t);
    read_frames t [ data_frame 1l 1 ];
    Alcotest.(check (list string))
      "One byte over the stream window"
      [ "WINDOW_UPDATE 0 1"; "RST_STREAM 1 3"; "WINDOW_UPDATE 0 16384" ]
      (written_frames t)

  let stream_is_closed (reqd : Reqd.t) =
    match reqd.state with Closed _ -> true | _ -> false

  let test_empty_responses_max_concurrent_streams () =
    (* From RFC7540§5.1.2:
     *   Streams that are in the "open" state or in either of the "half-closed"
     *   states count toward the maximum number of streams that an endpoint is
     *   permitted to open.
     *
     * A response without a body ends with its HEADERS frame, which closes a
     * stream whose request has ended. *)
    let reqds = ref [] in
    let request_handler reqd =
      reqds := reqd :: !reqds;
      Reqd.respond_with_string reqd (Response.create `OK) ""
    in
    let config = { Config.default with max_concurrent_streams = 2l } in
    let t = create_and_handle_preface ~config ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `GET "/" in
    List.iter
      (fun stream_id ->
         read_string t (request_on_stream ~end_stream:true stream_id request);
         Alcotest.(check (list string))
           (Printf.sprintf "Response on stream %ld" stream_id)
           [ Printf.sprintf "HEADERS %ld END_STREAM" stream_id ]
           (written_frames t))
      [ 1l; 3l; 5l; 7l ];
    Alcotest.(check (list bool))
      "Streams closed"
      [ true; true; true; true ]
      (List.map stream_is_closed !reqds);
    writer_yields t

  let test_empty_response_request_body_pending () =
    (* The response ends before the request: the stream is closed once the
     * request ends, and the handler still gets the request body. *)
    let reqds = ref [] in
    let request_handler reqd =
      reqds := reqd :: !reqds;
      Reqd.respond_with_string reqd (Response.create `OK) ""
    in
    let t = create_and_handle_preface ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_string t (request_on_stream 1l request);
    Alcotest.(check (list string))
      "Response written"
      [ "HEADERS 1 END_STREAM" ]
      (written_frames t);
    let reqd = List.hd !reqds in
    Alcotest.(check bool) "Stream open" false (stream_is_closed reqd);
    let body = Reqd.request_body reqd in
    read_frames t [ data_frame ~end_stream:true 1l 10 ];
    let received, eof = read_whole_body body in
    Alcotest.(check (pair int bool)) "Request body" (10, true) (received, eof);
    Alcotest.(check bool) "Stream closed" true (stream_is_closed reqd)

  let test_empty_pushed_response () =
    let reqds = ref [] in
    let request_handler reqd =
      let pushed_reqd =
        match
          Reqd.push reqd (Request.create `GET ~scheme:"http" "/main.css")
        with
        | Ok reqd -> reqd
        | Error _ -> Alcotest.fail "Expected `push` to succeed"
      in
      reqds := [ reqd; pushed_reqd ];
      Reqd.respond_with_string reqd (Response.create `OK) "";
      Reqd.respond_with_string pushed_reqd (Response.create `OK) ""
    in
    let t = create_and_handle_preface ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `GET "/" in
    read_string t (request_on_stream ~end_stream:true 1l request);
    Alcotest.(check (list string))
      "Responses written"
      [ "5 1"; "HEADERS 1 END_STREAM"; "HEADERS 2 END_STREAM" ]
      (written_frames t);
    Alcotest.(check (list bool))
      "Streams closed"
      [ true; true ]
      (List.map stream_is_closed !reqds);
    writer_yields t

  let collect_window_updates t =
    let rec loop acc =
      match next_write_operation t with
      | `Write iovecs ->
        let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
        report_write_result t (`Ok (IOVec.lengthv iovecs));
        let updates =
          List.filter_map
            (fun Frame.{ frame_header = { stream_id; _ }; frame_payload } ->
               match frame_payload with
               | Frame.WindowUpdate n -> Some (stream_id, n)
               | _ -> None)
            frames
        in
        loop (List.rev_append updates acc)
      | `Yield | `Close _ -> List.rev acc
    in
    loop []

  let test_close_stream_refunds_window_rst () =
    let body_ref = ref None in
    let request_handler reqd = body_ref := Some (Reqd.request_body reqd) in
    let t = create_and_handle_preface ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_request ~body:"yes" t request;
    let payload = Bigstringaf.of_string ~off:0 ~len:100 (String.make 100 'a') in
    let data =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = Data
          }
      ; frame_payload = Frame.Data { buffer = payload; off = 0; len = 100 }
      }
    in
    let rst =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.default_flags
          ; frame_type = RSTStream
          }
      ; frame_payload = Frame.RSTStream Error_code.Cancel
      }
    in
    read_frames t [ data ];
    let eof = ref false in
    Body.Reader.schedule_read
      (Option.get !body_ref)
      ~on_eof:(fun () -> eof := true)
      ~on_read:(fun _ ~off:_ ~len:_ -> ());
    (* Re-queue a fresh unread 50-byte frame, then reset. *)
    ignore (collect_window_updates t);
    eof := false;
    let payload2 = Bigstringaf.of_string ~off:0 ~len:50 (String.make 50 'b') in
    let data2 =
      { data with
        frame_payload = Frame.Data { buffer = payload2; off = 0; len = 50 }
      }
    in
    read_frames t [ data2; rst ];
    Alcotest.(check (list (pair int32 int32)))
      "Connection WINDOW_UPDATE refunds unread 50 bytes on RST_STREAM"
      [ 0l, 50l ]
      (collect_window_updates t);
    Alcotest.(check bool)
      "Request body closed on RST_STREAM"
      true
      (Body.Reader.is_closed (Option.get !body_ref));
    writer_yields t

  let test_close_stream_refunds_window_finished () =
    let reqd_ref = ref None in
    let request_handler reqd = reqd_ref := Some reqd in
    let t = create_and_handle_preface ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_request ~body:"yes" t request;
    let payload = Bigstringaf.of_string ~off:0 ~len:80 (String.make 80 'x') in
    let data =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream)
          ; frame_type = Data
          }
      ; frame_payload = Frame.Data { buffer = payload; off = 0; len = 80 }
      }
    in
    read_frames t [ data ];
    let reqd = Option.get !reqd_ref in
    let body = Reqd.request_body reqd in
    Reqd.respond_with_string reqd (Response.create `OK) "ok";
    Alcotest.(check (list (pair int32 int32)))
      "Connection WINDOW_UPDATE refunds unread 80 bytes on Finished"
      [ 0l, 80l ]
      (collect_window_updates t);
    (* Reading the body afterwards still succeeds and does not double-credit. *)
    let read_len = ref 0 in
    Body.Reader.schedule_read body ~on_eof:ignore ~on_read:(fun _ ~off:_ ~len ->
      read_len := len);
    Alcotest.(check int) "Handler still reads queued bytes" 80 !read_len;
    Alcotest.(check (list (pair int32 int32)))
      "No duplicate WINDOW_UPDATE after reading finished body"
      []
      (collect_window_updates t)

  let test_close_stream_refunds_window_early_response () =
    let body_ref = ref None in
    let request_handler reqd =
      body_ref := Some (Reqd.request_body reqd);
      Reqd.respond_with_string reqd (Response.create `OK) ""
    in
    let t = create_and_handle_preface ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_request ~body:"yes" t request;
    ignore (collect_window_updates t);
    let payload = Bigstringaf.of_string ~off:0 ~len:40 (String.make 40 'z') in
    let data =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream)
          ; frame_type = Data
          }
      ; frame_payload = Frame.Data { buffer = payload; off = 0; len = 40 }
      }
    in
    read_frames t [ data ];
    Alcotest.(check (list (pair int32 int32)))
      "Connection WINDOW_UPDATE refunds trailing 40 bytes after early response"
      [ 0l, 40l ]
      (collect_window_updates t);
    let read_len = ref 0 in
    Body.Reader.schedule_read
      (Option.get !body_ref)
      ~on_eof:ignore
      ~on_read:(fun _ ~off:_ ~len -> read_len := len);
    Alcotest.(check int) "Handler still reads trailing bytes" 40 !read_len;
    Alcotest.(check (list (pair int32 int32)))
      "No duplicate WINDOW_UPDATE"
      []
      (collect_window_updates t)

  let test_server_100_continue () =
    let reqd_ref = ref None in
    let t =
      create_and_handle_preface ~error_handler (fun reqd ->
        reqd_ref := Some reqd)
    in
    let request =
      Request.create
        ~scheme:"http"
        ~headers:
          (Headers.of_list [ "expect", "100-continue"; "content-length", "5" ])
        `POST
        "/"
    in
    let headers_wire =
      let writer = Serialize.Writer.create 0x400 in
      let hpack_encoder = Hpack.Encoder.create 4096 in
      let frame_info = Writer.make_frame_info ~flags:Flags.default_flags 1l in
      Serialize.Writer.write_request_headers
        writer
        hpack_encoder
        ~priority:Priority.default_priority
        frame_info
        request;
      Faraday.serialize_to_string (Serialize.Writer.faraday writer)
    in
    read_string t headers_wire;
    let reqd = Option.get !reqd_ref in
    let expected_encoder = Hpack.Encoder.create 4096 in
    Reqd.respond_with_string reqd (Response.create `Continue) "";
    let continue_wire =
      let writer = Serialize.Writer.create 0x400 in
      let frame_info = Writer.make_frame_info ~flags:Flags.default_flags 1l in
      Serialize.Writer.write_response_headers
        writer
        expected_encoder
        frame_info
        (Response.create `Continue);
      Faraday.serialize_to_string (Serialize.Writer.faraday writer)
    in
    write_string t ~msg:"100 Continue HEADERS without END_STREAM" continue_wire;
    writer_yields t;
    let body_buf = Buffer.create 5 in
    let request_body = Reqd.request_body reqd in
    let rec read_loop () =
      Body.Reader.schedule_read
        request_body
        ~on_eof:(fun () ->
          Reqd.respond_with_string
            reqd
            (Response.create
               ~headers:(Headers.of_list [ "content-length", "5" ])
               `OK)
            (Buffer.contents body_buf))
        ~on_read:(fun bs ~off ~len ->
          Buffer.add_string body_buf (Bigstringaf.substring bs ~off ~len);
          read_loop ())
    in
    read_loop ();
    let data_frame =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream)
          ; frame_type = Data
          }
      ; frame_payload =
          Frame.Data
            { buffer = Bigstringaf.of_string ~off:0 ~len:5 "hello"
            ; off = 0
            ; len = 5
            }
      }
    in
    read_frames t [ data_frame ];
    (match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      let stream_frames =
        List.filter
          (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
             frame_type = Frame.FrameType.Headers
             || frame_type = Frame.FrameType.Data)
          frames
      in
      Alcotest.(check (list int))
        "Final 200 OK response sends HEADERS and DATA frames"
        (List.map Frame.FrameType.serialize Frame.FrameType.[ Headers; Data ])
        (List.map
           (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
              Frame.FrameType.serialize frame_type)
           stream_frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> Alcotest.fail "Expected `Write for final 200 OK response");
    writer_yields t

  let test_headers_after_malformed_headers () =
    let error_calls = ref 0 in
    let error_handler ?request:_ _error handle =
      incr error_calls;
      let body = handle Headers.empty in
      Body.Writer.close body
    in
    let t = create_and_handle_preface ~error_handler default_request_handler in
    (* Stream 1: malformed initial HEADERS (missing :method, END_STREAM | END_HEADERS)
     * followed immediately in the same read by a second HEADERS frame on stream 1. *)
    let frame_wire ~flags payload =
      let len = String.length payload in
      let b = Bytes.create (9 + len) in
      Bytes.set_uint8 b 0 ((len lsr 16) land 0xff);
      Bytes.set_uint16_be b 1 (len land 0xffff);
      Bytes.set_uint8 b 3 1;
      Bytes.set_uint8 b 4 flags;
      Bytes.set_int32_be b 5 1l;
      Bytes.blit_string payload 0 b 9 len;
      Bytes.unsafe_to_string b
    in
    let bad_hdrs = frame_wire ~flags:0x05 "\x81\x84\x86" in
    let second_hdrs = frame_wire ~flags:0x05 "" in
    read_string t (bad_hdrs ^ second_hdrs);
    Alcotest.(check int) "error_handler called once" 1 !error_calls;
    (match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      let has_goaway =
        List.exists
          (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
             frame_type = Frame.FrameType.GoAway)
          frames
      in
      Alcotest.(check bool) "GOAWAY sent for STREAM_CLOSED" true has_goaway;
      report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> Alcotest.fail "Expected GOAWAY write");
    Alcotest.check
      read_operation
      "Reader closed after connection error"
      `Close
      (next_read_operation t)

  let test_headers_on_half_closed_stream () =
    let reqs = ref 0 in
    let t =
      create_and_handle_preface ~error_handler (fun reqd ->
        incr reqs;
        Reqd.respond_with_string reqd (Response.create `OK) "")
    in
    let req1 = request_to_string (Request.create ~scheme:"http" `GET "/") in
    (* Second HEADERS on stream 1 after END_STREAM must be a connection
       error. *)
    read_string t (req1 ^ req1);
    Alcotest.(check int) "Only first request processed" 1 !reqs;
    (match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      let has_goaway =
        List.exists
          (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
             frame_type = Frame.FrameType.GoAway)
          frames
      in
      Alcotest.(check bool) "GOAWAY sent for STREAM_CLOSED" true has_goaway;
      report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> Alcotest.fail "Expected GOAWAY write");
    Alcotest.check
      read_operation
      "Reader closed with connection error"
      `Close
      (next_read_operation t)

  let test_request_trailers_accessor () =
    let seen_before = ref None in
    let seen_at_eof = ref None in
    let request_handler reqd =
      seen_before := Some (Reqd.request_trailers reqd);
      let body = Reqd.request_body reqd in
      let rec loop () =
        Body.Reader.schedule_read
          body
          ~on_eof:(fun () ->
            seen_at_eof := Some (Reqd.request_trailers reqd);
            Reqd.respond_with_string reqd (Response.create `OK) "")
          ~on_read:(fun _ ~off:_ ~len:_ -> loop ())
      in
      loop ()
    in
    let t = create_and_handle_preface ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let headers_wire =
      let writer = Serialize.Writer.create 0x400 in
      let frame_info = Writer.make_frame_info ~flags:Flags.default_flags 1l in
      Serialize.Writer.write_request_headers
        writer
        hpack_encoder
        ~priority:Priority.default_priority
        frame_info
        request;
      Faraday.serialize_to_string (Serialize.Writer.faraday writer)
    in
    read_string t headers_wire;
    let trailers_block =
      let f = Faraday.create 64 in
      Hpack.Encoder.encode_header
        hpack_encoder
        f
        { Hpack.name = "x-checksum"; value = "abc"; sensitive = false };
      let s = Faraday.serialize_to_string f in
      Bigstringaf.of_string ~off:0 ~len:(String.length s) s
    in
    let trailers_frame =
      { Frame.frame_header =
          { payload_length = Bigstringaf.length trailers_block
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream |> set_end_header)
          ; frame_type = Headers
          }
      ; frame_payload = Frame.Headers (Priority.default_priority, trailers_block)
      }
    in
    read_frames t [ trailers_frame ];
    Alcotest.(check bool)
      "No trailers before trailer HEADERS"
      true
      (!seen_before = Some None);
    let trailers =
      match !seen_at_eof with Some (Some hs) -> Headers.to_list hs | _ -> []
    in
    Alcotest.(check (list (pair string string)))
      "Trailers exposed at EOF"
      [ "x-checksum", "abc" ]
      trailers

  let test_graceful_goaway () =
    let reqds = ref [] in
    let t =
      create_and_handle_preface ~error_handler (fun reqd ->
        reqds := reqd :: !reqds)
    in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let send_req stream_id =
      let writer = Serialize.Writer.create 0x400 in
      let frame_info =
        Writer.make_frame_info
          ~flags:Flags.(default_flags |> set_end_stream)
          stream_id
      in
      Serialize.Writer.write_request_headers
        writer
        hpack_encoder
        ~priority:Priority.default_priority
        frame_info
        (Request.create ~scheme:"http" `GET "/");
      read_string
        t
        (Faraday.serialize_to_string (Serialize.Writer.faraday writer))
    in
    send_req 1l;
    Alcotest.(check int) "Stream 1 accepted" 1 (List.length !reqds);
    Server_connection.goaway t;
    (match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "GOAWAY frame written"
        [ Frame.FrameType.serialize Frame.FrameType.GoAway ]
        (List.map
           (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
              Frame.FrameType.serialize frame_type)
           frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> Alcotest.fail "Expected GOAWAY write");
    (* New stream 3 after GOAWAY is refused with RST_STREAM(REFUSED_STREAM). *)
    send_req 3l;
    Alcotest.(check int)
      "Stream 3 not delivered to handler"
      1
      (List.length !reqds);
    (match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      let rst =
        List.exists
          (fun Frame.{ frame_header = { stream_id; _ }; frame_payload } ->
             stream_id = 3l
             &&
             match frame_payload with
             | Frame.RSTStream Error_code.RefusedStream -> true
             | _ -> false)
          frames
      in
      Alcotest.(check bool) "Stream 3 refused with REFUSED_STREAM" true rst;
      report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> Alcotest.fail "Expected RST_STREAM write");
    (* Stream 1 can still complete its response normally. *)
    Reqd.respond_with_string (List.hd !reqds) (Response.create `OK) "done";
    (match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "Stream 1 finishes with HEADERS and DATA"
        (List.map Frame.FrameType.serialize Frame.FrameType.[ Headers; Data ])
        (List.map
           (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
              Frame.FrameType.serialize frame_type)
           frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> Alcotest.fail "Expected stream 1 response write");
    (* Once all active streams complete and flush, the connection shuts down. *)
    (match next_write_operation t with
    | `Close _ -> ()
    | _ -> Alcotest.fail "Expected connection to close after last stream");
    Alcotest.(check bool) "Connection is closed" true (is_closed t)

  let test_graceful_goaway_idle () =
    let t = create (fun _ -> Alcotest.fail "unexpected request") in
    handle_preface t;
    goaway t;
    (match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      let goaway_ok =
        List.exists
          (fun Frame.{ frame_payload; _ } ->
             match frame_payload with
             | Frame.GoAway (0l, Error_code.NoError, _) -> true
             | _ -> false)
          frames
      in
      Alcotest.(check bool) "Idle GOAWAY(0, NO_ERROR) sent" true goaway_ok;
      report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> Alcotest.fail "Expected GOAWAY write");
    (match next_write_operation t with
    | `Close _ -> ()
    | _ -> Alcotest.fail "Expected idle connection to close after GOAWAY");
    Alcotest.(check bool) "Idle connection is closed" true (is_closed t)

  let frame_types_of_write t =
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      List.map
        (fun Frame.{ frame_header = { stream_id; _ }; frame_payload } ->
           let name =
             match frame_payload with
             | Frame.GoAway (_, Error_code.NoError, _) -> "GOAWAY(NO_ERROR)"
             | GoAway _ -> "GOAWAY"
             | Headers _ -> "HEADERS"
             | Data _ -> "DATA"
             | RSTStream e -> "RST_STREAM(" ^ Error_code.to_string e ^ ")"
             | Settings _ -> "SETTINGS"
             | _ -> "other"
           in
           Printf.sprintf "%ld %s" stream_id name)
        frames
    | `Yield -> [ "yield" ]
    | `Close _ -> [ "close" ]

  let raw_frame ~typ ~flags ~stream payload =
    let b = Bytes.make 9 '\000' in
    Bytes.set_uint16_be b 1 (String.length payload);
    Bytes.set_uint8 b 3 typ;
    Bytes.set_uint8 b 4 flags;
    Bytes.set_int32_be b 5 stream;
    Bytes.to_string b ^ payload

  (* The client's GOAWAY(NO_ERROR) says that it opens no more streams: it
     still waits for its responses. *)
  let test_client_goaway () =
    let reqds = ref [] in
    let t =
      create_and_handle_preface ~error_handler (fun reqd ->
        reqds := reqd :: !reqds)
    in
    read_string t (raw_frame ~typ:1 ~flags:5 ~stream:1l "\x82\x86\x84");
    let goaway = raw_frame ~typ:7 ~flags:0 ~stream:0l (String.make 8 '\000') in
    read_string t goaway;
    Alcotest.(check (list string))
      "GOAWAY in return"
      [ "0 GOAWAY(NO_ERROR)" ]
      (frame_types_of_write t);
    Alcotest.(check bool) "not closed" false (is_closed t);
    Reqd.respond_with_string (List.hd !reqds) (Response.create `OK) "done";
    Alcotest.(check (list string))
      "the response"
      [ "1 HEADERS"; "1 DATA" ]
      (frame_types_of_write t);
    Alcotest.(check (list string))
      "then the end"
      [ "close" ]
      (frame_types_of_write t);
    (* Without a request in progress, the connection closes at once. *)
    let t = create_and_handle_preface ~error_handler (fun _ -> assert false) in
    read_string t goaway;
    Alcotest.(check (list string))
      "GOAWAY in return, idle"
      [ "0 GOAWAY(NO_ERROR)" ]
      (frame_types_of_write t);
    Alcotest.(check (list string))
      "then the end, idle"
      [ "close" ]
      (frame_types_of_write t)

  (* Headers over [max_header_list_size], whatever the size of the block, are
     an error of the stream: the next request can use the table that their
     block changed. *)
  let test_max_header_list_size () =
    let config = { Config.default with max_header_list_size = Some 1000 } in
    let errors = ref [] in
    let requests = ref [] in
    let error_handler ?request:_ error start =
      errors := error :: !errors;
      Body.Writer.close (start Headers.empty)
    in
    let t =
      create_and_handle_preface ~config ~error_handler (fun reqd ->
        requests := Reqd.request reqd :: !requests;
        Reqd.respond_with_string reqd (Response.create `OK) "")
    in
    let get = "\x82\x86\x84" in
    let add = "\x40\x03x-a\x64" ^ String.make 100 'a' in
    let bomb = get ^ add ^ String.make 100 '\xbe' in
    let too_large = function
      | `Request_header_fields_too_large -> true
      | _ -> false
    in
    read_string t (raw_frame ~typ:1 ~flags:5 ~stream:1l bomb);
    Alcotest.(check int) "no request" 0 (List.length !requests);
    Alcotest.(check bool) "431" true (List.for_all too_large !errors);
    Alcotest.(check int) "one error" 1 (List.length !errors);
    Alcotest.(check int) "counted" 1 (client_errors t);
    (* In two frames. *)
    read_string t (raw_frame ~typ:1 ~flags:1 ~stream:3l bomb);
    read_string t (raw_frame ~typ:9 ~flags:4 ~stream:3l "\xbe");
    Alcotest.(check int) "two errors" 2 (List.length !errors);
    (* In trailers. *)
    read_string t (raw_frame ~typ:1 ~flags:4 ~stream:5l "\x83\x86\x84");
    Alcotest.(check int) "a request" 1 (List.length !requests);
    read_string
      t
      (raw_frame ~typ:1 ~flags:5 ~stream:5l (String.make 100 '\xbe'));
    read_string t (raw_frame ~typ:1 ~flags:5 ~stream:7l (get ^ "\xbe"));
    Alcotest.(check int) "another request" 2 (List.length !requests);
    Alcotest.(check (option string))
      "with a header of the table"
      (Some (String.make 100 'a'))
      (Headers.get (List.hd !requests).headers "x-a");
    Alcotest.(check bool) "not closed" false (is_closed t)

  (* The body of a request refused at its headers comes while the error handler
     prepares the response: it does not reset the stream, which would lose the
     response. *)
  let test_refused_request_body () =
    let config = { Config.default with max_header_list_size = Some 1000 } in
    List.iter
      (fun (label, headers) ->
         let start = ref None in
         let error_handler ?request:_ _ start_response =
           start := Some start_response
         in
         let t =
           create_and_handle_preface ~config ~error_handler (fun _ ->
             Alcotest.fail "the request has a handler")
         in
         let frames () =
           let rec go acc =
             match next_write_operation t with
             | `Write iovecs ->
               let s = Write_operation.iovecs_to_string iovecs in
               report_write_result t (`Ok (IOVec.lengthv iovecs));
               go (acc ^ s)
             | `Yield | `Close _ -> acc
           in
           let s = go "" in
           if s = "" then [] else parse_frames s
         in
         let resets =
           List.filter_map (fun f ->
             match f.Frame.frame_payload with
             | Frame.RSTStream code -> Some code
             | _ -> None)
         in
         read_string t (raw_frame ~typ:1 ~flags:4 ~stream:1l headers);
         ignore (frames ());
         read_string t (raw_frame ~typ:0 ~flags:0 ~stream:1l "abc");
         read_string t (raw_frame ~typ:0 ~flags:1 ~stream:1l "def");
         let after_body = frames () in
         Alcotest.(check int)
           (label ^ ": not reset")
           0
           (List.length (resets after_body));
         Alcotest.(check int32)
           (label ^ ": the connection's window is given back")
           6l
           (List.fold_left
              (fun n f ->
                 match f.Frame.frame_payload with
                 | Frame.WindowUpdate inc when f.frame_header.stream_id = 0l ->
                   Int32.add n inc
                 | _ -> n)
              0l
              after_body);
         let body = (Option.get !start) Headers.empty in
         Body.Writer.write_string body "refused";
         Body.Writer.close body;
         let data =
           List.filter_map
             (fun f ->
                match f.Frame.frame_payload with
                | Frame.Data { IOVec.buffer; off; len } ->
                  Some (Bigstringaf.substring buffer ~off ~len)
                | _ -> None)
             (frames ())
         in
         Alcotest.(check string)
           (label ^ ": the response")
           "refused"
           (String.concat "" data))
      [ ( "headers too large"
        , "\x83\x86\x84\x40\x03x-a\x64"
          ^ String.make 100 'a'
          ^ String.make 100 '\xbe' )
      ; "malformed", "\x83\x86"
      ]

  (* The errors that a client makes the server answer with a reset. *)
  let test_client_errors () =
    let reqds = ref [] in
    let config = { Config.default with max_concurrent_streams = 1l } in
    let t =
      create_and_handle_preface ~config ~error_handler (fun reqd ->
        reqds := reqd :: !reqds)
    in
    let check label n =
      Alcotest.(check int) label n (client_errors t);
      ignore (frame_types_of_write t)
    in
    let get stream = raw_frame ~typ:1 ~flags:5 ~stream "\x82\x86\x84" in
    let window_update stream n =
      raw_frame ~typ:8 ~flags:0 ~stream ("\000\000\000" ^ n)
    in
    read_string t (get 1l);
    read_string t (window_update 1l "\001");
    check "none" 0;
    Alcotest.(check bool) "open" false (Reqd.is_reset (List.hd !reqds));
    read_string t (window_update 1l "\000");
    check "WINDOW_UPDATE 0" 1;
    Alcotest.(check bool) "reset" true (Reqd.is_reset (List.hd !reqds));
    (* The slot is free, though the handler has not ended. *)
    read_string t (get 3l);
    Alcotest.(check int) "another request" 2 (List.length !reqds);
    read_string t (raw_frame ~typ:0 ~flags:0 ~stream:3l "x");
    check "DATA after END_STREAM" 2;
    read_string t (get 5l);
    read_string t (get 7l);
    check "a stream refused, before the client's SETTINGS ACK" 2;
    read_string t (raw_frame ~typ:4 ~flags:1 ~stream:0l "");
    read_string t (get 9l);
    check "too many streams" 3;
    (* The client's own reset is not one of these. *)
    read_string t (raw_frame ~typ:3 ~flags:0 ~stream:5l "\000\000\000\008");
    check "RST_STREAM" 3;
    Alcotest.(check bool) "reset" true (Reqd.is_reset (List.hd !reqds))

  (* A stream reset before its response has gone, or after. *)
  let test_cut_short () =
    let reqds = ref [] in
    let t =
      create_and_handle_preface ~error_handler (fun reqd ->
        reqds := reqd :: !reqds)
    in
    let last () = List.hd !reqds in
    let check label ~reset ~cut =
      Alcotest.(check (pair bool bool))
        label
        (reset, cut)
        (Reqd.is_reset (last ()), Reqd.is_cut_short (last ()))
    in
    let get ~flags stream = raw_frame ~typ:1 ~flags ~stream "\x82\x86\x84" in
    let respond n =
      Reqd.respond_with_string
        (last ())
        (Response.create `OK)
        (String.make n 'x');
      let rec flush () =
        match next_write_operation t with
        | `Write iovecs ->
          report_write_result t (`Ok (IOVec.lengthv iovecs));
          flush ()
        | `Yield | `Close _ -> ()
      in
      flush ()
    in
    read_string t (get ~flags:5 1l);
    respond 5;
    check "complete" ~reset:false ~cut:false;
    (* The client has not ended its request. *)
    read_string t (get ~flags:4 3l);
    respond 5;
    check "complete, and the request is not" ~reset:true ~cut:false;
    (* Past the client's window. *)
    read_string t (get ~flags:5 5l);
    respond 100_000;
    check "the response waits" ~reset:false ~cut:false;
    read_string t (raw_frame ~typ:3 ~flags:0 ~stream:5l "\000\000\000\008");
    check "reset by the client" ~reset:true ~cut:true;
    read_string t (get ~flags:5 7l);
    read_string t (raw_frame ~typ:8 ~flags:0 ~stream:7l "\000\000\000\000");
    check "reset after the client's error" ~reset:true ~cut:true

  (* TODO: test graceful shutdown, allowing lower numbered streams to
     complete. *)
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
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      stream_frames frames
    | _ -> Alcotest.fail "Expected a write operation"

  let scheduler_queue_size t = List.length (root_queue t)

  (* A stream waiting for its response is out of the scheduler's queue, and
   * goes back when the handler responds, and at each write. Stream 3 depends
   * on stream 1: both go back when stream 3 responds. *)
  let test_late_response () =
    let reqds = ref [] in
    let t =
      create_and_handle_preface ~error_handler (fun reqd ->
        reqds := reqd :: !reqds)
    in
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let request_frame ?(priority = Priority.default_priority) stream_id =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id
          ; flags = Flags.(default_flags |> set_end_header |> set_end_stream)
          ; frame_type = Headers
          }
      ; frame_payload =
          Frame.Headers
            ( priority
            , encode_headers
                hpack_encoder
                Headers.(
                  of_list [ ":method", "GET"; ":scheme", "http"; ":path", "/" ])
            )
      }
    in
    read_frames
      t
      [ request_frame 1l
      ; request_frame
          ~priority:{ Priority.default_priority with stream_dependency = 1l }
          3l
      ];
    let (Scheduler.Stream stream3) =
      opt_exn (Scheduler.get_node t.streams 3l)
    in
    Alcotest.(check int32)
      "Stream 3 depends on stream 1"
      1l
      stream3.priority.stream_dependency;
    writer_yields t;
    writer_yields t;
    Alcotest.(check int)
      "No stream left in the queue"
      0
      (scheduler_queue_size t);
    let[@ocaml.warning "-8"] [ reqd3; reqd1 ] = !reqds in
    let headers = Frame.FrameType.(serialize Headers)
    and data = Frame.FrameType.(serialize Data) in
    let body =
      Reqd.respond_with_streaming
        ~flush_headers_immediately:true
        reqd1
        (Response.create `OK)
    in
    Alcotest.check
      stream_frames_t
      "HEADERS for stream 1"
      [ headers, 1l, false ]
      (write_stream_frames t);
    writer_yields t;
    writer_yields t;
    Body.Writer.write_string body "hello";
    Alcotest.check
      stream_frames_t
      "DATA for stream 1"
      [ data, 1l, false ]
      (write_stream_frames t);
    writer_yields t;
    Reqd.respond_with_string reqd3 (Response.create `OK) "world";
    Alcotest.check
      stream_frames_t
      "Response for stream 3"
      [ headers, 3l, false; data, 3l, true ]
      (write_stream_frames t);
    writer_yields t;
    Body.Writer.close body;
    Alcotest.check
      stream_frames_t
      "END_STREAM for stream 1"
      [ data, 1l, true ]
      (write_stream_frames t);
    writer_yields t;
    Alcotest.(check int)
      "No stream left in the queue"
      0
      (scheduler_queue_size t)

  (* The WINDOW_UPDATE frames written, as (stream, increment). *)
  let window_updates t =
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      List.map
        (function
          | { Frame.frame_header = { stream_id; _ }
            ; frame_payload = Frame.WindowUpdate n
            } ->
            stream_id, n
          | _ -> Alcotest.fail "Expected WINDOW_UPDATE frames only")
        frames
    | `Yield -> []
    | `Close _ -> Alcotest.fail "Expected a write operation"

  (* A WINDOW_UPDATE frame waits until half the window is read, rather than
   * two frames for each chunk that the application reads. *)
  let test_window_updates_held_back () =
    let request_handler reqd =
      let request_body = Reqd.request_body reqd in
      let rec read () =
        Body.Reader.schedule_read
          request_body
          ~on_eof:ignore
          ~on_read:(fun _bs ~off:_ ~len:_ -> read ())
      in
      read ()
    in
    let config = { Config.default with initial_window_size = 65536l } in
    let t = create_and_handle_preface ~config ~error_handler request_handler in
    read_request
      ~body:"request body"
      t
      (Request.create ~scheme:"http" `POST "/");
    let check what expected =
      read_frames
        t
        [ { Frame.frame_header =
              { payload_length = 0
              ; stream_id = 1l
              ; flags = Flags.default_flags
              ; frame_type = Data
              }
          ; frame_payload =
              Frame.Data (payload_view_of_string (String.make 16384 '\000'))
          }
        ];
      Alcotest.(check (list (pair int32 int32)))
        what
        expected
        (window_updates t)
    in
    check "16 KiB read" [];
    check "32 KiB read, half the windows" [ 0l, 32768l; 1l, 32768l ];
    check "48 KiB read" [];
    check "64 KiB read" [ 0l, 32768l; 1l, 32768l ]

  let test_window_updates_small_connection_window () =
    (* A connection window smaller than the streams': the connection's credit
     * goes back once half of its own window is read. Held back until half
     * the stream's window, it would leave the client no room to send. *)
    let bodies, request_handler = unread_bodies () in
    let config =
      { Config.default with
        initial_window_size = 4194304l
      ; initial_connection_window_size = Some 65536l
      }
    in
    let t = create_and_handle_preface ~config ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_string t (request_on_stream 1l request);
    ignore (read_whole_body (List.hd !bodies) : int * bool);
    read_frames t (split_data 1l 32768);
    Alcotest.(check (list string))
      "Half the connection's window read"
      [ "WINDOW_UPDATE 0 32768" ]
      (written_frames t)

  let test_request_trailers_before_response () =
    let reqd_ref = ref None in
    let request_handler reqd = reqd_ref := Some reqd in
    let t = create_and_handle_preface ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_request ~body:"yes" t request;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let f = Faraday.create 64 in
    Hpack.Encoder.encode_header
      hpack_encoder
      f
      { Hpack.name = "x-trailer"; value = "ok"; sensitive = false };
    let block = Faraday.serialize_to_bigstring f in
    let trailers_frame =
      { Frame.frame_header =
          { payload_length = Bigstringaf.length block
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream |> set_end_header)
          ; frame_type = Headers
          }
      ; frame_payload = Frame.Headers (Priority.default_priority, block)
      }
    in
    read_frames t [ trailers_frame ];
    let reqd = Option.get !reqd_ref in
    Reqd.respond_with_string reqd (Response.create `OK) "done";
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "Response HEADERS and DATA sent after request trailers"
        Frame.FrameType.[ serialize Headers; serialize Data ]
        (List.map
           (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
              Frame.FrameType.serialize frame_type)
           frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      writer_yields t
    | _ -> Alcotest.fail "Expected response write after request trailers"

  let test_request_trailers_continuation () =
    let reqd_ref = ref None in
    let request_handler reqd = reqd_ref := Some reqd in
    let t = create_and_handle_preface ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_request ~body:"yes" t request;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let f = Faraday.create 64 in
    Hpack.Encoder.encode_header
      hpack_encoder
      f
      { Hpack.name = "x-trailer"; value = "split"; sensitive = false };
    let block = Faraday.serialize_to_bigstring f in
    let half = Bigstringaf.length block / 2 in
    let part1 = Bigstringaf.sub block ~off:0 ~len:half in
    let part2 =
      Bigstringaf.sub block ~off:half ~len:(Bigstringaf.length block - half)
    in
    let trailers_hdr =
      { Frame.frame_header =
          { payload_length = Bigstringaf.length part1
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream)
          ; frame_type = Headers
          }
      ; frame_payload = Frame.Headers (Priority.default_priority, part1)
      }
    in
    let trailers_cont =
      { Frame.frame_header =
          { payload_length = Bigstringaf.length part2
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_header)
          ; frame_type = Continuation
          }
      ; frame_payload = Frame.Continuation part2
      }
    in
    read_frames t [ trailers_hdr; trailers_cont ];
    let reqd = Option.get !reqd_ref in
    Reqd.respond_with_string reqd (Response.create `OK) "ok";
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check (list int))
        "Response sent after CONTINUATION request trailers"
        Frame.FrameType.[ serialize Headers; serialize Data ]
        (List.map
           (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
              Frame.FrameType.serialize frame_type)
           frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      writer_yields t
    | _ -> Alcotest.fail "Expected response write after CONTINUATION trailers"

  (* The trailers are complete, and refused, but the response to that has not
   * started: the stream is still there when the client sends a CONTINUATION
   * frame too many. *)
  let test_continuation_after_refused_trailers () =
    let errors = ref 0 in
    let error_handler ?request:_ _error _start_response = incr errors in
    let t = create_and_handle_preface ~error_handler (fun _reqd -> ()) in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_request ~body:"yes" t request;
    let hpack_encoder = Hpack.Encoder.create 4096 in
    let block name =
      let f = Faraday.create 64 in
      Hpack.Encoder.encode_header
        hpack_encoder
        f
        { Hpack.name; value = "a"; sensitive = false };
      Faraday.serialize_to_bigstring f
    in
    let continuation name =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_header)
          ; frame_type = Continuation
          }
      ; frame_payload = Frame.Continuation (block name)
      }
    in
    let trailers =
      { Frame.frame_header =
          { payload_length = 0
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream)
          ; frame_type = Headers
          }
      ; frame_payload = Frame.Headers (Priority.default_priority, block ":path")
      }
    in
    read_frames t [ trailers; continuation "b" ];
    Alcotest.(check int) "The trailers are refused" 1 !errors;
    Alcotest.(check bool) "The connection is open" false (is_closed t);
    read_frames t [ continuation "c" ];
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check bool)
        "A connection error"
        true
        (List.exists
           (fun Frame.{ frame_payload; _ } ->
              match frame_payload with
              | Frame.GoAway (_, Error_code.ProtocolError, _) -> true
              | _ -> false)
           frames)
    | _ -> Alcotest.fail "Expected a GOAWAY frame"

  let test_padded_data_frame_window_update () =
    let reqd_ref = ref None in
    let request_handler reqd = reqd_ref := Some reqd in
    let t = create_and_handle_preface ~error_handler request_handler in
    let request = Request.create ~scheme:"http" `POST "/" in
    read_request ~body:"" t request;
    let payload = "hello" in
    let pad_len = 10 in
    let frame_payload_len = 1 + String.length payload + pad_len in
    let buf = Bytes.create (9 + frame_payload_len) in
    Bytes.set buf 0 (Char.chr ((frame_payload_len lsr 16) land 0xff));
    Bytes.set buf 1 (Char.chr ((frame_payload_len lsr 8) land 0xff));
    Bytes.set buf 2 (Char.chr (frame_payload_len land 0xff));
    Bytes.set buf 3 '\x00';
    (* DATA *)
    Bytes.set buf 4 '\x08';
    (* PADDED *)
    Bytes.set buf 5 '\x00';
    Bytes.set buf 6 '\x00';
    Bytes.set buf 7 '\x00';
    Bytes.set buf 8 '\x01';
    (* stream 1 *)
    Bytes.set buf 9 (Char.chr pad_len);
    Bytes.blit_string payload 0 buf 10 (String.length payload);
    Bytes.fill buf (10 + String.length payload) pad_len '\x00';
    let raw = Bytes.unsafe_to_string buf in
    let n = read t (bs_of_string raw) ~off:0 ~len:(String.length raw) in
    Alcotest.(check int) "read padded DATA frame" (String.length raw) n;
    (match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      let expected_pad = Int32.of_int (1 + pad_len) in
      Alcotest.(check (list (pair int32 int32)))
        "WINDOW_UPDATE emitted for padding on connection and stream"
        [ 0l, expected_pad; 1l, expected_pad ]
        (List.filter_map
           (fun Frame.{ frame_header = { stream_id; _ }; frame_payload } ->
              match frame_payload with
              | Frame.WindowUpdate inc -> Some (stream_id, inc)
              | _ -> None)
           frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> Alcotest.fail "Expected WINDOW_UPDATE frames for padding");
    let reqd = Option.get !reqd_ref in
    let read_body = ref "" in
    Body.Reader.schedule_read
      (Reqd.request_body reqd)
      ~on_eof:(fun () -> ())
      ~on_read:(fun bs ~off ~len ->
        read_body := Bigstringaf.substring bs ~off ~len);
    Alcotest.(check string) "received unpadded payload" payload !read_body;
    writer_yields t

  let test_short_request_body_at_end_stream () =
    let error_called = ref false in
    let error_handler ?request:_ error start_response =
      error_called := true;
      Alcotest.(check bool) "bad request" true (error = `Bad_request);
      let body = start_response Headers.empty in
      Body.Writer.close body
    in
    let t = create_and_handle_preface ~error_handler (fun _ -> ()) in
    let request =
      Request.create
        ~headers:(Headers.of_list [ "content-length", "10" ])
        ~scheme:"http"
        `POST
        "/"
    in
    read_request ~body:"" t request;
    let payload = bs_of_string "hi" in
    let data =
      { Frame.frame_header =
          { payload_length = 2
          ; stream_id = 1l
          ; flags = Flags.(default_flags |> set_end_stream)
          ; frame_type = Data
          }
      ; frame_payload = Frame.Data { buffer = payload; off = 0; len = 2 }
      }
    in
    read_frames t [ data ];
    Alcotest.(check bool)
      "error handler called on short DATA"
      true
      !error_called;
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      Alcotest.(check bool)
        "RST_STREAM(PROTOCOL_ERROR) emitted"
        true
        (List.exists
           (function
             | { Frame.frame_payload = Frame.RSTStream ProtocolError; _ } ->
               true
             | _ -> false)
           frames);
      report_write_result t (`Ok (IOVec.lengthv iovecs));
      writer_yields t
    | _ -> Alcotest.fail "Expected error response write"

  let test_stream_error_on_idle_priority_stream () =
    (* A valid PRIORITY frame adds an Idle node to [t.streams] without advancing
       [max_client_stream_id]. A subsequent stream error on that Idle stream
       (such as a PRIORITY frame with length <> 5) must send RST_STREAM without
       marking the Idle stream Closed; otherwise it would flip between Closed
       and Idle depending on how many times [next_read_operation] ticks the
       closed-stream TTL. *)
    let run ~poll_between =
      let t =
        create_and_handle_preface ~error_handler default_request_handler
      in
      let good_priority =
        "000005020000000001000000006f" |> string_of_hex |> bs_of_string
      in
      let bad_priority =
        "00000d020000000001000000006f0060000003010400"
        |> string_of_hex
        |> bs_of_string
      in
      let data_on_idle =
        "00000500000000000168656c6c6f" |> string_of_hex |> bs_of_string
      in
      ignore
        (read t ~off:0 ~len:(Bigstringaf.length good_priority) good_priority);
      ignore (read t ~off:0 ~len:(Bigstringaf.length bad_priority) bad_priority);
      if poll_between
      then
        for _ = 1 to 20 do
          ignore (next_read_operation t)
        done;
      ignore (read t ~off:0 ~len:(Bigstringaf.length data_on_idle) data_on_idle);
      match next_write_operation t with
      | `Write iovecs ->
        let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
        report_write_result t (`Ok (IOVec.lengthv iovecs));
        List.map
          (fun Frame.{ frame_header = { frame_type; _ }; _ } ->
             Frame.FrameType.serialize frame_type)
          frames
      | _ -> Alcotest.fail "expected RST_STREAM and GOAWAY frames"
    in
    let expected = Frame.FrameType.[ serialize RSTStream; serialize GoAway ] in
    Alcotest.(check (list int))
      "DATA on idle stream after PRIORITY stream error emits GOAWAY (0 polls)"
      expected
      (run ~poll_between:false);
    Alcotest.(check (list int))
      "DATA on idle stream after PRIORITY stream error emits GOAWAY (20 polls)"
      expected
      (run ~poll_between:true)

  let test_padded_priority_headers_overflow () =
    (* HEADERS with PADDED (pad_length=6) + PRIORITY (5B) in 10B payload:
     * 1 + 5 + 6 = 12 > 10 -> ConnectionError ProtocolError (not negative take). *)
    let t = create_and_handle_preface ~error_handler (fun _ -> ()) in
    let raw =
      "\x00\x00\x0a\x01\x2c\x00\x00\x00\x01\x06\x00\x00\x00\x00\x00\x00\x00\x00\x00"
    in
    let n = read t (bs_of_string raw) ~off:0 ~len:(String.length raw) in
    Alcotest.(check int) "read padded+priority HEADERS" (String.length raw) n;
    Alcotest.(check read_operation)
      "connection error closes reader"
      `Close
      (next_read_operation t);
    match next_write_operation t with
    | `Write iovecs ->
      let frames = parse_frames (Write_operation.iovecs_to_string iovecs) in
      let has_goaway =
        List.exists
          (fun Frame.{ frame_payload; _ } ->
             match frame_payload with
             | Frame.GoAway (_, Error_code.ProtocolError, _) -> true
             | _ -> false)
          frames
      in
      Alcotest.(check bool) "emits GOAWAY(PROTOCOL_ERROR)" true has_goaway;
      report_write_result t (`Ok (IOVec.lengthv iovecs))
    | _ -> Alcotest.fail "expected GOAWAY frame"

  let test_truncated_padded_priority_headers_eof () =
    (* Truncated HEADERS frame (declared len 10, 8 bytes before EOF) with
     * PADDED (pad_length=6) + PRIORITY must close cleanly after read_eof
     * whether fed all at once or 1 byte at a time. *)
    let check_mode one_by_one =
      let t = create_and_handle_preface ~error_handler (fun _ -> ()) in
      let raw = "\x00\x00\x0a\x01\xff\xff\x01\x82\x04\x06/empRy\x86" in
      if one_by_one
      then (
        let pending = ref "" in
        String.iter
          (fun ch ->
             pending := !pending ^ String.make 1 ch;
             let s = !pending in
             let c = read t (bs_of_string s) ~off:0 ~len:(String.length s) in
             pending := String.sub s c (String.length s - c))
          raw;
        ignore
          (read_eof
             t
             (bs_of_string !pending)
             ~off:0
             ~len:(String.length !pending)))
      else (
        let c = read t (bs_of_string raw) ~off:0 ~len:(String.length raw) in
        let rem = String.sub raw c (String.length raw - c) in
        ignore (read_eof t (bs_of_string rem) ~off:0 ~len:(String.length rem)));
      Alcotest.(check read_operation)
        "reader closes after EOF (never reads after EOF)"
        `Close
        (next_read_operation t)
    in
    check_mode false;
    check_mode true

  let test_padded_zero_length_frame () =
    (* DATA frame with PADDED flag and payload_length = 0 -> ConnectionError
     * FrameSizeError without reading past payload. *)
    let t = create_and_handle_preface ~error_handler (fun _ -> ()) in
    let raw = "\x00\x00\x00\x00\x08\x00\x00\x00\x01" in
    let n = read t (bs_of_string raw) ~off:0 ~len:(String.length raw) in
    Alcotest.(check int) "read 0-length padded DATA" (String.length raw) n;
    Alcotest.(check read_operation)
      "connection error closes reader"
      `Close
      (next_read_operation t)

  let suite =
    [ "initial reader state", `Quick, test_initial_reader_state
    ; "shutdown reader closed", `Quick, test_reader_is_closed_after_eof
    ; "malformed frame", `Quick, test_reading_malformed_frame w
    ; ( "malformed frame"
      , `Quick
      , test_reading_malformed_frame ~is_failure:true w2 )
    ; "malformed frame", `Quick, test_reading_just_header w3
    ; ( "send frames after a padded frame"
      , `Quick
      , test_send_frame_after_padded_frame )
    ; ( "continuation frame on the same stream (correct)"
      , `Quick
      , test_continuation_frame )
    ; ( "continuation frame on another stream"
      , `Quick
      , test_continuation_frame_another_stream )
    ; ( "frame size error (frame size exceeds `Config.read_buffer_size`)"
      , `Quick
      , test_read_frame_size_error )
    ; ( "frame size error on a priority frame"
      , `Quick
      , test_read_frame_size_error_priority_frame )
    ; ( "connection preface read with more frames"
      , `Quick
      , test_preface_read_with_more_frames )
    ; ( "settings that exceeds the maximum allowed"
      , `Quick
      , test_settings_frame_unsigned )
    ; "settings of 0xffffffff", `Quick, test_large_settings_values
    ; "open existing stream", `Quick, test_open_existing_stream
    ; "dependent stream", `Quick, test_dependent_stream
    ; "server push", `Quick, test_server_push
    ; "CONNECT method", `Quick, test_connect
    ; "CONNECT method (malformed)", `Quick, test_connect_malformed
    ; "invalid request headers", `Quick, test_invalid_request_headers
    ; ( "Client sends 0 max concurrent streams"
      , `Quick
      , test_client_max_concurrent_streams )
    ; ( "empty fixed streaming response"
      , `Quick
      , test_empty_fixed_streaming_response )
    ; "starting an h2c connection", `Quick, test_h2c
    ; ( "non-zero `content-length` and no DATA frames"
      , `Quick
      , test_nonzero_content_length_no_data_frames )
    ; "premature remote close with pending bytes", `Quick, test_unexpected_eof
    ; "frames too large, of each type", `Quick, test_frame_too_large
    ; ( "frame size error unknown frame"
      , `Quick
      , test_read_frame_size_error_unknown_frame )
    ; ( "reading the request body as it arrives"
      , `Quick
      , test_reading_request_body )
    ; ( "reading the request body in place"
      , `Quick
      , test_reading_request_body_in_place )
    ; "accepting multiple RST_STREAM frames", `Quick, test_rst_stream_frames
    ; ( "a response after the client reset the stream"
      , `Quick
      , test_respond_after_reset ~streaming:false )
    ; ( "a streaming response after the client reset the stream"
      , `Quick
      , test_respond_after_reset ~streaming:true )
    ; ( "a second response after the stream finished"
      , `Quick
      , test_respond_twice_after_finish )
    ; "flow control", `Quick, test_flow_control
    ; "WINDOW_UPDATE held back", `Quick, test_window_updates_held_back
    ; ( "WINDOW_UPDATE, connection window smaller than the streams'"
      , `Quick
      , test_window_updates_small_connection_window )
    ; "the client's SETTINGS_MAX_FRAME_SIZE", `Quick, test_peer_max_frame_size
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
    ; ( "flow control -- can send empty data frame"
      , `Quick
      , test_flow_control_can_send_empty_data_frame )
    ; ( "flow control -- response body closed with bytes pending"
      , `Quick
      , test_flow_control_body_closed_with_bytes_pending )
    ; "trailers", `Quick, test_trailers
    ; "reset stream before all DATA frames were sent", `Quick, test_reset_stream
    ; ( "reset stream before all DATA frames were sent (streaming response)"
      , `Quick
      , test_reset_stream_streaming_response )
    ; ( "connection window: WINDOW_UPDATE at start"
      , `Quick
      , test_connection_window_at_start )
    ; ( "connection window larger than the streams'"
      , `Quick
      , test_connection_window_larger_than_streams )
    ; ( "DATA frames that fill the connection window"
      , `Quick
      , test_data_frames_fill_connection_window )
    ; ( "DATA frames that fill a stream window"
      , `Quick
      , test_data_frames_fill_stream_window )
    ; ( "responses without a body, and max concurrent streams"
      , `Quick
      , test_empty_responses_max_concurrent_streams )
    ; ( "response without a body, request body pending"
      , `Quick
      , test_empty_response_request_body_pending )
    ; "pushed response without a body", `Quick, test_empty_pushed_response
    ; "response long after the request", `Quick, test_late_response
    ; ( "close stream refunds connection window on RST_STREAM"
      , `Quick
      , test_close_stream_refunds_window_rst )
    ; ( "close stream refunds connection window on Finished"
      , `Quick
      , test_close_stream_refunds_window_finished )
    ; ( "close stream refunds connection window after early response"
      , `Quick
      , test_close_stream_refunds_window_early_response )
    ; ( "request trailers before response keep stream half-closed"
      , `Quick
      , test_request_trailers_before_response )
    ; ( "request trailers split across HEADERS and CONTINUATION"
      , `Quick
      , test_request_trailers_continuation )
    ; ( "a CONTINUATION frame after refused trailers"
      , `Quick
      , test_continuation_after_refused_trailers )
    ; ( "padded DATA frame credits padding back to flow-control windows"
      , `Quick
      , test_padded_data_frame_window_update )
    ; ( "request body shorter than content-length at END_STREAM"
      , `Quick
      , test_short_request_body_at_end_stream )
    ; ( "100 Continue followed by final response"
      , `Quick
      , test_server_100_continue )
    ; ( "second HEADERS after malformed initial HEADERS"
      , `Quick
      , test_headers_after_malformed_headers )
    ; ( "second HEADERS on half-closed stream is connection error"
      , `Quick
      , test_headers_on_half_closed_stream )
    ; ( "Reqd.request_trailers exposes received request trailers"
      , `Quick
      , test_request_trailers_accessor )
    ; ( "graceful GOAWAY refuses new streams and lets active streams finish"
      , `Quick
      , test_graceful_goaway )
    ; "the client's GOAWAY(NO_ERROR)", `Quick, test_client_goaway
    ; "max_header_list_size", `Quick, test_max_header_list_size
    ; ( "the body of a request refused at its headers"
      , `Quick
      , test_refused_request_body )
    ; "client_errors", `Quick, test_client_errors
    ; "a stream reset before its response has gone, or after", `Quick, test_cut_short
    ; ( "graceful GOAWAY on idle connection closes after flushing GOAWAY"
      , `Quick
      , test_graceful_goaway_idle )
    ; ( "stream error on idle PRIORITY stream does not flip state on TTL"
      , `Quick
      , test_stream_error_on_idle_priority_stream )
    ; ( "padded + priority HEADERS overflow is connection error"
      , `Quick
      , test_padded_priority_headers_overflow )
    ; ( "truncated padded + priority HEADERS closes cleanly at EOF"
      , `Quick
      , test_truncated_padded_priority_headers_eof )
    ; ( "padded frame with zero payload length is connection error"
      , `Quick
      , test_padded_zero_length_frame )
    ]
end

let () =
  Alcotest.run
    "ocaml-h2 unit tests"
    [ "server_connection", Server_connection_tests.suite ]
