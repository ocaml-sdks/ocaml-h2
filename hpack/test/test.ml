open Hpack
module Json = Yojson.Basic.Util

let parse_file file =
  let json = Yojson.Basic.from_file file in
  let description =
    match Json.(json |> member "description" |> to_string_option) with
    | Some x -> x
    | None -> file
  in
  let cases =
    List.map
      (fun case ->
         let header_table_size =
           match Json.(case |> member "header_table_size" |> to_int_option) with
           | Some size -> size
           | None -> 4096
         in
         let wire =
           match Json.(case |> member "wire" |> to_string_option) with
           | Some hex -> Hex.to_string (`Hex hex)
           | None -> ""
         in
         let headers =
           List.map
             (function
               | `Assoc [ (name, `String value) ] ->
                 { Hpack.name; value; sensitive = false }
               | _ -> assert false)
             Json.(case |> member "headers" |> to_list)
         in
         header_table_size, wire, headers)
      Json.(json |> member "cases" |> to_list)
  in
  description, cases

let h x = Hex.to_string (`Hex x)
let hex_of_string s = s |> Hex.of_string |> Hex.show

let encode_headers encoder headers =
  let faraday = Faraday.create 0x1000 in
  List.iter (Encoder.encode_header encoder faraday) headers;
  Faraday.serialize_to_string faraday

let encode cases =
  let encoder = Hpack.Encoder.create 4096 in
  List.mapi
    (fun seq (_nosize, _nowire, headers) ->
       let wire = encode_headers encoder headers in
       seq, hex_of_string wire, headers)
    cases

let encode_file fixtures_dir (story, file) =
  let _, cases = parse_file file in
  let result = encode cases in
  let json =
    `Assoc
      [ "description", `String "Encoded by h2's HPACK implementation"
      ; ( "cases"
        , `List
            (result
            |> List.map @@ fun (seq, wire, headers) ->
               `Assoc
                 [ "seqno", `Int seq
                 ; "wire", `String wire
                 ; ( "headers"
                   , `List
                       (headers
                       |> List.map @@ fun { name; value; _ } ->
                          `Assoc [ name, `String value ]) )
                 ]) )
      ]
  in
  let channel =
    open_out Filename.(concat fixtures_dir (concat "ocaml-hpack" story))
  in
  Yojson.pretty_to_channel channel json;
  close_out channel

let encode_raw_data fixtures_dir files =
  List.iter (encode_file fixtures_dir) files

let header_equal { name; value; _ } { name = name'; value = value'; _ } =
  name = name' && value = value'

let header_testable =
  (module struct
    type t = header

    let pp formatter { name; value; _ } = Fmt.pf formatter "%s: %s" name value

    let _pp_with_index formatter { name; value; sensitive } =
      Fmt.pf formatter "%s: %s (%B)" name value sensitive

    let equal h1 h2 = header_equal h1 h2
  end : Alcotest.TESTABLE
    with type t = header)

let headers_list_pp =
  let (module Headers) = header_testable in
  Format.pp_print_list
    ~pp_sep:(fun fmt () -> Format.pp_print_string fmt ";\n")
    Headers.pp

let decode_headers decoder size wire =
  let parser = Angstrom.Buffered.parse (Decoder.decode_headers decoder) in
  match Decoder.set_capacity decoder size with
  | Error _ -> assert false
  | Ok () ->
    let state = Angstrom.Buffered.feed parser (`String wire) in
    let state' = Angstrom.Buffered.feed state `Eof in
    (match Angstrom.Buffered.state_to_option state' with
    | Some (Ok headers) -> List.rev headers
    | Some _ | None -> assert false)

let decode_headers_direct decoder size wire =
  match Decoder.set_capacity decoder size with
  | Error _ -> assert false
  | Ok () ->
    let bs = Bigstringaf.of_string ~off:0 ~len:(String.length wire) wire in
    (match Decoder.decode_headers_bigstring decoder bs with
    | Ok headers -> List.rev headers
    | Error _ -> assert false)

let decode cases =
  let encoder = Encoder.create 4096 in
  (* Note: Encoders and decoders are stateful. To check rountripping we need to
     use 2 decoders. Here's why: We initially decode the headers we parsed from
     JSON and assert that they're the same as the JSON we got.

     We then want to: 1. Encode the resulting headers 2. Decode them again 3.
     Check they are indeed the same

     The reason why we need 2 decoders is because of `1.` above. Since
     compression / decompression state is stateful, and we don't have access to
     the first encoder (which may have state about indexed fields that
     `decoder1` has computed in the meantime), using `decoder1` would produce
     wrong headers (given wrong expectations about indexed header fields).

     From then on, we can feel free to use the `encoder` / `decoder2` pair, as
     that effectively mimics the same "connection". In fact, encoding and
     decoding the same headers multiple times will make the compressed payload
     smaller. We check that too. *)
  let decoder1 = Decoder.create 65536 in
  let decoder1_direct = Decoder.create 65536 in
  let decoder2 = Decoder.create 65536 in
  List.iter
    (fun (size, wire, headers) ->
       Encoder.set_capacity encoder size;
       let decoded_headers = decode_headers decoder1 size wire in
       let decoded_headers_direct =
         decode_headers_direct decoder1_direct size wire
       in
       Alcotest.(check int)
         "same length"
         (List.length headers)
         (List.length decoded_headers);
       List.iter2
         (fun h1 h2 ->
            Alcotest.(
              check header_testable "Headers are decoded correctly" h1 h2))
         headers
         decoded_headers;
       Alcotest.(check int)
         "direct same length"
         (List.length headers)
         (List.length decoded_headers_direct);
       List.iter2
         (fun h1 h2 ->
            Alcotest.(
              check header_testable "Headers are decoded directly" h1 h2))
         headers
         decoded_headers_direct;
       (* roundtripping *)
       let encoded = encode_headers encoder decoded_headers in
       let decoded_headers' = decode_headers decoder2 size encoded in
       Alcotest.(check int)
         "same length"
         (List.length headers)
         (List.length decoded_headers);
       List.iter2
         (fun h1 h2 ->
            Alcotest.(
              check header_testable "Headers are decoded correctly" h1 h2))
         decoded_headers'
         decoded_headers;
       (* Now check that the `encoded_again` payload is smaller than the `encoded`
        * payload. Indexing has happened! *)
       let enc', dec' =
         Array.fold_left
           (fun (_, decoded_headers) _ ->
              let encoded_again = encode_headers encoder decoded_headers in
              let decoded_again = decode_headers decoder2 size encoded_again in
              encoded_again, decoded_again)
           ("", decoded_headers')
           (Array.make 5 0)
       in
       Alcotest.(check bool)
         "encoded_again payload is smaller or equal than encoded"
         true
         (String.length enc' <= String.length encoded);
       (* And check roundtripping again for good measure. *)
       List.iter2
         (fun h1 h2 ->
            Alcotest.(
              check header_testable "Headers are decoded correctly" h1 h2))
         dec'
         headers)
    cases

let rec take_n acc i ys =
  match i, ys with
  | 0, _ -> acc
  | _, [] -> acc
  | _, x :: xs when i > 0 -> take_n (x :: acc) (i - 1) xs
  | _ -> acc

let gen_suites fixtures =
  let gen_suite filename =
    let test_case_name, fixture = parse_file filename in
    test_case_name, `Slow, fun () -> decode fixture
  in
  List.map
    (fun (suite_name, files) ->
       let suite = List.map gen_suite files in
       suite_name, suite)
    fixtures

let files_in_dir dir = dir |> Sys.readdir |> Array.to_list

let read_fixtures fixtures_dir =
  fixtures_dir
  |> files_in_dir
  |> List.map (fun dir -> dir, Filename.concat fixtures_dir dir)
  (* don't need to decode raw-data, it's already in ocaml-hpack. *)
  |> List.filter (fun (dir, fullpath) ->
    Sys.is_directory fullpath && dir <> "raw-data")
  |> List.map (fun (dir, fullpath) ->
    let files_in_dir =
      fullpath
      |> files_in_dir
      |> List.map (fun file -> Filename.concat fullpath file)
      |> List.filter (fun file ->
        (not (Sys.is_directory file)) && Filename.extension file = ".json")
    in
    dir, files_in_dir)

let test_evicting_table_size_0 () =
  let hs =
    [ { name = ":method"; value = "GET"; sensitive = false }
    ; { name = "field_not_indexed"; value = "foo"; sensitive = false }
    ]
  in
  let encoder = Encoder.create 0 in
  let encoded_headers = encode_headers encoder hs in
  Alcotest.(check bool)
    "Encodes to non-zero hex"
    true
    (String.length encoded_headers > 0);
  (* From RFC7541§6.3: Dynamic Table Size Update
   *   A dynamic table size update signals a change to the size of the dynamic
   *   table.
   *   A dynamic table size update starts with the '001' 3-bit pattern
   *
   * Note: we add 0x20 at the beginning of the following wire to signal a
   * dynamic table size update of 0 before the remaining headers are
   * decoded. *)
  let wire = h ("20" ^ hex_of_string encoded_headers) in
  let decoder = Decoder.create 4096 in
  let decoded_headers = decode_headers decoder 4096 wire in
  List.iter2
    (fun h1 h2 ->
       Alcotest.(check header_testable "Decoded headers are roundtripped" h1 h2))
    hs
    decoded_headers

let test_evicting_table_size_0_followup () =
  let hs =
    [ { name = ":method"; value = "GET"; sensitive = false }
    ; { name = "field_not_indexed"; value = "foo"; sensitive = false }
    ; { name = "yet_another_field_not_indexed"
      ; value = "baz"
      ; sensitive = false
      }
    ]
  in
  let encoder = Encoder.create 60 in
  let encoded_headers = encode_headers encoder hs in
  Alcotest.(check bool)
    "Encodes to non-zero hex"
    true
    (String.length encoded_headers > 0);
  let decoder = Decoder.create 60 in
  let decoded_headers = decode_headers decoder 60 encoded_headers in
  List.iter2
    (fun h1 h2 ->
       Alcotest.(check header_testable "Decoded headers are roundtripped" h1 h2))
    hs
    decoded_headers

let test_end_of_table () =
  let hs =
    [ { name = ":method"; value = "GET"; sensitive = false }
    ; { name = "www-authenticate"; value = "Basic"; sensitive = false }
    ]
  in
  let encoder = Encoder.create 60 in
  let encoded_headers = encode_headers encoder hs in
  Alcotest.(check bool)
    "Encodes to non-zero hex"
    true
    (String.length encoded_headers > 0);
  let decoder = Decoder.create 60 in
  let decoded_headers = decode_headers decoder 60 encoded_headers in
  List.iter2
    (fun h1 h2 ->
       Alcotest.(check header_testable "Decoded headers are roundtripped" h1 h2))
    hs
    decoded_headers

let test_encode_newline () =
  let hs =
    [ { name = "authorization"; value = "helloworld\na"; sensitive = true } ]
  in
  let encoder = Encoder.create 4096 in
  let encoded_headers = encode_headers encoder hs in
  Alcotest.(check bool)
    "Encodes to non-zero hex"
    true
    (String.length encoded_headers > 0);
  let decoder = Decoder.create 4096 in
  let decoded_headers = decode_headers decoder 4096 encoded_headers in
  List.iter2
    (fun h1 h2 ->
       Alcotest.(check header_testable "Decoded headers are roundtripped" h1 h2))
    hs
    decoded_headers

(* An entry larger than the whole table empties it and is not added
   (RFC7541§4.4): the encoder must not refer to it afterwards, and the indices
   of the entries added after it must stay right. *)
let test_entry_larger_than_table () =
  let encoder = Encoder.create 4096 in
  let decoder = Decoder.create 4096 in
  let block hs =
    let wire = encode_headers encoder hs in
    let decoded = decode_headers decoder 4096 wire in
    List.iter2
      (fun h1 h2 -> Alcotest.(check header_testable "roundtripped" h1 h2))
      hs
      decoded
  in
  let h name value = { name; value; sensitive = false } in
  block [ h "x-a" "1" ];
  block [ h "x-big" (String.make 5000 'c') ];
  block [ h "x-b" "2" ];
  block [ h "x-a" "1"; h "x-b" "2" ];
  block [ h "x-big" (String.make 5000 'c') ];
  block [ h "x-big" "small" ]

(* The sizes that the dynamic table size updates at the start of a block
   declare. *)
let size_updates wire =
  let rec go i acc =
    if i < String.length wire && Char.code wire.[i] land 0xe0 = 0x20
    then
      let v = Char.code wire.[i] land 0x1f in
      if v < 31
      then go (i + 1) (v :: acc)
      else
        let rec more j v shift =
          let b = Char.code wire.[j] in
          let v = v + ((b land 0x7f) lsl shift) in
          if b land 0x80 = 0 then j + 1, v else more (j + 1) v (shift + 7)
        in
        let j, v = more (i + 1) 31 0 in
        go j (v :: acc)
    else List.rev acc
  in
  go 0 []

let decode_block decoder wire =
  let parser = Angstrom.Buffered.parse (Decoder.decode_headers decoder) in
  let state = Angstrom.Buffered.feed parser (`String wire) in
  match
    Angstrom.Buffered.state_to_option (Angstrom.Buffered.feed state `Eof)
  with
  | Some (Ok headers) -> Some (List.rev headers)
  | Some (Error _) | None -> None

(* The encoder against two decoders, as a peer changes
   SETTINGS_HEADER_TABLE_SIZE between header blocks: one whose table follows
   each new limit at once, and one whose table starts at 4,096 bytes and changes
   only with the encoder's size updates (RFC9113§4.3.1). Each block must decode
   to its headers with both; a size update must stay within the limit; after a
   reduction below the declared size, the next block must start with a size
   update within the reduced limit, even if the limit went up again since. *)
let test_table_size_changes () =
  let limits = [| 0; 60; 256; 1000; 4096; 8192; 65536 |] in
  let names =
    [| "x-a"; "x-b"; "idempotency-key"; "authorization"; "cookie" |]
  in
  for seed = 1 to 200 do
    let rng = Random.State.make [| seed |] in
    let encoder = Encoder.create 4096 in
    let follows = Decoder.create 65536 in
    let strict = Decoder.create 65536 in
    ignore (Decoder.set_capacity strict 4096 : (unit, _) result);
    let limit = ref 4096 in
    let lowest = ref 4096 in
    let declared = ref 4096 in
    for step = 1 to 50 do
      let where = Printf.sprintf "seed %d, step %d" seed step in
      if Random.State.int rng 4 = 0
      then (
        let l = limits.(Random.State.int rng (Array.length limits)) in
        limit := l;
        lowest := min !lowest l;
        Encoder.set_capacity encoder l;
        ignore (Decoder.set_capacity follows l : (unit, _) result))
      else
        let value () =
          match Random.State.int rng 4 with
          | 0 -> String.make (1 + Random.State.int rng 2000) 'v'
          | 1 -> string_of_int (Random.State.int rng 1_000_000)
          | _ -> string_of_int (Random.State.int rng 4)
        in
        let hs =
          List.init
            (1 + Random.State.int rng 6)
            (fun _ ->
               { name = names.(Random.State.int rng (Array.length names))
               ; value = value ()
               ; sensitive = Random.State.int rng 8 = 0
               })
        in
        let f = Faraday.create 0x1000 in
        Encoder.start_block encoder f;
        List.iter (Encoder.encode_header encoder f) hs;
        let wire = Faraday.serialize_to_string f in
        let updates = size_updates wire in
        List.iter
          (fun u ->
             Alcotest.(check bool)
               (where ^ ": a size update within the limit")
               true
               (u <= !limit))
          updates;
        if !lowest < !declared
        then
          Alcotest.(check bool)
            (where ^ ": a size update after a reduction")
            true
            (match updates with u :: _ -> u <= !lowest | [] -> false);
        (match List.rev updates with u :: _ -> declared := u | [] -> ());
        lowest := !limit;
        let check name decoder =
          match decode_block decoder wire with
          | Some decoded ->
            Alcotest.(check int)
              (where ^ ": " ^ name ^ ", as many headers")
              (List.length hs)
              (List.length decoded);
            List.iter2
              (fun h1 h2 ->
                 Alcotest.(check header_testable (where ^ ": " ^ name) h1 h2))
              hs
              decoded
          | None ->
            Alcotest.failf
              "%s: %s, the block does not decode (limit %d, updates [%s], %s)"
              where
              name
              !limit
              (String.concat "; " (List.map string_of_int updates))
              (hex_of_string (String.sub wire 0 (min 8 (String.length wire))))
        in
        check "a decoder that follows the limit" follows;
        check "a decoder told by size updates" strict
    done
  done

(* What decoding a block gives, as a string: an exception there is a bug. *)
let decode_outcome decoder wire =
  match
    let parser = Angstrom.Buffered.parse (Decoder.decode_headers decoder) in
    let state = Angstrom.Buffered.feed parser (`String wire) in
    Angstrom.Buffered.feed state `Eof
  with
  | Done (_, Ok _) -> "ok"
  | Done (_, Error _) | Fail _ -> "error"
  | Partial _ -> "partial"
  | exception e -> Printexc.to_string e

(* From RFC7541§5.1: integer encodings that exceed implementation limits are
   decoding errors. A long one used to overflow and become negative. *)
let test_long_integers () =
  let check msg wire =
    Alcotest.(check string)
      msg
      "error"
      (decode_outcome (Decoder.create 4096) wire)
  in
  (* 2^62 + 2^56 - 1 after the prefix: negative with 63-bit integers. *)
  let long = String.make 8 '\xff' ^ "\x40" in
  check "an index" ("\xff" ^ long);
  check "a name index" ("\x7f" ^ long);
  check "a string length" ("\x40\xff" ^ long);
  check "a table size" ("\x3f" ^ long);
  (* Found by the test below. *)
  check
    "a block found by fuzzing"
    "\127\209\164\159\145\148\150\192\174\196~\170\005";
  (* Four octets after the prefix are still accepted. *)
  Alcotest.(check string)
    "a size update of 4096"
    "ok"
    (decode_outcome (Decoder.create 4096) "\x3f\xe1\x1f")

(* Random blocks, and valid blocks damaged or cut short, on the same connection:
   decoding must fail cleanly, never raise. *)
let test_damaged_blocks () =
  let rng = Random.State.make [| 42 |] in
  let names = [| "x-a"; "cookie"; ":path"; "authorization"; "content-type" |] in
  for i = 1 to 5_000 do
    let decoder = Decoder.create 4096 in
    let encoder = Encoder.create 4096 in
    for _ = 1 to 1 + Random.State.int rng 4 do
      let f = Faraday.create 256 in
      for _ = 0 to Random.State.int rng 5 do
        Encoder.encode_header
          encoder
          f
          { name = names.(Random.State.int rng (Array.length names))
          ; value =
              String.init (Random.State.int rng 300) (fun _ ->
                Char.chr (Random.State.int rng 256))
          ; sensitive = Random.State.int rng 5 = 0
          }
      done;
      let valid = Faraday.serialize_to_string f in
      let wire =
        match Random.State.int rng 3 with
        | 0 ->
          String.init (Random.State.int rng 64) (fun _ ->
            Char.chr (Random.State.int rng 256))
        | 1 ->
          let b = Bytes.of_string valid in
          for _ = 1 to 1 + Random.State.int rng 3 do
            if Bytes.length b > 0
            then
              Bytes.set
                b
                (Random.State.int rng (Bytes.length b))
                (Char.chr (Random.State.int rng 256))
          done;
          Bytes.to_string b
        | _ ->
          String.sub valid 0 (Random.State.int rng (String.length valid + 1))
      in
      match decode_outcome decoder wire with
      | "ok" | "error" | "partial" -> ()
      | e -> Alcotest.failf "connection %d: %s on %S" i e wire
    done
  done

(* Each byte, NUL included, in a value long enough that the encoder codes it
   with Huffman's code: the value comes back as it was. *)
let test_huffman_every_byte () =
  for b = 0 to 255 do
    let value =
      String.make 20 'a' ^ String.make 1 (Char.chr b) ^ String.make 20 'a'
    in
    let hs = [ { name = "x-a"; value; sensitive = false } ] in
    let encoder = Encoder.create 4096 in
    let wire = encode_headers encoder hs in
    Alcotest.(check bool)
      "Huffman's code is used"
      true
      (String.length wire < String.length value);
    let decoder = Decoder.create 4096 in
    match decode_headers decoder 4096 wire with
    | [ h ] ->
      Alcotest.(check string) (Printf.sprintf "byte %d" b) value h.value
    | _ -> Alcotest.fail "one header expected"
  done

(* The dynamic tables start with room for the entries that their initial size
   can hold; a smaller size evicts. *)
let test_table_growth () =
  let hs =
    List.init 600 (fun i ->
      { name = Printf.sprintf "x-h%d" i
      ; value = string_of_int i
      ; sensitive = false
      })
  in
  let check msg decoded =
    List.iter2
      (fun h1 h2 -> Alcotest.(check header_testable msg h1 h2))
      hs
      decoded
  in
  let encoder = Encoder.create 4096 in
  Encoder.set_capacity encoder 65536;
  let decoder = Decoder.create 65536 in
  let first = encode_headers encoder hs in
  check "First block" (decode_headers decoder 65536 first);
  (* The encoder keeps its table to 4,096 bytes, whatever the decoder allows:
     its table does not grow here. *)
  let second = encode_headers encoder hs in
  check "Second block" (decode_headers decoder 65536 second);
  Encoder.set_capacity encoder 1024;
  let third = encode_headers encoder hs in
  check "Third block, smaller table" (decode_headers decoder 1024 third);
  let fourth = encode_headers encoder hs in
  check "Fourth block, smaller table" (decode_headers decoder 1024 fourth)

(* One byte can stand for a large header of the dynamic table: the headers'
   size is bounded, not the block's alone, and the table is right after a block
   over the limit. *)
let test_header_list_limit () =
  let literal name value =
    Printf.sprintf
      "\x40%c%s%c%s"
      (Char.chr (String.length name))
      name
      (Char.chr (String.length value))
      value
  in
  let decode label decoder wire =
    let direct, angstrom = decoder in
    let bs = Bigstringaf.of_string ~off:0 ~len:(String.length wire) wire in
    let a = Decoder.decode_headers_bigstring direct bs in
    let b =
      match
        Angstrom.parse_bigstring
          ~consume:All
          (Decoder.decode_headers angstrom)
          bs
      with
      | Ok r -> r
      | Error e -> Alcotest.fail e
    in
    Alcotest.(check bool) (label ^ ": both decoders agree") true (a = b);
    a
  in
  let create limit =
    ( Decoder.create ~max_header_list_size:limit 4096
    , Decoder.create ~max_header_list_size:limit 4096 )
  in
  let value = String.make 100 'a' in
  (* Each takes 3 + 100 + 32 bytes. *)
  let decoder = create (3 * 135) in
  let count label wire =
    match decode label decoder wire with
    | Ok l -> List.length l
    | Error Header_list_too_large -> -1
    | Error Decoding_error -> Alcotest.fail (label ^ ": decoding error")
  in
  let check label expected wire =
    Alcotest.(check int) label expected (count label wire)
  in
  check "at the limit" 3 (literal "x-a" value ^ "\xbe\xbe");
  check "over the limit" (-1) (String.make 1000 '\xbe' ^ literal "x-b" "1");
  (match decode "after" decoder "\xbe\xbf" with
  | Ok [ a; b ] ->
    Alcotest.(check string) "x-a is still there" "x-a" a.name;
    Alcotest.(check string) "x-b was added" "x-b" b.name
  | _ -> Alcotest.fail "expected two headers");
  match decode "no limit" (Decoder.create 4096, Decoder.create 4096)
          (literal "x-a" value ^ String.make 1000 '\xbe')
  with
  | Ok l -> Alcotest.(check int) "no limit" 1001 (List.length l)
  | Error _ -> Alcotest.fail "expected no limit"

let test_direct_decoder_errors () =
  let check_err label wire =
    let dec = Decoder.create 4096 in
    let bs = Bigstringaf.of_string ~off:0 ~len:(String.length wire) wire in
    match Decoder.decode_headers_bigstring dec bs with
    | Error Decoding_error -> ()
    | Ok _ | Error Header_list_too_large ->
      Alcotest.fail ("expected Decoding_error for " ^ label)
  in
  (* Index 0 is invalid (RFC 7541 §6.1) *)
  check_err "index 0" "\x80";
  (* Out-of-bounds index *)
  check_err "index > table" "\xfe";
  (* Truncated multi-byte integer *)
  check_err "truncated int" "\xff\x80";
  (* Overflowing multi-byte integer *)
  check_err "overflow int" ("\xff" ^ String.make 12 '\xff' ^ "\x01");
  (* Truncated literal string *)
  check_err "truncated string" "\x40\x05abc";
  (* Invalid Huffman padding (not all 1-bits) *)
  check_err "bad huffman padding" "\x40\x81\x00\x01a";
  (* Dynamic table size update after a header *)
  check_err "table size update after header" "\x82\x20";
  (* Dynamic table size update exceeding max capacity *)
  check_err "table size > max" "\x3f\xe1\x2f"

let () =
  let fixtures_dir = "hpack-test-case" in
  let raw_data_dir = Filename.concat fixtures_dir "raw-data" in
  let raw_data =
    raw_data_dir
    |> files_in_dir
    |> List.map (fun file -> file, Filename.concat raw_data_dir file)
    |> List.sort (fun (file, _) (file2, _) -> compare file file2)
  in
  (try Unix.mkdir (Filename.concat fixtures_dir "ocaml-hpack") 0o755 with
  | Unix.Unix_error (Unix.EEXIST, _, _) -> ());
  encode_raw_data fixtures_dir raw_data;
  (* Now, test decoding what we just encoded + roundtripping *)
  let fixtures = read_fixtures fixtures_dir in
  let suites = gen_suites fixtures in
  Alcotest.run
    "HPACK"
    (( "Handcrafted HPACK tests"
     , [ ( "Evictions from the dynamic table with 0 capacity"
         , `Quick
         , test_evicting_table_size_0 )
       ; ( "Evictions from the dynamic table with 0 capacity (followup test)"
         , `Quick
         , test_evicting_table_size_0_followup )
       ; ( "Encoding the header from the end of the static table"
         , `Quick
         , test_end_of_table )
       ; ( "Encode huffman chars with bit length > 24"
         , `Quick
         , test_encode_newline )
       ; "An entry larger than the table", `Quick, test_entry_larger_than_table
       ; ( "Changes of the dynamic table's size, at random"
         , `Quick
         , test_table_size_changes )
       ; "Integers too long", `Quick, test_long_integers
       ; "Damaged blocks", `Quick, test_damaged_blocks
       ; "Huffman's code, every byte", `Quick, test_huffman_every_byte
       ; "Dynamic tables that grow and shrink", `Quick, test_table_growth
       ; "Header list over the limit", `Quick, test_header_list_limit
       ; ( "Direct decoder rejects malformed HPACK inputs"
         , `Quick
         , test_direct_decoder_errors )
       ] )
    :: suites)
