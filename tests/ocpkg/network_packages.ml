external collect_cycles : unit -> int = "ocamlcc_arc_collect"
external live_objects : unit -> int = "ocamlcc_arc_live"

let check_integers () =
  let open Optint in
  assert (to_int32 (of_int32 0xdead_beefl) = 0xdead_beefl);
  assert (Int63.equal (Int63.succ Int63.max_int) Int63.min_int);
  assert (Int63.to_int64 (Int63.of_int64 0x1020_3040_5060_7080L) = 0x1020_3040_5060_7080L);
  match Int63.is_immediate with
  | Conditional.True -> assert (Int63.of_int 42 = 42)
  | Conditional.False -> failwith "expected an immediate Int63 on the native target"

let check_packet () =
  let packet = Cstruct.create 12 in
  Cstruct.memset packet 0;
  Cstruct.set_uint8 packet 0 3;
  Cstruct.BE.set_uint32 packet 1 0xabcd_1234l;
  Cstruct.LE.set_uint16 packet 5 258;
  Cstruct.blit_from_string "abc" 0 packet 7 3;
  assert (Cstruct.get_uint8 packet 0 = 3);
  assert (Cstruct.BE.get_uint32 packet 1 = 0xabcd_1234l);
  assert (Cstruct.LE.get_uint16 packet 5 = 258);
  Cstruct.blit packet 7 packet 8 3;
  let payload = Cstruct.sub packet 8 3 in
  assert (Cstruct.equal payload (Cstruct.of_string "abc"));
  let digest = Digestif.SHA256.digest_bigstring (Cstruct.to_bigarray payload) in
  assert (Digestif.SHA256.to_hex digest =
    "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad");
  let copy = Bytes.create 3 in
  Cstruct.blit_to_bytes payload 0 copy 0 3;
  assert (Bytes.to_string copy = "abc")

let check_codec () =
  let codec = Encore.Syntax.product (Encore.Syntax.const "seq=")
      (Encore.Syntax.while1 (function '0' .. '9' -> true | _ -> false)) in
  let encode = Encore.to_lavoisier codec in
  let decode = Encore.to_angstrom codec in
  let frame = Encore.Lavoisier.emit_string ("seq=", "42") encode in
  assert (frame = "seq=42");
  assert (Angstrom.parse_string ~consume:All decode frame = Ok ("seq=", "42"));
  assert (Result.is_error (Angstrom.parse_string ~consume:All decode "seq="))

let () =
  check_integers ();
  check_packet ();
  check_codec ();
  ignore (collect_cycles ());
  let before = live_objects () in
  for _ = 1 to 40 do
    check_packet ();
    check_codec ()
  done;
  ignore (collect_cycles ());
  let after = live_objects () in
  if after <> before then failwith (Printf.sprintf "ARC live objects: %d -> %d" before after);
  print_endline "native network packages passed"
