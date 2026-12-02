let contains ~needle haystack =
  let n = String.length needle and h = String.length haystack in
  let rec loop i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else loop (i + 1)
  in
  loop 0

let () =
  let mli = {|
    type t
    type reading = { value : int; valid : bool }
    type mode = Off | On | Calibrate of int
    val create : int -> int -> t [@@embedded.slots 2]
    val step : t -> int -> t * bool [@@embedded.slots 1]
    val inspect : t -> reading
    val set_mode : mode -> int option -> int
  |} in
  (match
    Embedded_bindgen.generate ~filename:"sensor.mli" ~modname:"Sensor" mli
  with
  | Error msg -> failwith msg
  | Ok { header; shim_c; exported_symbols } ->
      (* Clean C symbol names without _5f escaping *)
      List.iter (fun sym ->
        if not (List.mem sym exported_symbols) then
          failwith ("missing exported symbol: " ^ sym))
        [ "sensor_t_destroy"; "sensor_create"; "sensor_step"; "sensor_inspect"; "sensor_set_mode" ];
      (* Header checks *)
      if not (contains ~needle:"typedef struct sensor_t_s *sensor_t;" header) then
        failwith "missing opaque handle typedef";
      if not (contains ~needle:"ocamlcc_embedded_status sensor_step(sensor_t *handle, int32_t arg1, bool *out);" header) then
        failwith "missing state-transition signature for sensor_step";
      if not (contains ~needle:"ocamlcc_embedded_status sensor_create(int32_t arg0, int32_t arg1, sensor_t *out);" header) then
        failwith "missing create signature for sensor_create";
      if not (contains ~needle:"typedef struct {" header) then
        failwith "missing struct typedefs";
      (* Shim checks *)
      if not (contains ~needle:"ocamlcc_embedded_can_allocate(2u)" shim_c) then
        failwith "expected [@embedded.slots 2] capacity check";
      if not (contains ~needle:"ocamlcc_embedded_fits_int" shim_c) then
        failwith "expected 31-bit int range check";
      if not (contains ~needle:"ocamlcc_embedded_Sensor_set_5fmode" shim_c) then
        failwith "expected shim to call escaped low-level symbol";
      if not (contains ~needle:"OCAMLCC_EMBEDDED_ERR_NULL" shim_c) then
        failwith "expected null-pointer error code");
  (* String, bytes, char, and int array marshaling *)
  let buf_mli = {|
    val checksum : bytes -> int
    val make_report : int -> int -> bytes [@@embedded.slots 1]
    val sum_keys : int array -> int
    val decode_keys : int -> int array [@@embedded.slots 1]
    val upper_byte : char -> char
  |} in
  match
    Embedded_bindgen.generate ~filename:"hid.mli" ~modname:"Hid" buf_mli
  with
  | Error msg -> failwith msg
  | Ok { header; shim_c; exported_symbols } ->
      List.iter (fun sym ->
        if not (List.mem sym exported_symbols) then
          failwith ("missing exported symbol: " ^ sym))
        [ "hid_checksum"; "hid_make_report"; "hid_sum_keys"; "hid_decode_keys"; "hid_upper_byte" ];
      if not (contains ~needle:"ocamlcc_embedded_bytes_view" header) then
        failwith "expected ocamlcc_embedded_bytes_view in header";
      if not (contains ~needle:"ocamlcc_embedded_bytes_buf *out" header) then
        failwith "expected ocamlcc_embedded_bytes_buf *out in header";
      if not (contains ~needle:"ocamlcc_embedded_int_array_view" header) then
        failwith "expected ocamlcc_embedded_int_array_view in header";
      if not (contains ~needle:"ocamlcc_embedded_int_array_buf *out" header) then
        failwith "expected ocamlcc_embedded_int_array_buf *out in header";
      if not (contains ~needle:"uint8_t" header) then
        failwith "expected uint8_t for char in header";
      if not (contains ~needle:"ocamlcc_embedded_bytes_of_slice" shim_c) then
        failwith "expected ocamlcc_embedded_bytes_of_slice in shim";
      if not (contains ~needle:"ocamlcc_embedded_int_array_of_slice" shim_c) then
        failwith "expected ocamlcc_embedded_int_array_of_slice in shim"
