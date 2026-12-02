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
  match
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
        failwith "expected null-pointer error code"
