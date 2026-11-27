let[@inline never] encode_scalar n = Uchar.unsafe_of_int n
let[@inline never] via_map f v = Option.map f v
let[@inline never] via_bind r f = Result.bind r f
let[@inline never] via_fold f init xs = List.fold_left f init xs
let[@inline never] read32 bytes offset = Int32.to_int (Bytes.get_int32_le bytes offset)
let[@inline never] read64 bytes offset = Int64.to_int (Bytes.get_int64_le bytes offset)
let[@inline never] read16 text offset keep =
  let value = String.get_uint16_le text offset in
  value, keep

type page = { scalars : bytes }
type row = { mutable page : page; mutable base : int }

let[@inline never] write_row row col scalar =
  Bytes.set_int32_le row.page.scalars ((row.base + col) * 4) (Int32.of_int scalar)

let expect_bounds_error read bytes offset =
  match read bytes offset with
  | _ -> failwith "expected Invalid_argument"
  | exception Invalid_argument message -> assert (message = "index out of bounds")

let () =
  assert (Uchar.to_int (encode_scalar 0x1f642) = 0x1f642);
  assert (via_map succ (Some 41) = Some 42);
  assert (via_bind (Ok 6) (fun n -> Ok (n * 7)) = Ok 42);
  assert (via_fold ( + ) 0 [10; 15; 17] = 42);
  let fiber = Fiber.create (fun n ->
    match via_map Fiber.suspend (Some n) with
    | None -> assert false
    | Some n -> n + 1)
  in
  assert (Fiber.resume fiber 17 = 17);
  assert (Fiber.resume fiber 41 = 42);
  let bytes = Bytes.make 17 '\x00' in
  Bytes.set_int32_le bytes 1 Int32.min_int;
  Bytes.set_int64_le bytes 5 0x7fff_ffff_ffff_ffffL;
  assert (read32 bytes 1 = -2_147_483_648);
  assert (read64 bytes 5 = -1);
  let text = "\x00\x34\x12" in
  let value, kept = read16 text 1 bytes in
  assert (value = 0x1234 && kept == bytes);
  expect_bounds_error (fun text offset -> read16 text offset bytes) text 2;
  expect_bounds_error (fun text offset -> read16 text offset bytes) text (-1);
  expect_bounds_error read32 bytes (-1);
  expect_bounds_error read64 bytes 10;
  expect_bounds_error read64 bytes max_int;
  expect_bounds_error read64 (Bytes.make 7 '\x00') 0;
  let row = { page = { scalars = bytes }; base = 1 } in
  write_row row (1 lsl (Sys.int_size - 2)) 42;
  assert (read32 row.page.scalars 4 = 42);
  expect_bounds_error (fun row col -> write_row row col 7) row (-2);
  assert (read32 row.page.scalars 4 = 42)
