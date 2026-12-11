let check = function Ok value -> value | Error message -> failwith message

let () =
  let reader, writer = Unix.pipe () in
  let output = Bytes.of_string "unix" in
  assert (Unix.write writer output 0 4 = 4);
  Unix.close writer;
  let input = Bytes.create 4 in
  assert (Unix.read reader input 0 4 = 4);
  Unix.close reader;
  let value = Json_model.{count = Model.count (); input = Bytes.to_string input} in
  let json = check (Jsont_bytesrw.encode_string Json_model.jsont value) in
  assert (check (Jsont_bytesrw.decode_string Json_model.jsont json) = value);
  print_endline json
