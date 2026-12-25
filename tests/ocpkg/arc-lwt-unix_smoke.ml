let invalid f =
  match Lwt_main.run (f ()) with
  | exception Invalid_argument _ -> ()
  | _ -> assert false

let () =
  let reader, writer = Unix.pipe () in
  let ch = Lwt_io.of_fd ~mode:Input reader in
  let dst = Bytes.make 5 '.' in
  assert (Unix.single_write_substring writer "_abc_" 1 3 = 3);
  Unix.close writer;
  (* A short source must not disguise an oversized destination request. *)
  List.iter (fun (pos, len) ->
      invalid (fun () -> Lwt_io.read_into ch dst pos len);
      invalid (fun () -> Lwt_io.read_into_exactly ch dst pos len))
    [1, 5; 0, -1; min_int, 0; 0, min_int; 6, 0; max_int, 1; 1, max_int];
  assert (Bytes.to_string dst = ".....");
  assert (Lwt_main.run (Lwt_io.read_into ch dst 5 0) = 0);
  Lwt_main.run (Lwt_io.read_into_exactly ch dst 5 0);
  (* None of those calls may have consumed input, even by prefetching. *)
  assert (Unix.read reader dst 1 1 = 1 && Bytes.get dst 1 = 'a');
  assert (Lwt_main.run (Lwt_io.read_into ch dst 2 1) = 1);
  assert (match Lwt_main.run (Lwt_io.read_into_exactly ch dst 3 2) with
    | exception End_of_file -> true
    | () -> false);
  assert (Bytes.to_string dst = ".abc.");
  Lwt_main.run (Lwt_io.close ch);
  (* Cross the 4096-byte refill boundary without relying on pipe capacity. *)
  let data = String.init 4103 (fun i -> Char.chr (i mod 251)) in
  Lwt_main.run (Lwt_io.with_file ~mode:Output "payload" (fun ch ->
      Lwt_io.write ch data));
  let dst = Bytes.make 4105 '.' in
  Lwt_main.run (Lwt_io.with_file ~mode:Input "payload" (fun ch ->
      Lwt_io.read_into_exactly ch dst 1 4103));
  assert (Bytes.to_string dst = "." ^ data ^ ".");
  Sys.remove "payload";
  print_endline "ARC Lwt buffered transfers passed"
