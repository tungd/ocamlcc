let compile source =
  let filename = Filename.temp_file "embedded" ".ml" in
  Fun.protect ~finally:(fun () -> Sys.remove filename) (fun () ->
    Out_channel.with_open_text filename (fun out -> output_string out source);
    Pipeline.compile_embedded_file (Pipeline.Request.create ~filename ~modname:"Probe"))

let expect_success source =
  match compile source with
  | Ok output -> output
  | Error message -> failwith message

let expect_error source expected =
  match compile source with
  | Error message when String.equal message expected -> ()
  | Error message -> failwith ("unexpected diagnostic: " ^ message)
  | Ok _ -> failwith ("unexpectedly compiled: " ^ source)

let () =
  ignore (expect_success "let min () = -1073741824 let max () = 1073741823");
  let expected = "embedded C does not support integer literal outside the signed 31-bit range" in
  expect_error "let run () = 1073741824" expected;
  expect_error "let run () = -1073741825" expected;
  expect_error "let run () = 4294967296" expected
