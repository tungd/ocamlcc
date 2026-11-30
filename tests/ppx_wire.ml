(* Round-trip a compiler AST through the native runtime's Marshal reader and
   writer. The payload is opaque here and the compiler typechecks the result. *)
let () =
  let magic, filename, ast =
    In_channel.with_open_bin Sys.argv.(1) (fun input ->
      let magic = really_input_string input 12 in
      let filename : string = Marshal.from_channel input in
      let ast : Obj.t = Marshal.from_channel input in
      assert (Filename.check_suffix filename ".ml" || Filename.check_suffix filename ".mli");
      magic, filename, ast)
  in
  Out_channel.with_open_bin Sys.argv.(2) (fun output ->
    output_string output magic;
    Marshal.to_channel output filename [];
    Marshal.to_channel output ast [])
