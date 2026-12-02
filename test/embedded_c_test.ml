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

let contains ~needle haystack =
  let n = String.length needle and h = String.length haystack in
  let rec loop i =
    if i + n > h then false
    else if String.sub haystack i n = needle then true
    else loop (i + 1)
  in
  loop 0

let () =
  ignore (expect_success "let min () = -1073741824 let max () = 1073741823");
  let expected = "embedded C does not support integer literal outside the signed 31-bit range" in
  expect_error "let run () = 1073741824" expected;
  expect_error "let run () = -1073741825" expected;
  expect_error "let run () = 4294967296" expected;
  (* Perceus in-place reuse: DropReuse + AllocReuse + FreeReuse *)
  let reuse_out = expect_success {|
    type t = { low : int; high : int; active : bool }
    external ( + ) : int -> int -> int = "%addint"
    external ( > ) : int -> int -> bool = "%gtint"
    external ( >= ) : int -> int -> bool = "%geint"
    let step state sample =
      let low = state.low in
      let high = state.high in
      let active = if state.active then sample > low else sample >= high in
      { low; high; active }, active
    let cond_reuse p flag =
      let x, y = p in
      if flag then let q = (x + 1, y) in let a, _ = q in a else x
  |} in
  if not (contains ~needle:"ocamlcc_embedded_drop_reuse" reuse_out.source) then
    failwith "expected ocamlcc_embedded_drop_reuse in generated C";
  if not (contains ~needle:"ocamlcc_embedded_alloc_reuse" reuse_out.source) then
    failwith "expected ocamlcc_embedded_alloc_reuse in generated C"
