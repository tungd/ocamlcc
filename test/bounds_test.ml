let source = {|
let upwards (a : int array) =
  let total = ref 0 in
  for i = 0 to Array.length a - 1 do total := !total + a.(i) done;
  !total

let downwards bytes =
  for i = Bytes.length bytes - 1 downto 0 do Bytes.set bytes i 'a' done

let plus_one (a : int array) i =
  if i >= 0 && i < Array.length a - 1 then a.(i + 1) else 0

let exact_expression (a : int array) i =
  if 0 <= i + 1 && i + 1 < Array.length a then a.(i + 1) else 0

let last (a : int array) =
  let len = Array.length a in
  if len > 0 then a.(len - 1) else 0

let transitive (a : int array) i j =
  if 0 <= i && i <= j && j < Array.length a then a.(i) else 0

let can_wrap_low (a : int array) i =
  if i >= 0 && i + 1 < Array.length a then a.(i + 1) else 0

let can_wrap_high (a : int array) i =
  if i <= Array.length a && 0 <= i - 1 then a.(i - 1) else 0

let word bytes i =
  if 0 <= i && i <= Bytes.length bytes - 4 then Bytes.get_int32_ne bytes i
  else 0l

let incomplete_word bytes i =
  if 0 <= i && i < Bytes.length bytes then Bytes.get_int32_ne bytes i
  else 0l
|}

let compile mode =
  let request =
    { (Pipeline.Request.create ~filename:"bounds_test.ml" ~modname:"Bounds_test") with
      mode; stdlib_dir = Some Config.standard_library }
  in
  match Pipeline.compile_source request source with
  | Ok { Pipeline.Output.ssa; _ } -> ssa
  | Error error -> failwith error

let raises_bounds ssa name expected =
  let find needle from = Str.search_forward (Str.regexp_string needle) ssa from in
  let entry = find ("function l $ocamlcc_Bounds_test." ^ name ^ "(") 0 in
  let finish = find "\n}" entry in
  let guarded = match find "ocamlcc_raise_invalid_arg_oob" entry with
    | index -> index < finish
    | exception Not_found -> false
  in
  if guarded <> expected then failwith ("incorrect bounds-check decision for " ^ name)

let () =
  let release = compile Build_mode.Release in
  List.iter (fun name -> raises_bounds release name false)
    ["upwards"; "downwards"; "plus_one"; "exact_expression"; "last"; "transitive"; "word"];
  List.iter (fun name -> raises_bounds release name true)
    ["can_wrap_low"; "can_wrap_high"; "incomplete_word"];
  raises_bounds (compile Build_mode.Debug) "upwards" true

let () =
  let source = {|
    external length : int array -> int = "%array_length"
    external get : int array -> int -> int = "%array_safe_get"
    external ( + ) : int -> int -> int = "%addint"
    external ( >= ) : int -> int -> bool = "%greaterequal"
    external ( <= ) : int -> int -> bool = "%lessequal"
    external ( < ) : int -> int -> bool = "%lessthan"
    external ( && ) : bool -> bool -> bool = "%sequand"
    let edge a i =
      if i >= 0 && i <= 1073741823 && i + 1 < length a then get a (i + 1)
      else 0
  |} in
  let file = Filename.temp_file "bounds_embedded_" ".ml" in
  Fun.protect ~finally:(fun () -> Sys.remove file) (fun () ->
    Out_channel.with_open_text file (fun out -> output_string out source);
    let request = Pipeline.Request.create ~filename:file ~modname:"Bounds_embedded" in
    match Pipeline.compile_embedded_file request with
    | Error error -> failwith error
    | Ok library ->
        let checked = Str.regexp "ocamlcc_embedded_array_get([^\n]+, true)" in
        (match Str.search_forward checked library.Embedded_c.source 0 with
         | _ -> ()
         | exception Not_found -> failwith "a wrapping 31-bit index lost its embedded bounds check"))
