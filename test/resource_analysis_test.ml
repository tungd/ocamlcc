let ok = function Ok x -> x | Error e -> failwith e

let has_sub ~sub s =
  match Str.search_forward (Str.regexp_string sub) s 0 with
  | _ -> true
  | exception Not_found -> false

let analyze mli ml =
  Sys_util.with_temp_dir "res-analysis" (fun dir ->
    let mli_path = Filename.concat dir "spec.mli" in
    let ml_path = Filename.concat dir "demo.ml" in
    Sys_util.write_file mli_path mli;
    Sys_util.write_file ml_path ml;
    let specs = ok (Contracts.parse ~filename:mli_path mli) in
    let ra = Resource_analysis.create () in
    List.iter (Resource_analysis.add_contract ra ~modname:"Demo") specs;
    let res =
      Frontend.with_implementation
        ~ast:(Frontend.parse_file Parse.implementation ~filename:ml_path ml_path)
        ~include_dirs:[dir] ~hidden_include_dirs:[]
        ~output_prefix:(Filename.concat dir "demo") ~emit_cmi:true
        ~nostdlib:false ~no_alias_deps:false ~open_modules:[]
        ~filename:ml_path ~modname:"Demo" ""
        (fun _ impl ->
          Resource_analysis.add_implementation ra ~modname:"Demo" impl.structure impl.signature)
    in
    (match res with Ok () -> () | Error e -> failwith e.Frontend.msg);
    Resource_analysis.solve ra)

let expect results sym want_status want_sub =
  match Resource_analysis.find results sym with
  | None -> failwith ("missing resource summary for " ^ sym)
  | Some r ->
      assert (r.status = want_status);
      if want_sub <> "" then assert (has_sub ~sub:want_sub r.reason)

let () =
  let results = analyze {|
    val pure_add : int -> int -> int
    val ok_protect : string -> string
    (*@ s = ok_protect p borrows {} *)
    val ok_try : string -> string
    val ok_open : string -> in_channel
    (*@ h = ok_open p opens {h} *)
    val ok_borrow : in_channel -> string
    (*@ s = ok_borrow h borrows {h} *)
    val ok_close : in_channel -> unit
    (*@ u = ok_close h closes {h} *)
    val ok_transfer : string -> string
    val leak_normal : string -> unit
    val leak_exn : string -> string
    val leak_branch : bool -> string -> unit
    val double_close : string -> unit
    val use_after_close : string -> char
    val escape_ref : string -> in_channel ref
    val escape_closure : string -> (unit -> string)
    val escape_return : string -> in_channel
    val close_borrowed : in_channel -> unit
    (*@ u = close_borrowed h borrows {h} *)
    val missing_close_param : in_channel -> unit
    (*@ u = missing_close_param h closes {h} *)
  |} {|
    let pure_add a b = a + b

    let ok_protect p =
      let ic = open_in p in
      Fun.protect ~finally:(fun () -> close_in_noerr ic) (fun () -> input_line ic)

    let ok_try p =
      let ic = open_in p in
      try
        let line = input_line ic in
        close_in ic;
        line
      with exn ->
        close_in_noerr ic;
        raise exn

    let ok_open p = open_in p
    let ok_borrow h = input_line h
    let ok_close h = close_in h
    let ok_transfer p =
      let h = ok_open p in
      Fun.protect ~finally:(fun () -> ok_close h) (fun () -> ok_borrow h)

    let leak_normal p =
      let _ic = open_in p in
      ()

    let leak_exn p =
      let ic = open_in p in
      let line = input_line ic in
      close_in ic;
      line

    let leak_branch flag p =
      let ic = open_in p in
      if flag then close_in ic else ()

    let double_close p =
      let ic = open_in p in
      close_in ic;
      close_in ic

    let use_after_close p =
      let ic = open_in p in
      close_in ic;
      input_char ic

    let escape_ref p =
      let ic = open_in p in
      let r = ref ic in
      r

    let escape_closure p =
      let ic = open_in p in
      fun () -> input_line ic

    let escape_return p =
      let ic = open_in p in
      ic

    let close_borrowed h = close_in h
    let missing_close_param _h = ()
  |} in
  (* Non-resource pure functions produce no resource obligation. *)
  assert (Resource_analysis.find results "Demo.pure_add" = None);
  expect results "Demo.ok_protect" "proved" "";
  expect results "Demo.ok_try" "proved" "";
  expect results "Demo.ok_open" "proved" "";
  expect results "Demo.ok_borrow" "proved" "";
  expect results "Demo.ok_close" "proved" "";
  expect results "Demo.ok_transfer" "proved" "";
  expect results "Demo.leak_normal" "conflict" "normal exit";
  expect results "Demo.leak_exn" "conflict" "exceptional exit";
  expect results "Demo.leak_branch" "conflict" "branch exit";
  expect results "Demo.double_close" "conflict" "double close";
  expect results "Demo.use_after_close" "conflict" "use after close";
  expect results "Demo.escape_ref" "conflict" "escapes via ref";
  expect results "Demo.escape_closure" "conflict" "escapes via closure";
  expect results "Demo.escape_return" "conflict" "escapes via return";
  expect results "Demo.close_borrowed" "conflict" "cannot close borrowed resource";
  expect results "Demo.missing_close_param" "conflict" "declared in closes is not closed";
  print_endline "resource_analysis_test: ok"
