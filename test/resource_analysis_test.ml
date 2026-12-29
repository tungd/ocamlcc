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
      if r.status <> want_status then
        failwith (Printf.sprintf "%s expected %s, got %s (%s)" sym want_status r.status r.reason);
      if want_sub <> "" then assert (has_sub ~sub:want_sub r.reason)

let () =
  let results = analyze {|
    val pure_add : int -> int -> int
    val ok_protect : string -> string
    (*@ s = ok_protect p borrows {} *)
    val ok_try : string -> string
    val ok_open : string -> in_channel
    (*@ h = ok_open p opens {h} *)
    val checked_open : string -> int
    (*@ fd = checked_open p opens {fd} *)
    val wrong_guard : string -> int
    (*@ fd = wrong_guard p opens {fd} *)
    val wrong_status : string -> int -> int
    (*@ fd = wrong_status p n opens {fd} *)
    val returns_error : string -> int
    (*@ fd = returns_error p opens {fd} *)
    val lost_descriptor : string -> int
    (*@ fd = lost_descriptor p opens {fd} *)
    val partial_return : bool -> string -> int
    (*@ fd = partial_return flag p opens {fd} *)
    val catch_invalid : string -> int
    (*@ fd = catch_invalid p opens {fd} *)
    val borrowed_fallback : int -> string -> int
    (*@ fd = borrowed_fallback old p borrows {old} opens {fd} *)
    val open_either : bool -> string -> string -> int
    (*@ fd = open_either flag a b opens {fd} *)
    val partial_close : bool -> string -> unit
    (*@ u = partial_close flag p borrows {} *)
    val unchecked_open : string -> unit
    (*@ u = unchecked_open p borrows {} *)
    val close_one_of_two : bool -> int -> int -> unit
    (*@ u = close_one_of_two flag a b closes {a, b} *)
    val close_either : bool -> string -> string -> unit
    (*@ u = close_either flag a b borrows {} *)
    val close_on_success : string -> unit
    (*@ u = close_on_success p borrows {} *)
    val leak_on_success : string -> unit
    (*@ u = leak_on_success p borrows {} *)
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
    val missing_case : in_channel -> unit
    (*@ u = missing_case h closes {h} *)
    val borrow_case : in_channel -> unit
    (*@ u = borrow_case h borrows {h} *)
    val close_case : in_channel -> unit
    (*@ u = close_case h closes {h} *)
    val borrow_loop : in_channel -> int -> unit
    (*@ u = borrow_loop h n borrows {h} *)
    val close_loop : in_channel -> bool -> unit
    (*@ u = close_loop h stop borrows {h} *)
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
    external raw_open : string -> int -> int -> int = "arc_unix_openfile"
    external raw_close : int -> int = "arc_unix_close"
    let checked_open p =
      let fd = raw_open p 0 0 in
      if fd < 0 then raise (Failure p) else fd
    let wrong_guard p =
      let fd = raw_open p 0 0 in
      if fd <= 0 then raise (Failure p) else fd
    let wrong_status p n =
      let fd = raw_open p 0 0 in
      if n < 0 then raise (Failure p) else fd
    let returns_error p =
      let fd = raw_open p 0 0 in
      if fd < 0 then 0 else fd
    let lost_descriptor p =
      let fd = raw_open p 0 0 in
      if fd < 0 then raise (Failure p) else 0
    let partial_return flag p =
      let fd = raw_open p 0 0 in
      if fd < 0 then raise (Failure p) else if flag then fd else 0
    let catch_invalid p =
      try checked_open p with _ -> 0
    let borrowed_fallback old p =
      let fd = raw_open p 0 0 in
      if fd < 0 then old else fd
    let open_either flag a b =
      if flag then checked_open a else checked_open b
    let partial_close flag p =
      let fd = raw_open p 0 0 in
      if fd < 0 then () else ignore (raw_close (if flag then fd else 0))
    let unchecked_open p = ignore (raw_open p 0 0)
    let close_one_of_two flag a b =
      ignore (raw_close (match flag with true -> a | false -> b))
    let close_either flag a b =
      ignore (raw_close (match flag with true -> checked_open a | false -> checked_open b))
    let close_on_success p =
      let fd = raw_open p 0 0 in
      if fd < 0 then () else ignore (raw_close fd)
    let leak_on_success p =
      let fd = raw_open p 0 0 in
      if fd < 0 then () else ()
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
    let missing_case = function _ -> ()
    let borrow_case = function h -> close_in h
    let close_case = function h -> close_in h
    let borrow_loop h n = for _i = 1 to n do ignore (input_line h) done
    let close_loop h stop = while not stop do close_in h done
    let missing_close_param _h = ()
  |} in
  (* Non-resource pure functions produce no resource obligation. *)
  assert (Resource_analysis.find results "Demo.pure_add" = None);
  expect results "Demo.ok_protect" "proved" "";
  expect results "Demo.ok_try" "proved" "";
  expect results "Demo.ok_open" "proved" "";
  expect results "Demo.checked_open" "proved" "";
  expect results "Demo.open_either" "proved" "";
  expect results "Demo.close_either" "proved" "";
  expect results "Demo.close_one_of_two" "conflict" "cannot establish which resource";
  expect results "Demo.unchecked_open" "conflict" "unchecked";
  expect results "Demo.close_on_success" "proved" "";
  expect results "Demo.leak_on_success" "conflict" "unclosed resource";
  List.iter (fun name -> expect results ("Demo." ^ name) "conflict" "")
    ["wrong_guard"; "wrong_status"; "returns_error"; "lost_descriptor";
     "partial_return"; "catch_invalid"; "borrowed_fallback"; "partial_close"];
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
  expect results "Demo.missing_case" "conflict" "declared in closes is not closed";
  expect results "Demo.borrow_case" "conflict" "cannot close borrowed resource";
  expect results "Demo.close_case" "proved" "";
  expect results "Demo.borrow_loop" "proved" "";
  expect results "Demo.close_loop" "conflict" "cannot close borrowed resource";
  expect results "Demo.missing_close_param" "conflict" "declared in closes is not closed";
  print_endline "resource_analysis_test: ok"
