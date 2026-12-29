let () =
  let db = Sqlite3.db_open ":memory:" in
  Fun.protect ~finally:(fun () -> assert (Sqlite3.db_close db)) (fun () ->
    let nullable = ref [] in
    Sqlite3.Rc.check
      (Sqlite3.exec db "SELECT 'first' AS name, NULL AS detail"
         ~cb:(fun row headers -> nullable := (row, headers) :: !nullable));
    assert (!nullable = [([|Some "first"; None|], [|"name"; "detail"|])]);
    let required = ref [] in
    Sqlite3.Rc.check
      (Sqlite3.exec_not_null db "SELECT 'second' AS name"
         ~cb:(fun row headers -> required := (row, headers) :: !required));
    assert (!required = [([|"second"|], [|"name"|])]))

let expect_prepare_error message f =
  match f () with
  | _ -> failwith ("expected preparation error: " ^ message)
  | exception Sqlite3.Error detail ->
      assert (String.starts_with ~prefix:message detail)

let () =
  let db = Sqlite3.db_open ":memory:" in
  Fun.protect ~finally:(fun () -> assert (Sqlite3.db_close db)) (fun () ->
    expect_prepare_error "Sqlite3.prepare:" (fun () ->
      Sqlite3.prepare db "SELECT * FROM missing");
    expect_prepare_error "No code compiled" (fun () ->
      Sqlite3.prepare db " -- comment only");
    let first = Sqlite3.prepare db "SELECT 1; SELECT * FROM missing" in
    Fun.protect ~finally:(fun () -> Sqlite3.Rc.check (Sqlite3.finalize first))
      (fun () ->
        expect_prepare_error "Sqlite3.prepare_tail:" (fun () ->
          Sqlite3.prepare_tail first));
    let first = Sqlite3.prepare db "SELECT 1; SELECT 2" in
    Fun.protect ~finally:(fun () -> Sqlite3.Rc.check (Sqlite3.finalize first))
      (fun () ->
        let next = Option.get (Sqlite3.prepare_tail first) in
        Fun.protect ~finally:(fun () -> Sqlite3.Rc.check (Sqlite3.finalize next))
          (fun () ->
            assert (Sqlite3.step next = Sqlite3.Rc.ROW);
            assert (Sqlite3.column_int next 0 = 2))))

external live : unit -> int = "ocamlcc_arc_live"

let read_row () =
  let db = Sqlite3.db_open ":memory:" in
  Fun.protect ~finally:(fun () -> assert (Sqlite3.db_close db)) (fun () ->
    let stmt = Sqlite3.prepare db "SELECT 'hello' AS txt, x'610062', 42, :empty" in
    Fun.protect ~finally:(fun () -> Sqlite3.Rc.check (Sqlite3.finalize stmt)) (fun () ->
      assert (Sqlite3.step stmt = Sqlite3.Rc.ROW);
      assert (Sqlite3.column_name stmt 0 = "txt");
      assert (Sqlite3.bind_parameter_name stmt 1 = Some ":empty");
      assert (Sqlite3.column_text stmt 0 = "hello");
      assert (Sqlite3.column_blob stmt 1 = "a\000b");
      assert (Sqlite3.column stmt 0 = Sqlite3.Data.TEXT "hello");
      assert (Sqlite3.column stmt 1 = Sqlite3.Data.BLOB "a\000b");
      assert (Sqlite3.column stmt 2 = Sqlite3.Data.INT 42L);
      assert (Sqlite3.column_text stmt 3 = "");
      assert (Sqlite3.column stmt 3 = Sqlite3.Data.NULL)))

let () =
  read_row ();
  let before = live () in
  for _ = 1 to 100 do read_row () done;
  let leaked = live () - before in
  if leaked <> 0 then failwith (Printf.sprintf "Reading rows leaked %d ARC blocks" leaked)

(* Finalize releases the prepared cursor, but not the SQL or the connection
   needed by these two documented operations. *)
let () =
  let db = Sqlite3.db_open ":memory:" in
  let check = Sqlite3.Rc.check in
  let first = Sqlite3.prepare db "SELECT 'kept' AS x; SELECT 2" in
  assert (Sqlite3.step first = Sqlite3.Rc.ROW);
  let text = Sqlite3.column_text first 0 in
  Sqlite3.recompile first;
  assert (Sqlite3.step first = Sqlite3.Rc.ROW);
  check (Sqlite3.finalize first);
  let tail = Option.get (Sqlite3.prepare_tail first) in
  assert (Sqlite3.step tail = Sqlite3.Rc.ROW);
  assert (Sqlite3.column_int tail 0 = 2);
  check (Sqlite3.finalize tail);
  Sqlite3.recompile first;
  assert (Sqlite3.step first = Sqlite3.Rc.ROW);
  assert (Sqlite3.column_text first 0 = text);
  check (Sqlite3.finalize first);
  assert (Sqlite3.db_close db);
  assert (text = "kept")

let () =
  let db = Sqlite3.db_open ":memory:" in
  let stmt = Sqlite3.prepare db "SELECT 1; SELECT 2" in
  Sqlite3.Rc.check (Sqlite3.finalize stmt);
  assert (Sqlite3.db_close db);
  expect_prepare_error "Sqlite3.prepare_tail" (fun () -> Sqlite3.prepare_tail stmt);
  expect_prepare_error "Sqlite3.recompile" (fun () -> Sqlite3.recompile stmt)
