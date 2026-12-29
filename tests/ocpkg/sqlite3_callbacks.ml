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

let expect_error message f =
  match f () with
  | _ -> failwith ("expected SQLite error: " ^ message)
  | exception Sqlite3.Error detail ->
      assert (String.starts_with ~prefix:message detail)

let () =
  let db = Sqlite3.db_open ":memory:" in
  Fun.protect ~finally:(fun () -> assert (Sqlite3.db_close db)) (fun () ->
    expect_error "Sqlite3.prepare:" (fun () ->
      Sqlite3.prepare db "SELECT * FROM missing");
    expect_error "No code compiled" (fun () ->
      Sqlite3.prepare db " -- comment only");
    let first = Sqlite3.prepare db "SELECT 1; SELECT * FROM missing" in
    Fun.protect ~finally:(fun () -> Sqlite3.Rc.check (Sqlite3.finalize first))
      (fun () ->
        expect_error "Sqlite3.prepare_tail:" (fun () ->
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

let check_repeated label run =
  run ();
  let before = live () in
  for _ = 1 to 100 do run () done;
  let leaked = live () - before in
  if leaked <> 0 then failwith (Printf.sprintf "%s leaked %d ARC blocks" label leaked)

let with_db f =
  let db = Sqlite3.db_open ":memory:" in
  Fun.protect ~finally:(fun () -> assert (Sqlite3.db_close db)) (fun () -> f db)

let copy_database src dst =
  let open Sqlite3 in
  let b = Backup.init ~dst ~dst_name:"main" ~src ~src_name:"main" in
  Fun.protect ~finally:(fun () -> Rc.check (Backup.finish b)) (fun () ->
    assert (Backup.step b (-1) = Rc.DONE);
    assert (Backup.remaining b = 0);
    assert (Backup.pagecount b > 0))

let backup () =
  with_db (fun src -> with_db (fun dst ->
    Sqlite3.Rc.check (Sqlite3.exec src "CREATE TABLE sample AS SELECT 42 AS answer");
    copy_database src dst;
    let stmt = Sqlite3.prepare dst "SELECT answer FROM sample" in
    Fun.protect ~finally:(fun () -> Sqlite3.Rc.check (Sqlite3.finalize stmt)) (fun () ->
      assert (Sqlite3.step stmt = Sqlite3.Rc.ROW);
      assert (Sqlite3.column_int stmt 0 = 42))))

let () =
  check_repeated "Backups" backup;
  with_db (fun src -> with_db (fun dst ->
    let open Sqlite3 in
    expect_error "Sqlite3.backup_init:" (fun () ->
      Backup.init ~dst ~dst_name:"main" ~src ~src_name:"missing");
    let b = Backup.init ~dst ~dst_name:"main" ~src ~src_name:"main" in
    Rc.check (Backup.finish b);
    expect_error "Sqlite3.backup_step " (fun () -> Backup.step b 1);
    expect_error "Sqlite3.backup_remaining " (fun () -> Backup.remaining b);
    expect_error "Sqlite3.backup_pagecount " (fun () -> Backup.pagecount b);
    expect_error "Sqlite3.backup_finish " (fun () -> Backup.finish b)))

let read_row () =
  with_db (fun db ->
    Sqlite3.Rc.check (Sqlite3.exec db
      "CREATE TABLE sample (name TEXT); INSERT INTO sample VALUES ('hello')");
    let stmt = Sqlite3.prepare db
      "SELECT name AS txt, x'610062', 42, :empty FROM sample" in
    Fun.protect ~finally:(fun () -> Sqlite3.Rc.check (Sqlite3.finalize stmt)) (fun () ->
      assert (Sqlite3.step stmt = Sqlite3.Rc.ROW);
      assert (Sqlite3.column_name stmt 0 = "txt");
      assert (Sqlite3.column_decltype stmt 0 = Some "TEXT");
      assert (Sqlite3.column_decltype stmt 1 = None);
      assert (Sqlite3.bind_parameter_name stmt 1 = Some ":empty");
      assert (Sqlite3.column_text stmt 0 = "hello");
      assert (Sqlite3.column_blob stmt 1 = "a\000b");
      assert (Sqlite3.column stmt 0 = Sqlite3.Data.TEXT "hello");
      assert (Sqlite3.column stmt 1 = Sqlite3.Data.BLOB "a\000b");
      assert (Sqlite3.column stmt 2 = Sqlite3.Data.INT 42L);
      assert (Sqlite3.column_text stmt 3 = "");
      assert (Sqlite3.column stmt 3 = Sqlite3.Data.NULL)))

let () = check_repeated "Reading rows" read_row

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
  expect_error "Sqlite3.prepare_tail" (fun () -> Sqlite3.prepare_tail stmt);
  expect_error "Sqlite3.recompile" (fun () -> Sqlite3.recompile stmt)
