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
