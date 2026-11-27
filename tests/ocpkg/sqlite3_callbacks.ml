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
