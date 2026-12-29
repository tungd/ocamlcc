"""Exercise lifecycle claims through real offline packages and typed callers."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile


tool = Path(sys.argv[1]).resolve()
with tempfile.TemporaryDirectory(prefix="ocpkg-handles-") as tmp:
    root = Path(tmp)
    src = root / "src"
    src.mkdir()

    def cli(*args, fails=False):
        p = subprocess.run([tool, *args], cwd=root, text=True, capture_output=True, timeout=180,
                           env=dict(os.environ, OCPKG_CACHE=str(root / "cache")))
        assert p.returncode == int(fails), (args, p.stdout, p.stderr)
        return p.stdout

    def check(name, expected, fragment):
        data = cli("prove", "Use." + name, "--json", fails=expected == "conflict")
        finding, = json.loads(data)["obligations"]
        assert finding["status"] == expected and fragment in finding["reason"], finding
        return finding

    (root / "ocpkg.mod").write_text("""module handles
kind static
source src
snapshot default
require curl 0.10.0
require sqlite3 5.4.2
""")
    (src / "use.mli").write_text("""val download : string -> int
(*@ status = download url borrows {} *)
val relay : string -> int
(*@ status = relay url borrows {} *)
val fetch : string -> string option -> unit
(*@ u = fetch url body borrows {} *)
val captured : Curl.t -> (string -> unit)
(*@ u = captured h value borrows {h} *)
val premature : Curl.Multi.mt -> unit
(*@ u = premature m borrows {m} *)
val double : Curl.t -> unit
(*@ u = double h closes {h} *)
val select : Sqlite3.db -> string -> Sqlite3.Rc.t
(*@ r = select db sql borrows {db} *)
val incomplete : Sqlite3.db -> string -> unit
(*@ u = incomplete db sql borrows {db} *)
val late : Sqlite3.db -> string -> unit
(*@ u = late db sql borrows {db} *)
val leak : unit -> unit
(*@ u = leak arg borrows {} *)
val fake : unit -> unit
(*@ u = fake arg borrows {} *)
""")
    (src / "use.ml").write_text("""module C = Curl
let download url =
  let h = C.init () in
  Fun.protect ~finally:(fun () -> C.cleanup h) (fun () ->
    C.set_url h url;
    C.set_writefunction h String.length;
    C.perform h;
    C.get_responsecode h)

let relay url = download url

let captured h = C.set_postfields h

let premature m =
  let rec loop () =
    if Curl.Multi.perform m > 0 then (Curl.Multi.cleanup m; loop ())
  in
  loop ()

let double h =
  let finish () = C.cleanup h in
  finish (); finish ()

let fetch url body =
  let h = Curl.init () in
  Fun.protect ~finally:(fun () -> Curl.cleanup h) (fun () ->
    Curl.set_url h url;
    Option.iter (Curl.set_postfields h) body;
    let m = Curl.Multi.create () in
    Fun.protect ~finally:(fun () -> Curl.Multi.cleanup m) (fun () ->
      Curl.Multi.add m h;
      let rec transfer () =
        let active = Curl.Multi.perform m in
        match Curl.Multi.remove_finished m with
        | Some _ -> ()
        | None when active > 0 -> transfer ()
        | None -> failwith "transfer"
      in
      transfer ()))

let select db sql =
  let stmt = Sqlite3.prepare db sql in
  Fun.protect ~finally:(fun () -> ignore (Sqlite3.finalize stmt)) (fun () ->
    ignore (Sqlite3.bind stmt 1 Sqlite3.Data.NULL);
    Sqlite3.step stmt)

let incomplete db sql =
  let stmt = Sqlite3.prepare db sql in
  ignore (Sqlite3.step stmt);
  ignore (Sqlite3.finalize stmt)

let late db sql =
  let stmt = Sqlite3.prepare db sql in
  ignore (Sqlite3.finalize stmt);
  ignore (Sqlite3.reset stmt)

let leak () = ignore (Curl.init ())

module Curl = struct let cleanup _ = () end
let fake () =
  let h = C.init () in Curl.cleanup h
""")
    cli("tidy")
    cli("vendor", "--offline")
    cli("verify")
    for pkg in ("curl", "sqlite3"):
        assert (root / "vendor" / ".contracts" / pkg / (pkg + ".mlc")).is_file()
        assert not list((root / "vendor" / pkg).rglob("*.mlc"))
    easy = check("download", "conditional", "ocaml_curl_easy_cleanup")
    assert any("ocaml_curl_easy_setopt" in a for a in easy["assumptions"]), easy
    assert check("relay", "conditional", "ocaml_curl_easy_cleanup")["assumptions"] == easy["assumptions"]
    multi = check("fetch", "conditional", "ocaml_curl_multi_cleanup")
    for op in ("perform", "remove_finished"):
        assert any(f"Curl.Multi.{op} -> native " in a for a in multi["assumptions"]), multi
    check("captured", "conflict", "escapes via call")
    check("premature", "conflict", "cannot close borrowed")
    check("double", "conflict", "double close")
    check("select", "conditional", "ocaml_sqlite3_stmt_finalize")
    check("incomplete", "conflict", "exceptional exit")
    late = check("late", "conflict", "use after close")
    assert any("Sqlite3.finalize" in a for a in late["assumptions"]), late
    leak = check("leak", "conflict", "unclosed resource")
    assert any("Curl.init" in a for a in leak["assumptions"]), leak
    check("fake", "conflict", "unclosed resource")
    warnings = json.loads(cli("check", "--json"))["diagnostics"]
    assert any("ocaml_curl_multi_cleanup" in d["message"] for d in warnings), warnings
    print("Curl easy/multi and SQLite statements: native assumptions, protected cleanup and misuse")
