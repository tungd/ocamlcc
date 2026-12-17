#!/bin/sh
# Exercise the upstream API surface and a SIGTERM coverage flush with no opam tools.
set -eu
case "$1" in /*) ocpkg=$1 ;; *) ocpkg=$PWD/$1 ;; esac
scratch=$(mktemp -d)
trap 'rm -rf "$scratch"' EXIT
cd "$scratch"
mkdir report counts
cat > report/ocpkg.mod <<'MOD'
module bisect-report
kind exe
snapshot default
require bisect-report 2.8.3
MOD
(cd report && "$ocpkg" tidy && "$ocpkg" vendor && "$ocpkg" build -o reporter)
cat > ocpkg.mod <<'MOD'
module ports
kind exe
snapshot default
entry main.ml
require cdp 0.1.0
require testcontainers-postgres 0.1.0
require jsonkit-jsonschema 1.0.0
require bisect-runtime 2.8.3
ppx jsonkit-ppx
ppx bisect_ppx
MOD
cat > main.ml <<'ML'
open Jsonkit.Primitives
open Ppx_deriving_jsonschema_runtime.Primitives.Jsonkit

type item = { name : string } [@@deriving json, jsonschema]

let test_protocol () =
  let p = Cdp_page.Navigate.make_params ~url:"https://localhost" () in
  assert (Cdp.Page.Navigate.equal_params p p);
  assert (Cdp.Page.Navigate.show_params p <> "");
  let cmd = Cdp.Page.Navigate.command p in
  let response = cmd.parse (Yojson.Basic.from_string {|{"frameId":"frame"}|}) in
  assert (Cdp.Page.Frame_id.to_string response.frame_id = "frame");
  assert (item_of_json (item_to_json {name="example"}) = {name="example"});
  assert (Yojson.Basic.Util.member "type" item_jsonschema = `String "object")

let test_io () =
  let open Lwt.Syntax in
  let module Pg = Testcontainers_postgres.Postgres_container in
  let request = Pg.to_request (Pg.create ()) in
  let _ : Testcontainers.Container_request.t = request in
  let _ : Testcontainers.Container.t -> string Lwt.t = Pg.connection_string (Pg.create ()) in
  let* () = Lwt_unix.sleep 0.001 in
  let* text = Lwt_process.pread (Lwt_process.shell "printf 'stdout'") in
  assert (text = "stdout");
  let* status = Lwt_process.exec ~timeout:0.05 (Lwt_process.shell "exec sleep 10") in
  assert (status = Unix.WSIGNALED Sys.sigkill);
  let* () = Lwt_process.with_process_full (Lwt_process.shell "printf ok; printf error >&2")
    (fun p ->
      let* out, err = Lwt.both (Lwt_io.read p#stdout) (Lwt_io.read p#stderr) in
      let* status = p#status in
      assert (out = "ok" && err = "error" && status = Unix.WEXITED 0);
      Lwt.return_unit) in
  Lwt.return_unit

let () =
  test_protocol ();
  Lwt_main.run (test_io ());
  if Array.length Sys.argv = 2 then (
    Unix.kill (Unix.getpid ()) Sys.sigterm;
    for _ = 1 to 512 do ignore (Sys.opaque_identity 1) done;
    failwith "SIGTERM was ignored")
ML
"$ocpkg" tidy
"$ocpkg" vendor
"$ocpkg" build -o probe
export BISECT_FILE="$scratch/counts/bisect-" BISECT_SIGTERM=yes
./probe
./probe terminate
set -- counts/*.coverage
test "$#" = 2
report/reporter summary --coverage-path counts --expect main.ml
