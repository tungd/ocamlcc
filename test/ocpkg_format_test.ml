open Ocpkg_format

let require = function Ok value -> value | Error msg -> failwith msg
let expect_error = function Error _ -> () | Ok _ -> failwith "expected an error"

let manifest = {|
# Editable description
module app
kind static
entry "src/my main.ml"
source src
source_file ../shared/json.ml
overlay ../../_build/gen/ppx/app
exclude generated_skip.ml
wrapped App
export App
export Extra
snapshot default
require (
  zed 1
  cmdliner 1.3.0
)
c_source glue.c
cflag "-DHELLO=\"a b\""
ldflag "-Wl,#example"
link_object ../_build/gen/extra.o
public_mli api.mli
replace cmdliner => ../cmdliner
path atlas => ../atlas
ppx first --flag "two words"
ppx ppx_deriving.show
test main test/main.ml test
test solo test/solo.ml
|}

let digest = String.make 64 '0'

let catalog =
  Printf.sprintf {|
schema 1

pkg zed 1
  dep cmdliner
  local ports/zed
  ppx true
  preprocess metaquot --cookie "mode=build mode"
  tree %s
  wrapped Zed
  export Zed
  file util.ml <= src/util.ml

pkg cmdliner 1.3.0
  url https://example.com/cmdliner.tar.gz
  sha256 %s
  root cmdliner-1.3.0
  tree %s
  wrapped false
  license ISC
  export Cmdliner
  file cmdliner.ml <= src/cmdliner.ml
|} digest digest digest

let () =
  let modfile = require (parse_manifest manifest) in
  let canonical = print_manifest modfile in
  assert (canonical = print_manifest (require (parse_manifest canonical)));
  assert (List.map (fun (item : requirement) -> Package_name.to_string item.name)
            modfile.requirements = ["cmdliner"; "zed"]);
  assert (modfile.c_port.cflags = ["-DHELLO=\"a b\""]);
  assert (modfile.c_port.ldflags = ["-Wl,#example"]);
  assert (modfile.wrapping = Wrapped "App");
  assert (modfile.exports = ["App"; "Extra"]);
  assert (List.map (fun (k, v) -> Package_name.to_string k, v) modfile.paths = ["atlas", "../atlas"]);
  assert (modfile.overlays = ["../../_build/gen/ppx/app"]);
  assert (modfile.source_files = ["../shared/json.ml"]);
  assert (List.map Rel_path.to_string modfile.excludes = ["generated_skip.ml"]);
  assert (modfile.link_objects = ["../_build/gen/extra.o"]);
  expect_error (parse_manifest "module app\nsource ../outside\n");
  expect_error (parse_manifest "module app\nentry a.ml\nentry b.ml\n");
  expect_error (parse_manifest "module app\nrequire (\n  zed 1\n");
  expect_error (parse_manifest "module app\npath foo => ../a\nreplace foo => ../b\n");
  expect_error (parse_manifest "module app\nrequire foo 1\npath foo => ../a\n");
  expect_error (parse_manifest "module app\npath foo => ../a\npath foo => ../b\n");
  expect_error (parse_manifest "module app\nwrapped badName\n");
  let rewriter = require (parse_manifest "module rewriter\nkind ppx\n") in
  assert (print_manifest rewriter = "module rewriter\nkind ppx\nsnapshot default\n");
  assert (String.split_on_char '\n' canonical |> List.mem "ppx first --flag \"two words\"");
  assert (String.split_on_char '\n' canonical |> List.mem "ppx ppx_deriving.show");
  let packages = require (parse_snapshot catalog) in
  let text = print_snapshot packages in
  assert (String.split_on_char '\n' text |> List.mem "  ppx true");
  assert (String.split_on_char '\n' text |> List.mem "  preprocess metaquot --cookie \"mode=build mode\"");
  assert (text = print_snapshot (require (parse_snapshot text)));
  let lock = { catalog = "default";
               digest = require (Sha256.of_hex digest); packages;
               path_packages = [{ path_name = require (Package_name.of_string "atlas");
                                  directory = "../atlas" }] } in
  let lock_text = print_lock lock in
  assert (lock_text = print_lock (require (parse_lock lock_text)));
  let packed = Printf.sprintf {|
schema 1

pkg eqaf 0.10
  local ports/eqaf
  tree %s
  wrapped Eqaf
  contracts_pack 1 r1 contracts/eqaf/0.10 %s
  file eqaf.ml <= eqaf.ml
|} digest digest in
  let packed_recipes = require (parse_snapshot packed) in
  assert (List.length packed_recipes = 1);
  let r = List.hd packed_recipes in
  assert (Option.is_some r.contract_pack);
  assert (print_snapshot packed_recipes = print_snapshot (require (parse_snapshot (print_snapshot packed_recipes))));
  let unpacked = { r with contract_pack = None } in
  assert (Sha256.equal (recipe_source_digest r) (recipe_source_digest unpacked));
  let idx_entry = [{
    package = { name = require (Package_name.of_string "eqaf"); version = "0.10" };
    source_digest = recipe_source_digest r;
    pack = Option.get r.contract_pack;
  }] in
  let idx_text = print_contract_index idx_entry in
  assert (idx_text = print_contract_index (require (parse_contract_index idx_text)));
  expect_error (parse_snapshot (catalog ^ "\npkg zed 2\n  local other\n  tree " ^ digest));
  let invalid_paths = ["../other.ml"; "/tmp/other.ml"; "src\\other.ml"; "a\nother.ml"] in
  List.iter (fun path -> expect_error (Rel_path.of_string path)) invalid_paths;
  expect_error (Comp_input.create ~name:"bin/main.ml" ~source:"other.ml");
  expect_error (Comp_input.create ~name:"main.cs" ~source:"other.ml");
  List.iter (fun input -> expect_error (Package_name.of_string input))
    ["org/app"; ".show"; "show."; "show..ext"; ".."]

let () =
  if Array.length Sys.argv = 2 then begin
    let catalog = In_channel.with_open_bin Sys.argv.(1) In_channel.input_all in
    let packages = require (parse_snapshot catalog) in
    let names = List.map (fun package -> Package_name.to_string package.package.name) packages in
    assert (names = ["alcotest"; "alcotest-engine"; "alcotest-stdlib-ext"; "alcotest-stubs"; "angstrom";
                     "arc-lwt-unix"; "arc-threads"; "arc-unix"; "astring"; "backoff"; "base64";
                     "bigstringaf"; "bisect-common"; "bisect-report"; "bisect-runtime"; "bisect_ppx";
                     "bos"; "bytesrw"; "cdp"; "cmarkit"; "cmdliner"; "compiler-libs-parse";
                     "compiler-libs-parsetree"; "compiler-libs-platform"; "console"; "console-input";
                     "console-text"; "console-width"; "crunch"; "crunch-unix"; "cstruct"; "curl";
                     "digestif"; "dispatch"; "domain-local-await"; "domainslib"; "encore"; "eqaf";
                     "fmt"; "fpath"; "jsonkit"; "jsonkit-jsonschema"; "jsonkit-ppx"; "jsonm"; "jsont";
                     "logs"; "lwt"; "matrix"; "mirage-crypto"; "mirage-crypto-ec"; "mirage-crypto-rng";
                     "mirage-crypto-rng-unix"; "mosaic_ui"; "multicore-magic"; "nghttp2";
                     "ocaml-compiler-libs-common"; "ocaml-compiler-libs-shadow"; "optint";
                     "ppx_derivers"; "ppx_deriving"; "ppx_deriving-runtime"; "ppx_deriving_jsont";
                     "ppxlib"; "ppxlib-ast"; "ppxlib-astlib"; "ppxlib-metaquot";
                     "ppxlib-metaquot-lifters"; "ppxlib-print-diff"; "ppxlib-stdppx";
                     "ppxlib-traverse-builtins"; "ptime"; "re"; "rresult"; "saturn"; "sexplib0";
                     "sqlite3"; "stdlib-shims"; "str"; "stringext"; "testcontainers";
                     "testcontainers-postgres"; "thread-table"; "toffee"; "tree_sitter";
                     "tree_sitter_json"; "tyxml"; "uri"; "uucp"; "uuseg"; "uutf"; "webs";
                     "webs-http2"; "webs-http3"; "yaml"; "yojson"; "zipc"])
  end
