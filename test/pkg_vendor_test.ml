open Ocpkg_format

let require = function Ok value -> value | Error msg -> failwith msg
let containing text needle =
  let rec at i =
    i + String.length needle <= String.length text
    && (String.sub text i (String.length needle) = needle || at (i + 1))
  in
  at 0

let reject needle = function
  | Ok _ -> failwith ("expected rejection containing " ^ needle)
  | Error msg when containing msg needle -> ()
  | Error msg -> failwith (Printf.sprintf "expected %s, got %s" needle msg)

let name value = Package_name.of_string value |> require
let rel value = Rel_path.of_string value |> require
let never_fetch ~url:_ ~destination:_ = failwith "unexpected network request"

let specimen name_ tree =
  { package = {name = name name_; version = "1"};
    dependencies = []; source = Local (rel "source"); tree; wrapping = Flat;
    files = [require (Comp_input.create ~name:"main.ml" ~source:"main.ml")];
    exports = []; executable = None; is_ppx = false; preprocess = []; license = None;
    c_port = C_port.empty; contract_pack = None }

let archive_file path members =
  let make_header (path, kind, body, size) =
    let block = Bytes.make 512 '\000' in
    let put i str = Bytes.blit_string str 0 block i (String.length str) in
    put 0 path;
    put 100 "0000644\000";
    put 124 (Printf.sprintf "%011o" size);
    put 148 "        ";
    Bytes.set block 156 kind;
    put 257 "ustar\00000";
    let sum = Bytes.fold_left (fun sum byte -> sum + Char.code byte) 0 block in
    put 148 (Printf.sprintf "%06o\000 " sum);
    let pad = (512 - String.length body mod 512) mod 512 in
    Bytes.to_string block ^ body ^ String.make pad '\000'
  in
  Sys_util.write_file path (String.concat "" (List.map make_header members) ^ String.make 1024 '\000')

let member path contents = (path, '0', contents, String.length contents)

let with_directory f =
  let root = Filename.temp_dir "ocpkg-test-" "" in
  Fun.protect ~finally:(fun () -> Sys_util.rm_rf root) (fun () -> f root)

let test label f =
  with_directory f;
  Printf.printf "PASS %s\n%!" label

let () =
  let tree = Sha256.string "unused" in
  test "topological dependency closure" (fun _ ->
    let lib = specimen "lib" tree in
    let app = {(specimen "app" tree) with dependencies = [name "lib"]} in
    let resolved = require (Pkg_vendor.resolve ~catalog:[app; lib] [app.package]) in
    assert (List.map (fun recipe -> recipe.package.name) resolved = [name "lib"; name "app"]);
    let lib = {lib with dependencies = [name "app"]} in
    reject "dependency cycle" (Pkg_vendor.resolve ~catalog:[app; lib] [app.package]);
    reject "missing package" (Pkg_vendor.resolve ~catalog:[app] [app.package]);
    reject "duplicate package" (Pkg_vendor.resolve ~catalog:[app; app] [app.package]));
  test "offline lock survives catalog revisions" (fun root ->
    let source = Filename.concat root "source" in
    Unix.mkdir source 0o755;
    Sys_util.write_file (Filename.concat source "main.ml") "let () = ()\n";
    let app = specimen "app" (Sha256.tree_hash source |> require) in
    let manifest =
      { (project (name "demo")) with snapshot = "test.snap"; requirements = [app.package] }
    in
    let workspace : Pkg_project.t = {root; manifest} in
    let snapshot = Filename.concat root "test.snap" in
    Sys_util.write_file snapshot (print_snapshot [app]);
    let catalog = Pkg_project.catalog workspace |> require in
    let lock = Pkg_project.make_lock workspace catalog |> require in
    let other = {app with package = {app.package with version = "2"}} in
    Pkg_project.write_lock workspace lock |> require;
    let contents = Sys_util.read_file (Filename.concat root "ocpkg.lock") in
    assert (contents = print_lock (Pkg_project.read_lock workspace |> require));
    Pkg_project.write_lock workspace {lock with packages = [other]} |> require;
    reject "pinned at 2" (Pkg_project.read_lock workspace);
    Pkg_project.write_lock workspace lock |> require;
    Sys_util.write_file snapshot ((print_snapshot [app]) ^ "\n");
    assert (contents = print_lock (Pkg_project.read_lock workspace |> require));
    Sys.remove snapshot;
    assert (contents = print_lock (Pkg_project.read_lock workspace |> require)));
  test "vendored edits, extra files and changed local recipe" (fun root ->
    let source = Filename.concat root "source" in
    Unix.mkdir source 0o755;
    let original = Filename.concat source "main.ml" in
    Sys_util.write_file original "let () = ()\n";
    let recipe = specimen "demo" (Sha256.tree_hash source |> require) in
    let vendor = Filename.concat root "vendor" in
    let cache = Filename.concat root "archives" in
    let acquire () =
      Pkg_vendor.vendor ~fetch:never_fetch ~offline:true ~cache ~vendor
        ~project_root:root ~catalog_root:root [recipe] in
    acquire () |> require;
    let edited = Filename.concat vendor "demo/main.ml" in
    Sys_util.write_file edited "local edit";
    reject "refusing to overwrite" (acquire ());
    assert (Sys_util.read_file edited = "local edit");
    Sys_util.write_file edited (Sys_util.read_file original);
    Sys_util.write_file (Filename.concat vendor "demo/extra.ml") "";
    reject "vendored source changed" (Pkg_vendor.verify ~vendor [recipe]);
    Sys_util.write_file original "changed local recipe";
    reject "local recipe source changed"
      (Pkg_vendor.pin ~project_root:root ~catalog_root:root ~replacements:[] [recipe]));
  test "archive entry safety" (fun root ->
    let archive = Filename.concat root "payload.tar" in
    let dest = Filename.concat root "unpack" in
    Unix.mkdir dest 0o700;
    let check needle members =
      archive_file archive members;
      reject needle (Pkg_archive.unpack ~archive ~root:(rel "pkg") ~into:dest);
      assert (Array.length (Sys.readdir dest) = 0)
    in
    check "relative path" [member "pkg/../../escape" "bad"];
    check "relative path" [member "/absolute" "bad"];
    check "unexpected archive root" [member "other/main.ml" ""];
    check "unsupported archive entry" ["pkg/link", '2', "", 0];
    check "unsupported archive entry" ["pkg/hard", '1', "", 0];
    check "unsupported archive entry" ["pkg/device", '4', "", 0];
    check "duplicate archive entry" [member "pkg/name" "a"; member "pkg/./name" "b"];
    check "tar parent is a file" [member "pkg/item" ""; member "pkg/item/child" ""];
    check "256 MiB" ["pkg/large", '0', "", 256 * 1024 * 1024 + 1];
    let oversized = "21 path=pkg/main.ml\n" in
    check "invalid PAX record length" ["extended", 'x', oversized, String.length oversized];
    archive_file archive [member "pkg/ok" "contents"];
    let bytes = Bytes.of_string (Sys_util.read_file archive) in
    Bytes.set bytes 148 '8';
    Sys_util.write_file archive (Bytes.to_string bytes);
    reject "invalid octal field" (Pkg_archive.unpack ~archive ~root:(rel "pkg") ~into:dest);
    assert (not (Sys.file_exists (Filename.concat root "escape"))));
  test "PAX overrides and padding at the last record boundary" (fun root ->
    let archive = Filename.concat root "payload.tar" in
    let records = "20 path=pkg/main.ml\n9 size=3\n" in
    archive_file archive ["extended", 'x', records, String.length records;
                          "ignored", '0', "abc", 0; member "pkg/next" "ok"];
    let dir = require (Pkg_archive.unpack ~archive ~root:(rel "pkg") ~into:root) in
    assert (Sys_util.read_file (Filename.concat dir "main.ml") = "abc");
    assert (Sys_util.read_file (Filename.concat dir "next") = "ok"));
  test "digest mismatch, file cap and offline cache miss" (fun root ->
    let archive = { url = "https://example.test/pkg.tar"; digest = tree; root = rel "pkg" } in
    let cache = Filename.concat root "archives" in
    let cached = Filename.concat cache (Sha256.to_hex tree) in
    let cached_archive ~offline ~fetch =
      Pkg_vendor.archive ~cache ~offline ~fetch archive
    in
    reject "offline cache" (cached_archive ~offline:true ~fetch:never_fetch);
    let wrong ~url:_ ~destination = Sys_util.write_file destination "wrong bytes"; Ok () in
    reject "digest mismatch" (cached_archive ~offline:false ~fetch:wrong);
    assert (Array.length (Sys.readdir cache) = 0);
    let too_big ~url:_ ~destination =
      Unix.truncate destination (64 * 1024 * 1024 + 1);
      Ok ()
    in
    reject "64 MiB" (cached_archive ~offline:false ~fetch:too_big);
    assert (Array.length (Sys.readdir cache) = 0);
    Sys_util.write_file cached "wrong bytes";
    reject "digest mismatch" (cached_archive ~offline:true ~fetch:never_fetch);
    reject "require HTTPS"
      (Pkg_vendor.archive ~cache ~offline:false ~fetch:never_fetch
         {archive with digest = Sha256.string "other"; url = "http://example.test/x"}));
  test "verified offline archive round trip" (fun root ->
    let source = Filename.concat root "reference" in
    Unix.mkdir source 0o755;
    let contents = "let x = 1\n" in
    Sys_util.write_file (Filename.concat source "main.ml") contents;
    let archive = Filename.concat root "payload.tar" in
    archive_file archive [member "pkg/main.ml" contents];
    let digest = Sha256.file archive |> require in
    let cache = Filename.concat root "archives" in
    Unix.mkdir cache 0o755;
    Sys_util.write_file (Filename.concat cache (Sha256.to_hex digest)) (Sys_util.read_file archive);
    let tree = Sha256.tree_hash source |> require in
    let recipe = {(specimen "app" tree) with
      source = Archive { url = "https://example.test/archive"; digest; root = rel "pkg" }} in
    let vendor = Filename.concat root "vendor" in
    Pkg_vendor.vendor ~cache ~vendor ~project_root:root ~catalog_root:root
      ~offline:true ~fetch:never_fetch [recipe] |> require;
    Pkg_vendor.verify ~vendor [recipe] |> require)

let () =
  test "failed dependency publication restores the verified vendor tree" (fun root ->
    let source = Filename.concat root "source" in
    let file = Filename.concat source "main.ml" in
    Unix.mkdir source 0o755;
    Sys_util.write_file file "let version = 1\n";
    let previous = specimen "app" (Sha256.tree_hash source |> require) in
    let vendor = Filename.concat root "vendor" in
    let cache = Filename.concat root "archives" in
    Pkg_vendor.vendor ~fetch:never_fetch ~offline:true ~cache ~vendor ~project_root:root
      ~catalog_root:root [previous] |> require;
    Sys_util.write_file file "let version = 2\n";
    let next = {previous with tree = Sha256.tree_hash source |> require} in
    let publish () =
      Pkg_vendor.verify ~vendor [next] |> require;
      Error "simulated metadata failure" in
    reject "simulated metadata failure"
      (Pkg_vendor.reconcile ~mode:Refresh ~cache:(fun () -> Ok cache) ~directory:vendor
         ~project_root:root ~catalog_root:root ~previous:[previous] ~next:[next] publish);
    Pkg_vendor.verify ~vendor [previous] |> require;
    assert (Array.to_list (Sys.readdir vendor) |> List.sort String.compare = [".ocpkg.lock"; "app"]));
  test "vendor root symlinks are refused" (fun root ->
    let outside = Filename.concat root "elsewhere" in
    Unix.mkdir outside 0o750;
    let vendor = Filename.concat root "vendor" in
    Unix.symlink outside vendor;
    let cache = Filename.concat root "archives" in
    reject "vendor must be a directory"
      (Pkg_vendor.vendor ~cache ~vendor ~project_root:root ~catalog_root:root
         ~offline:true ~fetch:never_fetch []);
    assert (Array.length (Sys.readdir outside) = 0));
  test "transitive path package resolution, locks, and validation" (fun root ->
    let app = Filename.concat root "app" in
    let snap_dir = Filename.concat root "snap" in
    let base_src = Filename.concat snap_dir "base_src" in
    Unix.mkdir app 0o755;
    Unix.mkdir snap_dir 0o755;
    Unix.mkdir base_src 0o755;
    Sys_util.write_file (Filename.concat base_src "base.ml") "let v = 1\n";
    let base_recipe =
      {(specimen "catbase" (Sha256.tree_hash base_src |> require)) with
       package = {name = name "catbase"; version = "1.0"};
       source = Local (rel "base_src")}
    in
    let snapshot = Filename.concat snap_dir "default.snap" in
    Sys_util.write_file snapshot (print_snapshot [base_recipe]);
    let lib_a = Filename.concat root "lib_a" in
    let lib_b = Filename.concat root "lib_b" in
    List.iter (fun d -> Unix.mkdir d 0o755) [lib_a; lib_b];
    Sys_util.write_file (Filename.concat lib_b "ocpkg.mod")
      "module lib_b\nkind static\nsource .\nrequire catbase 1.0\n";
    Sys_util.write_file (Filename.concat lib_b "b.ml") "let x = 2\n";
    Sys_util.write_file (Filename.concat lib_a "ocpkg.mod")
      "module lib_a\nkind static\nsource .\npath lib_b => ../lib_b\n";
    Sys_util.write_file (Filename.concat lib_a "a.ml") "let x = B.x\n";
    Sys_util.write_file (Filename.concat app "ocpkg.mod")
      "module app\nkind exe\nentry main.ml\nsource .\nsnapshot ../snap/default.snap\npath lib_a => ../lib_a\n";
    Sys_util.write_file (Filename.concat app "main.ml") "let () = ignore A.x\n";
    let manifest = Sys_util.read_file (Filename.concat app "ocpkg.mod") |> parse_manifest |> require in
    let workspace : Pkg_project.t = {root = app; manifest} in
    let resolved = Pkg_project.resolve_paths workspace |> require in
    assert (List.map (fun (p : Pkg_project.path_package) -> p.path_pkg_name) resolved = [name "lib_b"; name "lib_a"]);
    let catalog = Pkg_project.catalog workspace |> require in
    let lock = Pkg_project.make_lock workspace catalog |> require in
    assert (List.map (fun r -> r.package.name) lock.packages = [name "catbase"]);
    assert (List.map (fun p -> p.path_name, p.directory) lock.path_packages =
            [name "lib_a", "../lib_a"; name "lib_b", "../lib_b"]);
    Pkg_project.write_lock workspace lock |> require;
    (* Editing source inside a path package leaves the lock valid. *)
    Sys_util.write_file (Filename.concat lib_b "b.ml") "let x = 3\n";
    ignore (Pkg_project.read_lock workspace |> require);
    (* Adding an unlocked catalog requirement inside a path package invalidates lock. *)
    Sys_util.write_file (Filename.concat lib_b "ocpkg.mod")
      "module lib_b\nkind static\nsource .\nrequire catbase 2.0\n";
    reject "pinned at 1.0" (Pkg_project.read_lock workspace);
    (* Cycle detection. *)
    Sys_util.write_file (Filename.concat lib_b "ocpkg.mod")
      "module lib_b\nkind static\nsource .\npath lib_a => ../lib_a\n";
    reject "dependency cycle" (Pkg_project.resolve_paths workspace);
    (* Conflicting package kind detection. *)
    Sys_util.write_file (Filename.concat lib_b "ocpkg.mod")
      "module lib_b\nkind exe\nsource .\n";
    reject "kind static" (Pkg_project.resolve_paths workspace);
    (* Mismatched module name detection. *)
    Sys_util.write_file (Filename.concat lib_b "ocpkg.mod")
      "module other\nkind static\nsource .\n";
    reject "claims module" (Pkg_project.resolve_paths workspace))

let () =
  test "local and catalog PPX packages enter the lock with their host dependencies" (fun root ->
    let local = Filename.concat root "local" in
    let source = Filename.concat root "source" in
    Sys_util.mkdir_p local;
    Sys_util.mkdir_p source;
    Sys_util.write_file (Filename.concat source "main.ml") "let loaded = true\n";
    Sys_util.write_file (Filename.concat local "ocpkg.mod")
      "module local_ppx\nkind ppx\nrequire support 1\n";
    let tree = require (Sha256.tree_hash source) in
    let metaquot = {(specimen "metaquot" tree) with is_ppx = true; dependencies = [name "support"]} in
    let ppx = {(specimen "catalog_ppx.show" tree) with is_ppx = true;
               preprocess = [{ Rewriter.package = name "metaquot"; args = [] }]} in
    let support = specimen "support" tree in
    Sys_util.write_file (Filename.concat root "fixture.snap") (print_snapshot [ppx; metaquot; support]);
    let manifest text = require (parse_manifest ("module app\nsnapshot fixture.snap\n" ^ text)) in
    let workspace : Pkg_project.t = {root; manifest = manifest
      "path local_ppx => local\nppx local_ppx\nppx catalog_ppx.show\n"} in
    let catalog = require (Pkg_project.catalog workspace) in
    let lock = require (Pkg_project.make_lock workspace catalog) in
    assert (List.map (fun r -> r.package.name) lock.packages = [name "support"; name "metaquot"; name "catalog_ppx.show"]);
    assert (List.map (fun p -> p.path_name) lock.path_packages = [name "local_ppx"]);
    require (Pkg_project.write_lock workspace lock);
    ignore (require (Pkg_project.read_lock workspace));
    reject "not a PPX" (Pkg_project.make_lock
      {workspace with manifest = manifest "ppx support\n"} catalog));
  test "contract pack index pinning, offline verification, replacement, and pack-only upgrade" (fun root ->
    let source = Filename.concat root "source" in
    Unix.mkdir source 0o755;
    Sys_util.write_file (Filename.concat source "main.ml") "let f x = x + 1\n";
    let base_recipe = specimen "eqaf" (Sha256.tree_hash source |> require) in
    let src_digest = recipe_source_digest base_recipe in
    let pack_dir = Filename.concat root "contracts/eqaf/1" in
    Sys_util.mkdir_p pack_dir;
    Sys_util.write_file (Filename.concat pack_dir "eqaf.mlc") "val f : int -> int\n(*@ r = f x ensures r = x + 1 *)\n";
    let d1 = Sha256.tree_hash pack_dir |> require in
    let pack1 = { schema = 1; revision = "r1"; path = rel "contracts/eqaf/1"; digest = d1 } in
    let idx = [{ package = base_recipe.package; source_digest = src_digest; pack = pack1 }] in
    Sys_util.write_file (Filename.concat root "contracts/index") (print_contract_index idx);
    (* 1. Catalog index pins contract_pack automatically during pin. *)
    let pinned = Pkg_vendor.pin ~project_root:root ~catalog_root:root ~replacements:[] [base_recipe] |> require in
    assert (List.length pinned = 1);
    let r1 = List.hd pinned in
    assert (r1.contract_pack = Some pack1);
    (* 2. Replacement strips any contract_pack. *)
    let repl = Filename.concat root "repl" in
    Unix.mkdir repl 0o755;
    Sys_util.write_file (Filename.concat repl "main.ml") "let f x = x\n";
    let repl_pinned =
      Pkg_vendor.pin ~project_root:root ~catalog_root:root ~replacements:[name "eqaf", "repl"] [base_recipe] |> require
    in
    assert ((List.hd repl_pinned).contract_pack = None);
    (* 3. Vendoring copies pack to vendor/.contracts/eqaf without touching vendor/eqaf,
       populates offline cache, and detects tampering. *)
    let vendor = Filename.concat root "vendor" in
    let cache = Filename.concat root "cache/archives" in
    Pkg_vendor.vendor ~fetch:never_fetch ~offline:false ~cache ~vendor
      ~project_root:root ~catalog_root:root pinned |> require;
    assert (Sys.file_exists (Filename.concat vendor ".contracts/eqaf/eqaf.mlc"));
    assert (not (Sys.file_exists (Filename.concat vendor "eqaf/eqaf.mlc")));
    Pkg_vendor.verify ~vendor pinned |> require;
    Sys_util.write_file (Filename.concat vendor ".contracts/eqaf/eqaf.mlc") "tampered\n";
    reject "vendored contract pack changed" (Pkg_vendor.verify ~vendor pinned);
    Sys_util.write_file (Filename.concat vendor ".contracts/eqaf/eqaf.mlc")
      "val f : int -> int\n(*@ r = f x ensures r = x + 1 *)\n";
    Pkg_vendor.verify ~vendor pinned |> require;
    (* 4. Pack-only upgrade updates vendor/.contracts/eqaf offline without replacing vendor/eqaf. *)
    Sys_util.write_file (Filename.concat pack_dir "eqaf.mlc")
      "val f : int -> int\n(*@ r = f x requires x >= 0 ensures r = x + 1 *)\n";
    let d2 = Sha256.tree_hash pack_dir |> require in
    let pack2 = { schema = 1; revision = "r2"; path = rel "contracts/eqaf/1"; digest = d2 } in
    let r2 = { r1 with contract_pack = Some pack2 } in
    Pkg_vendor.reconcile ~mode:Pkg_vendor.Update.Refresh
      ~cache:(fun () -> Ok cache) ~directory:vendor ~project_root:root ~catalog_root:root
      ~previous:[r1] ~next:[r2] (fun () -> Ok ()) |> require;
    Pkg_vendor.verify ~vendor [r2] |> require;
    assert (Sys.file_exists (Filename.concat (Filename.concat root "cache/contracts") (Sha256.to_hex d2))))
