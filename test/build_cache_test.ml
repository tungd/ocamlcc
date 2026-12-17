let require = function Ok value -> value | Error msg -> failwith msg

let () =
  let root = Filename.temp_dir "ocpkg-cache-" "" in
  Fun.protect ~finally:(fun () -> Sys_util.rm_rf root) (fun () ->
    let cache = Filename.concat root "cache" in
    let toolchain = Filename.concat root "toolchain" in
    let input = Filename.concat root "runtime" in
    Sys_util.write_file toolchain "compiler";
    Sys_util.write_file input "runtime";
    let key () =
      Build_cache.fingerprints [toolchain; input] |> require |> Build_cache.key
    in
    let builds = ref 0 in
    let build destination =
      incr builds;
      Sys_util.write_file (Filename.concat destination "unit.o") "object";
      Ok ()
    in
    let ensure () = Build_cache.ensure ~store:cache ~key:(key ()) build |> require in
    let first = ensure () in
    assert (not first.hit && !builds = 1);
    assert ((ensure ()).hit && !builds = 1);
    Sys_util.write_file input "edited runtime";
    let runtime_change = ensure () in
    assert (not runtime_change.hit && !builds = 2);
    Sys_util.write_file (Filename.concat runtime_change.directory "unit.o") "tampered object";
    assert (not (ensure ()).hit && !builds = 3);
    assert ((ensure ()).hit && !builds = 3);
    let broken = Build_cache.key ["broken", "1"] in
    let interrupted path =
      Sys_util.write_file (Filename.concat path "partial.o") "partial";
      Error "simulated compiler failure"
    in
    assert (Result.is_error (Build_cache.ensure ~store:cache ~key:broken interrupted));
    assert (not (Build_cache.ensure ~store:cache ~key:broken build |> require).hit);
    let leased_key = Build_cache.key ["lease", "1"] in
    ignore (Build_cache.ensure ~store:cache ~key:leased_key build |> require);
    let hex = Sha256.to_hex leased_key in
    let ready_r, ready_w = Unix.pipe ~cloexec:true () in
    let done_r, done_w = Unix.pipe ~cloexec:true () in
    flush_all ();
    match Unix.fork () with
    | 0 ->
        Unix.close ready_r;
        Unix.close done_w;
        let _lease = Build_cache.acquire_lease ~store:cache ~key:leased_key in
        ignore (Unix.write ready_w (Bytes.of_string "1") 0 1);
        Unix.close ready_w;
        let buf = Bytes.create 1 in
        (try ignore (Unix.read done_r buf 0 1) with _ -> ());
        Unix._exit 0
    | pid ->
        Unix.close ready_w;
        Unix.close done_r;
        let buf = Bytes.create 1 in
        assert (Unix.read ready_r buf 0 1 = 1);
        Unix.close ready_r;
        assert (Build_cache.is_leased ~store:cache ~key_hex:hex);
        assert (Build_cache.try_evict ~store:cache ~key_hex:hex = `Leased);
        Unix.close done_w;
        ignore (Unix.waitpid [] pid);
        assert (not (Build_cache.is_leased ~store:cache ~key_hex:hex));
        assert (Build_cache.try_evict ~store:cache ~key_hex:hex = `Removed);
        assert (Build_cache.try_evict ~store:cache ~key_hex:hex = `Missing))

let () =
  let root = Filename.temp_dir "ocpkg-stat-" "" in
  Fun.protect ~finally:(fun () -> Sys_util.rm_rf root) (fun () ->
    let input = Filename.concat root "source" in
    Sys_util.write_file input "original";
    let stat = Unix.stat input in
    let digest ~verify =
      Digest_index.with_index ~cache:root ~workspace:root ~verify
        (fun index -> Digest_index.file index input |> require)
    in
    let original = digest ~verify:false in
    assert (Sha256.equal original (digest ~verify:false));
    Sys_util.write_file input "modified";
    Unix.utimes input stat.st_atime stat.st_mtime;
    let modified = digest ~verify:false in
    assert (not (Sha256.equal original modified));
    assert (Sha256.equal modified (digest ~verify:true)))

let () =
  let check_vec input expected =
    assert (Sha256.to_hex (Sha256.string input) = expected)
  in
  check_vec "" "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855";
  check_vec "abc" "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad";
  check_vec
    "abcdbcdecdefdefgefghfghighijhijkijkljklmklmnlmnomnopnopq"
    "248d6a61d20638b8e5c026930c3e6039a33ce45964ff2167f6ecedd419db06c1";
  let root = Filename.temp_dir "ocpkg-sha256-" "" in
  Fun.protect ~finally:(fun () -> Sys_util.rm_rf root) (fun () ->
    let payload = String.init 100_000 (fun i -> Char.chr (Char.code 'a' + (i mod 26))) in
    let sample = Filename.concat root "payload.bin" in
    Sys_util.write_file sample payload;
    let file_digest = Sha256.file sample |> require in
    assert (Sha256.equal file_digest (Sha256.string payload));
    assert (Result.is_error (Sha256.file (Filename.concat root "missing")));
    assert (Result.is_error (Sha256.file root)))
