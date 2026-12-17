let () =
  let dir = Filename.temp_file "ocamlcc-sys-util-" "" in
  Sys.remove dir;
  Unix.mkdir dir 0o700;
  let file = Filename.concat dir "artifact" in
  let original = Filename.concat dir "original" in
  Fun.protect
    ~finally:(fun () ->
      List.iter (fun path -> if Sys.file_exists path then Sys.remove path)
        [file; original];
      Unix.rmdir dir)
    (fun () ->
      Sys_util.write_if_changed file "first\000artifact";
      Unix.chmod file 0o640;
      Unix.link file original;
      let inode path = (Unix.stat path).st_ino in
      Sys_util.write_if_changed file "first\000artifact";
      assert (inode file = inode original);
      Sys_util.write_if_changed file "second\000artifact";
      assert (inode file <> inode original);
      assert ((Unix.stat file).st_perm = 0o640);
      let read path = In_channel.with_open_bin path In_channel.input_all in
      assert (read original = "first\000artifact");
      assert (read file = "second\000artifact"))

let () =
  match Sys_util.run_cmd ~verbose:false "/bin/sh"
          ["-c"; "echo rewriter-stderr >&2; kill -TERM $$"] with
  | Error msg -> assert (String.ends_with ~suffix:": rewriter-stderr" msg)
  | Ok () -> failwith "expected a signal failure"

let () =
  Sys_util.with_temp_dir "ocamlcc-clone-" (fun dir ->
    let src = Filename.concat dir "src.bin" in
    let dst = Filename.concat dir "dst.bin" in
    let payload = "clone\000payload" ^ String.make 4096 'x' in
    Sys_util.write_file src payload;
    Unix.chmod src 0o750;
    Sys_util.write_file dst "stale";
    Sys_util.clone_file ~src ~dst;
    let lstat_ino p = (Unix.lstat p).st_ino in
    assert (lstat_ino dst <> lstat_ino src);
    assert ((Unix.lstat dst).st_perm = 0o750);
    assert (Sys_util.read_file dst = payload);
    Sys_util.write_file dst "mutated";
    assert (Sys_util.read_file src = payload))
