let with_temp_file prefix suffix contents f =
  let path = Filename.temp_file prefix suffix in
  Fun.protect ~finally:(fun () -> if Sys.file_exists path then Sys.remove path) (fun () ->
    Out_channel.with_open_text path (fun out -> output_string out contents);
    f path)

let read_all path =
  In_channel.with_open_text path In_channel.input_all

let sample_ssa = {|
export function w $add_one(w %x) {
@start
  %cond =w csltw %x, 10
  jnz %cond, @yes, @no
@yes
  %r1 =w add %x, 1
  ret %r1
@no
  ret %x
}

export function l $quotient(l %x) {
@start
  %q =l div %x, -7
  ret %q
}

export function l $choose(l %code) {
@entry
  %ok =w ceql %code, 0
  jnz %ok, @hot, @cold
@hot
  call $hot_path()
  ret 1
@cold
  call $ocamlcc_set_exn(l %code)
  ret 2
}
|}

let () =
  with_temp_file "qbe_embed" ".ssa" sample_ssa (fun ssa ->
    let asm1 = Filename.temp_file "qbe_embed_arm1" ".s" in
    let asm2 = Filename.temp_file "qbe_embed_amd" ".s" in
    let asm3 = Filename.temp_file "qbe_embed_arm2" ".s" in
    Fun.protect ~finally:(fun () ->
      List.iter (fun p -> if Sys.file_exists p then Sys.remove p) [ asm1; asm2; asm3 ])
      (fun () ->
        (* 1. Compile for arm64_apple *)
        (match Qbe_embed.compile ~target:"arm64_apple" ~ssa_path:ssa ~asm_path:asm1 with
        | Ok () -> ()
        | Error msg -> failwith ("arm64_apple failed: " ^ msg));
        (* 2. Compile for amd64_sysv in the same process *)
        (match Qbe_embed.compile ~target:"amd64_sysv" ~ssa_path:ssa ~asm_path:asm2 with
        | Ok () -> ()
        | Error msg -> failwith ("amd64_sysv failed: " ^ msg));
        (* 3. Unknown target returns Error without aborting *)
        (match Qbe_embed.compile ~target:"no_such_target" ~ssa_path:ssa ~asm_path:asm3 with
        | Error _ -> ()
        | Ok () -> failwith "expected unknown target to fail");
        (* 4. Syntax error in SSA traps via longjmp and returns Error without aborting *)
        let reject_bad_ssa source = with_temp_file "qbe_bad" ".ssa" source (fun bad_ssa ->
          match Qbe_embed.compile ~target:"arm64_apple" ~ssa_path:bad_ssa ~asm_path:asm3 with
          | Error _ ->
              if Sys.file_exists asm3 then failwith "partial asm file left after error"
          | Ok () -> failwith "expected invalid SSA to fail") in
        reject_bad_ssa "this is not valid qbe ssa\n";
        reject_bad_ssa {|
export function w $broken(w %x) {
@start
  %cond =w add %x, 1
}
|};
        (* 5. Re-compile for arm64_apple after mixed target + error: must be bit-for-bit identical *)
        (match Qbe_embed.compile ~target:"arm64_apple" ~ssa_path:ssa ~asm_path:asm3 with
        | Ok () -> ()
        | Error msg -> failwith ("second arm64_apple failed: " ^ msg));
        let out1 = read_all asm1 and out3 = read_all asm3 in
        let uses opcode asm =
          String.split_on_char '\n' asm
          |> List.exists (fun line ->
            let line = String.trim line in
            String.starts_with ~prefix:(opcode ^ " ") line
            || String.starts_with ~prefix:(opcode ^ "\t") line)
        in
        if not (uses "smulh" out1 && uses "imulq" (read_all asm2)) then
          failwith "embedded QBE did not lower signed division to a high-half multiply";
        let call_order =
          String.split_on_char '\n' out1
          |> List.filter_map (fun line ->
            match String.split_on_char '\t' (String.trim line) with
            | [ "bl"; ("_hot_path" | "_ocamlcc_set_exn") as symbol ] -> Some symbol
            | _ -> None)
        in
        if call_order <> [ "_hot_path"; "_ocamlcc_set_exn" ] then
          failwith "embedded QBE did not move the cold arm after the hot arm";
        if out1 <> out3 then
          failwith "embedded QBE output drifted across sequential invocations"))
