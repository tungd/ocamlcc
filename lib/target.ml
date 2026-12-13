open Sys_util

type os =
  | Darwin
  | Linux
  | Ios
  | Ios_sim
  | Android
  | Windows

type t = {
  name : string;
  qbe_target : string;
  os : os;
  arch : string;
}

let targets =
  [ ["arm64_apple"; "macos-arm64"], ("arm64_apple", Darwin, "arm64");
    ["amd64_apple"; "macos-amd64"], ("amd64_apple", Darwin, "x86_64");
    ["arm64"; "linux-arm64"], ("arm64", Linux, "arm64");
    ["amd64_sysv"; "linux-amd64"], ("amd64_sysv", Linux, "x86_64");
    ["rv64"; "linux-rv64"], ("rv64", Linux, "riscv64");
    ["amd64_win"], ("amd64_win", Windows, "x86_64");
    ["ios-arm64"; "ios-xcframework"], ("arm64_apple_ios", Ios, "arm64");
    ["ios-sim-arm64"], ("arm64_apple", Ios_sim, "arm64");
    ["android-arm64"], ("arm64", Android, "arm64");
    ["android-x86_64"], ("amd64_sysv", Android, "x86_64") ]

let find_target name key =
  List.find_map (fun (aliases, (qbe_target, os, arch)) ->
    if List.mem key aliases then Some { name; qbe_target; os; arch } else None) targets

let host_target = lazy (
  let key =
    match capture_cmd "uname" ["-sm"] |> Result.map (String.split_on_char ' ') with
    | Ok ["Darwin"; ("arm64" | "aarch64")] -> "arm64_apple"
    | Ok ["Darwin"; _] -> "amd64_apple"
    | Ok [_; ("arm64" | "aarch64")] -> "arm64"
    | Ok [_; "riscv64"] -> "rv64"
    | _ -> "amd64_sysv"
  in
  Option.get (find_target key key))

let detect_host_target () = Lazy.force host_target

let cache_fields t =
  let os = match t.os with
    | Darwin -> "darwin"
    | Linux -> "linux"
    | Ios -> "ios"
    | Ios_sim -> "ios-sim"
    | Android -> "android"
    | Windows -> "windows"
  in
  ["qbe-target", t.qbe_target; "os", os; "arch", t.arch]

let linux_triple t =
  match t.os with
  | Linux -> Some ((if t.arch = "arm64" then "aarch64" else t.arch) ^ "-linux-gnu")
  | Darwin | Ios | Ios_sim | Android | Windows -> None

let pic_flags target = if target.os = Windows then [] else ["-fPIC"]

let max_tailcall_args t ~incoming_arity =
  match t.qbe_target with
  | "arm64" | "arm64_apple" | "arm64_apple_ios" -> max 8 incoming_arity
  | "amd64_sysv" | "amd64_apple" -> max 6 incoming_arity
  | "rv64" -> 8
  | "amd64_win" -> 4
  | _ -> 0

let resolve name =
  let key = String.lowercase_ascii (String.trim name) in
  match key with
  | "host" | "" -> Ok (detect_host_target ())
  | _ -> find_target name key |> Option.to_result ~none:("unsupported target: " ^ key)

(* Installed tools share their resources relative to the executable prefix. *)
let installed_toolchain () =
  let exe = realpath_or_self (executable_path ()) in
  let prefix = Filename.dirname (Filename.dirname exe) in
  ["lib/occ"; "lib/ocamlcc"]
  |> List.map (Filename.concat prefix)
  |> List.find_opt (fun dir -> Sys.file_exists (Filename.concat dir "qbe"))

let search_upwards rel_path =
  let starts = [Sys.getcwd (); realpath_or_self (Filename.dirname Sys.executable_name)] in
  let rec up dir =
    let candidate = Filename.concat dir rel_path in
    if Sys.file_exists candidate then Some (realpath_or_self candidate)
    else
      let parent = Filename.dirname dir in
      if parent = dir then None else up parent
  in
  List.find_map up starts

let executable_root () =
  Filename.dirname (Filename.dirname (realpath_or_self Sys.executable_name))

let from_tool_layout ~installed ~checkout =
  match installed_toolchain () with
  | Some dir -> installed dir
  | None -> checkout ()

let checkout_resource probe relative =
  let sibling = Filename.concat (executable_root ()) relative in
  match probe sibling with
  | Some _ as found -> found
  | None -> search_upwards (Filename.concat "build" relative)

let existing path = if Sys.file_exists path then Some path else None

let environment_resource name probe fallback =
  match Option.bind (Sys.getenv_opt name) probe with
  | Some _ as found -> found
  | None -> fallback ()

let qbe override =
  match override with
  | Some path -> Ok path
  | None ->
      environment_resource "OCAMLCC_QBE" (fun path -> Option.map realpath_or_self (existing path))
        (fun () ->
          from_tool_layout
            ~installed:(fun dir -> Some (Filename.concat dir "qbe"))
            ~checkout:(fun () ->
              match checkout_resource existing "qbe/qbe" with
              | Some _ as found -> found
              | None -> Option.map realpath_or_self (find_in_path "qbe")))
      |> Option.to_result ~none:"cannot locate qbe binary (pass --qbe or set OCAMLCC_QBE)"

let runtime_sources override =
  match override with
  | Some _ -> override
  | None ->
      environment_resource "OCAMLCC_RUNTIME_DIR" (fun path -> Option.map realpath_or_self (existing path))
        (fun () ->
          from_tool_layout
            ~installed:(fun dir -> List.find_map (fun name -> existing (Filename.concat dir name)) ["rt-src"; "runtime"])
            ~checkout:(fun () -> search_upwards "runtime"))

let prebuilt_runtime ~single_thread override =
  match override with
  | Some _ -> override
  | None ->
      from_tool_layout
        ~installed:(fun dir ->
          let runtime = Filename.concat dir "rt" in
          let archive = if single_thread then "libocamlrt_st.a" else "libocamlrt.a" in
          if Sys.file_exists (Filename.concat runtime archive) then Some runtime else None)
        ~checkout:(fun () -> checkout_resource existing (if single_thread then "rt-single" else "rt"))

let stdlib_sources override =
  let bundle directory = Filename.concat directory "stdlib.sources" in
  let file path =
    if Sys.file_exists path && not (Sys.is_directory path) then Some (realpath_or_self path) else None
  in
  let at path =
    if Sys.file_exists path && Sys.is_directory path then
      List.find_map file [bundle path; bundle (Filename.dirname path)]
    else file path
  in
  match override with
  | Some path -> at path
  | None ->
      environment_resource "OCAMLCC_STDLIB_DIR" at (fun () ->
        from_tool_layout
          ~installed:(fun dir -> List.find_map (fun name -> at (Filename.concat dir name)) ["stdlib-src"; "stdlib"])
          ~checkout:(fun () -> checkout_resource file "stdlib.sources"))

let prebuilt_stdlib override =
  let prebuilt directory =
    if Sys.file_exists (Filename.concat directory "libocamlstdlib.a") then Some (realpath_or_self directory)
    else None
  in
  match override with
  | Some _ -> override
  | None ->
      from_tool_layout ~installed:(fun dir -> prebuilt (Filename.concat dir "stdlib"))
        ~checkout:(fun () -> checkout_resource prebuilt "stdlib")

let resolve_ndk_cc arch =
  let ndk_opt =
    match Sys.getenv_opt "ANDROID_NDK_HOME" with
    | Some _ as p -> p
    | None -> Sys.getenv_opt "ANDROID_NDK_ROOT"
  in
  let triple =
    match arch with
    | "arm64" -> "aarch64-linux-android"
    | "x86_64" -> "x86_64-linux-android"
    | a -> a ^ "-linux-android"
  in
  let exe_name = triple ^ "24-clang" in
  let from_ndk =
    match ndk_opt with
    | None -> None
    | Some root ->
        let prebuilt = Filename.concat root "toolchains/llvm/prebuilt" in
        if Sys.file_exists prebuilt && Sys.is_directory prebuilt then
          let hosts = Array.to_list (Sys.readdir prebuilt) in
          List.find_map
            (fun h ->
              let cand = Filename.concat prebuilt (h ^ "/bin/" ^ exe_name) in
              if Sys.file_exists cand then Some cand else None)
            hosts
        else None
  in
  match from_ndk with
  | Some p -> Some p
  | None -> find_in_path exe_name

module Toolchain = struct
  type t = {
    cc_prog : string;
    cc_base_args : string list;
    cc_link_args : string list;
    ar_prog : string;
    ar_base_args : string list;
  }

  let cache_fields t =
    ["cc", t.cc_prog; "ar", t.ar_prog]
    @ List.map (fun arg -> "cc-base", arg) t.cc_base_args
    @ List.map (fun arg -> "cc-link", arg) t.cc_link_args
    @ List.map (fun arg -> "ar-base", arg) t.ar_base_args
end

let toolchain ?cc_path ?ar_path ?sysroot (t : t) : (Toolchain.t, string) result =
  let open Toolchain in
  let ar_prog =
    match ar_path with
    | Some a -> a
    | None -> (
        match cc_path with
        | Some cc ->
            let base = Filename.basename cc in
            let dir = Filename.dirname cc in
            let derive suffix =
              if String.ends_with ~suffix base then
                let prefix = String.sub base 0 (String.length base - String.length suffix) in
                let cand = if dir = "." then prefix ^ "ar" else Filename.concat dir (prefix ^ "ar") in
                if Sys.file_exists cand then Some cand
                else find_in_path (prefix ^ "ar")
              else None
            in
            let derived =
              List.find_map derive [ "-gcc"; "-clang"; "gcc"; "clang" ]
            in
            Option.value derived ~default:"ar"
        | None -> "ar")
  in
  let select ?(args = []) ?(cc_link_args = []) ?(archiver = ar_prog, []) cc_prog =
    let ar_prog, ar_base_args = Option.fold ~none:archiver ~some:(fun ar -> ar, []) ar_path in
    Ok { cc_prog; cc_base_args = args; cc_link_args; ar_prog; ar_base_args }
  in
  let sysroot = Option.map realpath_or_self sysroot in
  let sysroot_flag = Option.to_list (Option.map (fun path -> "--sysroot=" ^ path) sysroot) in
  let apple_tool sdk arch deployment =
    let sysroot = Option.fold ~none:[] ~some:(fun path -> ["-isysroot"; path]) sysroot in
    select ~args:(["--sdk"; sdk; "clang"; "-arch"; arch] @ deployment @ sysroot) "xcrun"
  in
  let linux_cross triple =
    let gcc_name = triple ^ "-gcc" in
    let zig = lazy (find_in_path "zig") in
    let elf_archiver () =
      match find_in_path (triple ^ "-ar"), find_in_path "llvm-ar" with
      | Some ar, _ | None, Some ar -> Some (ar, [])
      | None, None -> Option.map (fun zig -> zig, ["ar"]) (Lazy.force zig)
    in
    match find_in_path gcc_name, sysroot with
    | Some cc, _ -> select ~args:sysroot_flag ?archiver:(elf_archiver ()) cc
    | None, Some _ ->
        let archiver = match ar_path with Some ar -> Some (ar, []) | None -> elf_archiver () in
        (match find_in_path "clang", find_in_path "ld.lld", archiver with
         | Some clang, Some lld, Some archiver ->
             select ~args:(("--target=" ^ triple) :: sysroot_flag)
               ~cc_link_args:["--ld-path=" ^ lld] ~archiver clang
         | _ -> Error ("cannot locate a Linux toolchain for " ^ t.name
                       ^ " with --sysroot (use " ^ gcc_name ^ " or clang, ld.lld and llvm-ar)"))
    | None, None ->
        (match Lazy.force zig with
         | Some zig when t.arch = "x86_64" || t.arch = "arm64" ->
             select ~args:["cc"; "-target"; triple] ~archiver:(zig, ["ar"]) zig
         | _ -> Error ("cannot locate cross-compiler " ^ gcc_name
                       ^ " (install Zig for Linux amd64/arm64 or pass --cc)"))
  in
  match cc_path with
  | Some cc -> select ~args:sysroot_flag cc
  | None ->
      let host = detect_host_target () in
      match t.os with
      | Darwin when host.os = Darwin && host.arch = t.arch && sysroot = None -> select "cc"
      | Darwin -> apple_tool "macosx" t.arch []
      | Ios -> apple_tool "iphoneos" "arm64" ["-miphoneos-version-min=14.0"]
      | Ios_sim -> apple_tool "iphonesimulator" "arm64" ["-mios-simulator-version-min=14.0"]
      | Android ->
          (match resolve_ndk_cc t.arch with
           | Some cc -> select ~args:sysroot_flag cc
           | None -> Error ("cannot locate Android NDK clang for " ^ t.name
                           ^ " (pass --cc or set ANDROID_NDK_HOME)"))
      | Linux when host.os = Linux && host.arch = t.arch -> select ~args:sysroot_flag "cc"
      | Linux -> linux_cross (Option.get (linux_triple t))
      | Windows ->
          (match find_in_path "x86_64-w64-mingw32-gcc" with
           | Some cc -> select cc
           | None -> Error "cannot locate x86_64-w64-mingw32-gcc (pass --cc)")

let is_host t =
  let host = detect_host_target () in
  t.qbe_target = host.qbe_target && t.os = host.os && t.arch = host.arch

let cache_dir ?override () =
  match override with
  | Some path when path <> "" -> Ok path
  | _ -> (
      match Sys.getenv_opt "OCC_CACHE", Sys.getenv_opt "OCPKG_CACHE",
            Sys.getenv_opt "XDG_CACHE_HOME", Sys.getenv_opt "HOME" with
      | Some path, _, _, _ when path <> "" -> Ok path
      | _, Some path, _, _ when path <> "" -> Ok path
      | _, _, Some xdg, _ when xdg <> "" -> Ok (Filename.concat xdg "ocpkg")
      | _, _, _, Some home when home <> "" -> Ok (Filename.concat home ".cache/ocpkg")
      | _ -> Error "set OCPKG_CACHE or OCC_CACHE to locate the build cache")
