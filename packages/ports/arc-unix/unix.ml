module Error = struct
  type t =
    | EACCES | EAGAIN | EBADF | EBUSY | ECHILD | EINTR | EEXIST | EINVAL | EIO | EMFILE
    | ENFILE | ENOENT | ENOMEM | ENOSYS | EPERM | EPIPE | ESPIPE | ESRCH | ETIMEDOUT
    | EADDRINUSE | EADDRNOTAVAIL | EAFNOSUPPORT | EALREADY | ECONNREFUSED
    | ECONNRESET | EINPROGRESS | EISCONN | ENAMETOOLONG | ENOTCONN | ENOTSOCK
    | EPROTONOSUPPORT
    | EDEADLK | EISDIR | ELOOP | ENOLCK | ENOSPC | ENOTDIR | ENOTEMPTY
    | EOVERFLOW | EROFS | EXDEV
    | EWOULDBLOCK | EUNKNOWNERR of int

  external number : string -> int = "arc_unix_errno"
  external native_message : int -> string = "arc_unix_error_message"

  let codes =
    List.map (fun (name, error) -> number name, error)
      [ "EACCES", EACCES; "EAGAIN", EAGAIN; "EBADF", EBADF; "EBUSY", EBUSY; "ECHILD", ECHILD;
        "EINTR", EINTR; "EEXIST", EEXIST; "EINVAL", EINVAL; "EIO", EIO; "EMFILE", EMFILE;
        "ENFILE", ENFILE; "ENOENT", ENOENT; "ENOMEM", ENOMEM; "ENOSYS", ENOSYS;
        "EPERM", EPERM; "EPIPE", EPIPE; "ESPIPE", ESPIPE; "ESRCH", ESRCH; "ETIMEDOUT", ETIMEDOUT;
        "EADDRINUSE", EADDRINUSE; "EADDRNOTAVAIL", EADDRNOTAVAIL; "EAFNOSUPPORT", EAFNOSUPPORT;
        "EALREADY", EALREADY; "ECONNREFUSED", ECONNREFUSED; "ECONNRESET", ECONNRESET;
        "EINPROGRESS", EINPROGRESS; "EISCONN", EISCONN; "ENAMETOOLONG", ENAMETOOLONG;
        "ENOTCONN", ENOTCONN; "ENOTSOCK", ENOTSOCK; "EPROTONOSUPPORT", EPROTONOSUPPORT;
        "EDEADLK", EDEADLK; "EISDIR", EISDIR; "ELOOP", ELOOP; "ENOLCK", ENOLCK;
        "ENOSPC", ENOSPC; "ENOTDIR", ENOTDIR;
        "ENOTEMPTY", ENOTEMPTY; "EOVERFLOW", EOVERFLOW; "EROFS", EROFS; "EXDEV", EXDEV;
        "EWOULDBLOCK", EWOULDBLOCK ]

  let of_number code =
    Option.value (List.assoc_opt code codes) ~default:(EUNKNOWNERR code)

  let message = function
    | EUNKNOWNERR code -> native_message code
    | error ->
        match List.find_opt (fun (_, known) -> known = error) codes with
        | Some (code, _) -> native_message code
        | None -> "Unknown Unix error"
end

type error = Error.t =
  | EACCES | EAGAIN | EBADF | EBUSY | ECHILD | EINTR | EEXIST | EINVAL | EIO | EMFILE
  | ENFILE | ENOENT | ENOMEM | ENOSYS | EPERM | EPIPE | ESPIPE | ESRCH | ETIMEDOUT
  | EADDRINUSE | EADDRNOTAVAIL | EAFNOSUPPORT | EALREADY | ECONNREFUSED
  | ECONNRESET | EINPROGRESS | EISCONN | ENAMETOOLONG | ENOTCONN | ENOTSOCK
  | EPROTONOSUPPORT
  | EDEADLK | EISDIR | ELOOP | ENOLCK | ENOSPC | ENOTDIR | ENOTEMPTY
  | EOVERFLOW | EROFS | EXDEV
  | EWOULDBLOCK | EUNKNOWNERR of int

exception Unix_error of error * string * string

external register_leaf_error : (int -> string -> exn) -> unit =
  "arc_unix_register_leaf_error"

let () =
  register_leaf_error (fun errno operation ->
    Unix_error (Error.of_number errno, operation, ""))

let error_message = Error.message

let raise_errno ?(argument = "") operation code =
  raise (Unix_error (Error.of_number code, operation, argument))

let check ?argument operation result =
  if result < 0 then raise_errno ?argument operation (-result) else result

let get ?argument operation = function
  | Ok value -> value
  | Error code -> raise_errno ?argument operation code

let check_path operation path =
  if String.contains path '\000' then raise (Unix_error (EINVAL, operation, path))

module File_descr = struct
  type t = int

  let to_int fd = fd

  external probe : int -> int = "arc_unix_check_fd"

  let adopt fd = check "adopt" (probe fd)
end

type file_descr = File_descr.t

module Open_flag = struct
  type t =
    | O_RDONLY | O_WRONLY | O_RDWR | O_NONBLOCK | O_APPEND | O_CREAT
    | O_TRUNC | O_EXCL | O_NOCTTY | O_CLOEXEC | O_KEEPEXEC | O_SHARE_DELETE

  let encode flags =
    List.fold_left (fun mask flag ->
      let bit = match flag with
        | O_RDONLY -> 0 | O_WRONLY -> 1 | O_RDWR -> 2
        | O_NONBLOCK -> 4 | O_APPEND -> 8 | O_CREAT -> 16 | O_TRUNC -> 32
        | O_EXCL -> 64 | O_NOCTTY -> 128 | O_CLOEXEC -> 256 | O_KEEPEXEC -> 512
        | O_SHARE_DELETE -> 1024 in
      mask lor bit) 0 flags
end

type open_flag = Open_flag.t =
  | O_RDONLY | O_WRONLY | O_RDWR | O_NONBLOCK | O_APPEND | O_CREAT
  | O_TRUNC | O_EXCL | O_NOCTTY | O_CLOEXEC | O_KEEPEXEC | O_SHARE_DELETE

module File_kind = struct
  type t = S_REG | S_DIR | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK
end

module Stats = struct
  type t = {
    st_dev : int;
    st_ino : int;
    st_kind : File_kind.t;
    st_perm : int;
    st_nlink : int;
    st_uid : int;
    st_gid : int;
    st_rdev : int;
    st_size : int;
    st_atime : float;
    st_mtime : float;
    st_ctime : float;
  }
end

type file_kind = File_kind.t = S_REG | S_DIR | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK
type stats = Stats.t = {
  st_dev : int;
  st_ino : int;
  st_kind : file_kind;
  st_perm : int;
  st_nlink : int;
  st_uid : int;
  st_gid : int;
  st_rdev : int;
  st_size : int;
  st_atime : float;
  st_mtime : float;
  st_ctime : float;
}

module Access_permission = struct
  type t = R_OK | W_OK | X_OK | F_OK

  let encode permissions =
    List.fold_left (fun mask permission ->
      let bit = match permission with R_OK -> 1 | W_OK -> 2 | X_OK -> 4 | F_OK -> 0 in
      mask lor bit) 0 permissions
end

type access_permission = Access_permission.t = R_OK | W_OK | X_OK | F_OK

module Seek_command = struct
  type t = SEEK_SET | SEEK_CUR | SEEK_END
end

type seek_command = Seek_command.t = SEEK_SET | SEEK_CUR | SEEK_END

module Lock_command = struct
  type t = F_ULOCK | F_LOCK | F_TLOCK | F_TEST | F_RLOCK | F_TRLOCK
end

type lock_command = Lock_command.t = F_ULOCK | F_LOCK | F_TLOCK | F_TEST | F_RLOCK | F_TRLOCK

module Socket_domain = struct
  type t = PF_UNIX | PF_INET
end

module Socket_type = struct
  type t = SOCK_STREAM | SOCK_DGRAM
end

module Inet_addr = struct
  type t = string

  let any = "\000\000\000\000"
  let loopback = "\127\000\000\001"

  external parse : string -> t option = "arc_unix_inet_parse"
  let of_string text =
    if String.contains text '\000' then failwith "inet_addr_of_string";
    match parse text with
    | Some address -> address
    | None -> failwith "inet_addr_of_string"

  let to_string address =
    let octet i = Char.code address.[i] in
    Printf.sprintf "%d.%d.%d.%d" (octet 0) (octet 1) (octet 2) (octet 3)
end

module Sockaddr = struct
  type t = ADDR_UNIX of string | ADDR_INET of Inet_addr.t * int

  let check_port operation port =
    if port < 0 || port > 65535 then raise (Unix_error (EINVAL, operation, ""));
    port
end

module Shutdown_command = struct
  type t = SHUTDOWN_RECEIVE | SHUTDOWN_SEND | SHUTDOWN_ALL
end

module Socket_bool_option = struct
  type t = SO_REUSEADDR | TCP_NODELAY
end

module Socket_int_option = struct
  type t = SO_SNDBUF | SO_RCVBUF
end

module Socket_float_option = struct
  type t = SO_RCVTIMEO | SO_SNDTIMEO
end

type socket_domain = Socket_domain.t = PF_UNIX | PF_INET
type socket_type = Socket_type.t = SOCK_STREAM | SOCK_DGRAM
type inet_addr = Inet_addr.t
type sockaddr = Sockaddr.t = ADDR_UNIX of string | ADDR_INET of inet_addr * int
type shutdown_command = Shutdown_command.t = SHUTDOWN_RECEIVE | SHUTDOWN_SEND | SHUTDOWN_ALL
type socket_bool_option = Socket_bool_option.t = SO_REUSEADDR | TCP_NODELAY
type socket_int_option = Socket_int_option.t = SO_SNDBUF | SO_RCVBUF
type socket_float_option = Socket_float_option.t = SO_RCVTIMEO | SO_SNDTIMEO

module Wait_flag = struct
  type t = WNOHANG | WUNTRACED
end

module Process_status = struct
  type t = WEXITED of int | WSIGNALED of int | WSTOPPED of int
end

type wait_flag = Wait_flag.t = WNOHANG | WUNTRACED
type process_status = Process_status.t =
  | WEXITED of int | WSIGNALED of int | WSTOPPED of int

module Stdio = struct
  type t = { stdin : File_descr.t; stdout : File_descr.t; stderr : File_descr.t }
end

module Native = struct
  external pipe : bool -> (file_descr * file_descr, int) result = "arc_unix_pipe"
  external close : file_descr -> int = "arc_unix_close"
  external openfile : string -> int -> int -> int = "arc_unix_openfile"
  external stat : string -> bool -> (Stats.t, int) result = "arc_unix_stat"
  external utimes : string -> float -> float -> int = "arc_unix_utimes"
  external fstat : file_descr -> (Stats.t, int) result = "arc_unix_fstat"
  external umask : int -> int = "arc_unix_umask"
  external chmod : string -> int -> int = "arc_unix_chmod"
  external fchmod : file_descr -> int -> int = "arc_unix_fchmod"
  external mkdir : string -> int -> int = "arc_unix_mkdir"
  external rmdir : string -> int = "arc_unix_rmdir"
  external unlink : string -> int = "arc_unix_unlink"
  external rename : string -> string -> int = "arc_unix_rename"
  external access : string -> int -> int = "arc_unix_access"
  external realpath : string -> (string, int) result = "arc_unix_realpath"
  external lseek : file_descr -> int -> Seek_command.t -> (int, int) result = "arc_unix_lseek"
  external ftruncate : file_descr -> int -> int = "arc_unix_ftruncate"
  external fsync : file_descr -> int = "arc_unix_fsync"
  external lockf : file_descr -> Lock_command.t -> int -> int = "arc_unix_lockf"
  external dup : file_descr -> bool -> int = "arc_unix_dup"
  external dup2 : file_descr -> file_descr -> bool -> int = "arc_unix_dup2"
  external set_cloexec : file_descr -> bool -> int = "arc_unix_set_cloexec"
  external set_nonblock : file_descr -> bool -> int = "arc_unix_set_nonblock"
  external read : file_descr -> bytes -> int -> int -> int = "arc_unix_read"
  external write : file_descr -> bytes -> int -> int -> int = "arc_unix_write"
  external gettimeofday : unit -> (float, int) result = "arc_unix_gettimeofday"
  external environment : unit -> (string array, int) result = "arc_unix_environment"
  external spawn : string -> string array -> string array option -> Stdio.t -> int =
    "arc_unix_spawn"
  external fork : unit -> int = "arc_unix_fork"
  external _exit : int -> 'a = "arc_unix_exit"
  external setsid : unit -> int = "arc_unix_setsid"
  external execv : string -> string array -> int = "arc_unix_execv"
  external kill : int -> int -> int = "arc_unix_kill"
  external signal_number : int -> int = "arc_unix_signal_number"
  external waitpid : int -> bool -> bool -> (int * Process_status.t, int) result =
    "arc_unix_waitpid"
  external socket : Socket_domain.t -> Socket_type.t -> int -> bool -> int =
    "arc_unix_socket"
  external socketpair :
    Socket_domain.t -> Socket_type.t -> int -> bool -> (file_descr * file_descr, int) result =
    "arc_unix_socketpair"
  external bind : file_descr -> string -> int -> int -> int = "arc_unix_bind"
  external connect : file_descr -> string -> int -> int -> int = "arc_unix_connect"
  external listen : file_descr -> int -> int = "arc_unix_listen"
  external accept : file_descr -> bool -> (file_descr * Sockaddr.t, int) result =
    "arc_unix_accept"
  external socket_name : file_descr -> bool -> (Sockaddr.t, int) result =
    "arc_unix_socket_name"
  external shutdown : file_descr -> Shutdown_command.t -> int = "arc_unix_shutdown"
  external setsockopt_bool : file_descr -> Socket_bool_option.t -> bool -> int =
    "arc_unix_setsockopt_bool"
  external setsockopt_int : file_descr -> Socket_int_option.t -> int -> int =
    "arc_unix_setsockopt_int"
  external setsockopt_timeout : file_descr -> Socket_float_option.t -> int -> int -> int =
    "arc_unix_setsockopt_timeout"
end

let stdin = 0
let stdout = 1
let stderr = 2
let pipe ?(cloexec = false) () = get "pipe" (Native.pipe cloexec)
let close fd = ignore (check "close" (Native.close fd))
let dup ?(cloexec = false) fd = check "dup" (Native.dup fd cloexec)
let dup2 ?(cloexec = false) source target =
  ignore (check "dup2" (Native.dup2 source target cloexec))

let set_close_on_exec fd = ignore (check "set_close_on_exec" (Native.set_cloexec fd true))
let clear_close_on_exec fd = ignore (check "clear_close_on_exec" (Native.set_cloexec fd false))

let openfile path flags permissions =
  check_path "open" path;
  let fd = Native.openfile path (Open_flag.encode flags) permissions in
  if fd < 0 then raise (Unix_error (Error.of_number (-fd), "open", path)) else fd

let path_stat operation follow path =
  check_path operation path;
  get ~argument:path operation (Native.stat path follow)

let stat = path_stat "stat" true
let lstat = path_stat "lstat" false
let fstat fd = get "fstat" (Native.fstat fd)

let utimes path atime mtime =
  check_path "utimes" path;
  ignore (check ~argument:path "utimes" (Native.utimes path atime mtime))

let path_status operation call path =
  check_path operation path;
  ignore (check ~argument:path operation (call path))

let umask = Native.umask

let chmod path permissions = path_status "chmod" (fun path -> Native.chmod path permissions) path
let fchmod fd permissions = ignore (check "fchmod" (Native.fchmod fd permissions))
let mkdir path permissions = path_status "mkdir" (fun path -> Native.mkdir path permissions) path
let rmdir = path_status "rmdir" Native.rmdir
let unlink = path_status "unlink" Native.unlink

let rename source destination =
  check_path "rename" destination;
  path_status "rename" (fun path -> Native.rename path destination) source

let access path permissions =
  let mask = Access_permission.encode permissions in
  path_status "access" (fun path -> Native.access path mask) path

let realpath path =
  check_path "realpath" path;
  get ~argument:path "realpath" (Native.realpath path)

external getuid : unit -> int = "arc_unix_getuid"

let lseek fd offset origin = get "lseek" (Native.lseek fd offset origin)
let ftruncate fd size = ignore (check "ftruncate" (Native.ftruncate fd size))
let fsync fd = ignore (check "fsync" (Native.fsync fd))
let lockf fd command length = ignore (check "lockf" (Native.lockf fd command length))

let inet_addr_any = Inet_addr.any
let inet_addr_loopback = Inet_addr.loopback
let inet_addr_of_string = Inet_addr.of_string
let string_of_inet_addr = Inet_addr.to_string

let socket ?(cloexec = false) domain kind protocol =
  let fd = Native.socket domain kind protocol cloexec in
  if fd < 0 then raise (Unix_error (Error.of_number (-fd), "socket", "")) else fd

let socketpair ?(cloexec = false) domain kind protocol =
  get "socketpair" (Native.socketpair domain kind protocol cloexec)

let bind fd = function
  | ADDR_UNIX path ->
      ignore (check ~argument:path "bind" (Native.bind fd path (String.length path) (-1)))
  | ADDR_INET (address, port) ->
      ignore (check "bind" (Native.bind fd address 4 (Sockaddr.check_port "bind" port)))

let connect fd = function
  | ADDR_UNIX path ->
      ignore (check ~argument:path "connect" (Native.connect fd path (String.length path) (-1)))
  | ADDR_INET (address, port) ->
      ignore (check "connect" (Native.connect fd address 4 (Sockaddr.check_port "connect" port)))

let listen fd backlog = ignore (check "listen" (Native.listen fd backlog))
let accept ?(cloexec = false) fd = get "accept" (Native.accept fd cloexec)
let getsockname fd = get "getsockname" (Native.socket_name fd false)
let getpeername fd = get "getpeername" (Native.socket_name fd true)
let shutdown fd command = ignore (check "shutdown" (Native.shutdown fd command))

let setsockopt fd option enabled =
  ignore (check "setsockopt" (Native.setsockopt_bool fd option enabled))

let setsockopt_int fd opt value =
  ignore (check "setsockopt" (Native.setsockopt_int fd opt value))

let setsockopt_float fd opt seconds =
  if not (Float.is_finite seconds) || seconds < 0. || seconds >= float_of_int max_int then
    raise (Unix_error (EINVAL, "setsockopt", ""));
  let whole = int_of_float seconds in
  let micros = int_of_float ((seconds -. float_of_int whole) *. 1e6) in
  ignore (check "setsockopt" (Native.setsockopt_timeout fd opt whole micros))

let set_nonblock fd = ignore (check "set_nonblock" (Native.set_nonblock fd true))
let clear_nonblock fd = ignore (check "clear_nonblock" (Native.set_nonblock fd false))

let check_transfer name buffer pos len =
  if not (CamlinternalSlice.valid pos len (Bytes.length buffer)) then
    invalid_arg ("Unix." ^ name)

let read fd buffer pos len =
  check_transfer "read" buffer pos len;
  check "read" (Native.read fd buffer pos len)

let write fd buffer pos len =
  check_transfer "write" buffer pos len;
  check "write" (Native.write fd buffer pos len)

let single_write fd buffer pos len = write fd buffer pos len

let gettimeofday () = get "gettimeofday" (Native.gettimeofday ())
let time () = floor (gettimeofday ())

type tm = {
  tm_sec : int;
  tm_min : int;
  tm_hour : int;
  tm_mday : int;
  tm_mon : int;
  tm_year : int;
  tm_wday : int;
  tm_yday : int;
  tm_isdst : bool;
}

external localtime_native : float -> (tm, int) result = "arc_unix_localtime"
external mktime_native : tm -> (float * tm, int) result = "arc_unix_mktime"
external gethostname_native : unit -> (string, int) result = "arc_unix_gethostname"

let localtime seconds = get "localtime" (localtime_native seconds)
let mktime calendar = get "mktime" (mktime_native calendar)
let gethostname () = get "gethostname" (gethostname_native ())

external getpid : unit -> int = "arc_unix_getpid"

external isatty : file_descr -> bool = "arc_unix_isatty"

let environment () = get "environment" (Native.environment ())

let check_exec operation path argv =
  check_path operation path;
  if Array.length argv = 0 || Array.exists (fun value -> String.contains value '\000') argv then
    raise (Unix_error (EINVAL, operation, path))

let spawn environment path argv stdin stdout stderr =
  let operation = "create_process" in
  check_exec operation path argv;
  Option.iter (fun entries ->
    if Array.exists (fun value -> String.contains value '\000') entries then
      raise (Unix_error (EINVAL, operation, path))) environment;
  let stdio : Stdio.t = { stdin; stdout; stderr } in
  check ~argument:path operation (Native.spawn path argv environment stdio)

let create_process = spawn None
let create_process_env path argv env = spawn (Some env) path argv
let fork () = check "fork" (Native.fork ())
let _exit = Native._exit
let setsid () = check "setsid" (Native.setsid ())

let execv path argv =
  check_exec "execv" path argv;
  raise_errno ~argument:path "execv" (Native.execv path argv)

let kill pid signal = ignore (check "kill" (Native.kill pid signal))

let signal_number signal =
  let native = Native.signal_number signal in
  if native < 0 then invalid_arg "Unix.signal_number" else native

let waitpid flags pid =
  get "waitpid"
    (Native.waitpid pid (List.mem Wait_flag.WNOHANG flags)
       (List.mem Wait_flag.WUNTRACED flags))

module Signal_events = struct
  module Event = struct
    type t = Interrupt | Terminate | Child_exit
  end

  type t = { mutable fd : File_descr.t option }

  external open_queue : unit -> (File_descr.t, int) result =
    "arc_unix_signal_queue_open"

  external close_queue : File_descr.t -> int = "arc_unix_signal_queue_close"

  external next_event : File_descr.t -> (Event.t option, int) result =
    "arc_unix_signal_queue_next"

  let descriptor scope =
    match scope.fd with
    | Some fd -> fd
    | None -> invalid_arg "Unix.Signal_events: scope closed"

  let next scope = get "Signal_events.next" (next_event (descriptor scope))

  let with_events f =
    let fd = get "Signal_events.with_events" (open_queue ()) in
    let scope = { fd = Some fd } in
    Fun.protect ~finally:(fun () ->
      scope.fd <- None;
      ignore (check "Signal_events.close" (close_queue fd)))
      (fun () -> f scope)
end

(* ---- Paths, directories, polling, passwd, and channel descriptors ---- *)

type file_perm = int

type passwd_entry = {
    pw_name : string;
    pw_passwd : string;
    pw_uid : int;
    pw_gid : int;
    pw_gecos : string;
    pw_dir : string;
    pw_shell : string;
  }

type dir_handle

external symlink_native : string -> string -> int = "arc_unix_symlink"
external readlink_native : string -> (string, int) result = "arc_unix_readlink"
external link_native : string -> string -> int = "arc_unix_link"
external link_follow_native : bool -> string -> string -> int =
  "arc_unix_link_follow"
external truncate_native : string -> int -> int = "arc_unix_truncate"
external chdir_native : string -> int = "arc_unix_chdir"
external getcwd_native : unit -> (string, int) result = "arc_unix_getcwd"
external putenv_native : string -> string -> int = "arc_unix_putenv"
external opendir_native : string -> (dir_handle, int) result = "arc_unix_opendir"
external readdir_native : dir_handle -> (string, int) result = "arc_unix_readdir"
external rewinddir : dir_handle -> unit = "arc_unix_rewinddir"
external closedir_native : dir_handle -> int = "arc_unix_closedir"
external select_native :
  file_descr list -> file_descr list -> file_descr list -> int ->
  ((file_descr list * file_descr list * file_descr list), int) result =
  "arc_unix_select"
external getpwnam_native : string -> (passwd_entry, int) result =
  "arc_unix_getpwnam"
external getpwuid_native : int -> (passwd_entry, int) result =
  "arc_unix_getpwuid"

let symlink ?to_dir:_ target link =
  check_path "symlink" target;
  check_path "symlink" link;
  ignore (check "symlink" (symlink_native target link))

let has_symlink () = Sys.unix || Sys.cygwin

let readlink path =
  check_path "readlink" path;
  get "readlink" ~argument:path (readlink_native path)

let link ?follow source target =
  check_path "link" source;
  check_path "link" target;
  ignore
    (match follow with
     | None -> check "link" (link_native source target)
     | Some follow -> check "link" (link_follow_native follow source target))

let truncate path length =
  check_path "truncate" path;
  ignore (check "truncate" (truncate_native path length))

let chdir path =
  check_path "chdir" path;
  ignore (check "chdir" (chdir_native path))

let getcwd () = get "getcwd" (getcwd_native ())

let getenv = Sys.getenv

let putenv name contents = ignore (check "putenv" (putenv_native name contents))

let opendir path =
  check_path "opendir" path;
  get "opendir" ~argument:path (opendir_native path)

let readdir handle =
  match readdir_native handle with
  | Ok name -> name
  | Error 0 -> raise End_of_file
  | Error code -> raise_errno "readdir" code

let closedir handle = ignore (check "closedir" (closedir_native handle))

let select read write except timeout =
  let micros =
    if timeout < 0.0 then -1
    else int_of_float (Float.min timeout 1000.0 *. 1e6)
  in
  get "select" (select_native read write except micros)

let single_write_substring fd contents offset length =
  write fd (Bytes.unsafe_of_string contents) offset length

let not_found operation = function
  | Ok entry -> entry
  | Error 0 -> raise Not_found
  | Error code -> raise_errno operation code

let getpwnam name = not_found "getpwnam" (getpwnam_native name)
let getpwuid uid = not_found "getpwuid" (getpwuid_native uid)

external descr_of_in_channel : in_channel -> file_descr =
  "ocamlcc_channel_descriptor"

external descr_of_out_channel : out_channel -> file_descr =
  "ocamlcc_channel_descriptor"

external out_channel_of_descr : file_descr -> out_channel =
  "ocamlcc_open_descriptor_out"

external in_channel_of_descr : file_descr -> in_channel =
  "ocamlcc_open_descriptor_in"

module Process_channels = struct
  type t = Input of in_channel | Full of in_channel * out_channel * in_channel

  let mutex = Mutex.create ()
  let children = ref []

  let same left right =
    match left, right with
    | Input a, Input b -> a == b
    | Full (a, b, c), Full (x, y, z) -> a == x && b == y && c == z
    | _ -> false

  let register channels pid =
    Mutex.protect mutex (fun () -> children := (channels, pid) :: !children)

  let take operation channels =
    Mutex.protect mutex (fun () ->
      let matches, remaining =
        List.partition (fun (entry, _) -> same entry channels) !children
      in
      match matches with
      | [_, pid] -> children := remaining; pid
      | _ -> raise (Unix_error (EBADF, operation, "")))

  let rec wait pid =
    match waitpid [] pid with
    | _, status -> status
    | exception Unix_error (EINTR, _, _) -> wait pid

  type setup = {
    mutable descriptors : file_descr list;
    mutable close_channels : (unit -> unit) list;
  }

  let with_setup f =
    let setup = { descriptors = []; close_channels = [] } in
    Fun.protect
      ~finally:(fun () ->
        List.iter (fun fd -> ignore (Native.close fd)) setup.descriptors;
        List.iter (fun close_channel -> close_channel ()) setup.close_channels)
      (fun () -> f setup)

  let new_pipe setup =
    let reader, writer = pipe ~cloexec:true () in
    setup.descriptors <- reader :: writer :: setup.descriptors;
    reader, writer

  let adopt_channel setup create close fd =
    let channel = create fd in
    setup.descriptors <- List.filter ((<>) fd) setup.descriptors;
    setup.close_channels <- (fun () -> close channel) :: setup.close_channels;
    channel

  let input setup = adopt_channel setup in_channel_of_descr close_in_noerr
  let output setup = adopt_channel setup out_channel_of_descr close_out_noerr

  let started setup channels pid =
    register channels pid;
    setup.close_channels <- []
end

let open_process_args_in program argv =
  let open Process_channels in
  with_setup (fun setup ->
    let reader, writer = new_pipe setup in
    let channel = input setup reader in
    let pid = create_process program argv stdin writer stderr in
    started setup (Input channel) pid;
    channel)

let open_process_in command =
  open_process_args_in "/bin/sh" [| "sh"; "-c"; command |]

let open_process_args_full program argv environment =
  let open Process_channels in
  with_setup (fun setup ->
    let stdout_reader, stdout_writer = new_pipe setup in
    let stdin_reader, stdin_writer = new_pipe setup in
    let stderr_reader, stderr_writer = new_pipe setup in
    let stdout = input setup stdout_reader in
    let stdin = output setup stdin_writer in
    let stderr = input setup stderr_reader in
    let pid =
      create_process_env program argv environment stdin_reader stdout_writer stderr_writer
    in
    started setup (Full (stdout, stdin, stderr)) pid;
    stdout, stdin, stderr)

let close_process_in channel =
  let open Process_channels in
  let pid = take "close_process_in" (Input channel) in
  close_in_noerr channel;
  wait pid

let close_process_full (stdout, stdin, stderr) =
  let open Process_channels in
  let pid = take "close_process_full" (Full (stdout, stdin, stderr)) in
  close_out_noerr stdin;
  close_in_noerr stdout;
  close_in_noerr stderr;
  wait pid

(* ---- Terminal attributes ---- *)

type setattr_when = TCSANOW | TCSADRAIN | TCSAFLUSH

type terminal_io = {
  mutable c_ignbrk : bool;
  mutable c_brkint : bool;
  mutable c_ignpar : bool;
  mutable c_parmrk : bool;
  mutable c_inpck : bool;
  mutable c_istrip : bool;
  mutable c_inlcr : bool;
  mutable c_igncr : bool;
  mutable c_icrnl : bool;
  mutable c_ixon : bool;
  mutable c_ixoff : bool;
  mutable c_opost : bool;
  mutable c_obaud : int;
  mutable c_ibaud : int;
  mutable c_csize : int;
  mutable c_cstopb : int;
  mutable c_cread : bool;
  mutable c_parenb : bool;
  mutable c_parodd : bool;
  mutable c_hupcl : bool;
  mutable c_clocal : bool;
  mutable c_isig : bool;
  mutable c_icanon : bool;
  mutable c_noflsh : bool;
  mutable c_echo : bool;
  mutable c_echoe : bool;
  mutable c_echok : bool;
  mutable c_echonl : bool;
  mutable c_vintr : char;
  mutable c_vquit : char;
  mutable c_verase : char;
  mutable c_vkill : char;
  mutable c_veof : char;
  mutable c_veol : char;
  mutable c_vmin : int;
  mutable c_vtime : int;
  mutable c_vstart : char;
  mutable c_vstop : char;
}

external tcgetattr_native :
  file_descr -> (terminal_io, int) result = "arc_unix_tcgetattr"

external tcsetattr_native :
  file_descr -> int -> terminal_io -> (unit, int) result = "arc_unix_tcsetattr"

let tcgetattr fd = get "tcgetattr" (tcgetattr_native fd)

let tcsetattr fd when_ termios =
  let code =
    match when_ with
    | TCSANOW -> 0
    | TCSADRAIN -> 1
    | TCSAFLUSH -> 2
  in
  get "tcsetattr" (tcsetattr_native fd code termios)

external tcflush_native : file_descr -> int -> (unit, int) result = "arc_unix_tcflush"

type flush_queue = TCIFLUSH | TCOFLUSH | TCIOFLUSH

let tcflush fd queue =
  let code =
    match queue with
    | TCIFLUSH -> 0
    | TCOFLUSH -> 1
    | TCIOFLUSH -> 2
  in
  get "tcflush" (tcflush_native fd code)
