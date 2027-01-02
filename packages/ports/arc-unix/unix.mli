(** POSIX file, socket, process and clock operations for ARC. *)

module File_descr : sig
  type t
  val to_int : t -> int
  (** Borrow the descriptor number. Ownership remains with the caller. *)

  val adopt : int -> t
  (** Take ownership of an open native descriptor without duplicating it. *)
end

type file_descr = File_descr.t

type error =
  | EACCES | EAGAIN | EBADF | EBUSY | ECHILD | EINTR | EEXIST | EINVAL | EIO | EMFILE
  | ENFILE | ENOENT | ENOMEM | ENOSYS | EPERM | EPIPE | ESPIPE | ESRCH | ETIMEDOUT
  | EADDRINUSE | EADDRNOTAVAIL | EAFNOSUPPORT | EALREADY | ECONNREFUSED
  | ECONNRESET | EINPROGRESS | EISCONN | ENAMETOOLONG | ENOTCONN | ENOTSOCK
  | EPROTONOSUPPORT
  | EDEADLK | EISDIR | ELOOP | ENOLCK | ENOSPC | ENOTDIR | ENOTEMPTY
  | EOVERFLOW | EROFS | EXDEV
  | EWOULDBLOCK | EUNKNOWNERR of int

exception Unix_error of error * string * string

module Error : sig
  type t = error
  val of_number : int -> t
  (** Translate a native errno value. *)
  val message : t -> string
end

val error_message : error -> string
val stdin : file_descr
val stdout : file_descr
val stderr : file_descr
val pipe : ?cloexec:bool -> unit -> file_descr * file_descr
val close : file_descr -> unit
(*@ u = close fd closes {fd} *)
val dup : ?cloexec:bool -> file_descr -> file_descr
val dup2 : ?cloexec:bool -> file_descr -> file_descr -> unit
val set_close_on_exec : file_descr -> unit
(*@ r = set_close_on_exec fd borrows {fd} *)
val clear_close_on_exec : file_descr -> unit
(*@ r = clear_close_on_exec fd borrows {fd} *)
val set_nonblock : file_descr -> unit
(*@ r = set_nonblock fd borrows {fd} *)
val clear_nonblock : file_descr -> unit
(*@ r = clear_nonblock fd borrows {fd} *)
val read : file_descr -> bytes -> int -> int -> int
(*@ n = read fd buffer pos len borrows {fd} *)
val write : file_descr -> bytes -> int -> int -> int
(*@ n = write fd buffer pos len borrows {fd} *)
val single_write : file_descr -> bytes -> int -> int -> int
(*@ n = single_write fd buffer pos len borrows {fd} *)
val gettimeofday : unit -> float
(*@ r = gettimeofday u
    needs {clock} *)
val time : unit -> float
(*@ r = time u needs {clock} *)
val gethostname : unit -> string
(*@ r = gethostname u needs {network} *)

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

val localtime : float -> tm
(*@ r = localtime t needs {clock} *)
val mktime : tm -> float * tm
(*@ r = mktime tm needs {clock} *)

module Open_flag : sig
  type t =
    | O_RDONLY | O_WRONLY | O_RDWR | O_NONBLOCK | O_APPEND | O_CREAT
    | O_TRUNC | O_EXCL | O_NOCTTY | O_CLOEXEC | O_KEEPEXEC | O_SHARE_DELETE
end

type open_flag = Open_flag.t =
  | O_RDONLY | O_WRONLY | O_RDWR | O_NONBLOCK | O_APPEND | O_CREAT
  | O_TRUNC | O_EXCL | O_NOCTTY | O_CLOEXEC | O_KEEPEXEC | O_SHARE_DELETE

val openfile : string -> Open_flag.t list -> int -> File_descr.t
(*@ fd = openfile path flags perm opens {fd} *)

module File_kind : sig
  type t = S_REG | S_DIR | S_CHR | S_BLK | S_LNK | S_FIFO | S_SOCK
end

module Stats : sig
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

module Access_permission : sig
  type t = R_OK | W_OK | X_OK | F_OK
end

type access_permission = Access_permission.t = R_OK | W_OK | X_OK | F_OK

val stat : string -> Stats.t
(*@ r = stat path needs {filesystem} *)
val lstat : string -> Stats.t
(*@ r = lstat path needs {filesystem} *)
val fstat : File_descr.t -> Stats.t
(*@ r = fstat fd borrows {fd} *)
val utimes : string -> float -> float -> unit
(*@ r = utimes path atime mtime needs {filesystem} *)
val umask : int -> int
val chmod : string -> int -> unit
(*@ r = chmod path perm needs {filesystem} *)
val fchmod : File_descr.t -> int -> unit
(*@ r = fchmod fd mode borrows {fd} *)
val mkdir : string -> int -> unit
(*@ r = mkdir path perm needs {filesystem} *)
val rmdir : string -> unit
(*@ r = rmdir path needs {filesystem} *)
val unlink : string -> unit
(*@ r = unlink path needs {filesystem} *)
val rename : string -> string -> unit
(*@ r = rename src dst needs {filesystem} *)
val access : string -> Access_permission.t list -> unit
(*@ r = access path perms needs {filesystem} *)
val realpath : string -> string
(*@ r = realpath path needs {filesystem} *)
val getuid : unit -> int

module Seek_command : sig
  type t = SEEK_SET | SEEK_CUR | SEEK_END
end

type seek_command = Seek_command.t = SEEK_SET | SEEK_CUR | SEEK_END

module Lock_command : sig
  type t = F_ULOCK | F_LOCK | F_TLOCK | F_TEST | F_RLOCK | F_TRLOCK
end

type lock_command = Lock_command.t = F_ULOCK | F_LOCK | F_TLOCK | F_TEST | F_RLOCK | F_TRLOCK

val lseek : File_descr.t -> int -> Seek_command.t -> int
(*@ r = lseek fd offset origin borrows {fd} *)
val ftruncate : File_descr.t -> int -> unit
(*@ r = ftruncate fd size borrows {fd} *)
val fsync : File_descr.t -> unit
(*@ r = fsync fd borrows {fd} *)
val lockf : File_descr.t -> Lock_command.t -> int -> unit
(*@ r = lockf fd command len borrows {fd} *)
(** Lock relative to the current file offset. A zero length extends through
    future end-of-file. [F_LOCK] and [F_RLOCK] block the calling OS thread. *)

module Socket_domain : sig
  type t = PF_UNIX | PF_INET
end

module Socket_type : sig
  type t = SOCK_STREAM | SOCK_DGRAM
end

module Inet_addr : sig
  type t
  val any : t
  val loopback : t
  val of_string : string -> t
  val to_string : t -> string
end

module Sockaddr : sig
  type t = ADDR_UNIX of string | ADDR_INET of Inet_addr.t * int
end

module Shutdown_command : sig
  type t = SHUTDOWN_RECEIVE | SHUTDOWN_SEND | SHUTDOWN_ALL
end

module Socket_bool_option : sig
  type t = SO_REUSEADDR | TCP_NODELAY
end

module Socket_int_option : sig
  type t = SO_SNDBUF | SO_RCVBUF
end

module Socket_float_option : sig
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

val inet_addr_any : inet_addr
val inet_addr_loopback : inet_addr
val inet_addr_of_string : string -> inet_addr
val string_of_inet_addr : inet_addr -> string
val socket : ?cloexec:bool -> Socket_domain.t -> Socket_type.t -> int -> File_descr.t
(*@ fd = socket cloexec domain kind protocol opens {fd} *)
val socketpair :
  ?cloexec:bool -> Socket_domain.t -> Socket_type.t -> int -> File_descr.t * File_descr.t
(*@ r = socketpair cloexec domain kind protocol needs {network} *)
val bind : File_descr.t -> Sockaddr.t -> unit
(*@ r = bind fd address borrows {fd} *)
val connect : File_descr.t -> Sockaddr.t -> unit
(*@ r = connect fd address borrows {fd} *)
val listen : File_descr.t -> int -> unit
(*@ r = listen fd backlog borrows {fd} *)
val accept : ?cloexec:bool -> File_descr.t -> File_descr.t * Sockaddr.t
(*@ r = accept cloexec fd needs {network} *)
val getsockname : File_descr.t -> Sockaddr.t
(*@ r = getsockname fd borrows {fd} *)
val getpeername : File_descr.t -> Sockaddr.t
(*@ r = getpeername fd borrows {fd} *)
val shutdown : File_descr.t -> Shutdown_command.t -> unit
(*@ r = shutdown fd command borrows {fd} *)
val setsockopt : File_descr.t -> Socket_bool_option.t -> bool -> unit
(*@ r = setsockopt fd opt enabled borrows {fd} *)
val setsockopt_int : File_descr.t -> Socket_int_option.t -> int -> unit
(*@ r = setsockopt_int fd opt value borrows {fd} *)
val setsockopt_float : File_descr.t -> Socket_float_option.t -> float -> unit
(*@ r = setsockopt_float fd opt seconds borrows {fd} *)

module Wait_flag : sig
  type t = WNOHANG | WUNTRACED
end

module Process_status : sig
  type t = WEXITED of int | WSIGNALED of int | WSTOPPED of int
end

type wait_flag = Wait_flag.t = WNOHANG | WUNTRACED
type process_status = Process_status.t =
  | WEXITED of int | WSIGNALED of int | WSTOPPED of int

val getpid : unit -> int
val environment : unit -> string array
val create_process :
  string -> string array -> File_descr.t -> File_descr.t -> File_descr.t -> int
(** Start a program with the given argv and standard descriptors, inheriting
    the current environment. Searches PATH for a name without a slash. *)

val create_process_env :
  string -> string array -> string array ->
  File_descr.t -> File_descr.t -> File_descr.t -> int
(** Like [create_process], using the given environment in the child. *)

val open_process_in : string -> in_channel
(** Run the command through [/bin/sh -c] and read its standard output.
    Use [close_process_in] to close the channel and reap the process. *)

val open_process_args_in : string -> string array -> in_channel
val close_process_in : in_channel -> process_status

val open_process_args_full :
  string -> string array -> string array -> in_channel * out_channel * in_channel
val close_process_full : in_channel * out_channel * in_channel -> process_status

val fork : unit -> int
val _exit : int -> 'a
(** Fork from a single OS thread. Returns zero in the child. *)

val setsid : unit -> int
val execv : string -> string array -> 'a
(** Replace the current process with the program at the given path. *)

val kill : int -> int -> unit
(** Send a signal given as a [Sys.sig*] constant or native signal number. *)

val signal_number : int -> int
(** Convert a [Sys.sig*] constant to a native signal number. Nonnegative
    values in the native integer range pass through. Other values raise
    [Invalid_argument]. *)

val waitpid : Wait_flag.t list -> int -> int * Process_status.t
(** With [WNOHANG], [(0, WEXITED 0)] means no child status is ready. *)

module Signal_events : sig
  module Event : sig
    type t = Interrupt | Terminate | Child_exit
  end

  type t

  val with_events : (t -> 'a) -> 'a
  (** Route SIGINT, SIGTERM and SIGCHLD to a readable descriptor within
      the callback and restore the previous signal actions on exit.
      Use from a single OS thread with one active scope per process.
      Supported on macOS and Linux. Raises [Unix_error (EBUSY, _, _)] for
      a nested scope and [Unix_error (ENOSYS, _, _)] on other platforms. *)

  val descriptor : t -> File_descr.t
  (** Borrow the active scope's descriptor for [Fiber.fd_wait]. *)

  val next : t -> Event.t option
  (** Read one pending event without blocking. Signals can coalesce.
      On [Child_exit], drain [waitpid [WNOHANG] (-1)] until no child is ready. *)
end

(** {1 Paths and symbolic links} *)

type file_perm = int
(** Permissions of a file. *)

val symlink : ?to_dir:bool -> string -> string -> unit
(*@ r = symlink to_dir target link needs {filesystem} *)
(** [symlink ~to_dir target link] creates [link] as a symbolic link to
    [target]. On POSIX [~to_dir] is ignored. *)

val has_symlink : unit -> bool
(** Whether the platform supports symbolic links. Always [true] on
    POSIX systems. *)

val readlink : string -> string
(*@ r = readlink path needs {filesystem} *)
(** [readlink path] is the path stored in the symbolic link [path]. *)

val link : ?follow:bool -> string -> string -> unit
(*@ r = link follow source target needs {filesystem} *)
(** [link ?follow source target] creates a hard link named [target] to
    [source]. With [~follow:true] a [source] symbolic link is followed;
    with [~follow:false] the link refers to the symbolic link itself.
    Without [follow] the platform default is used. *)

val truncate : string -> int -> unit
(*@ r = truncate path length needs {filesystem} *)
(** [truncate path length] truncates the file [path] to [length] bytes. *)

val chdir : string -> unit
(*@ r = chdir path needs {filesystem} *)
(** Change the current working directory. *)

val getcwd : unit -> string
(*@ r = getcwd u needs {filesystem} *)
(** Return the current working directory. *)

val getenv : string -> string
(** [getenv name] is the value of the environment variable [name].
    @raise Not_found if the variable is unbound. *)

val putenv : string -> string -> unit
(** [putenv name contents] sets the environment variable [name]. *)

(** {1 Directory entries} *)

type dir_handle
(** Handle on an open directory. *)

val opendir : string -> dir_handle
(*@ r = opendir path needs {filesystem} *)
(** [opendir path] opens the directory [path] for reading. *)

val readdir : dir_handle -> string
(*@ r = readdir handle needs {filesystem} *)
(** [readdir handle] is the next entry in [handle].
    @raise End_of_file when the end of the directory has been
    reached. *)

val rewinddir : dir_handle -> unit
(*@ r = rewinddir handle needs {filesystem} *)
(** Reposition the descriptor to the beginning of the directory. *)

val closedir : dir_handle -> unit
(*@ r = closedir handle needs {filesystem} *)
(** Close a directory descriptor. *)

(** {1 Polling} *)

val select :
  file_descr list -> file_descr list -> file_descr list -> float ->
  file_descr list * file_descr list * file_descr list
(** [select read write except timeout] waits until one of the given
    descriptors is ready or [timeout] seconds have passed. A negative
    [timeout] waits without a limit. The result holds the ready subsets
    of [read], [write] and [except]. *)

val single_write_substring : file_descr -> string -> int -> int -> int
(*@ n = single_write_substring fd contents offset length borrows {fd} *)
(** [single_write_substring fd contents offset length] writes at most
    [length] bytes of [contents] starting at [offset] in a single
    write. Returns the number of bytes written. *)

val isatty : file_descr -> bool
(*@ r = isatty fd borrows {fd} *)
(** Whether the descriptor refers to a terminal. *)

(** {1 User database} *)

type passwd_entry = {
    pw_name : string;
    pw_passwd : string;
    pw_uid : int;
    pw_gid : int;
    pw_gecos : string;
    pw_dir : string;
    pw_shell : string;
  }
(** Entry in the user database. *)

val getpwnam : string -> passwd_entry
(** [getpwnam name] is the entry for user [name].
    @raise Not_found if no such entry exists. *)

val getpwuid : int -> passwd_entry
(** [getpwuid uid] is the entry for user id [uid].
    @raise Not_found if no such entry exists. *)

(** {1 Channels} *)

val descr_of_in_channel : in_channel -> file_descr
(** The descriptor backing the input channel. *)

val descr_of_out_channel : out_channel -> file_descr
(** The descriptor backing the output channel. *)

val out_channel_of_descr : file_descr -> out_channel
(** [out_channel_of_descr fd] buffers writes to [fd] in a fresh output
    channel. The channel takes ownership of [fd]. *)

val in_channel_of_descr : file_descr -> in_channel
(** [in_channel_of_descr fd] buffers reads from [fd] in a fresh input
    channel. The channel takes ownership of [fd]. *)

(** {1 Terminal attributes} *)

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

val tcgetattr : file_descr -> terminal_io
(*@ r = tcgetattr fd borrows {fd} *)

val tcsetattr : file_descr -> setattr_when -> terminal_io -> unit
(*@ r = tcsetattr fd when_ termios borrows {fd} *)

type flush_queue = TCIFLUSH | TCOFLUSH | TCIOFLUSH

val tcflush : file_descr -> flush_queue -> unit
(*@ r = tcflush fd queue borrows {fd} *)
