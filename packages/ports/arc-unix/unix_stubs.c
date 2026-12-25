#define _GNU_SOURCE
#include "arc.h"

#include <arpa/inet.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <limits.h>
#include <math.h>
#include <netinet/tcp.h>
#include <pwd.h>
#include <setjmp.h>
#include <signal.h>
#include <spawn.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <termios.h>
#include <time.h>
#include <sys/stat.h>
#include <sys/time.h>
#include <sys/un.h>
#include <sys/wait.h>
#include <unistd.h>

#ifdef __APPLE__
#include <crt_externs.h>
#include <sys/event.h>
#elif defined(__linux__)
#include <sys/eventfd.h>
#endif

typedef int64_t value;

static value integer(int64_t n) { return (value)(((uint64_t)n << 1) | 1); }
static int number(value v) { return (int)(v >> 1); }

/* Open, read and write all return a nonnegative result or -errno. */
static value io_result(int64_t result, int error)
{
    return integer(result < 0 ? -error : result);
}

static value boxed(unsigned tag, value field)
{
    value *box = arc_alloc(tag, 1, sizeof *box);
    *box = field;
    return (value)(uintptr_t)box;
}

static value pair(unsigned tag, value first, value second)
{
    value *fields = arc_alloc(tag, 2, 2 * sizeof *fields);
    fields[0] = first;
    fields[1] = second;
    return (value)(uintptr_t)fields;
}

static value tuple(value first, value second)
{
    return pair(0, first, second);
}

static value copy_string(const void *source, size_t length)
{
    char *buffer = arc_alloc_bytes(length);
    memcpy(buffer, source, length);
    return (value)(uintptr_t)buffer;
}

static value text(const char *str) { return copy_string(str, strlen(str)); }

typedef value (*arc_unix_leaf3_fn)(value, value, value);

/* The exception constructor is installed by Unix's module initializer. */
static value leaf_error_factory;
static _Thread_local struct {
    jmp_buf *target;
    char *operation;
    int error;
} leaf_error;

value arc_unix_register_leaf_error(value factory)
{
    value previous = leaf_error_factory;
    arc_retain_val(factory);
    leaf_error_factory = factory;
    if (previous != 0)
        arc_release_val(previous);
    return integer(0);
}

_Noreturn void arc_unix_leaf_uerror(const char *operation, value argument)
{
    int error = errno;
    if (leaf_error.target == NULL || argument != 0)
        abort();
    leaf_error.operation = strdup(operation);
    leaf_error.error = leaf_error.operation != NULL ? error : ENOMEM;
    longjmp(*leaf_error.target, 1);
}

value arc_unix_call_leaf3(arc_unix_leaf3_fn leaf, value a, value b, value c)
{
    jmp_buf target;
    jmp_buf *previous = leaf_error.target;
    leaf_error.target = &target;
    if (setjmp(target) == 0) {
        value result = leaf(a, b, c);
        leaf_error.target = previous;
        return result;
    }

    int error = leaf_error.error;
    char *operation = leaf_error.operation;
    leaf_error.operation = NULL;
    leaf_error.target = previous;
    if (leaf_error_factory == 0)
        abort();
    value name = text(operation != NULL ? operation : "uerror");
    free(operation);
    if (ocamlcc_get_exn() == 0) {
        value exception = ocamlcc_apply2(leaf_error_factory, integer(error), name);
        if (ocamlcc_get_exn() == 0)
            ocamlcc_set_exn(exception);
        else
            arc_release_val(exception);
    } else {
        arc_release_val(name);
    }
    return integer(0);
}

value arc_unix_errno(value name)
{
    const char *symbol = (const char *)(uintptr_t)name;
#define CHECK(code) if (!strcmp(symbol, #code)) return integer(code)
    CHECK(EACCES); CHECK(EAGAIN); CHECK(EBADF); CHECK(EBUSY); CHECK(ECHILD); CHECK(EINTR);
    CHECK(EEXIST); CHECK(EINVAL); CHECK(EIO); CHECK(EMFILE); CHECK(ENFILE); CHECK(ENOENT);
    CHECK(ENOMEM); CHECK(ENOSYS); CHECK(EPERM); CHECK(EPIPE); CHECK(ESPIPE); CHECK(ESRCH);
    CHECK(ETIMEDOUT); CHECK(EWOULDBLOCK);
    CHECK(EADDRINUSE); CHECK(EADDRNOTAVAIL); CHECK(EAFNOSUPPORT); CHECK(EALREADY);
    CHECK(ECONNREFUSED); CHECK(ECONNRESET); CHECK(EINPROGRESS); CHECK(EISCONN);
    CHECK(ENAMETOOLONG); CHECK(ENOTCONN); CHECK(ENOTSOCK); CHECK(EPROTONOSUPPORT);
    CHECK(EDEADLK); CHECK(EISDIR); CHECK(ELOOP); CHECK(ENOLCK); CHECK(ENOSPC);
    CHECK(ENOTDIR); CHECK(ENOTEMPTY);
    CHECK(EOVERFLOW); CHECK(EROFS); CHECK(EXDEV);
#undef CHECK
    return integer(-1);
}

value arc_unix_error_message(value error)
{
    char buffer[256];
#if defined(__GLIBC__)
    const char *message = strerror_r(number(error), buffer, sizeof buffer);
#else
    const char *message = strerror_r(number(error), buffer, sizeof buffer) == 0
        ? buffer : "Unknown system error";
#endif
    return text(message);
}

static int set_cloexec(int fd, int enabled)
{
    int flags = fcntl(fd, F_GETFD);
    if (flags < 0)
        return -1;
    return fcntl(fd, F_SETFD, enabled ? flags | FD_CLOEXEC : flags & ~FD_CLOEXEC);
}

value arc_unix_check_fd(value fd)
{
    int64_t raw = fd >> 1;
    if (raw < 0 || raw > INT_MAX)
        return integer(-EBADF);
    return integer(fcntl((int)raw, F_GETFD) < 0 ? -errno : raw);
}

value arc_unix_openfile(value path, value flags, value permissions)
{
    /* Order matches Unix.Open_flag.encode. */
    const int native_flags[] = {
        O_WRONLY, O_RDWR, O_NONBLOCK, O_APPEND, O_CREAT, O_TRUNC, O_EXCL,
        O_NOCTTY, O_CLOEXEC
    };
    unsigned mask = (unsigned)number(flags);
    if ((mask & 3u) == 3u)
        return integer(-EINVAL);
    if (mask & 512u)
        mask &= ~256u;
    int native = O_RDONLY;
    for (size_t i = 0; i < sizeof native_flags / sizeof *native_flags; i++)
        if (mask & (1u << i))
            native |= native_flags[i];
    int fd = open((const char *)(uintptr_t)path, native, (mode_t)number(permissions));
    return io_result(fd, errno);
}

static int stat_kind(mode_t mode)
{
    /* Match the constructors in Unix.File_kind. */
    switch (mode & S_IFMT) {
    case S_IFREG: return 0;
    case S_IFDIR: return 1;
    case S_IFCHR: return 2;
    case S_IFBLK: return 3;
    case S_IFLNK: return 4;
    case S_IFIFO: return 5;
    case S_IFSOCK: return 6;
    default: return -1;
    }
}

static int ocaml_int_fits(int64_t n)
{
    return n >= -(INT64_C(1) << 62) && n <= (INT64_MAX >> 1);
}

static value timestamp(struct timespec time)
{
    return ocamlcc_alloc_float((double)time.tv_sec + (double)time.tv_nsec / 1e9);
}

static value stat_result(const struct stat *info)
{
    int kind = stat_kind(info->st_mode);
    if (kind < 0)
        return boxed(1, integer(EINVAL));
    if (!ocaml_int_fits(info->st_size))
        return boxed(1, integer(EOVERFLOW));

#ifdef __APPLE__
    value access_time = timestamp(info->st_atimespec);
    value modify_time = timestamp(info->st_mtimespec);
    value change_time = timestamp(info->st_ctimespec);
#else
    value access_time = timestamp(info->st_atim);
    value modify_time = timestamp(info->st_mtim);
    value change_time = timestamp(info->st_ctim);
#endif
    /* Record layout of Unix.Stats.t. */
    value fields[] = {
        integer((int64_t)info->st_dev), integer((int64_t)info->st_ino), integer(kind),
        integer(info->st_mode & 07777), integer(info->st_nlink),
        integer(info->st_uid), integer(info->st_gid), integer((int64_t)info->st_rdev),
        integer(info->st_size), access_time, modify_time, change_time
    };
    value *record = arc_alloc(0, sizeof fields / sizeof *fields, sizeof fields);
    memcpy(record, fields, sizeof fields);
    return boxed(0, (value)(uintptr_t)record);
}

value arc_unix_stat(value path, value follow)
{
    struct stat info;
    const char *name = (const char *)(uintptr_t)path;
    int result = number(follow) ? stat(name, &info) : lstat(name, &info);
    return result < 0 ? boxed(1, integer(errno)) : stat_result(&info);
}

static int file_time(double timestamp, struct timeval *time)
{
    double seconds;
    double fraction = modf(timestamp, &seconds);
    if (!(seconds >= -0x1p63 && seconds < 0x1p63))
        return -1;
    int64_t whole = (int64_t)seconds;
    suseconds_t micros = (suseconds_t)(fraction * 1000000.0);
    if (micros < 0) {
        whole--;
        micros += 1000000;
    }
    time->tv_sec = (time_t)whole;
    time->tv_usec = micros;
    return (int64_t)time->tv_sec == whole ? 0 : -1;
}

value arc_unix_utimes(value path, value atime, value mtime)
{
    double access = *(const double *)(uintptr_t)atime;
    double modify = *(const double *)(uintptr_t)mtime;
    const char *name = (const char *)(uintptr_t)path;
    if (access == 0.0 && modify == 0.0)
        return integer(utimes(name, NULL) < 0 ? -errno : 0);

    struct timeval times[2];
    if (file_time(access, &times[0]) < 0 || file_time(modify, &times[1]) < 0)
        return integer(-EOVERFLOW);
    return integer(utimes(name, times) < 0 ? -errno : 0);
}

value arc_unix_fstat(value fd)
{
    struct stat info;
    return fstat(number(fd), &info) < 0 ? boxed(1, integer(errno)) : stat_result(&info);
}

value arc_unix_umask(value permissions)
{
    return integer(umask((mode_t)number(permissions)));
}

value arc_unix_chmod(value path, value permissions)
{
    int result = chmod((const char *)(uintptr_t)path, (mode_t)number(permissions));
    return integer(result < 0 ? -errno : 0);
}

value arc_unix_fchmod(value fd, value permissions)
{
    return integer(fchmod(number(fd), (mode_t)number(permissions)) < 0 ? -errno : 0);
}

value arc_unix_mkdir(value path, value permissions)
{
    int result = mkdir((const char *)(uintptr_t)path, (mode_t)number(permissions));
    return integer(result < 0 ? -errno : 0);
}

value arc_unix_rmdir(value path)
{
    return integer(rmdir((const char *)(uintptr_t)path) < 0 ? -errno : 0);
}

value arc_unix_unlink(value path)
{
    return integer(unlink((const char *)(uintptr_t)path) < 0 ? -errno : 0);
}

value arc_unix_rename(value source, value destination)
{
    int result = rename((const char *)(uintptr_t)source, (const char *)(uintptr_t)destination);
    return integer(result < 0 ? -errno : 0);
}

value arc_unix_access(value path, value permission)
{
    /* Bits are defined by Unix.Access_permission.encode. */
    unsigned mask = (unsigned)number(permission);
    int mode = ((mask & 1u) ? R_OK : 0) | ((mask & 2u) ? W_OK : 0) | ((mask & 4u) ? X_OK : 0);
    return integer(access((const char *)(uintptr_t)path, mode) < 0 ? -errno : 0);
}

value arc_unix_realpath(value path)
{
    char *resolved = realpath((const char *)(uintptr_t)path, NULL);
    if (resolved == NULL)
        return boxed(1, integer(errno));
    value result = text(resolved);
    free(resolved);
    return boxed(0, result);
}

value arc_unix_getuid(value unit)
{
    (void)unit;
    return integer(getuid());
}

value arc_unix_lseek(value descriptor, value offset, value origin)
{
    const int origins[] = {SEEK_SET, SEEK_CUR, SEEK_END};
    off_t position = lseek(number(descriptor), (off_t)(offset >> 1), origins[number(origin)]);
    if (position == (off_t)-1)
        return boxed(1, integer(errno));
    if (!ocaml_int_fits(position))
        return boxed(1, integer(EOVERFLOW));
    return boxed(0, integer(position));
}

value arc_unix_ftruncate(value descriptor, value length)
{
    return integer(ftruncate(number(descriptor), (off_t)(length >> 1)) < 0 ? -errno : 0);
}

value arc_unix_fsync(value descriptor)
{
    return integer(fsync(number(descriptor)) < 0 ? -errno : 0);
}

value arc_unix_lockf(value descriptor, value command, value length)
{
    /* Match the constructors in Unix.Lock_command. */
    const struct {
        short type;
        int action;
    } modes[] = {
        {F_UNLCK, F_SETLK}, {F_WRLCK, F_SETLKW}, {F_WRLCK, F_SETLK},
        {F_WRLCK, F_GETLK}, {F_RDLCK, F_SETLKW}, {F_RDLCK, F_SETLK}
    };
    int option = number(command);
    int action = modes[option].action;
    struct flock region = {
        .l_type = modes[option].type,
        .l_whence = SEEK_CUR,
        .l_len = (off_t)(length >> 1)
    };
    if (fcntl(number(descriptor), action, &region) < 0)
        return integer(-errno);
    if (action == F_GETLK && region.l_type != F_UNLCK)
        return integer(-EACCES);
    return integer(0);
}

value arc_unix_dup(value descriptor, value cloexec)
{
    int fd = number(descriptor);
    int copy = number(cloexec) ? fcntl(fd, F_DUPFD_CLOEXEC, 0) : dup(fd);
    return integer(copy < 0 ? -errno : copy);
}

value arc_unix_dup2(value source, value target, value cloexec)
{
    int from = number(source);
    int to = number(target);
    int close_on_exec = number(cloexec);
#if defined(__linux__)
    if (close_on_exec && from != to)
        return integer(dup3(from, to, O_CLOEXEC) < 0 ? -errno : 0);
#endif
    if (dup2(from, to) < 0)
        return integer(-errno);
    if (close_on_exec && set_cloexec(to, 1) < 0)
        return integer(-errno);
    return integer(0);
}

value arc_unix_set_cloexec(value descriptor, value cloexec)
{
    return integer(set_cloexec(number(descriptor), number(cloexec)) < 0 ? -errno : 0);
}

value arc_unix_inet_parse(value input)
{
    struct in_addr ip;
    if (inet_pton(AF_INET, (const char *)(uintptr_t)input, &ip) != 1)
        return integer(0);
    return boxed(0, copy_string(&ip, sizeof ip));
}

/* Match the constructors in Unix.Socket_domain and Unix.Socket_type. */
static int socket_domain(value domain) { return number(domain) == 0 ? AF_UNIX : AF_INET; }
static int socket_type(value kind) { return number(kind) == 0 ? SOCK_STREAM : SOCK_DGRAM; }

static int socket_with_cloexec(int fd, int cloexec)
{
#ifndef __linux__
    if (fd >= 0 && cloexec && set_cloexec(fd, 1) < 0) {
        int error = errno;
        close(fd);
        errno = error;
        return -1;
    }
#else
    (void)cloexec;
#endif
    return fd;
}

value arc_unix_socket(value domain, value kind, value protocol, value cloexec)
{
    if ((int64_t)number(protocol) != (protocol >> 1))
        return integer(-EINVAL);
    int flags = socket_type(kind);
#ifdef __linux__
    if (number(cloexec))
        flags |= SOCK_CLOEXEC;
#endif
    int fd = socket(socket_domain(domain), flags, number(protocol));
    fd = socket_with_cloexec(fd, number(cloexec));
    return integer(fd < 0 ? -errno : fd);
}

value arc_unix_socketpair(value domain, value kind, value protocol, value cloexec)
{
    if ((int64_t)number(protocol) != (protocol >> 1))
        return boxed(1, integer(EINVAL));
    int flags = socket_type(kind);
    int fds[2];
#ifdef __linux__
    if (number(cloexec))
        flags |= SOCK_CLOEXEC;
#endif
    if (socketpair(socket_domain(domain), flags, number(protocol), fds) < 0)
        return boxed(1, integer(errno));
#ifndef __linux__
    if (number(cloexec) && (set_cloexec(fds[0], 1) < 0 || set_cloexec(fds[1], 1) < 0)) {
        int error = errno;
        close(fds[0]);
        close(fds[1]);
        return boxed(1, integer(error));
    }
#endif
    return boxed(0, tuple(integer(fds[0]), integer(fds[1])));
}

union socket_address {
    struct sockaddr_storage storage;
    struct sockaddr generic;
    struct sockaddr_un local;
    struct sockaddr_in ipv4;
};

static int encode_address(union socket_address *address, socklen_t *length,
                          const char *bytes, size_t count, int port)
{
    if (port >= 0) {
        address->ipv4.sin_family = AF_INET;
        address->ipv4.sin_port = htons((uint16_t)port);
        memcpy(&address->ipv4.sin_addr, bytes, sizeof address->ipv4.sin_addr);
        *length = sizeof address->ipv4;
#ifdef __APPLE__
        address->ipv4.sin_len = *length;
#endif
        return 0;
    }

    int abstract = 0;
#ifdef __linux__
    abstract = count > 0 && bytes[0] == '\0';
#endif
    size_t used = count + (abstract ? 0 : 1);
    if (used > sizeof address->local.sun_path)
        return ENAMETOOLONG;
    if (!abstract && memchr(bytes, '\0', count) != NULL)
        return EINVAL;
    address->local.sun_family = AF_UNIX;
    memcpy(address->local.sun_path, bytes, count);
    *length = (socklen_t)(offsetof(struct sockaddr_un, sun_path) + used);
#ifdef __APPLE__
    address->local.sun_len = *length;
#endif
    return 0;
}

static value decode_address(const union socket_address *address, socklen_t length)
{
    /* A peer without a local address may have an empty sockaddr. */
    if (length == 0)
        return boxed(0, text(""));
    if (address->generic.sa_family == AF_INET && length >= sizeof address->ipv4) {
        value ip = copy_string(&address->ipv4.sin_addr, sizeof address->ipv4.sin_addr);
        return pair(1, ip, integer(ntohs(address->ipv4.sin_port)));
    }
    if (address->generic.sa_family == AF_UNIX) {
        size_t head = offsetof(struct sockaddr_un, sun_path);
        size_t count = length > head ? length - head : 0;
        if (count > sizeof address->local.sun_path)
            count = sizeof address->local.sun_path;
        const char *path = address->local.sun_path;
#ifdef __linux__
        if (count > 0 && path[0] == '\0')
            return boxed(0, copy_string(path, count));
#endif
        const char *end = memchr(path, '\0', count);
        return boxed(0, copy_string(path, end ? (size_t)(end - path) : count));
    }
    return 0;
}

static value use_address(int connecting, value fd, value bytes, value size, value port)
{
    union socket_address address = {0};
    socklen_t length;
    int error = encode_address(&address, &length, (const char *)(uintptr_t)bytes,
                               (size_t)(size >> 1), number(port));
    if (error != 0)
        return integer(-error);
    int descriptor = number(fd);
    int status = connecting ? connect(descriptor, &address.generic, length) :
                              bind(descriptor, &address.generic, length);
    return integer(status < 0 ? -errno : 0);
}

value arc_unix_bind(value fd, value bytes, value size, value port)
{
    return use_address(0, fd, bytes, size, port);
}

value arc_unix_connect(value fd, value bytes, value size, value port)
{
    return use_address(1, fd, bytes, size, port);
}

value arc_unix_listen(value fd, value backlog)
{
    if ((int64_t)number(backlog) != (backlog >> 1))
        return integer(-EINVAL);
    return integer(listen(number(fd), number(backlog)) < 0 ? -errno : 0);
}

value arc_unix_accept(value descriptor, value cloexec)
{
    union socket_address address = {0};
    socklen_t length = sizeof address.storage;
#ifdef __linux__
    int client = accept4(number(descriptor), &address.generic, &length,
                         number(cloexec) ? SOCK_CLOEXEC : 0);
#else
    int client = accept(number(descriptor), &address.generic, &length);
    client = socket_with_cloexec(client, number(cloexec));
#endif
    if (client < 0)
        return boxed(1, integer(errno));
    value peer = decode_address(&address, length);
    if (peer == 0) {
        close(client);
        return boxed(1, integer(EAFNOSUPPORT));
    }
    return boxed(0, tuple(integer(client), peer));
}

value arc_unix_socket_name(value descriptor, value peer)
{
    union socket_address address = {0};
    socklen_t length = sizeof address.storage;
    int fd = number(descriptor);
    int result = number(peer) ? getpeername(fd, &address.generic, &length) :
                                getsockname(fd, &address.generic, &length);
    if (result < 0)
        return boxed(1, integer(errno));
    value name = decode_address(&address, length);
    return name == 0 ? boxed(1, integer(EAFNOSUPPORT)) : boxed(0, name);
}

value arc_unix_shutdown(value descriptor, value command)
{
    const int modes[] = {SHUT_RD, SHUT_WR, SHUT_RDWR};
    return integer(shutdown(number(descriptor), modes[number(command)]) < 0 ? -errno : 0);
}

static value set_socket_option(value fd, int option, const void *setting, socklen_t size)
{
    return integer(setsockopt(number(fd), SOL_SOCKET, option, setting, size) < 0 ? -errno : 0);
}

value arc_unix_setsockopt_bool(value fd, value option, value enabled)
{
    int setting = number(enabled);
    if (number(option) == 0)
        return set_socket_option(fd, SO_REUSEADDR, &setting, sizeof setting);
    return integer(setsockopt(number(fd), IPPROTO_TCP, TCP_NODELAY,
                              &setting, sizeof setting) < 0 ? -errno : 0);
}

value arc_unix_setsockopt_int(value fd, value option, value amount)
{
    int size = number(amount);
    if ((int64_t)size != (amount >> 1))
        return integer(-EINVAL);
    int name = number(option) == 0 ? SO_SNDBUF : SO_RCVBUF;
    return set_socket_option(fd, name, &size, sizeof size);
}

value arc_unix_setsockopt_timeout(value fd, value option, value seconds, value micros)
{
    struct timeval timeout = {.tv_sec = (time_t)(seconds >> 1), .tv_usec = number(micros)};
    int name = number(option) == 0 ? SO_RCVTIMEO : SO_SNDTIMEO;
    return set_socket_option(fd, name, &timeout, sizeof timeout);
}

value arc_unix_pipe(value cloexec)
{
    int fds[2];
#ifdef __linux__
    if (pipe2(fds, number(cloexec) ? O_CLOEXEC : 0) < 0)
        return boxed(1, integer(errno));
#else
    if (pipe(fds) < 0)
        return boxed(1, integer(errno));
    if (number(cloexec) && (set_cloexec(fds[0], 1) < 0 || set_cloexec(fds[1], 1) < 0)) {
        int error = errno;
        close(fds[0]);
        close(fds[1]);
        return boxed(1, integer(error));
    }
#endif
    return boxed(0, tuple(integer(fds[0]), integer(fds[1])));
}

value arc_unix_close(value fd)
{
    return integer(close(number(fd)) < 0 ? -errno : 0);
}

value arc_unix_set_nonblock(value fd, value enable)
{
    int descriptor = number(fd);
    int flags = fcntl(descriptor, F_GETFL);
    if (flags < 0)
        return integer(-errno);
    flags = number(enable) ? flags | O_NONBLOCK : flags & ~O_NONBLOCK;
    return integer(fcntl(descriptor, F_SETFL, flags) < 0 ? -errno : 0);
}

/* Unix.check_transfer has checked both indices. Keep the full OCaml width here,
 * since a buffer offset or byte count need not fit the descriptor's C int. */
static size_t transfer_size(value count) { return (size_t)(count >> 1); }

value arc_unix_read(value fd, value bytes, value pos, value len)
{
    char *buffer = (char *)(uintptr_t)bytes;
    ssize_t n = read(number(fd), buffer + transfer_size(pos), transfer_size(len));
    return io_result(n, errno);
}

value arc_unix_write(value fd, value bytes, value pos, value len)
{
    const char *buffer = (const char *)(uintptr_t)bytes;
    ssize_t n = write(number(fd), buffer + transfer_size(pos), transfer_size(len));
    return io_result(n, errno);
}

value arc_unix_gettimeofday(value unit)
{
    (void)unit;
    struct timeval now;
    if (gettimeofday(&now, NULL) < 0)
        return boxed(1, integer(errno));
    return boxed(0, ocamlcc_alloc_float((double)now.tv_sec + (double)now.tv_usec / 1e6));
}

value arc_unix_gethostname(value unit)
{
    (void)unit;
    char hostname[256];
    if (gethostname(hostname, sizeof hostname) < 0)
        return boxed(1, integer(errno));
    hostname[sizeof hostname - 1] = '\0';
    return boxed(0, text(hostname));
}

static value calendar_value(const struct tm *calendar)
{
    value *fields = arc_alloc(0, 9, 9 * sizeof *fields);
    fields[0] = integer(calendar->tm_sec);
    fields[1] = integer(calendar->tm_min);
    fields[2] = integer(calendar->tm_hour);
    fields[3] = integer(calendar->tm_mday);
    fields[4] = integer(calendar->tm_mon);
    fields[5] = integer(calendar->tm_year);
    fields[6] = integer(calendar->tm_wday);
    fields[7] = integer(calendar->tm_yday);
    fields[8] = integer(calendar->tm_isdst > 0);
    return (value)(uintptr_t)fields;
}

value arc_unix_localtime(value timestamp)
{
    double seconds = floor(*(const double *)(uintptr_t)timestamp);
    if (!(seconds >= -0x1p63 && seconds < 0x1p63))
        return boxed(1, integer(EOVERFLOW));
    int64_t integral = (int64_t)seconds;
    time_t clock = (time_t)integral;
    if ((int64_t)clock != integral)
        return boxed(1, integer(EOVERFLOW));

    struct tm calendar;
    errno = 0;
    if (localtime_r(&clock, &calendar) == NULL)
        return boxed(1, integer(errno != 0 ? errno : EOVERFLOW));
    return boxed(0, calendar_value(&calendar));
}

value arc_unix_mktime(value timestamp)
{
    const value *fields = (const value *)(uintptr_t)timestamp;
    for (size_t i = 0; i < 6; ++i) {
        int64_t field = fields[i] >> 1;
        if (field < INT_MIN || field > INT_MAX)
            return boxed(1, integer(EOVERFLOW));
    }
    struct tm calendar = {
        .tm_sec = number(fields[0]),
        .tm_min = number(fields[1]),
        .tm_hour = number(fields[2]),
        .tm_mday = number(fields[3]),
        .tm_mon = number(fields[4]),
        .tm_year = number(fields[5]),
        .tm_wday = -1,
        .tm_isdst = -1,
    };
    errno = 0;
    time_t seconds = mktime(&calendar);
    /* -1 is also a valid timestamp; only success fills in tm_wday. */
    if (seconds == (time_t)-1 && calendar.tm_wday == -1)
        return boxed(1, integer(errno != 0 ? errno : EOVERFLOW));
    return boxed(0, pair(0, ocamlcc_alloc_float((double)seconds), calendar_value(&calendar)));
}

/* Share the runtime's Sys.signal mapping, including platform aliases. */
extern value caml_sys_convert_signal_number(value);
extern value caml_sys_rev_convert_signal_number(value);

static int signal_to_native(int64_t signo)
{
    return (int)(caml_sys_convert_signal_number(integer(signo)) >> 1);
}

static int signal_from_native(int signo)
{
    return (int)(caml_sys_rev_convert_signal_number(integer(signo)) >> 1);
}

value arc_unix_signal_number(value signal)
{
    return integer(signal_to_native(signal >> 1));
}

value arc_unix_getpid(value unit)
{
    (void)unit;
    return integer(getpid());
}

value arc_unix_isatty(value descriptor)
{
    return integer(isatty(number(descriptor)) != 0);
}

static char **process_environment(void)
{
    static char *empty[] = {NULL};
#ifdef __APPLE__
    char **entries = *_NSGetEnviron();
#else
    extern char **environ;
    char **entries = environ;
#endif
    return entries != NULL ? entries : empty;
}

value arc_unix_environment(value unit)
{
    (void)unit;
    char **entries = process_environment();
    size_t count = 0;
    while (entries[count] != NULL)
        count++;
    if (count > (UINT32_MAX - sizeof(ArcHeader)) / sizeof(value))
        return boxed(1, integer(ENOMEM));
    value *array = arc_alloc(ARC_TAG_ARRAY, count == 0 ? 0 : 1,
                             (uint32_t)(count * sizeof *array));
    for (size_t i = 0; i < count; i++)
        array[i] = text(entries[i]);
    return boxed(0, (value)(uintptr_t)array);
}

/* The vector owns only its pointer array. The ARC strings are borrowed. */
static char **string_vector(value array)
{
    const value *members = (const value *)(uintptr_t)array;
    const ArcHeader *header = (const ArcHeader *)members - 1;
    size_t count = header->byte_size / sizeof *members;
    char **result = malloc((count + 1) * sizeof *result);
    if (result == NULL)
        return NULL;
    for (size_t i = 0; i < count; i++)
        result[i] = (char *)(uintptr_t)members[i];
    result[count] = NULL;
    return result;
}

static int spawn_with_stdio(pid_t *pid, const char *program, char *const argv[],
                            char *const env[], const value *stdio)
{
    posix_spawn_file_actions_t actions;
    int error = posix_spawn_file_actions_init(&actions);
    if (error != 0)
        return error;

    int from[3] = {number(stdio[0]), number(stdio[1]), number(stdio[2])};
    int saved[3] = {-1, -1, -1};
    for (int i = 0; i < 3; i++) {
        if (fcntl(from[i], F_GETFD) < 0) {
            error = errno;
            goto cleanup;
        }
    }
    /* Preserve any standard descriptor that is both a source and a target
       of a conflicting redirection before applying actions in order. */
    for (int source = 0; source < 3; source++) {
        if (from[source] == source ||
            (from[0] != source && from[1] != source && from[2] != source))
            continue;
        saved[source] = fcntl(source, F_DUPFD_CLOEXEC, 3);
        if (saved[source] < 0) {
            error = errno;
            goto cleanup;
        }
    }
    for (int target = 0; target < 3; target++) {
        int source = from[target];
        if (source >= 0 && source < 3 && saved[source] >= 0)
            source = saved[source];
        error = posix_spawn_file_actions_adddup2(&actions, source, target);
        if (error != 0)
            goto cleanup;
    }
    error = posix_spawnp(pid, program, &actions, NULL, argv, env);

cleanup:
    for (int i = 0; i < 3; i++)
        if (saved[i] >= 0)
            close(saved[i]);
    posix_spawn_file_actions_destroy(&actions);
    return error;
}

value arc_unix_spawn(value program, value argv, value environment, value stdio)
{
    char **arguments = string_vector(argv);
    if (arguments == NULL)
        return integer(-ENOMEM);
    int inherit = environment == integer(0);
    char **env = inherit ? process_environment() :
                string_vector(*(const value *)(uintptr_t)environment);
    if (env == NULL) {
        free(arguments);
        return integer(-ENOMEM);
    }
    pid_t pid;
    int error = spawn_with_stdio(&pid, (const char *)(uintptr_t)program, arguments,
                                 env, (const value *)(uintptr_t)stdio);
    if (!inherit)
        free(env);
    free(arguments);
    return integer(error != 0 ? -error : pid);
}

_Noreturn value arc_unix_exit(value status)
{
    _exit(number(status));
}

value arc_unix_fork(value unit)
{
    (void)unit;
    pid_t pid = fork();
    return integer(pid < 0 ? -errno : pid);
}

value arc_unix_setsid(value unit)
{
    (void)unit;
    pid_t session = setsid();
    return integer(session < 0 ? -errno : session);
}

value arc_unix_execv(value program, value argv)
{
    char **arguments = string_vector(argv);
    if (arguments == NULL)
        return integer(ENOMEM);
    execv((const char *)(uintptr_t)program, arguments);
    int error = errno;
    free(arguments);
    return integer(error);
}

value arc_unix_kill(value pid, value signal)
{
    int64_t requested = pid >> 1;
    int native = signal_to_native(signal >> 1);
    if ((pid_t)requested != requested || native < 0)
        return integer(-EINVAL);
    return integer(kill((pid_t)requested, native) < 0 ? -errno : 0);
}

value arc_unix_waitpid(value pid, value nohang, value untraced)
{
    int64_t requested = pid >> 1;
    if ((pid_t)requested != requested)
        return boxed(1, integer(EINVAL));
    int options = (number(nohang) ? WNOHANG : 0) |
                  (number(untraced) ? WUNTRACED : 0);
    int status = 0;
    pid_t ready = waitpid((pid_t)requested, &status, options);
    if (ready < 0)
        return boxed(1, integer(errno));

    value outcome;
    if (ready == 0 || WIFEXITED(status))
        outcome = boxed(0, integer(WEXITSTATUS(status)));
    else if (WIFSTOPPED(status))
        outcome = boxed(2, integer(signal_from_native(WSTOPSIG(status))));
    else
        outcome = boxed(1, integer(signal_from_native(WTERMSIG(status))));
    return boxed(0, tuple(integer(ready), outcome));
}

#if defined(__APPLE__) || defined(__linux__)
enum { SIGNAL_COUNT = 3 };
/* Keep this order aligned with Unix.Signal_events.Event.t. */
static const int watched_signals[SIGNAL_COUNT] = {SIGINT, SIGTERM, SIGCHLD};
static struct {
    volatile sig_atomic_t fd;
    struct sigaction previous[SIGNAL_COUNT];
} signal_queue = {.fd = -1};

static int signal_index(int signal)
{
    for (int i = 0; i < SIGNAL_COUNT; i++) {
        if (watched_signals[i] == signal)
            return i;
    }
    return SIGNAL_COUNT;
}

static void watched_signal_mask(sigset_t *mask)
{
    sigemptyset(mask);
    for (size_t i = 0; i < SIGNAL_COUNT; i++)
        sigaddset(mask, watched_signals[i]);
}

static int block_watched_signals(sigset_t *previous)
{
    sigset_t watched;
    watched_signal_mask(&watched);
    return sigprocmask(SIG_BLOCK, &watched, previous);
}

static int restore_signal_actions(size_t installed)
{
    int error = 0;
    while (installed > 0) {
        installed--;
        if (sigaction(watched_signals[installed], &signal_queue.previous[installed],
                      NULL) < 0 && error == 0)
            error = errno;
    }
    return error;
}

#ifdef __APPLE__
static void enqueue_signal(int signal)
{
    (void)signal; /* kqueue records delivery. */
}

static int create_signal_queue(void)
{
    int fd = kqueue();
    if (fd < 0)
        return -errno;
    struct kevent events[SIGNAL_COUNT];
    for (size_t i = 0; i < SIGNAL_COUNT; i++)
        EV_SET(&events[i], (uintptr_t)watched_signals[i],
               EVFILT_SIGNAL, EV_ADD, 0, 0, NULL);
    if (fcntl(fd, F_SETFD, FD_CLOEXEC) < 0 ||
        kevent(fd, events, SIGNAL_COUNT, NULL, 0, NULL) < 0) {
        int error = errno;
        close(fd);
        return -error;
    }
    return fd;
}

static int next_signal(int fd)
{
    struct kevent event;
    const struct timespec zero = {0};
    int count;
    do {
        count = kevent(fd, NULL, 0, &event, 1, &zero);
    } while (count < 0 && errno == EINTR);
    if (count < 0)
        return -errno;
    if (count == 0)
        return SIGNAL_COUNT;
    int index = signal_index((int)event.ident);
    return event.filter == EVFILT_SIGNAL && index != SIGNAL_COUNT ? index : -EIO;
}
#else
static volatile sig_atomic_t signal_owner;
static volatile sig_atomic_t pending_signals;

static void enqueue_signal(int signal)
{
    int saved_errno = errno;
    int fd = signal_queue.fd;
    if (fd >= 0 && getpid() == signal_owner) {
        /* The handler's mask prevents the watched signals from nesting. */
        pending_signals |= 1 << signal_index(signal);
        uint64_t wake = 1;
        ssize_t result;
        do {
            result = write(fd, &wake, sizeof wake);
        } while (result < 0 && errno == EINTR);
        /* EAGAIN means the descriptor is already readable. */
    }
    errno = saved_errno;
}

static int create_signal_queue(void)
{
    int fd = eventfd(0, EFD_CLOEXEC | EFD_NONBLOCK);
    if (fd < 0)
        return -errno;
    signal_owner = getpid();
    pending_signals = 0;
    return fd;
}

static int next_signal(int fd)
{
    sigset_t previous_mask;
    if (block_watched_signals(&previous_mask) < 0)
        return -errno;
    int event = SIGNAL_COUNT;
    for (int i = 0; i < SIGNAL_COUNT; i++) {
        int bit = 1 << i;
        if (pending_signals & bit) {
            pending_signals &= ~bit;
            event = i;
            break;
        }
    }
    /* Keep the descriptor readable while another signal is pending. */
    if (pending_signals == 0) {
        uint64_t wake;
        ssize_t result;
        do {
            result = read(fd, &wake, sizeof wake);
        } while (result < 0 && errno == EINTR);
        if (result < 0 && errno != EAGAIN)
            event = -errno;
    }
    if (sigprocmask(SIG_SETMASK, &previous_mask, NULL) < 0)
        return -errno;
    return event;
}
#endif

static int open_signal_queue(void)
{
    if (signal_queue.fd != -1)
        return -EBUSY;
    sigset_t previous_mask;
    if (block_watched_signals(&previous_mask) < 0)
        return -errno;
    int fd = create_signal_queue();
    if (fd < 0) {
        sigprocmask(SIG_SETMASK, &previous_mask, NULL);
        return fd;
    }
    int error;
    size_t installed = 0;
    struct sigaction action = {.sa_handler = enqueue_signal};
    watched_signal_mask(&action.sa_mask);
    for (; installed < SIGNAL_COUNT; installed++) {
        int signal = watched_signals[installed];
        action.sa_flags = SA_RESTART | (signal == SIGCHLD ? SA_NOCLDSTOP : 0);
        if (sigaction(signal, &action, &signal_queue.previous[installed]) < 0)
            goto rollback;
    }
    signal_queue.fd = fd;
    if (sigprocmask(SIG_SETMASK, &previous_mask, NULL) < 0)
        goto rollback;
    return fd;

rollback:
    error = errno;
    signal_queue.fd = -1;
    restore_signal_actions(installed);
    close(fd);
    sigprocmask(SIG_SETMASK, &previous_mask, NULL);
    return -error;
}
#endif

value arc_unix_signal_queue_open(value unit)
{
    (void)unit;
#if defined(__APPLE__) || defined(__linux__)
    int fd = open_signal_queue();
    return fd < 0 ? boxed(1, integer(-fd)) : boxed(0, integer(fd));
#else
    return boxed(1, integer(ENOSYS));
#endif
}

value arc_unix_signal_queue_close(value descriptor)
{
#if defined(__APPLE__) || defined(__linux__)
    int fd = number(descriptor);
    if (fd != signal_queue.fd)
        return integer(-EBADF);
    sigset_t previous_mask;
    if (block_watched_signals(&previous_mask) < 0)
        return integer(-errno);
    int error = restore_signal_actions(SIGNAL_COUNT);
    if (close(fd) < 0 && error == 0)
        error = errno;
    signal_queue.fd = -1;
    if (sigprocmask(SIG_SETMASK, &previous_mask, NULL) < 0 && error == 0)
        error = errno;
    return integer(-error);
#else
    (void)descriptor;
    return integer(-ENOSYS);
#endif
}

value arc_unix_signal_queue_next(value descriptor)
{
#if defined(__APPLE__) || defined(__linux__)
    int event = next_signal(number(descriptor));
    if (event < 0)
        return boxed(1, integer(-event));
    if (event == SIGNAL_COUNT)
        return boxed(0, integer(0));
    return boxed(0, boxed(0, integer(event)));
#else
    (void)descriptor;
    return boxed(1, integer(ENOSYS));
#endif
}


/* ---- Paths and symbolic links ---- */

value arc_unix_symlink(value target, value linkpath)
{
    return integer(symlink((const char *)(uintptr_t)target,
                           (const char *)(uintptr_t)linkpath) < 0 ? -errno : 0);
}

value arc_unix_readlink(value path)
{
    char buffer[4096];
    ssize_t length = readlink((const char *)(uintptr_t)path, buffer,
                              sizeof buffer - 1);
    if (length < 0)
        return boxed(1, integer(errno));
    return boxed(0, copy_string(buffer, (size_t)length));
}

value arc_unix_link(value source, value target)
{
    return integer(link((const char *)(uintptr_t)source,
                        (const char *)(uintptr_t)target) < 0 ? -errno : 0);
}

value arc_unix_link_follow(value follow, value source, value target)
{
    int flags = number(follow) ? AT_SYMLINK_FOLLOW : AT_SYMLINK_NOFOLLOW;
    return integer(linkat(AT_FDCWD, (const char *)(uintptr_t)source,
                          AT_FDCWD, (const char *)(uintptr_t)target,
                          flags) < 0 ? -errno : 0);
}

value arc_unix_truncate(value path, value length)
{
    return integer(truncate((const char *)(uintptr_t)path,
                            (off_t)number(length)) < 0 ? -errno : 0);
}

value arc_unix_chdir(value path)
{
    return integer(chdir((const char *)(uintptr_t)path) < 0 ? -errno : 0);
}

value arc_unix_getcwd(value unit)
{
    (void)unit;
    char buffer[4096];
    if (getcwd(buffer, sizeof buffer) == NULL)
        return boxed(1, integer(errno));
    return boxed(0, text(buffer));
}

value arc_unix_putenv(value name, value contents)
{
    const char *key = (const char *)(uintptr_t)name;
    if (setenv(key, (const char *)(uintptr_t)contents, 1) < 0)
        return integer(-errno);
    /* localtime_r need not refresh the timezone after an environment change. */
    if (strcmp(key, "TZ") == 0)
        tzset();
    return integer(0);
}

/* ---- Directory handles: an unscanned block holding the DIR pointer ---- */

static value dir_box(DIR *directory)
{
    value *box = arc_alloc(0, 0, sizeof *box);
    *box = (value)(uintptr_t)directory;
    return (value)(uintptr_t)box;
}

static DIR *dir_unbox(value box)
{
    return *(DIR **)(uintptr_t)box;
}

value arc_unix_opendir(value path)
{
    DIR *directory = opendir((const char *)(uintptr_t)path);
    if (directory == NULL)
        return boxed(1, integer(errno));
    return boxed(0, dir_box(directory));
}

value arc_unix_readdir(value handle)
{
    errno = 0;
    struct dirent *entry = readdir(dir_unbox(handle));
    if (entry == NULL)
        return boxed(1, integer(errno)); /* Error 0 is end of directory */
    return boxed(0, text(entry->d_name));
}

value arc_unix_rewinddir(value handle)
{
    rewinddir(dir_unbox(handle));
    return integer(0);
}

value arc_unix_closedir(value handle)
{
    return integer(closedir(dir_unbox(handle)) < 0 ? -errno : 0);
}

/* ---- Polling: lists of tagged descriptors ---- */

static void list_into_set(value list, fd_set *set, int *maxfd)
{
    while (list != integer(0)) {
        const value *cell = (const value *)(uintptr_t)list;
        int fd = number(cell[0]);
        if (fd < 0 || fd >= FD_SETSIZE) {
            *maxfd = -2;
            return;
        }
        FD_SET(fd, set);
        if (fd > *maxfd)
            *maxfd = fd;
        list = cell[1];
    }
}

static value set_into_list(fd_set *set, value list)
{
    value result = integer(0);
    value pending[FD_SETSIZE];
    int count = 0;
    while (list != integer(0)) {
        const value *cell = (const value *)(uintptr_t)list;
        int fd = number(cell[0]);
        if (FD_ISSET(fd, set))
            pending[count++] = cell[0];
        list = cell[1];
    }
    for (int i = count - 1; i >= 0; i--)
        result = pair(0, pending[i], result);
    return result;
}

value arc_unix_select(value read, value write, value except, value timeout_us)
{
    fd_set rd, wr, ex;
    FD_ZERO(&rd);
    FD_ZERO(&wr);
    FD_ZERO(&ex);
    int maxfd = -1;
    list_into_set(read, &rd, &maxfd);
    if (maxfd != -2)
        list_into_set(write, &wr, &maxfd);
    if (maxfd != -2)
        list_into_set(except, &ex, &maxfd);
    if (maxfd == -2)
        return boxed(1, integer(EINVAL));
    struct timeval timeout;
    struct timeval *timeoutp = NULL;
    int64_t micros = number(timeout_us);
    if (micros >= 0) {
        timeout.tv_sec = (time_t)(micros / 1000000);
        timeout.tv_usec = (suseconds_t)(micros % 1000000);
        timeoutp = &timeout;
    }
    int ready = select(maxfd + 1, &rd, &wr, &ex, timeoutp);
    if (ready < 0)
        return boxed(1, integer(errno));
    value triples[3];
    triples[0] = set_into_list(&rd, read);
    triples[1] = set_into_list(&wr, write);
    triples[2] = set_into_list(&ex, except);
    value *tuple3 = arc_alloc(0, 3, 3 * sizeof *tuple3);
    tuple3[0] = triples[0];
    tuple3[1] = triples[1];
    tuple3[2] = triples[2];
    return boxed(0, (value)(uintptr_t)tuple3);
}


/* ---- Terminal attributes (termios) ---- */

static int baud_to_int(speed_t speed)
{
    /* On BSD (macOS) speed_t values are the baud numbers themselves. */
    if (speed <= 4000000u)
        return (int)speed;
#ifdef B57600
    static const struct { speed_t constant; int value; } table[] = {
        {B0, 0}, {B50, 50}, {B75, 75}, {B110, 110}, {B134, 134}, {B150, 150},
        {B200, 200}, {B300, 300}, {B600, 600}, {B1200, 1200}, {B1800, 1800},
        {B2400, 2400}, {B4800, 4800}, {B9600, 9600}, {B19200, 19200},
        {B38400, 38400}, {B57600, 57600}, {B115200, 115200},
    };
    for (size_t i = 0; i < sizeof table / sizeof table[0]; i++)
        if (table[i].constant == speed)
            return table[i].value;
#endif
    return (int)speed;
}

static speed_t int_to_baud(int value)
{
#ifdef B115200
    static const struct { int value; speed_t constant; } table[] = {
        {0, B0}, {50, B50}, {75, B75}, {110, B110}, {134, B134}, {150, B150},
        {200, B200}, {300, B300}, {600, B600}, {1200, B1200}, {1800, B1800},
        {2400, B2400}, {4800, B4800}, {9600, B9600}, {19200, B19200},
        {38400, B38400}, {57600, B57600}, {115200, B115200},
    };
    for (size_t i = 0; i < sizeof table / sizeof table[0]; i++)
        if (table[i].value == value)
            return table[i].constant;
#endif
    return (speed_t)value;
}

value arc_unix_tcflush(value fd, value queue_val)
{
    int queue = (int)number(queue_val);
    int constant = queue == 1 ? TCOFLUSH : queue == 2 ? TCIOFLUSH : TCIFLUSH;
    if (tcflush((int)number(fd), constant) != 0)
        return boxed(1, integer(errno));
    return boxed(0, integer(0));
}

value arc_unix_tcgetattr(value fd)
{
    struct termios tio;
    if (tcgetattr((int)number(fd), &tio) != 0)
        return boxed(1, integer(errno));
    value *r = arc_alloc(0, 38, 38 * sizeof *r);
#define TERM_BOOL(slot, mask) r[slot] = integer((tio.c_lflag & (mask)) != 0)
#define TERM_IFLAG(slot, mask) \
    r[slot] = integer((tio.c_iflag & (mask)) != 0)
#define TERM_OFLAG(slot, mask) \
    r[slot] = integer((tio.c_oflag & (mask)) != 0)
#define TERM_CFLAG_BOOL(slot, mask) \
    r[slot] = integer((tio.c_cflag & (mask)) != 0)
    TERM_IFLAG(0, IGNBRK);
    TERM_IFLAG(1, BRKINT);
    TERM_IFLAG(2, IGNPAR);
    TERM_IFLAG(3, PARMRK);
    TERM_IFLAG(4, INPCK);
    TERM_IFLAG(5, ISTRIP);
    TERM_IFLAG(6, INLCR);
    TERM_IFLAG(7, IGNCR);
    TERM_IFLAG(8, ICRNL);
    TERM_IFLAG(9, IXON);
    TERM_IFLAG(10, IXOFF);
    TERM_OFLAG(11, OPOST);
    r[12] = integer(baud_to_int(cfgetospeed(&tio)));
    r[13] = integer(baud_to_int(cfgetispeed(&tio)));
    {
        int csize = 8;
        switch (tio.c_cflag & CSIZE) {
        case CS5: csize = 5; break;
        case CS6: csize = 6; break;
        case CS7: csize = 7; break;
        case CS8: csize = 8; break;
        }
        r[14] = integer(csize);
    }
    r[15] = integer((tio.c_cflag & CSTOPB) != 0 ? 2 : 1);
    TERM_CFLAG_BOOL(16, CREAD);
    TERM_CFLAG_BOOL(17, PARENB);
    TERM_CFLAG_BOOL(18, PARODD);
    TERM_CFLAG_BOOL(19, HUPCL);
    TERM_CFLAG_BOOL(20, CLOCAL);
    TERM_BOOL(21, ISIG);
    TERM_BOOL(22, ICANON);
    TERM_BOOL(23, NOFLSH);
    TERM_BOOL(24, ECHO);
    TERM_BOOL(25, ECHOE);
    TERM_BOOL(26, ECHOK);
    TERM_BOOL(27, ECHONL);
    r[28] = integer(tio.c_cc[VINTR]);
    r[29] = integer(tio.c_cc[VQUIT]);
    r[30] = integer(tio.c_cc[VERASE]);
    r[31] = integer(tio.c_cc[VKILL]);
    r[32] = integer(tio.c_cc[VEOF]);
    r[33] = integer(tio.c_cc[VEOL]);
    r[34] = integer(tio.c_cc[VMIN]);
    r[35] = integer(tio.c_cc[VTIME]);
    r[36] = integer(tio.c_cc[VSTART]);
    r[37] = integer(tio.c_cc[VSTOP]);
#undef TERM_BOOL
#undef TERM_IFLAG
#undef TERM_OFLAG
#undef TERM_CFLAG_BOOL
    return boxed(0, (value)(uintptr_t)r);
}

value arc_unix_tcsetattr(value fd, value when_val, value record)
{
    const value *f = (const value *)(uintptr_t)record;
    struct termios tio;
    memset(&tio, 0, sizeof tio);
#define TERM_GET_BOOL(slot, target, mask) \
    do { if (number(f[slot]) != 0) (target) |= (mask); } while (0)
    TERM_GET_BOOL(0, tio.c_iflag, IGNBRK);
    TERM_GET_BOOL(1, tio.c_iflag, BRKINT);
    TERM_GET_BOOL(2, tio.c_iflag, IGNPAR);
    TERM_GET_BOOL(3, tio.c_iflag, PARMRK);
    TERM_GET_BOOL(4, tio.c_iflag, INPCK);
    TERM_GET_BOOL(5, tio.c_iflag, ISTRIP);
    TERM_GET_BOOL(6, tio.c_iflag, INLCR);
    TERM_GET_BOOL(7, tio.c_iflag, IGNCR);
    TERM_GET_BOOL(8, tio.c_iflag, ICRNL);
    TERM_GET_BOOL(9, tio.c_iflag, IXON);
    TERM_GET_BOOL(10, tio.c_iflag, IXOFF);
    TERM_GET_BOOL(11, tio.c_oflag, OPOST);
    cfsetospeed(&tio, int_to_baud((int)number(f[12])));
    cfsetispeed(&tio, int_to_baud((int)number(f[13])));
    {
        int csize = (int)number(f[14]);
        tio.c_cflag &= ~CSIZE;
        tio.c_cflag |= csize <= 5   ? CS5
                       : csize == 6 ? CS6
                       : csize == 7 ? CS7
                                    : CS8;
    }
    if ((int)number(f[15]) >= 2)
        tio.c_cflag |= CSTOPB;
    TERM_GET_BOOL(16, tio.c_cflag, CREAD);
    TERM_GET_BOOL(17, tio.c_cflag, PARENB);
    TERM_GET_BOOL(18, tio.c_cflag, PARODD);
    TERM_GET_BOOL(19, tio.c_cflag, HUPCL);
    TERM_GET_BOOL(20, tio.c_cflag, CLOCAL);
    TERM_GET_BOOL(21, tio.c_lflag, ISIG);
    TERM_GET_BOOL(22, tio.c_lflag, ICANON);
    TERM_GET_BOOL(23, tio.c_lflag, NOFLSH);
    TERM_GET_BOOL(24, tio.c_lflag, ECHO);
    TERM_GET_BOOL(25, tio.c_lflag, ECHOE);
    TERM_GET_BOOL(26, tio.c_lflag, ECHOK);
    TERM_GET_BOOL(27, tio.c_lflag, ECHONL);
    tio.c_cc[VINTR] = (cc_t)number(f[28]);
    tio.c_cc[VQUIT] = (cc_t)number(f[29]);
    tio.c_cc[VERASE] = (cc_t)number(f[30]);
    tio.c_cc[VKILL] = (cc_t)number(f[31]);
    tio.c_cc[VEOF] = (cc_t)number(f[32]);
    tio.c_cc[VEOL] = (cc_t)number(f[33]);
    tio.c_cc[VMIN] = (cc_t)number(f[34]);
    tio.c_cc[VTIME] = (cc_t)number(f[35]);
    tio.c_cc[VSTART] = (cc_t)number(f[36]);
    tio.c_cc[VSTOP] = (cc_t)number(f[37]);
#undef TERM_GET_BOOL
    int when = (int)number(when_val);
    int code = tcsetattr((int)number(fd),
                         when == 1 ? TCSADRAIN
                         : when == 2 ? TCSAFLUSH
                                     : TCSANOW,
                         &tio);
    if (code != 0)
        return boxed(1, integer(errno));
    return boxed(0, integer(0));
}

/* ---- User database ---- */

static value passwd_entry(struct passwd *pw)
{
    value *entry = arc_alloc(0, 7, 7 * sizeof *entry);
    entry[0] = text(pw->pw_name);
    entry[1] = text(pw->pw_passwd);
    entry[2] = integer(pw->pw_uid);
    entry[3] = integer(pw->pw_gid);
    entry[4] = text(pw->pw_gecos != NULL ? pw->pw_gecos : "");
    entry[5] = text(pw->pw_dir);
    entry[6] = text(pw->pw_shell != NULL ? pw->pw_shell : "");
    return (value)(uintptr_t)entry;
}

value arc_unix_getpwnam(value name)
{
    struct passwd entry, *found = NULL;
    char buffer[4096];
    int code = getpwnam_r((const char *)(uintptr_t)name, &entry, buffer,
                          sizeof buffer, &found);
    if (code != 0)
        return boxed(1, integer(code));
    if (found == NULL)
        return boxed(1, integer(0)); /* Error 0 is Not_found */
    return boxed(0, passwd_entry(&entry));
}

value arc_unix_getpwuid(value uid)
{
    struct passwd entry, *found = NULL;
    char buffer[4096];
    int code = getpwuid_r((uid_t)number(uid), &entry, buffer, sizeof buffer,
                          &found);
    if (code != 0)
        return boxed(1, integer(code));
    if (found == NULL)
        return boxed(1, integer(0)); /* Error 0 is Not_found */
    return boxed(0, passwd_entry(&entry));
}
