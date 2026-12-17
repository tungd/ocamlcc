#if !defined(__APPLE__) && !defined(_WIN32)
#define _POSIX_C_SOURCE 200809L
#endif

#include <errno.h>
#include <stdint.h>
#include <string.h>
#include <sys/stat.h>

#if defined(__APPLE__)
#include <sys/clonefile.h>
#elif defined(__linux__)
#include <fcntl.h>
#include <unistd.h>
#include <sys/ioctl.h>
#include <linux/fs.h>
#endif

#include <caml/alloc.h>
#include <caml/memory.h>
#ifdef OCAMLCC_CAML_ALLOC
#define CAMLparam0() ((void)0)
#define Store_field(block, index, field) (Field(block, index) = (field))
#define caml_alloc_tuple(size) caml_alloc_small((size), 0)
#endif

static value stat_error(const char *message)
{
    CAMLparam0();
    CAMLlocal2(text, result);
    text = caml_copy_string(message);
    result = caml_alloc_small(1, 1);
    Store_field(result, 0, text);
    CAMLreturn(result);
}

static value digest_stat(value path)
{
    CAMLparam1(path);
    CAMLlocal4(result, device, inode, size);
    struct stat info;
    const char *name = String_val(path);
    if (memchr(name, '\0', caml_string_length(path)) != NULL)
        CAMLreturn(stat_error("path contains NUL"));
    if (stat(name, &info) != 0)
        CAMLreturn(stat_error(strerror(errno)));

    device = caml_copy_int64((int64_t) info.st_dev);
    inode = caml_copy_int64((int64_t) info.st_ino);
    size = caml_copy_int64((int64_t) info.st_size);
    result = caml_alloc_tuple(7);
    Store_field(result, 0, device);
    Store_field(result, 1, inode);
    Store_field(result, 2, size);
    Store_field(result, 3, Val_long(info.st_mtime));
    Store_field(result, 5, Val_long(info.st_ctime));
#if defined(__APPLE__)
    Store_field(result, 4, Val_long(info.st_mtimespec.tv_nsec));
    Store_field(result, 6, Val_long(info.st_ctimespec.tv_nsec));
#elif defined(_WIN32)
    Store_field(result, 4, Val_long(0));
    Store_field(result, 6, Val_long(0));
#else
    Store_field(result, 4, Val_long(info.st_mtim.tv_nsec));
    Store_field(result, 6, Val_long(info.st_ctim.tv_nsec));
#endif
    device = caml_alloc_small(1, 0);
    Store_field(device, 0, result);
    CAMLreturn(device);
}

#ifdef OCAMLCC_CAML_ALLOC
static value arc_digest_stat(const value *args)
{
    return digest_stat(args[0]);
}
#endif

CAMLprim value ocpkg_digest_stat(value path)
{
#ifdef OCAMLCC_CAML_ALLOC
    return ocamlcc_caml_call(arc_digest_stat, (const value[]){path});
#else
    return digest_stat(path);
#endif
}

static value lstat_disk(value path)
{
    CAMLparam1(path);
    CAMLlocal5(result, device, inode, size, alloc);
    struct stat info;
    const char *name = String_val(path);
    if (memchr(name, '\0', caml_string_length(path)) != NULL)
        CAMLreturn(stat_error("path contains NUL"));
#ifdef _WIN32
    if (stat(name, &info) != 0)
#else
    if (lstat(name, &info) != 0)
#endif
        CAMLreturn(stat_error(strerror(errno)));

    int kind = 3;
    if (S_ISREG(info.st_mode))
        kind = 0;
    else if (S_ISDIR(info.st_mode))
        kind = 1;
#ifdef S_ISLNK
    else if (S_ISLNK(info.st_mode))
        kind = 2;
#endif

    device = caml_copy_int64((int64_t) info.st_dev);
    inode = caml_copy_int64((int64_t) info.st_ino);
    size = caml_copy_int64((int64_t) info.st_size);
#ifdef _WIN32
    alloc = size;
#else
    alloc = caml_copy_int64((int64_t) info.st_blocks * 512LL);
#endif
    result = caml_alloc_tuple(6);
    Store_field(result, 0, device);
    Store_field(result, 1, inode);
    Store_field(result, 2, Val_long((long) info.st_nlink));
    Store_field(result, 3, size);
    Store_field(result, 4, alloc);
    Store_field(result, 5, Val_long(kind));
    device = caml_alloc_small(1, 0);
    Store_field(device, 0, result);
    CAMLreturn(device);
}

#ifdef OCAMLCC_CAML_ALLOC
static value arc_lstat_disk(const value *args)
{
    return lstat_disk(args[0]);
}
#endif

CAMLprim value ocpkg_lstat_disk(value path)
{
#ifdef OCAMLCC_CAML_ALLOC
    return ocamlcc_caml_call(arc_lstat_disk, (const value[]){path});
#else
    return lstat_disk(path);
#endif
}

static value ok_bool(int flag)
{
    CAMLparam0();
    CAMLlocal1(result);
    result = caml_alloc_small(1, 0);
    Store_field(result, 0, Val_bool(flag));
    CAMLreturn(result);
}

static value clone_file_impl(value src_val, value dst_val)
{
    CAMLparam2(src_val, dst_val);
    const char *src = String_val(src_val);
    const char *dst = String_val(dst_val);
    if (memchr(src, '\0', caml_string_length(src_val)) != NULL ||
        memchr(dst, '\0', caml_string_length(dst_val)) != NULL)
        CAMLreturn(stat_error("path contains NUL"));

#if defined(__APPLE__)
    if (clonefile(src, dst, 0) == 0)
        CAMLreturn(ok_bool(1));
    if (errno == ENOTSUP || errno == EXDEV || errno == EOPNOTSUPP || errno == EINVAL)
        CAMLreturn(ok_bool(0));
    CAMLreturn(stat_error(strerror(errno)));
#elif defined(__linux__) && defined(FICLONE)
    struct stat info;
    if (stat(src, &info) != 0)
        CAMLreturn(stat_error(strerror(errno)));
    int src_fd = open(src, O_RDONLY);
    if (src_fd < 0)
        CAMLreturn(stat_error(strerror(errno)));
    int dst_fd = open(dst, O_WRONLY | O_CREAT | O_EXCL, info.st_mode & 0777);
    if (dst_fd < 0) {
        int saved = errno;
        close(src_fd);
        CAMLreturn(stat_error(strerror(saved)));
    }
    int rc = ioctl(dst_fd, FICLONE, src_fd);
    int saved = errno;
    close(dst_fd);
    close(src_fd);
    if (rc == 0)
        CAMLreturn(ok_bool(1));
    unlink(dst);
    if (saved == EOPNOTSUPP || saved == ENOTTY || saved == EXDEV ||
        saved == EINVAL || saved == ENOSYS)
        CAMLreturn(ok_bool(0));
    CAMLreturn(stat_error(strerror(saved)));
#else
    (void)src;
    (void)dst;
    CAMLreturn(ok_bool(0));
#endif
}

#ifdef OCAMLCC_CAML_ALLOC
static value arc_clone_file(const value *args)
{
    return clone_file_impl(args[0], args[1]);
}
#endif

CAMLprim value ocpkg_clone_file(value src, value dst)
{
#ifdef OCAMLCC_CAML_ALLOC
    return ocamlcc_caml_call(arc_clone_file, (const value[]){src, dst});
#else
    return clone_file_impl(src, dst);
#endif
}
