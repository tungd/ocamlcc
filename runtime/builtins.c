/* builtins.c — C entry points the code generator emits calls to. */
#if defined(__linux__) && !defined(_DEFAULT_SOURCE)
#define _DEFAULT_SOURCE 1
#endif

#include <ctype.h>
#include <dirent.h>
#include <errno.h>
#include <fcntl.h>
#include <pthread.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#if defined(__APPLE__)
#include <TargetConditionals.h>
#elif defined(__linux__)
#include <sys/random.h>
#endif

void ocamlcc_print_int(int64_t n) { printf("%lld", (long long)n); }

void ocamlcc_print_string(const char *s, size_t len)
{
    (void)fwrite(s, 1, len, stdout);
}

void ocamlcc_print_endline(const char *s, size_t len)
{
    ocamlcc_print_string(s, len);
    (void)fputc('\n', stdout);
}

void ocamlcc_exit(int64_t code)
{
    fflush(stdout);
    exit((int)code);
}

enum { NUMERIC_FORMAT_CAP = 64 };

/* Parse the common prefix: percent, flags, width, and optional precision.
   The caller must validate the remaining length modifier and conversion. */
static size_t numeric_format_prefix(const char *fmt, size_t len)
{
    if (len < 2 || len >= NUMERIC_FORMAT_CAP || fmt[0] != '%')
        return 0;
    size_t end = len - 1;
    size_t i = 1;
    while (i < end && fmt[i] != '\0' && strchr("-+#0 ", fmt[i]) != NULL)
        i++;
    while (i < end && fmt[i] >= '0' && fmt[i] <= '9')
        i++;
    if (i < end && fmt[i] == '.') {
        i++;
        while (i < end && fmt[i] >= '0' && fmt[i] <= '9')
            i++;
    }
    return i;
}

/* Format a double with one floating-point conversion. Return the written
   length, or -1 for an invalid format or insufficient output space. */
int ocamlcc_snprintf_double(char *out, size_t cap, const char *fmt, size_t fmt_len,
                            double d)
{
    size_t i = numeric_format_prefix(fmt, fmt_len);
    if (i == 0 || i != fmt_len - 1 || fmt[i] == '\0' ||
        strchr("fFeEgGaA", fmt[i]) == NULL)
        return -1;
    char safe_fmt[NUMERIC_FORMAT_CAP];
    memcpy(safe_fmt, fmt, fmt_len);
    safe_fmt[fmt_len] = '\0';
    int n = snprintf(out, cap, safe_fmt, d);
    if (n < 0 || (size_t)n >= cap)
        return -1;
    return n;
}

int ocamlcc_parse_double(const char *s, size_t len, double *out)
{
    if (len == 0 || len > 512u)
        return 0;
    size_t start = 0;
    while (start < len && isspace((unsigned char)s[start]))
        start++;
    size_t end = len;
    while (end > start && isspace((unsigned char)s[end - 1u]))
        end--;
    if (start >= end)
        return 0;
    char buf[520];
    size_t k = 0;
    for (size_t i = start; i < end; i++) {
        char c = s[i];
        if (c == '\0')
            return 0;
        if (c == '_') {
            if (k == 0)
                return 0;
            continue;
        }
        buf[k++] = c;
    }
    buf[k] = '\0';
    errno = 0;
    char *ep = NULL;
    double d = strtod(buf, &ep);
    if (ep != buf + k)
        return 0;
    *out = d;
    return 1;
}

int ocamlcc_c_hexstring_of_float(char *out, size_t cap, double d, int64_t prec, char sign)
{
    int n;
    if (prec < 0) {
        const char *fmt = (sign == '+') ? "%+a" : (sign == ' ' ? "% a" : "%a");
        n = snprintf(out, cap, fmt, d);
    } else {
        const char *fmt = (sign == '+') ? "%+.*a" : (sign == ' ' ? "% .*a" : "%.*a");
        n = snprintf(out, cap, fmt, (int)prec, d);
    }
    if (n < 0 || (size_t)n >= cap)
        return -1;
    return n;
}

int ocamlcc_c_system(const char *cmd, int *err_out)
{
#if defined(__APPLE__) && defined(TARGET_OS_IPHONE) && TARGET_OS_IPHONE
    (void)cmd;
    *err_out = ENOSYS;
    return -1;
#else
    int rc = system(cmd);
    if (rc == -1) {
        *err_out = errno;
        return -1;
    }
    *err_out = 0;
#ifdef WIFEXITED
    if (WIFEXITED(rc))
        return WEXITSTATUS(rc);
    if (WIFSIGNALED(rc))
        return 128 + WTERMSIG(rc);
#endif
    return rc;
#endif
}

void ocamlcc_c_readdir_free(char **names, size_t cnt)
{
    for (size_t i = 0; i < cnt; i++)
        free(names[i]);
    free(names);
}

int ocamlcc_c_readdir_alloc(const char *path, char ***out_names, size_t *out_cnt, int *err_out)
{
    DIR *d = opendir(path);
    if (d == NULL) {
        *err_out = errno;
        return -1;
    }
    size_t cap = 16u, n = 0u;
    char **names = (char **)malloc(cap * sizeof(char *));
    if (names == NULL)
        goto no_memory;
    struct dirent *ent;
    while ((ent = readdir(d)) != NULL) {
        if (strcmp(ent->d_name, ".") == 0 || strcmp(ent->d_name, "..") == 0)
            continue;
        if (n == cap) {
            cap *= 2u;
            char **nn = (char **)realloc(names, cap * sizeof(char *));
            if (nn == NULL)
                goto no_memory;
            names = nn;
        }
        size_t l = strlen(ent->d_name);
        char *copy = (char *)malloc(l + 1u);
        if (copy == NULL)
            goto no_memory;
        memcpy(copy, ent->d_name, l + 1u);
        names[n++] = copy;
    }
    closedir(d);
    *out_names = names;
    *out_cnt = n;
    *err_out = 0;
    return 0;

no_memory:
    ocamlcc_c_readdir_free(names, n);
    closedir(d);
    *err_out = ENOMEM;
    return -1;
}

/* ---- POSIX mutex / condition ---- */

void *ocamlcc_c_mutex_new(void)
{
    pthread_mutex_t *m = (pthread_mutex_t *)malloc(sizeof(pthread_mutex_t));
    if (m == NULL) return NULL;
    pthread_mutexattr_t attr;
    pthread_mutexattr_init(&attr);
    pthread_mutexattr_settype(&attr, PTHREAD_MUTEX_ERRORCHECK);
    if (pthread_mutex_init(m, &attr) != 0) {
        pthread_mutexattr_destroy(&attr);
        free(m);
        return NULL;
    }
    pthread_mutexattr_destroy(&attr);
    return m;
}

void ocamlcc_c_mutex_free(void *p)
{
    if (p != NULL) {
        pthread_mutex_destroy((pthread_mutex_t *)p);
        free(p);
    }
}

void *ocamlcc_c_cond_new(void)
{
    pthread_cond_t *c = (pthread_cond_t *)malloc(sizeof(pthread_cond_t));
    if (c == NULL) return NULL;
    if (pthread_cond_init(c, NULL) != 0) {
        free(c);
        return NULL;
    }
    return c;
}

void ocamlcc_c_cond_free(void *c)
{
    if (c != NULL) {
        pthread_cond_destroy((pthread_cond_t *)c);
        free(c);
    }
}

int ocamlcc_c_random_bytes(uint8_t *buf, size_t len)
{
#if defined(__APPLE__) || defined(__FreeBSD__) || defined(__OpenBSD__) || defined(__NetBSD__)
    arc4random_buf(buf, len);
    return 0;
#elif defined(__linux__)
    size_t off = 0;
    while (off < len) {
        ssize_t r = getrandom(buf + off, len - off, 0);
        if (r > 0) {
            off += (size_t)r;
            continue;
        }
        if (r < 0 && errno == EINTR)
            continue;
        break;
    }
    if (off == len)
        return 0;
    int fd = open("/dev/urandom", O_RDONLY);
    if (fd >= 0) {
        while (off < len) {
            ssize_t r = read(fd, buf + off, len - off);
            if (r > 0)
                off += (size_t)r;
            else if (r < 0 && errno == EINTR)
                continue;
            else
                break;
        }
        close(fd);
    }
    return (off == len) ? 0 : -1;
#else
    (void)buf;
    (void)len;
    return -1;
#endif
}
