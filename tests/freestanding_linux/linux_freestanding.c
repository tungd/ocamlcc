/* Startup and the C primitives used by the PAL in a freestanding executable. */
#include "arc.h"

#include <elf.h>
#include <errno.h>
#include <stdlib.h>
#include <string.h>
#include <sys/mman.h>
#include <sys/syscall.h>
#include <time.h>
#include <unistd.h>

static long linux_syscall(long n, long a, long b, long c, long d, long e, long f)
{
#if defined(__aarch64__)
    register long x0 __asm__("x0") = a;
    register long x1 __asm__("x1") = b;
    register long x2 __asm__("x2") = c;
    register long x3 __asm__("x3") = d;
    register long x4 __asm__("x4") = e;
    register long x5 __asm__("x5") = f;
    register long x8 __asm__("x8") = n;
    __asm__ volatile("svc 0" : "+r"(x0)
                     : "r"(x1), "r"(x2), "r"(x3), "r"(x4), "r"(x5), "r"(x8)
                     : "memory", "cc");
    return x0;
#elif defined(__x86_64__)
    register long r10 __asm__("r10") = d;
    register long r8 __asm__("r8") = e;
    register long r9 __asm__("r9") = f;
    long result;
    __asm__ volatile("syscall" : "=a"(result)
                     : "a"(n), "D"(a), "S"(b), "d"(c), "r"(r10), "r"(r8), "r"(r9)
                     : "rcx", "r11", "memory", "cc");
    return result;
#else
#error Unsupported architecture for the freestanding Linux runtime
#endif
}

static int error_number;
static long page_size;

int *__errno_location(void) { return &error_number; }

static long syscall_result(long result)
{
    if ((unsigned long)result >= (unsigned long)-4095) {
        error_number = (int)-result;
        return -1;
    }
    return result;
}

void *mmap(void *address, size_t length, int prot, int flags, int fd, off_t offset)
{
    return (void *)syscall_result(linux_syscall(SYS_mmap, (long)address, length,
                                                 prot, flags, fd, offset));
}

int munmap(void *address, size_t length)
{
    return (int)syscall_result(linux_syscall(SYS_munmap, (long)address, length, 0, 0, 0, 0));
}

int mprotect(void *address, size_t length, int prot)
{
    return (int)syscall_result(linux_syscall(SYS_mprotect, (long)address, length, prot, 0, 0, 0));
}

long sysconf(int name)
{
    if (name == _SC_PAGESIZE)
        return page_size;
    error_number = EINVAL;
    return -1;
}

int clock_gettime(clockid_t clock, struct timespec *time)
{
    return (int)syscall_result(linux_syscall(SYS_clock_gettime, clock, (long)time, 0, 0, 0, 0));
}

ssize_t write(int fd, const void *buffer, size_t length)
{
    return syscall_result(linux_syscall(SYS_write, fd, (long)buffer, length, 0, 0, 0));
}

static void copy_forward(unsigned char *dest, const unsigned char *src, size_t length)
{
    for (size_t i = 0; i < length; i++)
        dest[i] = src[i];
}

void *memcpy(void *dest, const void *src, size_t length)
{
    copy_forward(dest, src, length);
    return dest;
}

void *memmove(void *dest, const void *src, size_t length)
{
    if ((uintptr_t)dest <= (uintptr_t)src) {
        copy_forward(dest, src, length);
    } else {
        unsigned char *d = dest;
        const unsigned char *s = src;
        while (length != 0) {
            --length;
            d[length] = s[length];
        }
    }
    return dest;
}

void *memset(void *dest, int value, size_t length)
{
    unsigned char *d = dest;
    for (size_t i = 0; i < length; i++)
        d[i] = (unsigned char)value;
    return dest;
}

static _Noreturn void exit_process(int status)
{
    linux_syscall(SYS_exit_group, status, 0, 0, 0, 0, 0);
    __builtin_trap();
}

_Noreturn void abort(void) { exit_process(134); }

extern void ocamlcc_module_init(void);

_Noreturn void ocamlcc_linux_start(const uintptr_t *initial_stack)
{
    const uintptr_t *env = initial_stack + initial_stack[0] + 2;
    while (*env != 0)
        env++;
    for (const uintptr_t *aux = env + 1; aux[0] != AT_NULL; aux += 2) {
        if (aux[0] == AT_PAGESZ)
            page_size = (long)aux[1];
    }
    if (page_size <= 0)
        abort();

    ocamlcc_module_init();
    exit_process(ocamlcc_get_exn() != 0 ? 1 : 0);
}
