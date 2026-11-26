/*
 * Native ARC port of matrix's terminal_stubs.c (upstream uses the
 * upstream-runtime caml headers and caml/unixsupport.h's uerror).
 *
 * Four entry points bound by the matrix terminal package: terminal
 * dimensions via TIOCGWINSZ, a POSIX no-op VT-enable, and the IEXTEN
 * line-discipline flag get/set that Unix.terminal_io cannot represent.
 *
 * Upstream raises Unix_error on tcgetattr/tcsetattr failure; this port
 * raises Failure with the operation name (the runtime's predef-exception
 * construction), which callers of Matrix.Terminal treat identically for
 * the non-tty case. */
#include "arc.h"

#include <errno.h>
#include <string.h>
#include <sys/ioctl.h>
#include <termios.h>
#include <unistd.h>

typedef int64_t value;

extern const void *ocamlcc_global_Failure;

static value integer(int64_t n) { return (value)(((uint64_t)n << 1) | 1); }
static int number(value v) { return (int)(v >> 1); }

static value stub_text(const char *s)
{
    size_t len = strlen(s);
    char *p = (char *)(uintptr_t)arc_alloc_bytes(len);
    memcpy(p, s, len);
    return (value)(uintptr_t)p;
}

static void stub_failwith(const char *msg)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 2u, 16u);
    blk[0] = (int64_t)(uintptr_t)ocamlcc_global_Failure;
    blk[1] = (int64_t)(uintptr_t)stub_text(msg);
    ocamlcc_set_exn((int64_t)(uintptr_t)blk);
}

value terminal_get_size(value fd_val)
{
    int fd = number(fd_val);
    int width = 80, height = 24;
    struct winsize ws;
    if (ioctl(fd, TIOCGWINSZ, &ws) == 0) {
        width = ws.ws_col;
        height = ws.ws_row;
    }
    if (width <= 0 || height <= 0) {
        width = 80;
        height = 24;
    }
    int64_t *result = (int64_t *)(uintptr_t)arc_alloc(0u, 2u, 16u);
    result[0] = integer(width);
    result[1] = integer(height);
    return (value)(uintptr_t)result;
}

value terminal_enable_vt(value fd_val)
{
    (void)fd_val;
    /* VT processing is always on for POSIX terminals; the Windows console
       path is not applicable. */
    return integer(0);
}

value terminal_get_iexten(value fd_val)
{
    struct termios tio;
    if (tcgetattr(number(fd_val), &tio) != 0) {
        stub_failwith("tcgetattr");
        return integer(0);
    }
    return integer((tio.c_lflag & IEXTEN) != 0);
}

value terminal_set_iexten(value fd_val, value on_val)
{
    int fd = number(fd_val);
    struct termios tio;
    if (tcgetattr(fd, &tio) != 0) {
        stub_failwith("tcgetattr");
        return integer(0);
    }
    if (number(on_val) != 0)
        tio.c_lflag |= IEXTEN;
    else
        tio.c_lflag &= ~(tcflag_t)IEXTEN;
    if (tcsetattr(fd, TCSANOW, &tio) != 0) {
        stub_failwith("tcsetattr");
        return integer(0);
    }
    return integer(0);
}
