/* Native ARC port of alcotest's C stubs (alcotest_stubs.c upstream).
 *
 * Three entry points are bound by the alcotest package: terminal
 * dimensions via TIOCGWINSZ, and the before/after output-capture hooks
 * that redirect stdout/stderr into the test output channel.  Channels
 * are CamlinternalChannel records whose first field is the fd.
 *
 * Failures raise Sys_error using the runtime's own predef-exception
 * construction (the primitives.c raise_sys_error_cstr shape). */
#include "arc.h"

#include <errno.h>
#include <fcntl.h>
#include <stdlib.h>
#include <string.h>
#include <sys/ioctl.h>
#include <unistd.h>

typedef int64_t value;

extern const void *ocamlcc_global_Sys_error;

static value integer(int64_t n) { return (value)(((uint64_t)n << 1) | 1); }
static int number(value v) { return (int)(v >> 1); }

static value boxed(unsigned tag, value field)
{
    value *box = arc_alloc(tag, 1, sizeof *box);
    *box = field;
    return (value)(uintptr_t)box;
}

static value copy_string(const void *source, size_t length)
{
    char *buffer = arc_alloc_bytes(length);
    memcpy(buffer, source, length);
    return (value)(uintptr_t)buffer;
}

static int channel_fd(value channel)
{
    const value *fields = (const value *)(uintptr_t)channel;
    return number(fields[0]);
}

static value raise_sys_error(const char *message)
{
    size_t len = strlen(message);
    value text = copy_string(message, len);
    int64_t *blk = (int64_t *)arc_alloc(0u, 2u, 16u);
    blk[0] = (int64_t)(uintptr_t)ocamlcc_global_Sys_error;
    blk[1] = (int64_t)(uintptr_t)text;
    ocamlcc_set_exn((int64_t)(uintptr_t)blk);
    return integer(0);
}

value ocaml_alcotest_get_terminal_dimensions(value unit)
{
    (void)unit;
    struct winsize ws;
    int fd = open("/dev/tty", O_RDONLY | O_NONBLOCK | O_CLOEXEC);
    if (fd < 0)
        return integer(0); /* None */
    int rc = ioctl(fd, TIOCGWINSZ, &ws);
    close(fd);
    if (rc == -1)
        return integer(0); /* None */
    value *pair = arc_alloc(0, 2, 2 * sizeof *pair);
    pair[0] = integer(ws.ws_row);
    pair[1] = integer(ws.ws_col);
    value some = boxed(0, (value)(uintptr_t)pair);
    return some;
}

static int saved_stdout = -1;
static int saved_stderr = -1;

value alcotest_before_test(value voutput, value vstdout, value vstderr)
{
    int output_fd = channel_fd(voutput);
    int stdout_fd = channel_fd(vstdout);
    int stderr_fd = channel_fd(vstderr);
    int fd = dup(stdout_fd);
    if (fd == -1)
        return raise_sys_error(strerror(errno));
    saved_stdout = fd;
    fd = dup(stderr_fd);
    if (fd == -1)
        return raise_sys_error(strerror(errno));
    saved_stderr = fd;
    if (dup2(output_fd, stdout_fd) == -1)
        return raise_sys_error(strerror(errno));
    if (dup2(output_fd, stderr_fd) == -1)
        return raise_sys_error(strerror(errno));
    return integer(0); /* Val_unit */
}

value alcotest_after_test(value vstdout, value vstderr)
{
    int stdout_fd = channel_fd(vstdout);
    int stderr_fd = channel_fd(vstderr);
    if (dup2(saved_stdout, stdout_fd) == -1)
        return raise_sys_error(strerror(errno));
    if (dup2(saved_stderr, stderr_fd) == -1)
        return raise_sys_error(strerror(errno));
    if (close(saved_stdout) == -1)
        return raise_sys_error(strerror(errno));
    if (close(saved_stderr) == -1)
        return raise_sys_error(strerror(errno));
    saved_stdout = -1;
    saved_stderr = -1;
    return integer(0); /* Val_unit */
}
