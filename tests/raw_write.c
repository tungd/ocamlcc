/* Drive the real primitive with a short write followed by zero or an error. */
#include "../runtime/arc.h"
#include <assert.h>
#include <errno.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

extern int64_t ocamlcc_raw_fd_write(int64_t, int64_t, int64_t, int64_t);

static const char *start;
static int calls;
static int second;

static int64_t tagged(int64_t n) { return 2 * n + 1; }

int64_t scripted_write(int fd, const void *buf, size_t len)
{
    assert(fd == 7);
    if (++calls == 1) {
        assert(buf == start && len == 5);
        return 2;
    }
    /* Reject a retry at the same offset without hanging the test. */
    assert(calls == 2 && buf == start + 2 && len == 3);
    errno = EBADF;
    return second;
}

int main(void)
{
    int64_t before = arc_live_objects();
    char *buffer = arc_alloc_bytes(8);
    start = buffer + 1;
    const int64_t bytes = (int64_t)(uintptr_t)buffer;
    ocamlcc_raw_fd_write(tagged(7), bytes, tagged(8), tagged(0));
    assert(calls == 0 && !ocamlcc_get_exn());
    const int responses[] = {0, -1, 3};
    for (size_t i = 0; i < sizeof(responses) / sizeof(*responses); ++i) {
        calls = 0;
        second = responses[i];
        ocamlcc_raw_fd_write(tagged(7), bytes, tagged(1), tagged(5));
        assert(calls == 2);
        int64_t exn = ocamlcc_get_exn();
        assert((exn != 0) == (second <= 0));
        if (exn) {
            char message[512];
            ocamlcc_format_exn(exn, message, sizeof(message));
            assert(strstr(message, "Sys_error") && strstr(message, strerror(second ? EBADF : EIO)));
            ocamlcc_set_exn(0);
            arc_release_val(exn);
        }
    }
    arc_release(buffer);
    assert(arc_live_objects() == before);
    puts("Raw writes stop on zero progress and preserve the remaining slice");
    return 0;
}
