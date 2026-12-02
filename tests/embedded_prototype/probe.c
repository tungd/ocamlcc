#include "arc.h"

#if defined(__ZEPHYR__)
#include <zephyr/sys/printk.h>
#define report printk
#else
#include <stdio.h>
#define report printf
#endif

#if defined(PICO_ON_DEVICE)
#include "pico/stdlib.h"
#endif

static int check(int32_t input, int32_t expected)
{
    int32_t observed = embedded_score(input);
    unsigned live = arc_measure().live;
    if (observed != expected || live != 0) {
        report("ARC probe FAIL input=%ld expected=%ld observed=%ld live=%u\n",
               (long)input, (long)expected, (long)observed, live);
        return 0;
    }
    return 1;
}

int main(void)
{
#if defined(PICO_ON_DEVICE)
    stdio_init_all();
#endif
    enum { cases = 512 };
    for (int32_t input = -cases / 2; input < cases / 2; ++input)
        if (!check(input, 6 * input + 3))
            return 1;

    if (!check(INT32_C(1073741823), -3) || !check(-INT32_C(1073741824), 3))
        return 1;

    struct arc_stats stats = arc_measure();
    int passed = stats.allocations == cases + 2 && stats.retains == cases + 2 &&
                 stats.peak == 1 && stats.live == 0;
    report("ARC probe %s calls=%u allocations=%u retains=%u peak=%u live=%u arena_bytes=%u\n",
           passed ? "PASS" : "FAIL", cases + 2u, stats.allocations, stats.retains,
           stats.peak, stats.live, stats.arena_bytes);
    return passed ? 0 : 1;
}
