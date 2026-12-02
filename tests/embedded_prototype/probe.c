#include "filter.h"
#include "score_generated.h"

#include <stddef.h>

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
    int32_t observed = ocamlcc_embedded_to_int(ocamlcc_embedded_Score_run(ocamlcc_embedded_int((uint32_t)input)));
    unsigned live = ocamlcc_embedded_measure().live;
    if (observed != expected || live != 0) {
        report("ARC probe FAIL input=%ld expected=%ld observed=%ld live=%u\n",
               (long)input, (long)expected, (long)observed, live);
        return 0;
    }
    return 1;
}

static bool replay_filter(void)
{
    static const struct { int32_t sample; bool active; } trace[] = {
        {-11, false}, {-10, false}, {0, false}, {19, false}, {20, true},
        {19, true}, {0, true}, {-9, true}, {-10, false}, {20, true}, {-11, false},
        {-INT32_C(1073741824), false}, {INT32_C(1073741823), true},
        {-INT32_C(1073741824), false},
    };
    embedded_filter sensor = NULL, other = NULL;
    bool active = true;
    if (embedded_filter_step(&sensor, 0, &active) || !active ||
        embedded_filter_create(&sensor, 20, -10) || sensor != NULL ||
        !embedded_filter_create(&sensor, -10, 20) ||
        embedded_filter_create(&sensor, 0, 10) ||
        !embedded_filter_create(&other, 5, 10) ||
        !embedded_filter_step(&other, 10, &active) || !active ||
        embedded_filter_step(&sensor, INT32_MAX, &active) || !active)
        return false;

    enum { repeats = 32, samples = sizeof(trace) / sizeof(trace[0]) };
    unsigned allocs_before = ocamlcc_embedded_measure().allocations;
    for (unsigned repeat = 0; repeat < repeats; ++repeat) {
        for (unsigned i = 0; i < samples; ++i) {
            if (!embedded_filter_step(&sensor, trace[i].sample, &active) ||
                active != trace[i].active || ocamlcc_embedded_measure().live != 2) {
                report("ARC probe FAIL filter sample=%ld expected=%u observed=%u live=%u\n",
                       (long)trace[i].sample, (unsigned)trace[i].active, (unsigned)active,
                       ocamlcc_embedded_measure().live);
                return false;
            }
        }
    }
    /* Each step reuses the state slot in place, allocating only the 2-tuple. */
    if (ocamlcc_embedded_measure().allocations - allocs_before != repeats * samples) {
        report("ARC probe FAIL reuse allocations=%u expected=%u\n",
               ocamlcc_embedded_measure().allocations - allocs_before, repeats * samples);
        return false;
    }

    embedded_filter_destroy(&sensor);
    embedded_filter_destroy(&sensor);
    if (sensor != NULL || ocamlcc_embedded_measure().live != 1 ||
        !embedded_filter_step(&other, 6, &active) || !active ||
        !embedded_filter_step(&other, 5, &active) || active)
        return false;
    embedded_filter_destroy(&other);
    struct ocamlcc_embedded_stats stats = ocamlcc_embedded_measure();
    report("Filter replay samples=%u peak=%u live=%u peak_bytes=%u arena_bytes=%u\n",
           repeats * samples, stats.peak, stats.live, stats.peak_bytes, stats.arena_bytes);
    return other == NULL && stats.live == 0;
}

static bool filter_capacity(void)
{
    /* Eight arena slots with one left for the result tuple (state reuses in place). */
    embedded_filter sensors[8] = {NULL};
    for (unsigned i = 0; i < 7; ++i)
        if (!embedded_filter_create(&sensors[i], 0, 10))
            return false;
    bool active = false;
    if (embedded_filter_create(&sensors[7], 0, 10) || sensors[7] != NULL ||
        !embedded_filter_step(&sensors[0], 10, &active) || !active)
        return false;
    for (unsigned i = 0; i < 7; ++i)
        embedded_filter_destroy(&sensors[i]);
    return ocamlcc_embedded_measure().live == 0;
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

    struct ocamlcc_embedded_stats stats = ocamlcc_embedded_measure();
    if (stats.allocations != cases + 2 || stats.retains != cases + 2 ||
        stats.peak != 1 || stats.live != 0 || !replay_filter() || !filter_capacity()) {
        report("ARC probe FAIL fixture invariant\n");
        return 1;
    }

    stats = ocamlcc_embedded_measure();
    report("ARC probe PASS arithmetic_calls=%u peak=%u live=%u peak_bytes=%u arena_bytes=%u\n",
           cases + 2u, stats.peak, stats.live, stats.peak_bytes, stats.arena_bytes);
    return 0;
}
