/* Exercise adjacent bits, duplicate registrations of a single object
 * and large-root vector swaps under ThreadSanitizer. */
#include "../runtime/arc.h"
#include <assert.h>
#include <pthread.h>
#include <sched.h>
#include <stdatomic.h>
#include <stdio.h>
#include <stdlib.h>

#define NUM_WORKERS 4

/* Allocate on one thread so that different workers update bits in the
 * same word. Keep an external reference until every worker has finished. */
enum { ROOTS = 4096 };
static void *roots[ROOTS];

static int64_t *scanned_array(uint32_t len)
{
    /* arc_alloc_array with an immediate initializer omits the scan bit. */
    int64_t *a = arc_alloc(ARC_TAG_ARRAY, 1, len * sizeof(*a));
    for (uint32_t i = 0; i < len; i++)
        a[i] = 1;
    return a;
}

static void *share_slab(void *arg)
{
    size_t lane = (uintptr_t)arg;
    int entered = arc_mutator_enter();
    for (size_t i = lane; i < ROOTS / 2; i += NUM_WORKERS) {
        arc_retain(roots[i]);
        arc_release(roots[i]);
    }
    for (size_t i = ROOTS / 2; i < ROOTS; i++) {
        arc_retain(roots[i]);
        arc_release(roots[i]);
    }
    arc_mutator_leave(entered);
    return NULL;
}

static void *clear_slab(void *arg)
{
    size_t lane = (uintptr_t)arg;
    int entered = arc_mutator_enter();
    for (size_t i = lane * 2; i < ROOTS; i += 2 * NUM_WORKERS)
        arc_release(roots[i]);
    arc_mutator_leave(entered);
    return NULL;
}

static void *drop_shared(void *arg)
{
    size_t lane = (uintptr_t)arg;
    int entered = arc_mutator_enter();
    for (size_t i = 0; i < ROOTS; i++)
        arc_release(roots[lane & 1 ? ROOTS - 1 - i : i]);
    arc_mutator_leave(entered);
    return NULL;
}

static void run_workers(void *(*worker)(void *))
{
    pthread_t threads[NUM_WORKERS];
    for (uintptr_t i = 0; i < NUM_WORKERS; i++)
        if (pthread_create(&threads[i], NULL, worker, (void *)i) != 0)
            abort();
    for (size_t i = 0; i < NUM_WORKERS; i++)
        if (pthread_join(threads[i], NULL) != 0)
            abort();
}

static void test_shared_slab(void)
{
    int64_t live = arc_live_objects();
    for (size_t i = 0; i < ROOTS; i++)
        roots[i] = scanned_array(1);
    run_workers(share_slab);
    assert(arc_memory_stats().cycle_roots == ROOTS);
    run_workers(clear_slab);
    assert(arc_memory_stats().cycle_roots == ROOTS / 2);
    assert(ocamlcc_arc_collect(1) == 1);
    assert(arc_memory_stats().cycle_roots == 0);
    for (size_t i = 1; i < ROOTS; i += 2)
        arc_release(roots[i]);
    assert(arc_live_objects() == live);

    /* No external owner this time. Whichever worker drops the last
     * reference must see all registrations, including large-root moves. */
    for (size_t i = 0; i < ROOTS; i++) {
        roots[i] = scanned_array(i % 32 == 0 ? 257 : 1);
        for (size_t j = 1; j < NUM_WORKERS; j++)
            arc_retain(roots[i]);
    }
    run_workers(drop_shared);
    assert(arc_memory_stats().cycle_roots == 0);
    assert(arc_live_objects() == live);
}

static _Atomic unsigned ready, running, done;

static void *race_worker(void *p)
{
    (void)p;
    for (unsigned i = 0; i < 4096; i++) {
        int entered = arc_mutator_enter();
        int64_t *arr = scanned_array(i % 64 == 63 ? 257 : 1);
        arc_retain(arr); /* rc 2 */
        arc_release(arr); /* rc 1: buffered as a cycle candidate */
        arc_mutator_leave(entered);
        /* Keep a strong reference across a possible trial. Force one
         * such trial before allowing any worker to drop its first root. */
        if (i == 0) {
            atomic_fetch_add(&ready, 1);
            while (!atomic_load(&running))
                sched_yield();
        }
        entered = arc_mutator_enter();
        arc_retain(arr);
        arc_release(arr); /* re-register if a trial cleared the flag */
        arc_release(arr); /* rc 0: retire the marked slot */
        arc_mutator_leave(entered);
    }
    atomic_fetch_add(&done, 1);
    return NULL;
}

int main(void)
{
    test_shared_slab();
    int64_t live = arc_live_objects();
    pthread_t workers[NUM_WORKERS];
    for (int i = 0; i < NUM_WORKERS; i++) {
        if (pthread_create(&workers[i], NULL, race_worker, NULL) != 0)
            return 1;
    }
    while (atomic_load(&ready) != NUM_WORKERS)
        sched_yield();
    assert(arc_memory_stats().cycle_roots == NUM_WORKERS);
    if (ocamlcc_arc_collect(1) != 1)
        return 1;
    assert(arc_memory_stats().cycle_roots == 0);
    atomic_store(&running, 1);
    /* Collect from outside the gate. A nested collector would just
     * skip trials while another thread was running as a mutator. */
    while (atomic_load(&done) != NUM_WORKERS) {
        if (ocamlcc_arc_collect(1) != 1)
            return 1;
        sched_yield();
    }
    for (int i = 0; i < NUM_WORKERS; i++)
        pthread_join(workers[i], NULL);
    assert(arc_live_objects() == live && arc_memory_stats().cycle_roots == 0);
    if (ocamlcc_arc_collect(1) != 1) {
        fputs("final collect failed\n", stderr);
        return 1;
    }
    puts("cc reserved race stress: done");
    return 0;
}
