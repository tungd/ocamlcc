/* Bacon–Rajan trial deletion and cycle-root management. */
#include "arc_internal.h"

/* Retain reusable collector scratch buffers up to 4 MiB each to avoid
 * per-collection mmap/munmap/memset overhead. Protected by g_cc_collect_lock. */
#define CC_SCRATCH_MAX_BYTES (4u * 1024u * 1024u)

/* Shards hold a list of slabs marked since the last trial. Individually
 * mapped objects use indexed vectors. Under the mutator gate we append
 * the marked slots to those vectors for the duration of the trial. */
#define CC_SHARDS SLAB_ARENAS
#ifdef OCAMLCC_FREESTANDING
#define CC_SHARD_RETAIN_MAX_BYTES CC_SCRATCH_MAX_BYTES
#else
#define CC_SHARD_RETAIN_MAX_BYTES (128u * 1024u)
#endif

typedef struct __attribute__((aligned(64))) CCShard {
#ifndef OCAMLCC_FREESTANDING
    ArcSpinLock lock;
#endif
    CCVec roots;
    SlabPage *pages;
} CCShard;

ArcSpinLock g_cc_lock = { 0u }; /* protects finalizers; ordered before g_cc_shards[] */
static ArcSpinLock g_cc_collect_lock = { 0u };
static CCShard g_cc_shards[CC_SHARDS];

static inline CCShard *cc_shard_for(const ArcHeader *hdr)
{
#ifdef OCAMLCC_FREESTANDING
    (void)hdr;
    return &g_cc_shards[0];
#else
    return &g_cc_shards[arc_pointer_hash((uintptr_t)hdr >> 12) & (CC_SHARDS - 1u)];
#endif
}

static inline void cc_shard_lock(CCShard *sh)
{
#ifndef OCAMLCC_FREESTANDING
    arc_lock(&sh->lock);
#else
    (void)sh;
#endif
}

static inline void cc_shard_unlock(CCShard *sh)
{
#ifndef OCAMLCC_FREESTANDING
    arc_unlock(&sh->lock);
#else
    (void)sh;
#endif
}

static void cc_lock_all_shards(void)
{
    for (size_t s = 0; s < CC_SHARDS; s++)
        cc_shard_lock(&g_cc_shards[s]);
}

static void cc_unlock_all_shards(void)
{
    for (size_t s = CC_SHARDS; s > 0; s--)
        cc_shard_unlock(&g_cc_shards[s - 1u]);
}

/* Only the first registration on a slab since the last trial takes the
 * lock. Empty slabs unlink before reset or unmap. Lock order is always
 * slab class -> shard, never the reverse (trials use PAL scratch storage). */
void cc_queue_slab(SlabPage *s)
{
    CCShard *sh = &g_cc_shards[s->arena];
    cc_shard_lock(sh);
    if (!atomic_load_explicit(&s->queued, memory_order_relaxed)) {
        s->cc_prev = NULL;
        s->cc_next = sh->pages;
        if (sh->pages)
            sh->pages->cc_prev = s;
        sh->pages = s;
        atomic_store_explicit(&s->queued, 1u, memory_order_release);
    }
    cc_shard_unlock(sh);
}

static void cc_unlink_slab(CCShard *sh, SlabPage *s)
{
    if (s->cc_prev)
        s->cc_prev->cc_next = s->cc_next;
    else
        sh->pages = s->cc_next;
    if (s->cc_next)
        s->cc_next->cc_prev = s->cc_prev;
    atomic_store_explicit(&s->queued, 0u, memory_order_release);
}

void cc_unqueue_slab(SlabPage *s)
{
    CCShard *sh = &g_cc_shards[s->arena];
    cc_shard_lock(sh);
    if (atomic_load_explicit(&s->queued, memory_order_relaxed))
        cc_unlink_slab(sh, s);
    cc_shard_unlock(sh);
}

static void cc_take_slab_roots(CCShard *sh)
{
    while (sh->pages) {
        SlabPage *s = sh->pages;
        for (size_t i = 0; i < SLAB_ROOT_WORDS; i++) {
            uint64_t bits = atomic_load_explicit(&s->roots[i], memory_order_relaxed);
            if (!bits)
                continue;
            atomic_store_explicit(&s->roots[i], 0, memory_order_relaxed);
            do {
                size_t slot = i * 64u + __builtin_ctzll(bits);
                ccvec_push(&sh->roots, (ArcHeader *)((char *)s + slot * sizeof(ArcHeader)));
                bits &= bits - 1;
            } while (bits);
        }
        cc_unlink_slab(sh, s);
    }
}

int64_t cc_root_count(void)
{
    int64_t count = 0;
    for (size_t i = 0; i < CC_SHARDS; i++) {
        CCShard *sh = &g_cc_shards[i];
        cc_shard_lock(sh);
        count += (int64_t)sh->roots.len;
        for (SlabPage *s = sh->pages; s; s = s->cc_next)
            for (size_t j = 0; j < SLAB_ROOT_WORDS; j++) {
                uint64_t bits = atomic_load_explicit(&s->roots[j], memory_order_relaxed);
                for (; bits; bits &= bits - 1)
                    count++;
            }
        cc_shard_unlock(sh);
    }
    return count;
}

void ccvec_push(CCVec *v, ArcHeader *h)
{
    if (v->len == v->cap) {
        size_t new_bytes =
            (v->alloc_bytes == 0u) ? (size_t)LARGE_PAGE_ALIGN : (v->alloc_bytes * 2u);
        ArcHeader **nd = (ArcHeader **)pal_page_alloc(new_bytes);
        if (nd == NULL)
            pal_abort();
        if (v->data != NULL) {
            pal_memcpy(nd, v->data, v->len * sizeof(ArcHeader *));
            pal_page_free(v->data, v->alloc_bytes);
        }
        v->data = nd;
        v->alloc_bytes = new_bytes;
        v->cap = new_bytes / sizeof(ArcHeader *);
    }
    v->data[v->len++] = h;
}

void ccvec_free(CCVec *v)
{
    if (v->data != NULL)
        pal_page_free(v->data, v->alloc_bytes);
    *v = (CCVec){0};
}

void cc_large_root_add(ArcHeader *hdr)
{
    CCShard *sh = cc_shard_for(hdr);
    cc_shard_lock(sh);
    if ((atomic_load_explicit(&hdr->reserved, memory_order_relaxed) & CC_BUFFERED) != 0u) {
        cc_shard_unlock(sh);
        return;
    }
    if (sh->roots.len >= CC_MAX_ROOTS) {
        cc_shard_unlock(sh);
        return;
    }
    uint32_t idx = (uint32_t)sh->roots.len;
    ccvec_push(&sh->roots, hdr);
    atomic_store_explicit(
        &hdr->reserved,
        (atomic_load_explicit(&hdr->reserved, memory_order_relaxed) & CC_COLOR_MASK) |
            CC_BUFFERED | (idx << CC_INDEX_SHIFT),
        memory_order_relaxed);
    cc_shard_unlock(sh);
}

void cc_large_root_remove(ArcHeader *hdr)
{
    CCShard *sh = cc_shard_for(hdr);
    cc_shard_lock(sh);
    uint32_t state = atomic_load_explicit(&hdr->reserved, memory_order_relaxed);
    if ((state & CC_BUFFERED) == 0u || !is_cycle_candidate_obj(hdr)) {
        cc_shard_unlock(sh);
        return;
    }
    uint32_t idx = state >> CC_INDEX_SHIFT;
    uint32_t last = (uint32_t)--sh->roots.len;
    if (idx != last) {
        ArcHeader *moved = sh->roots.data[last];
        sh->roots.data[idx] = moved;
        /* release_subtree reads reserved lock-free on other threads, so this
         * swap-move rewrite must be an atomic store to stay C11-defined. */
        atomic_store_explicit(
            &moved->reserved,
            (atomic_load_explicit(&moved->reserved, memory_order_relaxed) & CC_COLOR_MASK) |
                CC_BUFFERED | (idx << CC_INDEX_SHIFT),
            memory_order_relaxed);
    }
    atomic_fetch_and_explicit(&hdr->reserved, CC_COLOR_MASK, memory_order_relaxed);
    cc_shard_unlock(sh);
}

void cc_visit_children(ArcHeader *hdr, CcChildFn fn, void *ctx)
{
    uint16_t tag = hdr->tag;
    if (tag == ARC_TAG_PAP) {
        ArcPap *p = (ArcPap *)(hdr + 1);
        fn((int64_t)(uintptr_t)p->orig, ctx);
        uint64_t n = p->n_applied;
        for (uint64_t i = 0; i < n; i++)
            fn(p->args[i], ctx);
    } else if (tag == (uint16_t)ARC_TAG_FIBER) {
        fiber_visit_owned_values((Fiber *)(hdr + 1), fn, ctx);
    } else {
        ArcWordChildren children = arc_word_children(hdr, hdr + 1);
        for (uint32_t i = 0; i < children.count; i++)
            fn(children.words[i], ctx);
    }
}

static ArcHeader *cc_trial_child(int64_t val, int include_leaves)
{
    if (!is_heap_ptr(val))
        return NULL;
    ArcHeader *chdr = (ArcHeader *)(uintptr_t)val - 1;
    if (include_leaves)
        return atomic_load_explicit(&chdr->refcount, memory_order_relaxed) == ARC_IMMORTAL
            ? NULL : chdr;
    return is_cycle_candidate_obj(chdr) ? chdr : NULL;
}

typedef struct TrialEntry {
    ArcHeader *hdr;
    int64_t    rc;
    uint32_t   color;
    uint32_t   gen;
} TrialEntry;

typedef struct TrialMap {
    TrialEntry *entries;
    size_t      cap;
    size_t      len;
    size_t      alloc_bytes;
    uint32_t    gen;
    int         include_leaves;
} TrialMap;

static CCVec ccvec_clear(CCVec *v, size_t max_bytes)
{
    v->len = 0;
    if (v->alloc_bytes <= max_bytes)
        return (CCVec){0};
    CCVec detached = *v;
    *v = (CCVec){0};
    return detached;
}

static TrialMap g_cc_tm;
enum ScratchList { SCAN, BLACK, DEAD, LEAVES, SCRATCH_LISTS };
static CCVec scratch[SCRATCH_LISTS];

static void trial_reset(TrialMap *tm)
{
    tm->len = 0;
    tm->include_leaves = 0;
    tm->gen++;
    if (tm->gen == 0u) {
        tm->gen = 1u;
        if (tm->entries != NULL)
            pal_memset(tm->entries, 0, tm->alloc_bytes);
    }
}

static void trial_reserve(TrialMap *tm, size_t entries)
{
    size_t new_cap = tm->cap == 0u ? 512u : tm->cap;
    while (entries * 3u > new_cap * 2u)
        new_cap *= 2u;
    if (new_cap == tm->cap)
        return;

    /* Round the mapping size independently of the power-of-two table. */
    size_t new_bytes =
        (new_cap * sizeof(TrialEntry) + (size_t)LARGE_PAGE_ALIGN - 1u) &
        ~((size_t)LARGE_PAGE_ALIGN - 1u);
    TrialEntry *ne = (TrialEntry *)pal_page_alloc(new_bytes);
    if (ne == NULL)
        pal_abort();
    pal_memset(ne, 0, new_bytes);
    if (tm->entries != NULL) {
        for (size_t i = 0; i < tm->cap; i++) {
            if (tm->entries[i].gen == tm->gen) {
                size_t j = arc_pointer_hash((uintptr_t)tm->entries[i].hdr) & (new_cap - 1u);
                while (ne[j].gen == tm->gen)
                    j = (j + 1u) & (new_cap - 1u);
                ne[j] = tm->entries[i];
            }
        }
        pal_page_free(tm->entries, tm->alloc_bytes);
    }
    tm->entries = ne;
    tm->cap = new_cap;
    tm->alloc_bytes = new_bytes;
}

static TrialEntry *trial_get(TrialMap *tm, ArcHeader *h)
{
    if (tm->entries == NULL || (tm->len + 1u) * 3u > tm->cap * 2u)
        trial_reserve(tm, tm->len + 1u);
    size_t mask = tm->cap - 1u;
    size_t j = arc_pointer_hash((uintptr_t)h) & mask;
    while (tm->entries[j].gen == tm->gen) {
        if (tm->entries[j].hdr == h)
            return &tm->entries[j];
        j = (j + 1u) & mask;
    }
    tm->entries[j].hdr = h;
    tm->entries[j].rc =
        (int64_t)atomic_load_explicit(&h->refcount, memory_order_acquire);
    tm->entries[j].color = CC_COLOR_BLACK;
    tm->entries[j].gen = tm->gen;
    tm->len++;
    return &tm->entries[j];
}

static void trial_free(TrialMap *tm)
{
    if (tm->entries != NULL)
        pal_page_free(tm->entries, tm->alloc_bytes);
}

typedef struct CCTrialCtx {
    TrialMap *tm;
    CCVec    *work;
    uint32_t  color;
    int       delta;
} CCTrialCtx;

static void cc_recolor_child(int64_t val, void *ctx)
{
    CCTrialCtx *trial = ctx;
    ArcHeader *child = cc_trial_child(val, trial->tm->include_leaves);
    if (child == NULL)
        return;
    TrialEntry *entry = trial_get(trial->tm, child);
    entry->rc += trial->delta;
    if (entry->color != trial->color) {
        entry->color = trial->color;
        ccvec_push(trial->work, child);
    }
}

static void cc_recolor(TrialMap *tm, CCVec *work, ArcHeader *root, uint32_t color, int delta)
{
    trial_get(tm, root)->color = color;
    ccvec_push(work, root);
    CCTrialCtx ctx = { tm, work, color, delta };
    while (work->len > 0u) {
        ArcHeader *current = work->data[--work->len];
        cc_visit_children(current, cc_recolor_child, &ctx);
    }
}

static void cc_scan_cb(int64_t val, void *ctx)
{
    CCTrialCtx *tc = (CCTrialCtx *)ctx;
    ArcHeader *chdr = cc_trial_child(val, tc->tm->include_leaves);
    if (chdr == NULL)
        return;
    TrialEntry *e = trial_get(tc->tm, chdr);
    if (e->color == CC_COLOR_GRAY)
        ccvec_push(tc->work, chdr);
}

static void cc_scan(TrialMap *tm, CCVec *scan_work, CCVec *black_work,
                    ArcHeader *start)
{
    if (trial_get(tm, start)->color != CC_COLOR_GRAY)
        return;
    ccvec_push(scan_work, start);
    CCTrialCtx tc = { .tm = tm, .work = scan_work };
    while (scan_work->len > 0u) {
        ArcHeader *cur = scan_work->data[--scan_work->len];
        TrialEntry *e = trial_get(tm, cur);
        if (e->color != CC_COLOR_GRAY)
            continue;
        if (e->rc > 0) {
            cc_recolor(tm, black_work, cur, CC_COLOR_BLACK, 1);
        } else {
            e->color = CC_COLOR_WHITE;
            cc_visit_children(cur, cc_scan_cb, &tc);
        }
    }
}

typedef struct CCWhiteCtx {
    TrialMap *tm;
    CCVec    *work;
    CCVec    *dead;
} CCWhiteCtx;

static void cc_collect_white_cb(int64_t val, void *ctx)
{
    ArcHeader *chdr = cc_trial_child(val, 0);
    if (chdr == NULL)
        return;
    CCWhiteCtx *wc = (CCWhiteCtx *)ctx;
    TrialEntry *e = trial_get(wc->tm, chdr);
    if (e->color == CC_COLOR_WHITE) {
        e->color = CC_COLOR_DEAD;
        ccvec_push(wc->work, chdr);
        ccvec_push(wc->dead, chdr);
    }
}

static void cc_collect_white(TrialMap *tm, CCVec *work, CCVec *dead,
                             ArcHeader *start)
{
    TrialEntry *se = trial_get(tm, start);
    if (se->color != CC_COLOR_WHITE)
        return;
    CCWhiteCtx wc = { tm, work, dead };
    se->color = CC_COLOR_DEAD;
    ccvec_push(work, start);
    ccvec_push(dead, start);
    while (work->len > 0u) {
        ArcHeader *cur = work->data[--work->len];
        cc_visit_children(cur, cc_collect_white_cb, &wc);
    }
}

static void finalizers_mark(TrialMap *tm, CCVec *work)
{
    for (Finalizer *f = finalizers; f != NULL; f = f->next) {
        TrialEntry *e = trial_get(tm, finalizer_target(f));
        e->rc--;
        if (e->color == CC_COLOR_BLACK)
            cc_recolor(tm, work, finalizer_target(f), CC_COLOR_GRAY, -1);
    }
}

static bool unreachable_target(Finalizer *f, void *context)
{
    return trial_get(context, finalizer_target(f))->color == CC_COLOR_WHITE;
}

/* Preserve registration order in the ready list. Snapshot eligibility for
 * every target before restoring any pins, including targets in one cycle. */
static void finalizers_claim(TrialMap *tm, CCVec *work, CCVec *black_work)
{
    for (Finalizer *f = finalizers; f != NULL; f = f->next)
        cc_scan(tm, work, black_work, finalizer_target(f));

    Finalizer *ready = claim_finalizers(&finalizers, unreachable_target, tm);
    for (Finalizer *f = ready; f != NULL; f = f->next) {
        if (trial_get(tm, finalizer_target(f))->color == CC_COLOR_WHITE)
            cc_recolor(tm, black_work, finalizer_target(f), CC_COLOR_BLACK, 1);
    }
    append_pending(ready);
}

typedef struct { TrialMap *tm; CCVec *values; } OutgoingEdges;

static void cc_collect_outgoing_cb(int64_t val, void *ctx)
{
    if (!is_heap_ptr(val))
        return;
    ArcHeader *chdr = (ArcHeader *)(uintptr_t)val - 1;
    if (atomic_load_explicit(&chdr->refcount, memory_order_relaxed) == ARC_IMMORTAL)
        return;
    OutgoingEdges *out = ctx;
    if (!is_cycle_candidate_obj(chdr) || trial_get(out->tm, chdr)->color != CC_COLOR_DEAD)
        ccvec_push(out->values, (ArcHeader *)(uintptr_t)val);
}

/* Number reclaimed, or -1 when another mutator prevents a trial. */
int64_t collect_cycles(int discover_finalizers)
{
    if (tls_os_mutator_active != 0) {
        /* Inside an active FFI mutator call: never block on g_cc_collect_lock
           (an external collector may hold it waiting for us to exit), and
           skip if other FFI mutator threads are active. */
        if (!arc_trylock(&g_cc_collect_lock))
            return -1;
    } else {
        arc_lock(&g_cc_collect_lock);
    }

    atomic_store_explicit(&g_cc_waiting, 1, memory_order_seq_cst);
    if (tls_os_mutator_active != 0) {
        if (atomic_load_explicit(&g_active_mutators, memory_order_seq_cst) > 1) {
            atomic_store_explicit(&g_cc_waiting, 0, memory_order_release);
            arc_unlock(&g_cc_collect_lock);
            return -1;
        }
    } else {
        while (atomic_load_explicit(&g_active_mutators, memory_order_seq_cst) > 0)
            cpu_relax();
    }

    arc_lock(&g_cc_lock);
    cc_lock_all_shards();
    size_t total_roots = 0;
    for (size_t s = 0; s < CC_SHARDS; s++) {
        cc_take_slab_roots(&g_cc_shards[s]);
        total_roots += g_cc_shards[s].roots.len;
    }
    CCVec drop_roots[CC_SHARDS] = {0};
    if (total_roots == 0u && !(discover_finalizers && finalizers != NULL)) {
        for (size_t s = 0; s < CC_SHARDS; s++)
            drop_roots[s] = ccvec_clear(&g_cc_shards[s].roots, CC_SHARD_RETAIN_MAX_BYTES);
        cc_unlock_all_shards();
        arc_unlock(&g_cc_lock);
        atomic_store_explicit(&g_cc_waiting, 0, memory_order_release);
        arc_unlock(&g_cc_collect_lock);
        for (size_t s = 0; s < CC_SHARDS; s++)
            ccvec_free(&drop_roots[s]);
        return 0;
    }

    trial_reset(&g_cc_tm);
    if (total_roots != 0u)
        trial_reserve(&g_cc_tm, total_roots);
    /* The normal cycle trial omits leaves. A registered leaf can also be
     * unreachable via a dying parent, so account for incoming edges to
     * leaves during discovery. The sweep still reclaims them by ARC. */
    if (discover_finalizers) {
        for (Finalizer *f = finalizers; f != NULL; f = f->next) {
            if (!is_cycle_candidate_obj(finalizer_target(f))) {
                g_cc_tm.include_leaves = 1;
                break;
            }
        }
    }
    for (size_t s = 0; s < CC_SHARDS; s++) {
        for (size_t i = 0; i < g_cc_shards[s].roots.len; i++) {
            ArcHeader *r = g_cc_shards[s].roots.data[i];
            if (trial_get(&g_cc_tm, r)->color == CC_COLOR_BLACK)
                cc_recolor(&g_cc_tm, &scratch[SCAN], r, CC_COLOR_GRAY, -1);
        }
    }

    if (discover_finalizers)
        finalizers_mark(&g_cc_tm, &scratch[SCAN]);

    for (size_t s = 0; s < CC_SHARDS; s++) {
        for (size_t i = 0; i < g_cc_shards[s].roots.len; i++)
            cc_scan(&g_cc_tm, &scratch[SCAN], &scratch[BLACK], g_cc_shards[s].roots.data[i]);
    }

    if (discover_finalizers)
        finalizers_claim(&g_cc_tm, &scratch[SCAN], &scratch[BLACK]);

    for (size_t s = 0; s < CC_SHARDS; s++) {
        for (size_t i = 0; i < g_cc_shards[s].roots.len; i++) {
            ArcHeader *r = g_cc_shards[s].roots.data[i];
            if (trial_get(&g_cc_tm, r)->color == CC_COLOR_WHITE)
                cc_collect_white(&g_cc_tm, &scratch[SCAN], &scratch[DEAD], r);
            atomic_fetch_and_explicit(&r->reserved, CC_COLOR_MASK, memory_order_relaxed);
        }
        drop_roots[s] = ccvec_clear(&g_cc_shards[s].roots, CC_SHARD_RETAIN_MAX_BYTES);
    }

    OutgoingEdges outgoing = { &g_cc_tm, &scratch[LEAVES] };
    for (size_t i = 0; i < scratch[DEAD].len; i++) {
        ArcHeader *w = scratch[DEAD].data[i];
        if (might_be_weak_target(w))
            clear_weak_target(w);
        if (w->tag == ARC_TAG_FIBER)
            fiber_collect_dead((Fiber *)(w + 1), cc_collect_outgoing_cb, &outgoing);
        else
            cc_visit_children(w, cc_collect_outgoing_cb, &outgoing);
    }

    cc_unlock_all_shards();
    arc_unlock(&g_cc_lock);

    defer_foreign_releases();
    for (size_t i = 0; i < scratch[LEAVES].len; i++)
        arc_release((void *)scratch[LEAVES].data[i]);
    for (size_t i = 0; i < scratch[DEAD].len; i++) {
        account_dead_object(scratch[DEAD].data[i]);
        slab_free(scratch[DEAD].data[i]);
    }

    int64_t reclaimed = (int64_t)scratch[DEAD].len;

    /* Detach oversized scratch mappings before releasing the collector lock
     * so munmap runs outside the stop-the-world pause. */
    TrialMap drop_tm = {0};
    CCVec drop[SCRATCH_LISTS] = {0};
    if (g_cc_tm.alloc_bytes > CC_SCRATCH_MAX_BYTES) {
        drop_tm = g_cc_tm;
        g_cc_tm = (TrialMap){0};
    }
    for (size_t i = 0; i < SCRATCH_LISTS; i++)
        drop[i] = ccvec_clear(&scratch[i], CC_SCRATCH_MAX_BYTES);

    atomic_store_explicit(&g_cc_waiting, 0, memory_order_release);
    arc_unlock(&g_cc_collect_lock);
    for (size_t s = 0; s < CC_SHARDS; s++)
        ccvec_free(&drop_roots[s]);
    trial_free(&drop_tm);
    for (size_t i = 0; i < SCRATCH_LISTS; i++)
        ccvec_free(&drop[i]);
    resume_foreign_releases();
    return reclaimed;
}

int64_t ocamlcc_arc_collect(int64_t unit)
{
    (void)unit;
    int64_t reclaimed = collect_cycles(0);
    slab_drain_local_magazines();
    slab_trim_empty_slabs();
    return tag_int(reclaimed < 0 ? 0 : reclaimed);
}
