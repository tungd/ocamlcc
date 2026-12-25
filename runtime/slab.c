/* Slab pages, per-arena/class locks, and size-class-scaled thread magazines. */
#include "arc_internal.h"

#ifdef OCAMLCC_FREESTANDING
#define SLAB_MAX_EMPTY_PER_CLASS 2u
#else
#define SLAB_MAX_EMPTY_PER_CLASS 8u
#endif

typedef struct __attribute__((aligned(64))) SlabClass {
#ifndef OCAMLCC_FREESTANDING
    ArcSpinLock lock;
#endif
    SlabPage   *partial;
    SlabPage   *full;
    SlabPage   *empty;
    uint32_t    slab_count;
    uint32_t    empty_count;
} SlabClass;

static SlabClass g_classes[SLAB_ARENAS][NUM_SIZE_CLASSES];

static inline void slab_lock(SlabClass *sc)
{
#ifndef OCAMLCC_FREESTANDING
    arc_lock(&sc->lock);
#else
    (void)sc;
#endif
}

static inline void slab_unlock(SlabClass *sc)
{
#ifndef OCAMLCC_FREESTANDING
    arc_unlock(&sc->lock);
#else
    (void)sc;
#endif
}

_Static_assert((SLAB_SIZE & (SLAB_SIZE - 1u)) == 0u,
               "Slab lookup requires power-of-two alignment");
_Static_assert((sizeof(SlabPage) % 16u) == 0u,
               "SlabPage header must preserve 16-byte slot alignment");

_Atomic int64_t g_active_slabs = 0;
static void slab_list_push(SlabPage **head, SlabPage *s)
{
    s->prev = NULL;
    s->next = *head;
    if (*head != NULL)
        (*head)->prev = s;
    *head = s;
}

static void slab_list_remove(SlabPage **head, SlabPage *s)
{
    if (s->prev != NULL)
        s->prev->next = s->next;
    else
        *head = s->next;
    if (s->next != NULL)
        s->next->prev = s->prev;
    s->prev = NULL;
    s->next = NULL;
}

static inline int slab_has_space(const SlabPage *s, uint32_t step)
{
    return s->free_list != NULL || s->bump_off + step <= SLAB_SIZE;
}

/* The magazine is empty on refill. Take returned slots first, then
 * reserve a contiguous run with one bump and one occupancy update. */
static uint32_t slab_refill(SlabPage *s, uint32_t step, ArcHeader **slots, uint32_t cap)
{
    uint32_t n = 0;
    FreeSlot *free = s->free_list;
    while (free != NULL && n < cap) {
        slots[n++] = (ArcHeader *)free;
        free = free->next;
    }
    s->free_list = free;
    if (n < cap) {
        uint32_t available = (SLAB_SIZE - s->bump_off) / step;
        uint32_t take = available < cap - n ? available : cap - n;
        uint8_t *base = (uint8_t *)s + s->bump_off;
        s->bump_off += take * step;
        n += take;
        /* Pop fresh slots in ascending address order. */
        for (uint32_t i = 0; i < take; i++)
            slots[n - 1u - i] = (ArcHeader *)(base + i * step);
    }
    s->used_slots += n;
    return n;
}

static inline void slab_reset_page(SlabPage *s, uint32_t arena, int cls)
{
    s->prev = NULL;
    s->next = NULL;
    s->free_list = NULL;
    s->cls = (uint32_t)cls;
    s->used_slots = 0u;
    s->bump_off = (uint32_t)sizeof(SlabPage);
    s->is_full = 0u;
    s->arena = arena;
    atomic_init(&s->queued, 0u);
    for (size_t i = 0; i < SLAB_ROOT_WORDS; i++)
        atomic_init(&s->roots[i], 0);
}

/* Keep counts and capacities together, and reserve each magazine only
 * its actual number of slots. No per-class allocations on the fast path. */
static void slab_init_magazines(SlabMagazine *magazines, ArcHeader **storage)
{
    size_t offset = 0;
    for (unsigned cls = 0; cls < NUM_SIZE_CLASSES; cls++) {
        uint32_t capacity = 512u >> (cls / 2u);
        if (offset + capacity > SLAB_MAGAZINE_SLOTS)
            pal_abort();
        magazines[cls] = (SlabMagazine){ storage + offset, 0u, capacity };
        offset += capacity;
    }
}

static ArcHeader *slab_alloc_shared(uint32_t arena, int cls, SlabMagazine *mag)
{
    SlabClass *sc = &g_classes[arena][cls];
    uint32_t step = k_class_sizes[cls];
#ifdef OCAMLCC_FREESTANDING
    static ArcHeader *single_slots[SLAB_MAGAZINE_SLOTS];
    if (!mag->slots)
        slab_init_magazines(single_magazines, single_slots);
#endif
    slab_lock(sc);
    while (sc->partial == NULL) {
        if (sc->empty != NULL) {
            SlabPage *reused = sc->empty;
            slab_list_remove(&sc->empty, reused);
            sc->empty_count--;
            slab_reset_page(reused, arena, cls);
            slab_list_push(&sc->partial, reused);
            sc->slab_count++;
            account_objects(&g_active_slabs, 1);
            break;
        }
        slab_unlock(sc);
        SlabPage *fresh = pal_page_alloc_aligned(SLAB_SIZE, SLAB_SIZE);
        if (fresh == NULL)
            pal_abort();
        slab_reset_page(fresh, arena, cls);
        slab_lock(sc);
        if (sc->partial == NULL) {
            slab_list_push(&sc->partial, fresh);
            sc->slab_count++;
            account_objects(&g_active_slabs, 1);
        } else {
            slab_unlock(sc);
            pal_page_free(fresh, SLAB_SIZE);
            slab_lock(sc);
        }
    }
    SlabPage *s = sc->partial;
    ArcHeader *single;
    ArcHeader **slots = mag ? mag->slots : &single;
    uint32_t n = slab_refill(s, step, slots, mag ? mag->capacity : 1u);
    if (mag)
        mag->count = n - 1u;
    if (!slab_has_space(s, step)) {
        slab_list_remove(&sc->partial, s);
        slab_list_push(&sc->full, s);
        s->is_full = 1u;
    }
    slab_unlock(sc);
    return slots[n - 1u];
}

/* Cached slots count as used until returned here. A cached or live slot
 * therefore pins its slab even if another thread frees its last live block. */
static SlabPage *slab_return_run(SlabClass *sc, SlabPage *s,
                                 ArcHeader *const *slots, uint32_t count)
{
    s->used_slots -= count;
    if (s->used_slots == 0u && atomic_load_explicit(&s->queued, memory_order_acquire))
        cc_unqueue_slab(s);
    if (s->used_slots == 0u && sc->slab_count > 1u) {
        if (s->is_full)
            slab_list_remove(&sc->full, s);
        else
            slab_list_remove(&sc->partial, s);
        sc->slab_count--;
        account_objects(&g_active_slabs, -1);
        if (sc->empty_count < SLAB_MAX_EMPTY_PER_CLASS) {
            slab_list_push(&sc->empty, s);
            sc->empty_count++;
            return NULL;
        }
        return s;
    }
    /* Avoid writing the free list of a page that is about to be reset. */
    if (s->used_slots == 0u) {
        s->free_list = NULL;
        s->bump_off = sizeof(SlabPage);
    } else {
        FreeSlot *head = s->free_list;
        for (uint32_t i = 0; i < count; i++) {
            FreeSlot *slot = (FreeSlot *)slots[i];
            slot->next = head;
            head = slot;
        }
        s->free_list = head;
    }
    if (s->is_full) {
        slab_list_remove(&sc->full, s);
        slab_list_push(&sc->partial, s);
        s->is_full = 0u;
    }
    return NULL;
}

static void slab_return_slots(int cls, ArcHeader *const *slots, uint32_t count)
{
    if (count == 0u)
        return;
    uint32_t cur_arena = slab_owner(slots[0])->arena;
    SlabClass *sc = &g_classes[cur_arena][cls];
    SlabPage *retired = NULL;
    slab_lock(sc);
    for (uint32_t i = 0; i < count; ) {
        uint32_t first = i++;
        SlabPage *owner = slab_owner(slots[first]);
        while (i < count && slab_owner(slots[i]) == owner)
            i++;
        if (SLAB_ARENAS > 1u && owner->arena != cur_arena) {
            slab_unlock(sc);
            cur_arena = owner->arena;
            sc = &g_classes[cur_arena][cls];
            slab_lock(sc);
        }
        SlabPage *s = slab_return_run(sc, owner, slots + first, i - first);
        if (s != NULL) {
            s->next = retired;
            retired = s;
        }
    }
    slab_unlock(sc);
    while (retired != NULL) {
        SlabPage *next = retired->next;
        pal_page_free(retired, SLAB_SIZE);
        retired = next;
    }
}

static void slab_drain_magazines(SlabMagazine *magazines)
{
    for (int cls = 0; cls < NUM_SIZE_CLASSES; cls++) {
        SlabMagazine *m = &magazines[cls];
        uint32_t count = m->count;
        m->count = 0;
        if (count != 0)
            slab_return_slots(cls, m->slots, count);
    }
}

#ifdef OCAMLCC_FREESTANDING
SlabMagazine single_magazines[NUM_SIZE_CLASSES];

ArcCounterSnapshot arc_counter_snapshot(void)
{
    return (ArcCounterSnapshot){
        .live_objects = atomic_load_explicit(&g_live_objects, memory_order_relaxed),
        .live_bytes = atomic_load_explicit(&g_live_bytes, memory_order_relaxed),
        .alloc_words = atomic_load_explicit(&g_alloc_words, memory_order_relaxed),
        .reuse_hits = atomic_load_explicit(&g_reuse_hits, memory_order_relaxed),
    };
}
#else
static pthread_once_t g_slab_cache_once = PTHREAD_ONCE_INIT;
static pthread_key_t g_slab_cache_key;
/* 0 before key creation, 1 for a valid key, -1 if caching is unavailable. */
static _Atomic int g_slab_cache_ready;
ARC_THREAD_LOCAL SlabThreadCache *tls_slab_cache;
static _Thread_local int tls_slab_cache_ended;
static ArcSpinLock g_thread_cache_lock = { 0u };
static SlabThreadCache *g_thread_caches = NULL;
static _Atomic uint32_t g_next_arena = 0u;

static void slab_cache_destroy(void *arg)
{
    SlabThreadCache *cache = arg;
    tls_slab_cache = NULL;
    tls_slab_cache_ended = 1;
    slab_drain_magazines(cache->magazines);

    int64_t objects = atomic_load_explicit(&cache->live_objects, memory_order_relaxed);
    int64_t bytes = atomic_load_explicit(&cache->live_bytes, memory_order_relaxed);
    uint64_t words = atomic_load_explicit(&cache->alloc_words, memory_order_relaxed);
    int64_t hits = atomic_load_explicit(&cache->reuse_hits, memory_order_relaxed);

    arc_lock(&g_thread_cache_lock);
    if (cache->prev != NULL)
        cache->prev->next = cache->next;
    else
        g_thread_caches = cache->next;
    if (cache->next != NULL)
        cache->next->prev = cache->prev;
    if (objects != 0)
        atomic_fetch_add_explicit(&g_live_objects, objects, memory_order_relaxed);
    if (bytes != 0)
        atomic_fetch_add_explicit(&g_live_bytes, bytes, memory_order_relaxed);
    if (words != 0)
        atomic_fetch_add_explicit(&g_alloc_words, words, memory_order_relaxed);
    if (hits != 0)
        atomic_fetch_add_explicit(&g_reuse_hits, hits, memory_order_relaxed);
    arc_unlock(&g_thread_cache_lock);

    pal_page_free(cache, sizeof(*cache));
}

ArcCounterSnapshot arc_counter_snapshot(void)
{
    arc_lock(&g_thread_cache_lock);
    ArcCounterSnapshot snap = {
        .live_objects = atomic_load_explicit(&g_live_objects, memory_order_relaxed),
        .live_bytes = atomic_load_explicit(&g_live_bytes, memory_order_relaxed),
        .alloc_words = atomic_load_explicit(&g_alloc_words, memory_order_relaxed),
        .reuse_hits = atomic_load_explicit(&g_reuse_hits, memory_order_relaxed),
    };
    for (SlabThreadCache *c = g_thread_caches; c != NULL; c = c->next) {
        snap.live_objects += atomic_load_explicit(&c->live_objects, memory_order_relaxed);
        snap.live_bytes += atomic_load_explicit(&c->live_bytes, memory_order_relaxed);
        snap.alloc_words += atomic_load_explicit(&c->alloc_words, memory_order_relaxed);
        snap.reuse_hits += atomic_load_explicit(&c->reuse_hits, memory_order_relaxed);
    }
    arc_unlock(&g_thread_cache_lock);
    return snap;
}

static void slab_cache_create_key(void)
{
    int rc = pthread_key_create(&g_slab_cache_key, slab_cache_destroy);
    atomic_store_explicit(&g_slab_cache_ready, rc == 0 ? 1 : -1, memory_order_release);
}

static SlabThreadCache *slab_cache_init(void)
{
    /* Other pthread destructors can still release objects after ours. */
    if (tls_slab_cache_ended)
        return NULL;
    int ready = atomic_load_explicit(&g_slab_cache_ready, memory_order_acquire);
    if (ready == 0) {
        pthread_once(&g_slab_cache_once, slab_cache_create_key);
        ready = atomic_load_explicit(&g_slab_cache_ready, memory_order_acquire);
    }
    if (ready != 1)
        return NULL;

    SlabThreadCache *cache = pal_page_alloc(sizeof(*cache));
    if (cache == NULL)
        return NULL;
    cache->arena = atomic_fetch_add_explicit(&g_next_arena, 1u, memory_order_relaxed) &
                   (SLAB_ARENAS - 1u);
    slab_init_magazines(cache->magazines, cache->slots);
    atomic_init(&cache->live_objects, 0);
    atomic_init(&cache->live_bytes, 0);
    atomic_init(&cache->alloc_words, 0);
    atomic_init(&cache->reuse_hits, 0);
    if (pthread_setspecific(g_slab_cache_key, cache) != 0) {
        pal_page_free(cache, sizeof(*cache));
        return NULL;
    }

    arc_lock(&g_thread_cache_lock);
    cache->prev = NULL;
    cache->next = g_thread_caches;
    if (g_thread_caches != NULL)
        g_thread_caches->prev = cache;
    g_thread_caches = cache;
    arc_unlock(&g_thread_cache_lock);

    tls_slab_cache = cache;
    return cache;
}

static inline SlabThreadCache *slab_thread_cache(void)
{
    SlabThreadCache *cache = tls_slab_cache;
    if (__builtin_expect(cache == NULL, 0))
        cache = slab_cache_init();
    return cache;
}
#endif

static SlabMagazine *slab_local_magazines(void)
{
#ifdef OCAMLCC_FREESTANDING
    return single_magazines;
#else
    return tls_slab_cache == NULL ? NULL : tls_slab_cache->magazines;
#endif
}

void slab_drain_local_magazines(void)
{
    SlabMagazine *magazines = slab_local_magazines();
    if (magazines != NULL)
        slab_drain_magazines(magazines);
}

void slab_trim_empty_slabs(void)
{
    for (uint32_t arena = 0; arena < SLAB_ARENAS; arena++) {
        for (int cls = 0; cls < NUM_SIZE_CLASSES; cls++) {
            SlabClass *sc = &g_classes[arena][cls];
            SlabPage *retired = NULL;
            slab_lock(sc);
            if (sc->empty != NULL) {
                retired = sc->empty;
                sc->empty = NULL;
                sc->empty_count = 0u;
            }
            slab_unlock(sc);
            while (retired != NULL) {
                SlabPage *next = retired->next;
                pal_page_free(retired, SLAB_SIZE);
                retired = next;
            }
        }
    }
}

int64_t slab_local_magazine_slots(void)
{
    const SlabMagazine *magazines = slab_local_magazines();
    if (magazines == NULL)
        return 0;
    int64_t count = 0;
    for (int cls = 0; cls < NUM_SIZE_CLASSES; cls++)
        count += magazines[cls].count;
    return count;
}

#ifdef OCAMLCC_FREESTANDING
void slab_spill_single(SlabMagazine *m, int cls)
{
    /* No thread teardown will drain these slots. Age them out as
     * newer slots move through the process-owned magazine. */
    uint32_t half = m->capacity / 2u;
    m->count -= half;
    slab_return_slots(cls, m->slots, half);
    pal_memmove(m->slots, m->slots + half, m->count * sizeof(*m->slots));
}
#else
static inline void slab_cache_slot(SlabMagazine *m, int cls, ArcHeader *hdr)
{
    uint32_t cap = m->capacity;
    if (m->count == cap) {
        uint32_t half = cap / 2u;
        m->count = cap - half;
        slab_return_slots(cls, m->slots + m->count, half);
    }
    m->slots[m->count++] = hdr;
}
#endif

static ArcHeader *slab_alloc_with_cache(SlabThreadCache *cache, uint32_t total_bytes)
{
    int cls = size_class_for(total_bytes);
    if (cls >= 0) {
#ifdef OCAMLCC_FREESTANDING
        (void)cache;
        SlabMagazine *m = &single_magazines[cls];
        if (m->count != 0)
            return m->slots[--m->count];
        return slab_alloc_shared(0u, cls, m);
#else
        if (cache != NULL) {
            SlabMagazine *m = &cache->magazines[cls];
            if (m->count != 0)
                return m->slots[--m->count];
            return slab_alloc_shared(cache->arena, cls, m);
        }
        return slab_alloc_shared(0u, cls, NULL);
#endif
    }

    size_t page_sz = align_up_large(total_bytes);
    ArcHeader *hdr = (ArcHeader *)pal_page_alloc(page_sz);
    if (hdr == NULL)
        pal_abort();
    return hdr;
}

#ifndef OCAMLCC_FREESTANDING
void slab_free_slow(SlabThreadCache *cache, ArcHeader *hdr)
{
    uint32_t total_bytes = (uint32_t)sizeof(ArcHeader) + hdr->byte_size;
    if (total_bytes <= k_class_sizes[NUM_SIZE_CLASSES - 1]) {
        int cls = (int)slab_owner(hdr)->cls;
        if (cache == NULL)
            cache = slab_thread_cache();
        if (cache != NULL) {
            slab_cache_slot(&cache->magazines[cls], cls, hdr);
            return;
        }
        slab_return_slots(cls, &hdr, 1u);
    } else {
        pal_page_free(hdr, align_up_large(total_bytes));
    }
}

void slab_free(ArcHeader *hdr)
{
    slab_free_with_cache(tls_slab_cache, hdr);
}
#endif

static inline void *allocate_payload(uint16_t tag, uint16_t scan_fields, uint32_t byte_size)
{
    if ((uint64_t)sizeof(ArcHeader) + (uint64_t)byte_size > (uint64_t)UINT32_MAX)
        pal_abort();
#ifdef OCAMLCC_FREESTANDING
    SlabThreadCache *cache = NULL;
#else
    SlabThreadCache *cache = slab_thread_cache();
#endif
    ArcHeader *hdr = slab_alloc_with_cache(cache, (uint32_t)sizeof(ArcHeader) + byte_size);
    init_live_header_with_cache(cache, hdr, tag, scan_fields, byte_size);
    account_words_with_cache(cache, (uint64_t)(byte_size / 8u) + 2u);
    return hdr + 1;
}

void *alloc_object(uint16_t tag, uint16_t scan_fields, uint32_t byte_size)
{
    return allocate_payload(tag, scan_fields, byte_size);
}

int64_t *arc_alloc_pair(int64_t first, int64_t second)
{
    int64_t *p = allocate_payload(0u, 2u, 2u * sizeof(*p));
    p[0] = first;
    p[1] = second;
    return p;
}

/* Keep single-word boxes next to the allocator so their size class,
 * header constants and accounting deltas fold at compile time. */
int64_t ocamlcc_alloc_float(double value)
{
    double *p = allocate_payload(ARC_TAG_FLOAT, 0u, sizeof(*p));
    *p = value;
    return (int64_t)(uintptr_t)p;
}

int64_t ocamlcc_alloc_custom(uint32_t kind, uint64_t bits)
{
    uint64_t *p = allocate_payload(ARC_TAG_CUSTOM, 0u, sizeof(*p));
    ArcHeader *hdr = (ArcHeader *)p - 1;
    atomic_store_explicit(&hdr->reserved, kind, memory_order_relaxed);
    *p = bits;
#ifdef ARC_LSAN
    if (arc_pthread_handle(kind))
        __lsan_register_root_region(p, sizeof(*p));
#endif
    return (int64_t)(uintptr_t)p;
}

void *arc_alloc(uint16_t tag, uint16_t scan_fields, uint32_t byte_size)
{
    return alloc_object(tag, raw_scan_fields(tag, scan_fields, byte_size), byte_size);
}

void *ocamlcc_alloc_immediate_array(uint32_t byte_size)
{
    return alloc_object(ARC_TAG_ARRAY, 0u, byte_size);
}
