/* Private implementation shared by the ARC runtime translation units. */
#ifndef OCAMLCC_ARC_INTERNAL_H
#define OCAMLCC_ARC_INTERNAL_H

#include "arc.h"
#include "ocamlcc_bigarray.h"

#include "fiber.h"
#include "pal.h"
#include <stdbool.h>
#include <pthread.h>

#define ARC_PRIVATE __attribute__((visibility("hidden")))

#if defined(__SANITIZE_ADDRESS__)
#define ARC_ASAN 1
#elif defined(__has_feature)
#if __has_feature(address_sanitizer)
#define ARC_ASAN 1
#endif
#endif

#if defined(ARC_ASAN) && defined(__linux__) && !defined(OCAMLCC_FREESTANDING)
#define ARC_LSAN 1
#include <sanitizer/lsan_interface.h>
/* LeakSanitizer cannot follow a module root through an mmap-backed slab.
 * Expose only the live pointer word owned by a pthread handle, never the
 * rest of the slab or the unused contents of a returned slot. */
static inline bool arc_pthread_handle(uint32_t kind)
{
    return kind == ARC_CUSTOM_MUTEX || kind == ARC_CUSTOM_COND || kind == ARC_CUSTOM_THREAD;
}
#endif

/* The freestanding process starts before a C library can initialize TLS. */
#ifdef OCAMLCC_FREESTANDING
#define ARC_THREAD_LOCAL
#else
#define ARC_THREAD_LOCAL _Thread_local
#endif

#define OCAMLCC_POLL_SIGNAL_BIT     1ull
#define OCAMLCC_POLL_FINALIZER_STEP 2ull
extern _Atomic uint64_t ocamlcc_poll_pending;
void ocamlcc_dispatch_signals(void);

#define SLAB_SIZE        (64u * 1024u)
#define LARGE_PAGE_ALIGN (16u * 1024u)
#define NUM_SIZE_CLASSES 12
static const uint32_t k_class_sizes[NUM_SIZE_CLASSES] = {
    16u, 32u, 48u, 64u, 96u, 128u, 192u, 256u, 384u, 512u, 1024u, 2048u
};

typedef struct ArcWeakArray {
    struct ArcWeakArray *prev;
    struct ArcWeakArray *next;
    uint64_t             len;
    int64_t              slots[];
} ArcWeakArray;
typedef struct ForeignRelease {
    OcamlccBigarrayRelease release;
    void *base;
    void *context;
    struct ForeignRelease *next;
} ForeignRelease;

typedef struct ArcBigarrayBuffer {
    uint8_t *data;
    size_t bytes;
    ForeignRelease *owner;
} ArcBigarrayBuffer;

typedef struct OcamlccBigarrayView {
    ArcBigarrayBuffer *backing;
    const void *runtime_id; /* distinguish independently linked ARC heaps */
    uint8_t *data;
    int ndims, kind, layout;
    int64_t dims[16];
} ArcBigarray;

typedef struct ArcSpinLock {
    _Atomic uint32_t locked;
} ArcSpinLock;

typedef struct OcamlccThreadCtx {
    pthread_t tid;
    int64_t fn;      /* owned closure until the worker runs it */
    int64_t result;  /* owned result after completion (0 until then) */
    int64_t exn;     /* owned exception after completion (0 until then) */
    int32_t id;
} OcamlccThreadCtx;

static inline void cpu_relax(void)
{
#if defined(__aarch64__)
    __asm__ volatile("yield" ::: "memory");
#elif defined(__x86_64__)
    __asm__ volatile("pause" ::: "memory");
#endif
}

static inline void arc_lock(ArcSpinLock *l)
{
    while (atomic_exchange_explicit(&l->locked, 1u, memory_order_acquire) != 0u) {
        while (atomic_load_explicit(&l->locked, memory_order_relaxed) != 0u)
            cpu_relax();
    }
}

static inline void arc_unlock(ArcSpinLock *l)
{
    atomic_store_explicit(&l->locked, 0u, memory_order_release);
}

static inline int arc_trylock(ArcSpinLock *l)
{
    return atomic_exchange_explicit(&l->locked, 1u, memory_order_acquire) == 0u;
}


ARC_PRIVATE int64_t caml_record_backtrace(int64_t enabled);
void ocamlcc_trace_reset(void);
void ocamlcc_reraise(int64_t exn);

/* Cross-file allocator and collector state. Mutator and registry access
 * follows the same lock order throughout the runtime. */
extern ARC_PRIVATE _Atomic int64_t g_live_objects;
extern ARC_PRIVATE _Atomic int64_t g_live_bytes;
extern ARC_PRIVATE _Atomic int64_t g_reuse_hits;
extern ARC_PRIVATE _Atomic int64_t g_active_slabs;
ARC_PRIVATE int64_t slab_local_magazine_slots(void);
ARC_PRIVATE void slab_drain_local_magazines(void);
ARC_PRIVATE void slab_trim_empty_slabs(void);
ARC_PRIVATE int64_t cc_root_count(void);
extern ARC_PRIVATE _Atomic uint64_t g_alloc_words;

typedef struct ArcCounterSnapshot {
    int64_t  live_objects;
    int64_t  live_bytes;
    uint64_t alloc_words;
    int64_t  reuse_hits;
} ArcCounterSnapshot;
ARC_PRIVATE ArcCounterSnapshot arc_counter_snapshot(void);
extern ARC_PRIVATE ArcSpinLock g_weak_lock;
extern ARC_PRIVATE _Atomic uint64_t g_weak_count;
extern ARC_PRIVATE ArcSpinLock g_cc_lock;
extern ARC_PRIVATE _Atomic int g_cc_waiting;
extern ARC_PRIVATE _Atomic int g_active_mutators;
extern ARC_PRIVATE ARC_THREAD_LOCAL int tls_os_mutator_active;

/* Opt-in Bacon-Rajan trial-deletion cycle collector state.
 * For cycle candidates (is_cycle_candidate_obj), ArcHeader.reserved encodes:
 *   bits [1:0]  : color (0 = black, 1 = gray, 2 = white, 3 = dead)
 *   bit  2      : CC_BUFFERED (present in a slab bitmap or large root vector)
 *   bits [31:3] : vector index for large objects only */
#define CC_COLOR_BLACK  0u
#define CC_COLOR_GRAY   1u
#define CC_COLOR_WHITE  2u
#define CC_COLOR_DEAD   3u
#define CC_COLOR_MASK   0x3u
#define CC_BUFFERED     0x4u
#define CC_INDEX_SHIFT  3u
#define CC_MAX_ROOTS    ((size_t)1u << 29)

static inline size_t arc_pointer_hash(uintptr_t pointer)
{
    uint64_t x = (uint64_t)pointer;
    x ^= x >> 33;
    x *= 0xff51afd7ed558ccdULL;
    x ^= x >> 33;
    return (size_t)x;
}

typedef struct ArcPointerSet {
    uintptr_t *keys;
    size_t capacity, live, used;
} ArcPointerSet;

/* Zero marks an empty slot. A removed heap key becomes a tombstone (1). */
static inline size_t pointer_set_slot(const ArcPointerSet *set, uintptr_t key)
{
    size_t mask = set->capacity - 1u;
    size_t slot = arc_pointer_hash(key) & mask;
    size_t spare = set->capacity;
    while (set->keys[slot] != 0 && set->keys[slot] != key) {
        if (set->keys[slot] == 1 && spare == set->capacity)
            spare = slot;
        slot = (slot + 1u) & mask;
    }
    return set->keys[slot] == key || spare == set->capacity ? slot : spare;
}

static inline int pointer_set_rehash(ArcPointerSet *set, size_t capacity)
{
    uintptr_t *keys = pal_page_alloc(capacity * sizeof *keys);
    if (keys == NULL)
        return -1;
    pal_memset(keys, 0, capacity * sizeof *keys);
    ArcPointerSet next = {keys, capacity, set->live, set->live};
    for (size_t i = 0; i < set->capacity; ++i) {
        uintptr_t key = set->keys[i];
        if (key > 1)
            keys[pointer_set_slot(&next, key)] = key;
    }
    if (set->keys != NULL)
        pal_page_free(set->keys, set->capacity * sizeof *set->keys);
    *set = next;
    return 0;
}

/* Returns 1 for a new key, 0 for an existing key, and -1 on allocation failure. */
static inline int pointer_set_insert(ArcPointerSet *set, uintptr_t key,
                                     size_t initial_capacity, bool allow_tombstones)
{
    size_t capacity = set->capacity;
    size_t slot = capacity == 0 ? 0 : pointer_set_slot(set, key);
    if (capacity > 0 && set->keys[slot] == key)
        return 0;
    size_t used = set->used + 1u;
    if (capacity == 0 || (allow_tombstones ? used * 3u > capacity * 2u : used * 2u >= capacity)) {
        size_t grown = capacity == 0 ? initial_capacity : capacity * 2u;
        /* Keep the current capacity when removing old tombstones is enough. */
        if (allow_tombstones && capacity > 0 && (set->live + 1u) * 2u <= capacity)
            grown = capacity;
        if (pointer_set_rehash(set, grown) < 0)
            return -1;
        slot = pointer_set_slot(set, key);
    }
    if (set->keys[slot] == 0)
        set->used++;
    set->keys[slot] = key;
    set->live++;
    return 1;
}

static inline bool pointer_set_remove(ArcPointerSet *set, uintptr_t key)
{
    if (set->capacity == 0)
        return false;
    size_t slot = pointer_set_slot(set, key);
    if (set->keys[slot] != key)
        return false;
    set->keys[slot] = 1;
    set->live--;
    return true;
}

typedef struct CCVec {
    ArcHeader **data;
    size_t      len;
    size_t      cap;
    size_t      alloc_bytes;
} CCVec;

static inline void raise_string_arg(int64_t constructor, int64_t arg)
{
    int64_t *block = arc_alloc(0u, 2u, 16u);
    block[0] = constructor;
    block[1] = arg;
    ocamlcc_set_exn((int64_t)(uintptr_t)block);
}

static inline int is_heap_ptr(int64_t val)
{
    return val != 0 && (val & 1) == 0;
}

static inline bool arc_has_threads(void)
{
#ifdef OCAMLCC_FREESTANDING
    return false;
#else
    return atomic_load_explicit(&ocamlcc_threads_started, memory_order_relaxed) != 0u;
#endif
}

/* An owned copy of the value in a field that another thread may change. */
static inline int64_t arc_load_slot(int64_t *slot)
{
    if (arc_has_threads())
        return ocamlcc_load_shared(slot);
    int64_t value = *slot;
    arc_retain_val(value);
    return value;
}
ARC_PRIVATE bool arc_compare_exchange_slot(int64_t *slot, int64_t expected, int64_t value);
int64_t caml_obj_dup(int64_t v);

/* Forcing a lazy value changes its tag after its field. */
static inline uint16_t arc_load_tag(const ArcHeader *hdr)
{
    return __atomic_load_n(&hdr->tag, __ATOMIC_ACQUIRE);
}

/* The caller either owns the last drop or is the single mutator. A
 * shared-runtime decrement may not inspect fields that can still change. */
static inline int is_small_immediate_block(const ArcHeader *hdr)
{
    if (hdr->tag >= ARC_TAG_ARRAY || hdr->byte_size > 2u * sizeof(int64_t))
        return 0;
    uint16_t count = arc_scan_count(hdr);
    const int64_t *fields = (const int64_t *)(hdr + 1);
    return count <= 2u &&
           (count == 0u || !is_heap_ptr(fields[0])) &&
           (count < 2u || !is_heap_ptr(fields[1]));
}

static inline int is_unscanned_leaf_tag(uint16_t tag)
{
    return tag == (uint16_t)ARC_TAG_STRING ||
           tag == (uint16_t)ARC_TAG_WEAK ||
           tag == (uint16_t)ARC_TAG_FLOAT ||
           tag == (uint16_t)ARC_TAG_FLOAT_ARRAY ||
           tag == (uint16_t)ARC_TAG_CUSTOM;
}

/* Word arrays use scan_fields as a presence bit. Arrays with pointers
 * always traverse their full length, which can exceed UINT16_MAX. */
static inline uint32_t array_pointer_slots(const ArcHeader *hdr)
{
    return arc_scan_count(hdr) == 0u ? 0u : hdr->byte_size / 8u;
}

typedef struct ArcWordChildren {
    const int64_t *words;
    uint32_t count;
} ArcWordChildren;

/* Use the source shape when scanning a payload copied into a dummy block. */
static inline ArcWordChildren arc_word_children(const ArcHeader *shape, const void *payload)
{
    if (shape->tag == ARC_TAG_CLOSURE) {
        const ArcClosure *closure = payload;
        return (ArcWordChildren){ (const int64_t *)closure->env, arc_scan_count(shape) };
    }
    uint32_t count = shape->tag == ARC_TAG_ARRAY ? array_pointer_slots(shape)
                   : is_unscanned_leaf_tag(shape->tag) ? 0u : arc_scan_count(shape);
    return (ArcWordChildren){ payload, count };
}

static inline void arc_retain_word_children(const ArcHeader *shape, const void *payload)
{
    ArcWordChildren children = arc_word_children(shape, payload);
    for (uint32_t i = 0; i < children.count; i++)
        arc_retain_val(children.words[i]);
}

static inline void array_enable_scan(ArcHeader *hdr)
{
    if (arc_scan_count(hdr) == 0u)
        atomic_fetch_or_explicit(&hdr->scan_fields, 1u, memory_order_relaxed);
}

static inline int has_cycle_edges(const ArcHeader *hdr)
{
    uint16_t tag = arc_load_tag(hdr);
    if (is_unscanned_leaf_tag(tag))
        return 0;
    if (tag == (uint16_t)ARC_TAG_FIBER)
        return 1; /* the shadow stack holds owning references (see
                     cc_visit_children); queued fibers keep the scheduler's
                     +1 from spawn and survive every trial */
    if (tag == (uint16_t)ARC_TAG_PAP)
        return 1;
    return arc_scan_count(hdr) > 0u;
}

static inline int is_cycle_candidate_obj(const ArcHeader *hdr)
{
    return atomic_load_explicit(&hdr->refcount, memory_order_relaxed) != ARC_IMMORTAL &&
           has_cycle_edges(hdr);
}


ARC_PRIVATE void *alloc_object(uint16_t tag, uint16_t scan_fields, uint32_t byte_size);
/* Classes come in pairs, with capacity halved after each pair. */
#define SLAB_MAGAZINE_SLOTS (2u * (512u + 256u + 128u + 64u + 32u + 16u))

typedef struct FreeSlot {
    struct FreeSlot *next;
} FreeSlot;

#ifdef OCAMLCC_FREESTANDING
#define SLAB_ARENAS 1u
#else
#define SLAB_ARENAS 16u
#endif

/* One bit per possible aligned header. A live or cached slot pins its
 * page, so no other object's header needs an index update on removal. */
#define SLAB_ROOT_WORDS (SLAB_SIZE / (sizeof(ArcHeader) * 64u))
typedef struct SlabPage {
    struct SlabPage *prev;
    struct SlabPage *next;
    FreeSlot        *free_list;
    uint32_t         cls;
    uint32_t         used_slots;
    uint32_t         bump_off;
    uint32_t         is_full;
    uint32_t         arena;
    _Atomic uint32_t queued;
    struct SlabPage *cc_prev;
    struct SlabPage *cc_next;
    _Alignas(64) _Atomic uint64_t roots[SLAB_ROOT_WORDS];
} SlabPage;

typedef struct {
    ArcHeader **slots;
    uint32_t count;
    uint32_t capacity;
} SlabMagazine;

#ifndef OCAMLCC_FREESTANDING
typedef struct SlabThreadCache {
    struct SlabThreadCache *prev;
    struct SlabThreadCache *next;
    uint32_t                arena;
    _Atomic int64_t         live_objects;
    _Atomic int64_t         live_bytes;
    _Atomic uint64_t        alloc_words;
    _Atomic int64_t         reuse_hits;
    SlabMagazine            magazines[NUM_SIZE_CLASSES];
    ArcHeader              *slots[SLAB_MAGAZINE_SLOTS];
} SlabThreadCache;

extern ARC_PRIVATE ARC_THREAD_LOCAL SlabThreadCache *tls_slab_cache;
#endif

static inline SlabPage *slab_owner(const ArcHeader *hdr)
{
    return (SlabPage *)((uintptr_t)hdr & ~((uintptr_t)SLAB_SIZE - 1u));
}

static inline size_t align_up_large(uint32_t total_bytes)
{
    size_t mask = (size_t)LARGE_PAGE_ALIGN - 1u;
    return ((size_t)total_bytes + mask) & ~mask;
}

typedef struct SlabThreadCache SlabThreadCache;

#ifdef OCAMLCC_FREESTANDING
extern ARC_PRIVATE SlabMagazine single_magazines[NUM_SIZE_CLASSES];
ARC_PRIVATE void slab_spill_single(SlabMagazine *magazine, int cls);

static inline SlabThreadCache *arc_tls_cache(void)
{
    return NULL;
}

/* The process-owned magazine can accept small drops without a call.
 * Spilling and returning pages are the allocator's slow paths. */
static inline void slab_free(ArcHeader *hdr)
{
    uint32_t total_bytes = (uint32_t)sizeof(ArcHeader) + hdr->byte_size;
    if (total_bytes <= k_class_sizes[NUM_SIZE_CLASSES - 1]) {
        int cls = (int)slab_owner(hdr)->cls;
        SlabMagazine *magazine = &single_magazines[cls];
        if (magazine->count == magazine->capacity)
            slab_spill_single(magazine, cls);
        magazine->slots[magazine->count++] = hdr;
    } else {
        pal_page_free(hdr, align_up_large(total_bytes));
    }
}

static inline void slab_free_with_cache(SlabThreadCache *cache, ArcHeader *hdr)
{
    (void)cache;
    slab_free(hdr);
}
#else
ARC_PRIVATE void slab_free_slow(SlabThreadCache *cache, ArcHeader *hdr);
ARC_PRIVATE void slab_free(ArcHeader *hdr);

static inline SlabThreadCache *arc_tls_cache(void)
{
    return tls_slab_cache;
}

static inline void slab_free_with_cache(SlabThreadCache *cache, ArcHeader *hdr)
{
    uint32_t total_bytes = (uint32_t)sizeof(ArcHeader) + hdr->byte_size;
    if (cache != NULL && total_bytes <= k_class_sizes[NUM_SIZE_CLASSES - 1]) {
        int cls = (int)slab_owner(hdr)->cls;
        SlabMagazine *m = &cache->magazines[cls];
        if (m->count < m->capacity) {
            m->slots[m->count++] = hdr;
            return;
        }
    }
    slab_free_slow(cache, hdr);
}
#endif

ARC_PRIVATE void ccvec_push(CCVec *v, ArcHeader *h);
ARC_PRIVATE void ccvec_free(CCVec *v);
typedef void (*CcChildFn)(int64_t val, void *ctx);
ARC_PRIVATE void cc_visit_children(ArcHeader *hdr, CcChildFn fn, void *ctx);
ARC_PRIVATE void cc_queue_slab(SlabPage *s);
ARC_PRIVATE void cc_unqueue_slab(SlabPage *s);
ARC_PRIVATE void cc_large_root_add(ArcHeader *hdr);
ARC_PRIVATE void cc_large_root_remove(ArcHeader *hdr);
ARC_PRIVATE int64_t collect_cycles(int discover_finalizers);
ARC_PRIVATE int64_t collect_cycles_slice(int discover_finalizers, size_t node_budget);
ARC_PRIVATE int cc_has_buffered_work(void);

ARC_PRIVATE void weak_targets_insert(int64_t val);
ARC_PRIVATE void clear_weak_target(ArcHeader *hdr);
ARC_PRIVATE void weak_unlink(ArcWeakArray *w);
ARC_PRIVATE void raise_invalid_arg_imm(const char *imm_str);
ARC_PRIVATE int64_t dup_with_tag(int64_t v, int override_tag, uint16_t new_atag);

ARC_PRIVATE void defer_foreign_releases(void);
ARC_PRIVATE void resume_foreign_releases(void);

static inline bool slab_managed(const ArcHeader *hdr)
{
    return hdr->byte_size <= k_class_sizes[NUM_SIZE_CLASSES - 1] - sizeof(ArcHeader);
}

static inline void slab_mark_root(ArcHeader *hdr, bool present)
{
    SlabPage *s = slab_owner(hdr);
    size_t index = ((uintptr_t)hdr & (SLAB_SIZE - 1u)) / sizeof(ArcHeader);
    uint64_t mask = UINT64_C(1) << (index % 64u);
    _Atomic uint64_t *word = &s->roots[index / 64u];
    if (present) {
        if (!atomic_load_explicit(&s->queued, memory_order_relaxed))
            cc_queue_slab(s);
        atomic_fetch_or_explicit(word, mask, memory_order_relaxed);
    } else {
        atomic_fetch_and_explicit(word, ~mask, memory_order_relaxed);
    }
}

static inline void cc_forget_candidate(ArcHeader *hdr)
{
    uint32_t state = atomic_load_explicit(&hdr->reserved, memory_order_relaxed);
    if (!(state & CC_BUFFERED))
        return;
    if (!slab_managed(hdr)) {
        cc_large_root_remove(hdr);
        return;
    }
    slab_mark_root(hdr, false);
    atomic_store_explicit(&hdr->reserved, state & CC_COLOR_MASK, memory_order_relaxed);
}

static inline int might_be_weak_target(ArcHeader *hdr)
{
    /* Registration has an owning reference. The final decrement or the
     * collector's mutator handoff makes its mark visible before retirement.
     * Oversized payloads keep the original scan-count representation. */
    if (arc_has_spare_scan_bit(hdr))
        return (atomic_load_explicit(&hdr->scan_fields, memory_order_relaxed) &
                ARC_FLAG_WEAK_TARGET) != 0u;
    return atomic_load_explicit(&g_weak_count, memory_order_acquire) != 0u;
}

/* Keep atomic snapshots for C readers. Single-thread RC and per-thread caches
 * each have one writer, so counter updates avoid atomic read-modify-writes. */
static inline void account_objects(_Atomic int64_t *counter, int64_t delta)
{
#ifdef OCAMLCC_FREESTANDING
    int64_t count = atomic_load_explicit(counter, memory_order_relaxed);
    atomic_store_explicit(counter, count + delta, memory_order_relaxed);
#else
    atomic_fetch_add_explicit(counter, delta, memory_order_relaxed);
#endif
}

static inline void arc_account_live_with_cache(SlabThreadCache *cache,
                                               int64_t objects, int64_t bytes)
{
#ifdef OCAMLCC_FREESTANDING
    (void)cache;
    account_objects(&g_live_objects, objects);
    account_objects(&g_live_bytes, bytes);
#else
    if (cache != NULL) {
        int64_t live = atomic_load_explicit(&cache->live_objects, memory_order_relaxed);
        int64_t total = atomic_load_explicit(&cache->live_bytes, memory_order_relaxed);
        atomic_store_explicit(&cache->live_objects, live + objects, memory_order_relaxed);
        atomic_store_explicit(&cache->live_bytes, total + bytes, memory_order_relaxed);
    } else {
        atomic_fetch_add_explicit(&g_live_objects, objects, memory_order_relaxed);
        atomic_fetch_add_explicit(&g_live_bytes, bytes, memory_order_relaxed);
    }
#endif
}

static inline void arc_account_live_delta(int64_t objects, int64_t bytes)
{
    arc_account_live_with_cache(arc_tls_cache(), objects, bytes);
}

static inline void account_words_with_cache(SlabThreadCache *cache, uint64_t words)
{
#ifdef OCAMLCC_FREESTANDING
    (void)cache;
    uint64_t count = atomic_load_explicit(&g_alloc_words, memory_order_relaxed);
    atomic_store_explicit(&g_alloc_words, count + words, memory_order_relaxed);
#else
    if (cache != NULL) {
        uint64_t count = atomic_load_explicit(&cache->alloc_words, memory_order_relaxed);
        atomic_store_explicit(&cache->alloc_words, count + words, memory_order_relaxed);
    } else {
        atomic_fetch_add_explicit(&g_alloc_words, words, memory_order_relaxed);
    }
#endif
}

static inline void account_words(uint64_t words)
{
    account_words_with_cache(arc_tls_cache(), words);
}

static inline void account_reuse_hit_with_cache(SlabThreadCache *cache)
{
#ifdef OCAMLCC_FREESTANDING
    (void)cache;
    account_objects(&g_reuse_hits, 1);
#else
    if (cache != NULL) {
        int64_t hits = atomic_load_explicit(&cache->reuse_hits, memory_order_relaxed);
        atomic_store_explicit(&cache->reuse_hits, hits + 1, memory_order_relaxed);
    } else {
        atomic_fetch_add_explicit(&g_reuse_hits, 1, memory_order_relaxed);
    }
#endif
}

static inline void account_reuse_hit(void)
{
    account_reuse_hit_with_cache(arc_tls_cache());
}

static inline void account_dead_with_cache(SlabThreadCache *cache, const ArcHeader *hdr)
{
    arc_account_live_with_cache(cache, -1, -(int64_t)(sizeof(*hdr) + hdr->byte_size));
}

static inline void account_dead_object(const ArcHeader *hdr)
{
    account_dead_with_cache(arc_tls_cache(), hdr);
}

static inline int64_t tag_int(int64_t n)
{
    return (int64_t)(((uint64_t)n << 1) | 1ull);
}

static inline bool slice_in_bounds(int64_t ofs, int64_t len, uint64_t capacity)
{
    return ofs >= 0 && len >= 0 && (uint64_t)ofs <= capacity &&
           (uint64_t)len <= capacity - (uint64_t)ofs;
}

static inline uint8_t *checked_bytes_slice(int64_t bytes, int64_t offset,
                                             int64_t length, size_t *len_out)
{
    uint8_t *payload = (uint8_t *)(uintptr_t)bytes;
    const ArcHeader *header = (const ArcHeader *)payload - 1;
    int64_t ofs = offset >> 1, len = length >> 1;
    if (!slice_in_bounds(ofs, len, header->reserved)) {
        ocamlcc_raise_invalid_arg_oob();
        return NULL;
    }
    *len_out = (size_t)len;
    return payload + ofs;
}

static inline int size_class_for(uint32_t total_bytes)
{
    /* The first eight classes in k_class_sizes rounded up to 16 bytes. */
    static const uint8_t small_class[] = {
        0, 0, 1, 2, 3, 4, 4, 5, 5, 6, 6, 6, 6, 7, 7, 7, 7
    };
    if (total_bytes <= 256u)
        return small_class[(total_bytes + 15u) >> 4];
    for (int i = 8; i < NUM_SIZE_CLASSES; i++) {
        if (total_bytes <= k_class_sizes[i])
            return i;
    }
    return -1;
}

static inline uint16_t raw_scan_fields(uint16_t tag, uint16_t scan, uint32_t size)
{
    /* A C caller can populate raw array storage with pointers. */
    return tag == ARC_TAG_ARRAY && size >= 8u && scan == 0u ? 1u : scan;
}
extern const void *ocamlcc_global_Invalid_argument;
extern const void *ocamlcc_global_Failure;
extern const void *ocamlcc_global_Sys_error;

#define DEFINE_IMMORTAL_STR(sym, lit)                                          \
    static const struct __attribute__((aligned(16))) {                         \
        ArcHeader hdr;                                                         \
        char str[sizeof(lit)];                                                 \
    } sym = {                                                                  \
        { ARC_IMMORTAL, (uint16_t)ARC_TAG_STRING, 0u,                          \
          (uint32_t)sizeof(lit), (uint32_t)(sizeof(lit) - 1u) },               \
        lit                                                                    \
    }

static inline void init_live_header_with_cache(SlabThreadCache *cache,
                                              ArcHeader *hdr, uint16_t tag,
                                              uint16_t scan_fields,
                                              uint32_t byte_size)
{
    atomic_init(&hdr->refcount, 1u);
    hdr->tag = tag;
    atomic_init(&hdr->scan_fields, scan_fields);
    hdr->byte_size = byte_size;
    atomic_init(&hdr->reserved, 0u);
    arc_account_live_with_cache(cache, 1, (int64_t)(sizeof(*hdr) + byte_size));
}

static inline void init_live_header(ArcHeader *hdr, uint16_t tag,
                                   uint16_t scan_fields, uint32_t byte_size)
{
    init_live_header_with_cache(arc_tls_cache(), hdr, tag, scan_fields, byte_size);
}

/* Keep the header ABI identical in both builds. On the single owner thread
   relaxed loads and stores suffice, and require no atomic read-modify-write. */
static inline void refcount_add(ArcHeader *hdr, uint32_t old_rc, uint32_t n)
{
#ifdef OCAMLCC_FREESTANDING
    atomic_store_explicit(&hdr->refcount, old_rc + n, memory_order_relaxed);
#else
    (void)old_rc;
    atomic_fetch_add_explicit(&hdr->refcount, n, memory_order_relaxed);
#endif
}

static inline int refcount_drop_last(ArcHeader *hdr, uint32_t old_rc)
{
#ifdef OCAMLCC_FREESTANDING
    atomic_store_explicit(&hdr->refcount, old_rc - 1u, memory_order_relaxed);
    return old_rc == 1u;
#else
    (void)old_rc;
    return atomic_fetch_sub_explicit(&hdr->refcount, 1u, memory_order_acq_rel) == 1u;
#endif
}
/* Registrations own both their callback and a temporary pin on the target.
 * The major-collection trial discounts these pins to find unreachable values.
 * Ordinary ARC release and reuse therefore need no registry lookup or lock. */
typedef struct Finalizer {
    struct Finalizer *next;
    int64_t value; /* ordinary target, or a one-slot weak array for last callbacks */
    int64_t callback;
    int last;
    uint32_t seen_gen; /* trial generation that accounted for this pin */
} Finalizer;
static inline ArcHeader *finalizer_target(Finalizer *f)
{
    return (ArcHeader *)(uintptr_t)f->value - 1;
}


extern const void *ocamlcc_global_Not_found;

extern ARC_PRIVATE Finalizer *finalizers; /* protected by g_cc_lock */
ARC_PRIVATE Finalizer *claim_finalizers(Finalizer **list,
                                        bool (*ready)(Finalizer *, void *), void *context);
ARC_PRIVATE void append_pending(Finalizer *ready);

#endif
