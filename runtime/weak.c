/* Weak arrays, target registration, and retirement. */
#include "arc_internal.h"

ArcSpinLock g_weak_lock = { 0u };
static ArcWeakArray     *g_weak_head = NULL;
_Atomic uint64_t  g_weak_count = 0;

/* Weak-target registry: values currently referenced by any Weak.t slot.
   [weak_clear_target] walks the weak arrays only for objects in this set,
   so dropping an object that was never weakly referenced is O(1) even when
   weak arrays exist. Entries are removed when a target dies, keeping the
   set proportional to live weak data. Stale entries (a value overwritten
   out of its slot) are harmless: the next death lookup scans once, finds
   nothing, and removes the entry. */
static ArcPointerSet g_weak_targets;

void weak_targets_insert(int64_t v)
{
    ArcHeader *hdr = (ArcHeader *)(uintptr_t)v - 1;
    if (atomic_load_explicit(&hdr->refcount, memory_order_relaxed) == ARC_IMMORTAL)
        return; /* An immortal target never needs to be cleared. */
    if (arc_has_spare_scan_bit(hdr))
        atomic_fetch_or_explicit(&hdr->scan_fields, ARC_FLAG_WEAK_TARGET,
                                 memory_order_relaxed);
    if (pointer_set_insert(&g_weak_targets, (uintptr_t)v, 1024u, true) < 0)
        pal_abort();
}

static void weak_clear_target_locked(int64_t dead_obj)
{
    if (!pointer_set_remove(&g_weak_targets, (uintptr_t)dead_obj))
        return;
    for (ArcWeakArray *w = g_weak_head; w != NULL; w = w->next) {
        for (uint64_t i = 0; i < w->len; i++) {
            if (w->slots[i] == dead_obj)
                w->slots[i] = 0;
        }
    }
}

__attribute__((noinline)) void clear_weak_target(ArcHeader *hdr)
{
    arc_lock(&g_weak_lock);
    weak_clear_target_locked((int64_t)(uintptr_t)(hdr + 1));
    arc_unlock(&g_weak_lock);
}

void weak_unlink(ArcWeakArray *w)
{
    arc_lock(&g_weak_lock);
    if (w->prev != NULL)
        w->prev->next = w->next;
    else
        g_weak_head = w->next;
    if (w->next != NULL)
        w->next->prev = w->prev;
    w->prev = NULL;
    w->next = NULL;
    atomic_fetch_sub_explicit(&g_weak_count, 1u, memory_order_relaxed);
    arc_unlock(&g_weak_lock);
}

DEFINE_IMMORTAL_STR(g_inv_arg_weak_str, "Weak.create");
static int arc_try_retain(ArcHeader *hdr)
{
#ifdef OCAMLCC_SINGLE_THREAD_RC
    uint32_t rc = atomic_load_explicit(&hdr->refcount, memory_order_relaxed);
    if (rc == 0u)
        return 0;
    if (rc != ARC_IMMORTAL)
        refcount_add(hdr, rc, 1u);
    return 1;
#else
    uint32_t rc = atomic_load_explicit(&hdr->refcount, memory_order_acquire);
    while (rc != 0u) {
        if (rc == ARC_IMMORTAL)
            return 1;
        if (atomic_compare_exchange_weak_explicit(
                &hdr->refcount, &rc, rc + 1u,
                memory_order_acq_rel, memory_order_acquire))
            return 1;
    }
    return 0;
#endif
}

int64_t ocamlcc_weak_table_cap(int64_t unit)
{
    (void)unit;
    arc_lock(&g_weak_lock);
    size_t cap = g_weak_targets.capacity;
    arc_unlock(&g_weak_lock);
    return tag_int((int64_t)cap);
}

int64_t ocamlcc_weak_create(int64_t len_val)
{
    int64_t len_s = len_val >> 1;
    if (len_s < 0) {
        raise_invalid_arg_imm(g_inv_arg_weak_str.str);
        return 1;
    }
    uint64_t len = (uint64_t)len_s;
    if (len > ((uint64_t)UINT32_MAX - (uint64_t)sizeof(ArcHeader) -
               (uint64_t)sizeof(ArcWeakArray)) / 8u) {
        raise_invalid_arg_imm(g_inv_arg_weak_str.str);
        return 1;
    }
    uint32_t bsz = (uint32_t)(sizeof(ArcWeakArray) + len * sizeof(int64_t));
    ArcWeakArray *w = (ArcWeakArray *)arc_alloc((uint16_t)ARC_TAG_WEAK, 0u, bsz);
    w->len = len;
    for (uint64_t i = 0; i < len; i++)
        w->slots[i] = 0;
    arc_lock(&g_weak_lock);
    w->prev = NULL;
    w->next = g_weak_head;
    if (g_weak_head != NULL)
        g_weak_head->prev = w;
    g_weak_head = w;
    atomic_fetch_add_explicit(&g_weak_count, 1u, memory_order_relaxed);
    arc_unlock(&g_weak_lock);
    return (int64_t)(uintptr_t)w;
}

int64_t ocamlcc_weak_length(int64_t weak_val)
{
    ArcWeakArray *w = (ArcWeakArray *)(uintptr_t)weak_val;
    return tag_int((int64_t)w->len);
}

int64_t ocamlcc_weak_set(int64_t weak_val, int64_t idx_val, int64_t opt_val)
{
    ArcWeakArray *w = (ArcWeakArray *)(uintptr_t)weak_val;
    int64_t idx = idx_val >> 1;
    if (idx < 0 || (uint64_t)idx >= w->len) {
        ocamlcc_raise_invalid_arg_oob();
        return 1;
    }
    int64_t target = 0;
    if (opt_val != 1) {
        int64_t *some = (int64_t *)(uintptr_t)opt_val;
        target = some[0];
    }
    arc_lock(&g_weak_lock);
    w->slots[idx] = target;
    if (target != 0 && is_heap_ptr(target))
        weak_targets_insert(target);
    arc_unlock(&g_weak_lock);
    return 1;
}

static int64_t weak_read(int64_t weak_val, int64_t idx_val, bool retain)
{
    ArcWeakArray *w = (ArcWeakArray *)(uintptr_t)weak_val;
    int64_t idx = idx_val >> 1;
    if (idx < 0 || (uint64_t)idx >= w->len) {
        ocamlcc_raise_invalid_arg_oob();
        return 0;
    }
    arc_lock(&g_weak_lock);
    int64_t val = w->slots[idx];
    if (val != 0 && is_heap_ptr(val)) {
        ArcHeader *hdr = (ArcHeader *)(uintptr_t)val - 1;
        bool alive = retain ? arc_try_retain(hdr) :
            atomic_load_explicit(&hdr->refcount, memory_order_acquire) != 0u;
        if (!alive) {
            w->slots[idx] = 0;
            val = 0;
        }
    }
    arc_unlock(&g_weak_lock);
    return val;
}

static int64_t weak_get(int64_t weak_val, int64_t idx_val, bool copy)
{
    int64_t val = weak_read(weak_val, idx_val, true);
    if (val == 0)
        return 1; /* None */
    if (copy) {
        int64_t target = val;
        val = dup_with_tag(target, 0, 0u);
        arc_release_val(target);
    }
    int64_t *some = (int64_t *)arc_alloc(0u, 1u, 8u);
    some[0] = val;
    return (int64_t)(uintptr_t)some;
}

int64_t ocamlcc_weak_get(int64_t weak_val, int64_t idx_val)
{
    return weak_get(weak_val, idx_val, false);
}

int64_t ocamlcc_weak_get_copy(int64_t weak_val, int64_t idx_val)
{
    return weak_get(weak_val, idx_val, true);
}

int64_t ocamlcc_weak_check(int64_t weak_val, int64_t idx_val)
{
    return weak_read(weak_val, idx_val, false) != 0 ? 3 : 1;
}

int64_t caml_weak_blit(int64_t src_val, int64_t src_ofs_val,
                       int64_t dst_val, int64_t dst_ofs_val, int64_t len_val)
{
    ArcWeakArray *src = (ArcWeakArray *)(uintptr_t)src_val;
    ArcWeakArray *dst = (ArcWeakArray *)(uintptr_t)dst_val;
    int64_t so = src_ofs_val >> 1;
    int64_t dofs = dst_ofs_val >> 1;
    int64_t len = len_val >> 1;
    if (len < 0 || so < 0 || dofs < 0 ||
        (uint64_t)so + (uint64_t)len > src->len ||
        (uint64_t)dofs + (uint64_t)len > dst->len) {
        ocamlcc_raise_invalid_arg_oob();
        return 1;
    }
    if (len == 0)
        return 1;
    arc_lock(&g_weak_lock);
    pal_memmove(dst->slots + dofs, src->slots + so, (size_t)len * sizeof(*src->slots));
    arc_unlock(&g_weak_lock);
    return 1;
}
