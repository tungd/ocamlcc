#include "arc.h"

/* -1 for an immortal block, else its reference count. */
int64_t probe_refcount(int64_t value)
{
    const ArcHeader *header = (const ArcHeader *)(uintptr_t)value - 1;
    uint32_t count = atomic_load_explicit(&header->refcount, memory_order_relaxed);
    return (int64_t)(((uint64_t)(count == ARC_IMMORTAL ? -1 : (int64_t)count) << 1) | 1u);
}
