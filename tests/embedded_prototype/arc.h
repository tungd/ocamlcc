#ifndef EMBEDDED_PROTOTYPE_ARC_H
#define EMBEDDED_PROTOTYPE_ARC_H

#include <stdint.h>

typedef uintptr_t arc_value;

struct arc_stats {
    unsigned allocations;
    unsigned retains;
    unsigned live;
    unsigned peak;
    unsigned arena_bytes;
};

static inline arc_value arc_int(uint32_t bits)
{
    return (bits << 1) | 1u;
}

static inline int32_t arc_to_int(arc_value value)
{
    uint32_t bits = (uint32_t)value >> 1;
    return (int32_t)(bits & UINT32_C(0x3fffffff)) -
           (int32_t)(bits & UINT32_C(0x40000000));
}

static inline arc_value arc_add(arc_value a, arc_value b)
{
    return (uint32_t)a + (uint32_t)b - 1u;
}

arc_value arc_pair(arc_value first, arc_value second);
arc_value arc_field(arc_value owner, unsigned field);
void arc_retain(arc_value value);
void arc_release(arc_value value);
struct arc_stats arc_measure(void);
int32_t embedded_score(int32_t input);

#endif
