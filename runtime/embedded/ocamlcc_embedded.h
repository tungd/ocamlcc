#ifndef OCAMLCC_EMBEDDED_H
#define OCAMLCC_EMBEDDED_H

#include <stdbool.h>
#include <stdint.h>

typedef uintptr_t ocamlcc_embedded_value;

struct ocamlcc_embedded_stats {
    unsigned allocations;
    unsigned retains;
    unsigned live;
    unsigned peak;
    unsigned peak_bytes;
    unsigned arena_bytes;
};

static inline ocamlcc_embedded_value ocamlcc_embedded_int(uint32_t bits)
{
    return (bits << 1) | 1u;
}

static inline int32_t ocamlcc_embedded_to_int(ocamlcc_embedded_value value)
{
    uint32_t bits = (uint32_t)value >> 1;
    return (int32_t)(bits & UINT32_C(0x3fffffff)) -
           (int32_t)(bits & UINT32_C(0x40000000));
}

static inline ocamlcc_embedded_value ocamlcc_embedded_add(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    return (uint32_t)a + (uint32_t)b - 1u;
}

enum { OCAMLCC_EMBEDDED_MAX_FIELDS = 3 };

#ifdef __cplusplus
extern "C" {
#endif

bool ocamlcc_embedded_can_allocate(unsigned count);
ocamlcc_embedded_value ocamlcc_embedded_block(unsigned count, const ocamlcc_embedded_value *fields);
ocamlcc_embedded_value ocamlcc_embedded_drop_reuse(ocamlcc_embedded_value value);
ocamlcc_embedded_value ocamlcc_embedded_alloc_reuse(
    ocamlcc_embedded_value primary,
    ocamlcc_embedded_value fallback,
    unsigned count,
    const ocamlcc_embedded_value *fields);
void ocamlcc_embedded_free_reuse(ocamlcc_embedded_value token);
ocamlcc_embedded_value ocamlcc_embedded_field(ocamlcc_embedded_value owner, unsigned field);
ocamlcc_embedded_value ocamlcc_embedded_field_owned(ocamlcc_embedded_value owner, unsigned field);
void ocamlcc_embedded_retain(ocamlcc_embedded_value value);
void ocamlcc_embedded_release(ocamlcc_embedded_value value);
struct ocamlcc_embedded_stats ocamlcc_embedded_measure(void);

#ifdef __cplusplus
}
#endif

#endif
