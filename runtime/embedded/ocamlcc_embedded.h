#ifndef OCAMLCC_EMBEDDED_H
#define OCAMLCC_EMBEDDED_H

#include <stdbool.h>
#include <stdint.h>

typedef uintptr_t ocamlcc_embedded_value;

typedef enum {
    OCAMLCC_EMBEDDED_OK = 0,
    OCAMLCC_EMBEDDED_ERR_NULL = 1,
    OCAMLCC_EMBEDDED_ERR_RANGE = 2,
    OCAMLCC_EMBEDDED_ERR_CAPACITY = 3
} ocamlcc_embedded_status;

static inline bool ocamlcc_embedded_fits_int(int32_t input)
{
    return input >= -INT32_C(1073741824) && input <= INT32_C(1073741823);
}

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

static inline ocamlcc_embedded_value ocamlcc_embedded_sub(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    return ((uint32_t)a - (uint32_t)b) | 1u;
}

static inline ocamlcc_embedded_value ocamlcc_embedded_mul(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    return ocamlcc_embedded_int(
        (uint32_t)ocamlcc_embedded_to_int(a) * (uint32_t)ocamlcc_embedded_to_int(b));
}

static inline ocamlcc_embedded_value ocamlcc_embedded_div(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    int32_t rhs = ocamlcc_embedded_to_int(b);
    if (rhs == 0)
        __builtin_trap();
    return ocamlcc_embedded_int((uint32_t)(ocamlcc_embedded_to_int(a) / rhs));
}

static inline ocamlcc_embedded_value ocamlcc_embedded_mod(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    int32_t rhs = ocamlcc_embedded_to_int(b);
    if (rhs == 0)
        __builtin_trap();
    return ocamlcc_embedded_int((uint32_t)(ocamlcc_embedded_to_int(a) % rhs));
}

static inline ocamlcc_embedded_value ocamlcc_embedded_and(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    return (uint32_t)a & (uint32_t)b;
}

static inline ocamlcc_embedded_value ocamlcc_embedded_or(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    return (uint32_t)a | (uint32_t)b;
}

static inline ocamlcc_embedded_value ocamlcc_embedded_xor(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    return ((uint32_t)a ^ (uint32_t)b) | 1u;
}

static inline ocamlcc_embedded_value ocamlcc_embedded_lsl(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    uint32_t shift = (uint32_t)ocamlcc_embedded_to_int(b) & 31u;
    return ocamlcc_embedded_int(((uint32_t)ocamlcc_embedded_to_int(a)) << shift);
}

static inline ocamlcc_embedded_value ocamlcc_embedded_lsr(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    uint32_t shift = (uint32_t)ocamlcc_embedded_to_int(b) & 31u;
    uint32_t bits = ((uint32_t)a >> 1) & UINT32_C(0x7fffffff);
    return ocamlcc_embedded_int(bits >> shift);
}

static inline ocamlcc_embedded_value ocamlcc_embedded_asr(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    uint32_t shift = (uint32_t)ocamlcc_embedded_to_int(b) & 31u;
    int32_t x = ocamlcc_embedded_to_int(a);
    uint32_t ux = (uint32_t)x;
    uint32_t res = (x < 0 && shift > 0)
        ? (ux >> shift) | (~UINT32_C(0) << (32u - shift))
        : (ux >> shift);
    return ocamlcc_embedded_int(res);
}

static inline ocamlcc_embedded_value ocamlcc_embedded_neg(ocamlcc_embedded_value a)
{
    return ocamlcc_embedded_int(0u - (uint32_t)ocamlcc_embedded_to_int(a));
}

static inline ocamlcc_embedded_value ocamlcc_embedded_not(ocamlcc_embedded_value a)
{
    return ocamlcc_embedded_int(a == ocamlcc_embedded_int(0) ? 1u : 0u);
}

static inline ocamlcc_embedded_value ocamlcc_embedded_offset(ocamlcc_embedded_value a, int32_t k)
{
    return ocamlcc_embedded_int((uint32_t)ocamlcc_embedded_to_int(a) + (uint32_t)k);
}

static inline ocamlcc_embedded_value ocamlcc_embedded_isint(ocamlcc_embedded_value a)
{
    return ocamlcc_embedded_int((uint32_t)(a & 1u));
}

static inline ocamlcc_embedded_value ocamlcc_embedded_compare_ints(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    int32_t x = ocamlcc_embedded_to_int(a);
    int32_t y = ocamlcc_embedded_to_int(b);
    return ocamlcc_embedded_int((uint32_t)((x > y) - (x < y)));
}

static inline ocamlcc_embedded_value ocamlcc_embedded_isout(ocamlcc_embedded_value a, ocamlcc_embedded_value b)
{
    return ocamlcc_embedded_int((uint32_t)a < (uint32_t)b ? 1u : 0u);
}

#ifndef OCAMLCC_EMBEDDED_ARENA_SLOTS
#define OCAMLCC_EMBEDDED_ARENA_SLOTS 8
#endif

#ifndef OCAMLCC_EMBEDDED_MAX_FIELDS
#define OCAMLCC_EMBEDDED_MAX_FIELDS 4
#endif

#define OCAMLCC_EMBEDDED_MAX_BYTES \
    ((uint32_t)(OCAMLCC_EMBEDDED_MAX_FIELDS * sizeof(ocamlcc_embedded_value)))

typedef struct {
    const uint8_t *data;
    uint32_t len;
} ocamlcc_embedded_bytes_view;

typedef struct {
    uint8_t *data;
    uint32_t cap;
    uint32_t len;
} ocamlcc_embedded_bytes_buf;

typedef struct {
    const int32_t *data;
    uint32_t len;
} ocamlcc_embedded_int_array_view;

typedef struct {
    int32_t *data;
    uint32_t cap;
    uint32_t len;
} ocamlcc_embedded_int_array_buf;

#define OCAMLCC_EMBEDDED_REFS_IMMORTAL 0xffffu
#define OCAMLCC_EMBEDDED_TAG_STRING    252u
#define OCAMLCC_EMBEDDED_TAG_CLOSURE   247u
#define OCAMLCC_EMBEDDED_FLAG_FIELDS   0u
#define OCAMLCC_EMBEDDED_FLAG_BYTES    1u
#define OCAMLCC_EMBEDDED_FLAG_CLOSURE  2u

/* Shared 8-byte header for arena blocks and flash-resident (.rodata) constants.
   Aligned to uintptr_t (>= 4) so bit 1 cleanly tags immortal .rodata pointers. */
struct ocamlcc_embedded_header {
    _Alignas(ocamlcc_embedded_value) uint16_t refs;
    uint8_t tag;
    uint8_t flags;
    uint16_t count;
    uint16_t next_drop;
};

typedef ocamlcc_embedded_value (*ocamlcc_embedded_closure_fn)(
    ocamlcc_embedded_value closure,
    const ocamlcc_embedded_value *args);

struct ocamlcc_embedded_const_closure {
    struct ocamlcc_embedded_header hdr;
    ocamlcc_embedded_closure_fn fn;
    ocamlcc_embedded_value arity;
};

#define OCAMLCC_EMBEDDED_CONST_INT(bits) \
    ((ocamlcc_embedded_value)((((uint32_t)(bits)) << 1) | 1u))

#define OCAMLCC_EMBEDDED_CONST_PTR(ptr) \
    ((ocamlcc_embedded_value)((const char *)(ptr) + 2))

#ifdef __cplusplus
extern "C" {
#endif

bool ocamlcc_embedded_can_allocate(unsigned count);
ocamlcc_embedded_value ocamlcc_embedded_block(unsigned count, const ocamlcc_embedded_value *fields);
ocamlcc_embedded_value ocamlcc_embedded_block_tagged(
    unsigned tag,
    unsigned count,
    const ocamlcc_embedded_value *fields);
ocamlcc_embedded_value ocamlcc_embedded_drop_reuse(ocamlcc_embedded_value value);
ocamlcc_embedded_value ocamlcc_embedded_alloc_reuse(
    ocamlcc_embedded_value primary,
    ocamlcc_embedded_value fallback,
    unsigned count,
    const ocamlcc_embedded_value *fields);
ocamlcc_embedded_value ocamlcc_embedded_alloc_reuse_tagged(
    ocamlcc_embedded_value primary,
    ocamlcc_embedded_value fallback,
    unsigned tag,
    unsigned count,
    const ocamlcc_embedded_value *fields);
void ocamlcc_embedded_free_reuse(ocamlcc_embedded_value token);
unsigned ocamlcc_embedded_tag(ocamlcc_embedded_value value);
unsigned ocamlcc_embedded_block_length(ocamlcc_embedded_value value);
unsigned ocamlcc_embedded_byte_length(ocamlcc_embedded_value value);
const uint8_t *ocamlcc_embedded_bytes_ptr(ocamlcc_embedded_value value);
ocamlcc_embedded_value ocamlcc_embedded_field(ocamlcc_embedded_value owner, unsigned field);
ocamlcc_embedded_value ocamlcc_embedded_field_owned(ocamlcc_embedded_value owner, unsigned field);
ocamlcc_embedded_value ocamlcc_embedded_set_field(
    ocamlcc_embedded_value owner,
    unsigned field,
    ocamlcc_embedded_value val);
ocamlcc_embedded_value ocamlcc_embedded_offset_ref(ocamlcc_embedded_value r, int32_t delta);
ocamlcc_embedded_value ocamlcc_embedded_array_length(ocamlcc_embedded_value arr);
ocamlcc_embedded_value ocamlcc_embedded_array_make(
    ocamlcc_embedded_value len,
    ocamlcc_embedded_value init);
ocamlcc_embedded_value ocamlcc_embedded_array_get(
    ocamlcc_embedded_value arr,
    ocamlcc_embedded_value idx,
    bool checked);
ocamlcc_embedded_value ocamlcc_embedded_array_set(
    ocamlcc_embedded_value arr,
    ocamlcc_embedded_value idx,
    ocamlcc_embedded_value val,
    bool checked);
ocamlcc_embedded_value ocamlcc_embedded_string_length(ocamlcc_embedded_value s);
ocamlcc_embedded_value ocamlcc_embedded_string_get(
    ocamlcc_embedded_value s,
    ocamlcc_embedded_value idx,
    bool checked);
ocamlcc_embedded_value ocamlcc_embedded_bytes_create(ocamlcc_embedded_value len);
ocamlcc_embedded_value ocamlcc_embedded_bytes_set(
    ocamlcc_embedded_value b,
    ocamlcc_embedded_value idx,
    ocamlcc_embedded_value ch,
    bool checked);
ocamlcc_embedded_value ocamlcc_embedded_bytes_of_slice(const uint8_t *data, uint32_t len);
ocamlcc_embedded_status ocamlcc_embedded_bytes_copy_out(
    ocamlcc_embedded_value value,
    ocamlcc_embedded_bytes_buf *out);
ocamlcc_embedded_value ocamlcc_embedded_int_array_of_slice(const int32_t *data, uint32_t len);
ocamlcc_embedded_status ocamlcc_embedded_int_array_copy_out(
    ocamlcc_embedded_value value,
    ocamlcc_embedded_int_array_buf *out);
ocamlcc_embedded_value ocamlcc_embedded_closure(
    ocamlcc_embedded_closure_fn fn,
    unsigned arity,
    unsigned env_count,
    const ocamlcc_embedded_value *env);
ocamlcc_embedded_value ocamlcc_embedded_closure_env(
    ocamlcc_embedded_value closure,
    unsigned index);
ocamlcc_embedded_value ocamlcc_embedded_apply(
    ocamlcc_embedded_value closure,
    unsigned argc,
    const ocamlcc_embedded_value *args);
void ocamlcc_embedded_retain(ocamlcc_embedded_value value);
void ocamlcc_embedded_release(ocamlcc_embedded_value value);
struct ocamlcc_embedded_stats ocamlcc_embedded_measure(void);

#ifdef __cplusplus
}
#endif

#endif
