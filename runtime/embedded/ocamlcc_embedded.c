#include "ocamlcc_embedded.h"

/* Fixed-size slots for the prototype's acyclic blocks. */
struct block {
    unsigned refs;
    unsigned count;
    ocamlcc_embedded_value fields[OCAMLCC_EMBEDDED_MAX_FIELDS];
};

enum { slots = 8 };
static struct block arena[slots];
static unsigned allocations;
static unsigned retains;
static unsigned live;
static unsigned peak;

bool ocamlcc_embedded_can_allocate(unsigned count)
{
    return count <= slots - live;
}

ocamlcc_embedded_value ocamlcc_embedded_block(unsigned count, const ocamlcc_embedded_value *fields)
{
    if (count == 0 || count > OCAMLCC_EMBEDDED_MAX_FIELDS)
        __builtin_trap();
    for (unsigned i = 0; i < slots; ++i) {
        struct block *block = &arena[i];
        if (block->refs == 0) {
            block->refs = 1;
            block->count = count;
            for (unsigned field = 0; field < count; ++field)
                block->fields[field] = fields[field];
            ++allocations;
            if (++live > peak)
                peak = live;
            return (ocamlcc_embedded_value)block;
        }
    }
    __builtin_trap();
}

static struct block *owned_block(ocamlcc_embedded_value value)
{
    uintptr_t base = (uintptr_t)arena;
    uintptr_t limit = base + sizeof(arena);
    if (value < base || value >= limit)
        __builtin_trap();
    uintptr_t offset = value - base;
    if (offset % sizeof(arena[0]) != 0)
        __builtin_trap();
    struct block *block = &arena[offset / sizeof(arena[0])];
    if (block->refs == 0)
        __builtin_trap();
    return block;
}

ocamlcc_embedded_value ocamlcc_embedded_field(ocamlcc_embedded_value owner, unsigned field)
{
    const struct block *block = owned_block(owner);
    if (field >= block->count)
        __builtin_trap();
    return block->fields[field];
}

ocamlcc_embedded_value ocamlcc_embedded_field_owned(ocamlcc_embedded_value owner, unsigned field)
{
    ocamlcc_embedded_value value = ocamlcc_embedded_field(owner, field);
    ocamlcc_embedded_retain(value);
    return value;
}

void ocamlcc_embedded_retain(ocamlcc_embedded_value value)
{
    if ((value & 1u) == 0) {
        ++owned_block(value)->refs;
        ++retains;
    }
}

void ocamlcc_embedded_release(ocamlcc_embedded_value value)
{
    if ((value & 1u) != 0)
        return;
    struct block *block = owned_block(value);
    if (--block->refs == 0) {
        --live;
        for (unsigned field = 0; field < block->count; ++field)
            ocamlcc_embedded_release(block->fields[field]);
    }
}

ocamlcc_embedded_value ocamlcc_embedded_drop_reuse(ocamlcc_embedded_value value)
{
    if ((value & 1u) != 0)
        return 0;
    struct block *block = owned_block(value);
    if (block->refs == 1) {
        unsigned count = block->count;
        block->count = 0;
        for (unsigned field = 0; field < count; ++field)
            ocamlcc_embedded_release(block->fields[field]);
        return (ocamlcc_embedded_value)block;
    }
    --block->refs;
    return 0;
}

void ocamlcc_embedded_free_reuse(ocamlcc_embedded_value token)
{
    if (token == 0)
        return;
    struct block *block = owned_block(token);
    if (block->refs != 1 || block->count != 0)
        __builtin_trap();
    block->refs = 0;
    --live;
}

ocamlcc_embedded_value ocamlcc_embedded_alloc_reuse(
    ocamlcc_embedded_value primary,
    ocamlcc_embedded_value fallback,
    unsigned count,
    const ocamlcc_embedded_value *fields)
{
    if (count == 0 || count > OCAMLCC_EMBEDDED_MAX_FIELDS)
        __builtin_trap();
    ocamlcc_embedded_value token = primary;
    if (token != 0) {
        ocamlcc_embedded_free_reuse(fallback);
    } else if (fallback != 0) {
        token = fallback;
    } else {
        return ocamlcc_embedded_block(count, fields);
    }
    struct block *block = owned_block(token);
    if (block->refs != 1 || block->count != 0)
        __builtin_trap();
    block->count = count;
    for (unsigned field = 0; field < count; ++field)
        block->fields[field] = fields[field];
    return (ocamlcc_embedded_value)block;
}

struct ocamlcc_embedded_stats ocamlcc_embedded_measure(void)
{
    return (struct ocamlcc_embedded_stats){allocations, retains, live, peak,
                              peak * sizeof(arena[0]), sizeof(arena)};
}
