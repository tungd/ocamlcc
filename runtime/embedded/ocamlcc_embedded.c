#include "ocamlcc_embedded.h"

/* Fixed-size slots for acyclic blocks with O(1)-stack iterative release. */
struct block {
    uint16_t refs;
    uint8_t tag;
    uint8_t count;
    uint16_t next_drop;
    ocamlcc_embedded_value fields[OCAMLCC_EMBEDDED_MAX_FIELDS];
};

enum {
    slots = OCAMLCC_EMBEDDED_ARENA_SLOTS,
    drop_none = 0xffffu
};

_Static_assert(OCAMLCC_EMBEDDED_ARENA_SLOTS > 0 && OCAMLCC_EMBEDDED_ARENA_SLOTS < 0xffffu,
               "OCAMLCC_EMBEDDED_ARENA_SLOTS must fit in uint16_t");
_Static_assert(OCAMLCC_EMBEDDED_MAX_FIELDS > 0 && OCAMLCC_EMBEDDED_MAX_FIELDS <= 255,
               "OCAMLCC_EMBEDDED_MAX_FIELDS must fit in uint8_t");

static struct block arena[slots];
static unsigned allocations;
static unsigned retains;
static unsigned live;
static unsigned peak;

bool ocamlcc_embedded_can_allocate(unsigned count)
{
    return count <= slots - live;
}

ocamlcc_embedded_value ocamlcc_embedded_block_tagged(
    unsigned tag,
    unsigned count,
    const ocamlcc_embedded_value *fields)
{
    if (tag > 255u || count == 0 || count > OCAMLCC_EMBEDDED_MAX_FIELDS)
        __builtin_trap();
    for (unsigned i = 0; i < slots; ++i) {
        struct block *block = &arena[i];
        if (block->refs == 0) {
            block->refs = 1;
            block->tag = (uint8_t)tag;
            block->count = (uint8_t)count;
            block->next_drop = drop_none;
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

ocamlcc_embedded_value ocamlcc_embedded_block(unsigned count, const ocamlcc_embedded_value *fields)
{
    return ocamlcc_embedded_block_tagged(0, count, fields);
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

static void release_children_iter(struct block *first)
{
    uint16_t head = (uint16_t)(first - arena);
    first->next_drop = drop_none;
    while (head != drop_none) {
        struct block *block = &arena[head];
        head = block->next_drop;
        block->next_drop = drop_none;
        unsigned count = block->count;
        block->count = 0;
        for (unsigned field = 0; field < count; ++field) {
            ocamlcc_embedded_value child_val = block->fields[field];
            if ((child_val & 1u) != 0)
                continue;
            struct block *child = owned_block(child_val);
            if (--child->refs == 0) {
                --live;
                child->next_drop = head;
                head = (uint16_t)(child - arena);
            }
        }
    }
}

unsigned ocamlcc_embedded_tag(ocamlcc_embedded_value value)
{
    return owned_block(value)->tag;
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
        struct block *block = owned_block(value);
        if (block->refs == 0xffffu)
            __builtin_trap();
        ++block->refs;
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
        release_children_iter(block);
    }
}

ocamlcc_embedded_value ocamlcc_embedded_drop_reuse(ocamlcc_embedded_value value)
{
    if ((value & 1u) != 0)
        return 0;
    struct block *block = owned_block(value);
    if (block->refs == 1) {
        release_children_iter(block);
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

ocamlcc_embedded_value ocamlcc_embedded_alloc_reuse_tagged(
    ocamlcc_embedded_value primary,
    ocamlcc_embedded_value fallback,
    unsigned tag,
    unsigned count,
    const ocamlcc_embedded_value *fields)
{
    if (tag > 255u || count == 0 || count > OCAMLCC_EMBEDDED_MAX_FIELDS)
        __builtin_trap();
    ocamlcc_embedded_value token = primary;
    if (token != 0) {
        ocamlcc_embedded_free_reuse(fallback);
    } else if (fallback != 0) {
        token = fallback;
    } else {
        return ocamlcc_embedded_block_tagged(tag, count, fields);
    }
    struct block *block = owned_block(token);
    if (block->refs != 1 || block->count != 0)
        __builtin_trap();
    block->tag = (uint8_t)tag;
    block->count = (uint8_t)count;
    for (unsigned field = 0; field < count; ++field)
        block->fields[field] = fields[field];
    return (ocamlcc_embedded_value)block;
}

ocamlcc_embedded_value ocamlcc_embedded_alloc_reuse(
    ocamlcc_embedded_value primary,
    ocamlcc_embedded_value fallback,
    unsigned count,
    const ocamlcc_embedded_value *fields)
{
    return ocamlcc_embedded_alloc_reuse_tagged(primary, fallback, 0, count, fields);
}

struct ocamlcc_embedded_stats ocamlcc_embedded_measure(void)
{
    return (struct ocamlcc_embedded_stats){allocations, retains, live, peak,
                              peak * sizeof(arena[0]), sizeof(arena)};
}
