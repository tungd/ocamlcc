#include "ocamlcc_embedded.h"

#include <stddef.h>
#include <string.h>

/* Fixed-size slots for acyclic blocks with O(1)-stack iterative release. */
struct block {
    struct ocamlcc_embedded_header hdr;
    ocamlcc_embedded_value fields[OCAMLCC_EMBEDDED_MAX_FIELDS];
};

enum {
    slots = OCAMLCC_EMBEDDED_ARENA_SLOTS,
    drop_none = 0xffffu
};

_Static_assert(OCAMLCC_EMBEDDED_ARENA_SLOTS > 0 && OCAMLCC_EMBEDDED_ARENA_SLOTS < 0xffffu,
               "OCAMLCC_EMBEDDED_ARENA_SLOTS must fit in uint16_t");
_Static_assert(OCAMLCC_EMBEDDED_MAX_FIELDS > 0 && OCAMLCC_EMBEDDED_MAX_FIELDS <= 0xffffu,
               "OCAMLCC_EMBEDDED_MAX_FIELDS must fit in uint16_t");
_Static_assert(offsetof(struct block, fields) == sizeof(struct ocamlcc_embedded_header),
               "block fields must immediately follow ocamlcc_embedded_header");
_Static_assert(sizeof(ocamlcc_embedded_closure_fn) == sizeof(ocamlcc_embedded_value),
               "closure function pointer must match ocamlcc_embedded_value width");
_Static_assert(offsetof(struct ocamlcc_embedded_const_closure, fn) == sizeof(struct ocamlcc_embedded_header),
               "const closure payload must immediately follow ocamlcc_embedded_header");

static struct block arena[slots];
static unsigned allocations;
static unsigned retains;
static unsigned live;
static unsigned peak;

bool ocamlcc_embedded_can_allocate(unsigned count)
{
    return count <= slots - live;
}

static struct block *allocate_slot(uint8_t tag, uint8_t flags, uint16_t count)
{
    for (unsigned i = 0; i < slots; ++i) {
        struct block *block = &arena[i];
        if (block->hdr.refs == 0) {
            block->hdr = (struct ocamlcc_embedded_header){
                .refs = 1, .tag = tag, .flags = flags,
                .count = count, .next_drop = drop_none
            };
            return block;
        }
    }
    __builtin_trap();
}

static ocamlcc_embedded_value publish_slot(struct block *block)
{
    ++allocations;
    if (++live > peak)
        peak = live;
    return (ocamlcc_embedded_value)block;
}

static void initialize_fields(struct block *block, const ocamlcc_embedded_value *fields)
{
    for (unsigned field = 0; field < block->hdr.count; ++field)
        block->fields[field] = fields[field];
}

ocamlcc_embedded_value ocamlcc_embedded_block_tagged(
    unsigned tag,
    unsigned count,
    const ocamlcc_embedded_value *fields)
{
    if (tag > 255u || count > OCAMLCC_EMBEDDED_MAX_FIELDS)
        __builtin_trap();
    struct block *block = allocate_slot((uint8_t)tag, OCAMLCC_EMBEDDED_FLAG_FIELDS, (uint16_t)count);
    initialize_fields(block, fields);
    return publish_slot(block);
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
    if (block->hdr.refs == 0 || block->hdr.refs == OCAMLCC_EMBEDDED_REFS_IMMORTAL)
        __builtin_trap();
    return block;
}

static const struct ocamlcc_embedded_header *const_header(ocamlcc_embedded_value value)
{
    uintptr_t ptr = value & ~(uintptr_t)3u;
    uintptr_t base = (uintptr_t)arena;
    uintptr_t limit = base + sizeof(arena);
    if (ptr == 0 || (ptr >= base && ptr < limit))
        __builtin_trap();
    const struct ocamlcc_embedded_header *hdr =
        (const struct ocamlcc_embedded_header *)ptr;
    if (hdr->refs != OCAMLCC_EMBEDDED_REFS_IMMORTAL)
        __builtin_trap();
    return hdr;
}

static const struct ocamlcc_embedded_header *read_header(ocamlcc_embedded_value value)
{
    if ((value & 1u) != 0)
        __builtin_trap();
    if ((value & 3u) == 2u)
        return const_header(value);
    return &owned_block(value)->hdr;
}

static const ocamlcc_embedded_value *header_fields(const struct ocamlcc_embedded_header *hdr)
{
    return (const ocamlcc_embedded_value *)(hdr + 1);
}

static const uint8_t *header_bytes(const struct ocamlcc_embedded_header *hdr)
{
    return (const uint8_t *)(hdr + 1);
}

static void release_children_iter(struct block *first)
{
    uint16_t head = (uint16_t)(first - arena);
    first->hdr.next_drop = drop_none;
    while (head != drop_none) {
        struct block *block = &arena[head];
        head = block->hdr.next_drop;
        block->hdr.next_drop = drop_none;
        unsigned count = block->hdr.count;
        uint8_t flags = block->hdr.flags;
        block->hdr.count = 0;
        if (flags == OCAMLCC_EMBEDDED_FLAG_BYTES)
            continue;
        unsigned start = (flags == OCAMLCC_EMBEDDED_FLAG_CLOSURE) ? 2u : 0u;
        for (unsigned field = start; field < count; ++field) {
            ocamlcc_embedded_value child_val = block->fields[field];
            if ((child_val & 1u) != 0)
                continue;
            if ((child_val & 3u) == 2u) {
                (void)const_header(child_val);
                continue;
            }
            struct block *child = owned_block(child_val);
            if (--child->hdr.refs == 0) {
                --live;
                child->hdr.next_drop = head;
                head = (uint16_t)(child - arena);
            }
        }
    }
}

unsigned ocamlcc_embedded_tag(ocamlcc_embedded_value value)
{
    return read_header(value)->tag;
}

static const struct ocamlcc_embedded_header *header_of_kind(
    ocamlcc_embedded_value value, bool bytes)
{
    const struct ocamlcc_embedded_header *hdr = read_header(value);
    if ((hdr->flags == OCAMLCC_EMBEDDED_FLAG_BYTES) != bytes)
        __builtin_trap();
    return hdr;
}

unsigned ocamlcc_embedded_block_length(ocamlcc_embedded_value value)
{
    return header_of_kind(value, false)->count;
}

unsigned ocamlcc_embedded_byte_length(ocamlcc_embedded_value value)
{
    return header_of_kind(value, true)->count;
}

const uint8_t *ocamlcc_embedded_bytes_ptr(ocamlcc_embedded_value value)
{
    return header_bytes(header_of_kind(value, true));
}

ocamlcc_embedded_value ocamlcc_embedded_field(ocamlcc_embedded_value owner, unsigned field)
{
    const struct ocamlcc_embedded_header *hdr = header_of_kind(owner, false);
    if (field >= hdr->count)
        __builtin_trap();
    return header_fields(hdr)[field];
}

ocamlcc_embedded_value ocamlcc_embedded_field_owned(ocamlcc_embedded_value owner, unsigned field)
{
    ocamlcc_embedded_value value = ocamlcc_embedded_field(owner, field);
    ocamlcc_embedded_retain(value);
    return value;
}

ocamlcc_embedded_value ocamlcc_embedded_set_field(
    ocamlcc_embedded_value owner,
    unsigned field,
    ocamlcc_embedded_value val)
{
    struct block *block = owned_block(owner);
    if (block->hdr.flags == OCAMLCC_EMBEDDED_FLAG_BYTES || field >= block->hdr.count)
        __builtin_trap();
    ocamlcc_embedded_value old = block->fields[field];
    block->fields[field] = val;
    ocamlcc_embedded_release(old);
    return ocamlcc_embedded_int(0);
}

ocamlcc_embedded_value ocamlcc_embedded_offset_ref(ocamlcc_embedded_value r, int32_t delta)
{
    struct block *block = owned_block(r);
    if (block->hdr.flags == OCAMLCC_EMBEDDED_FLAG_BYTES || block->hdr.count < 1)
        __builtin_trap();
    block->fields[0] = ocamlcc_embedded_offset(block->fields[0], delta);
    return ocamlcc_embedded_int(0);
}

ocamlcc_embedded_value ocamlcc_embedded_array_length(ocamlcc_embedded_value arr)
{
    return ocamlcc_embedded_int(ocamlcc_embedded_block_length(arr));
}

ocamlcc_embedded_value ocamlcc_embedded_array_make(
    ocamlcc_embedded_value len_val,
    ocamlcc_embedded_value init)
{
    int32_t len = ocamlcc_embedded_to_int(len_val);
    if (len < 0 || (uint32_t)len > OCAMLCC_EMBEDDED_MAX_FIELDS)
        __builtin_trap();
    unsigned count = (unsigned)len;
    struct block *block = allocate_slot(0, OCAMLCC_EMBEDDED_FLAG_FIELDS, (uint16_t)count);
    if (count == 0) {
        ocamlcc_embedded_release(init);
    } else {
        block->fields[0] = init;
        for (unsigned field = 1; field < count; ++field) {
            ocamlcc_embedded_retain(init);
            block->fields[field] = init;
        }
    }
    return publish_slot(block);
}

ocamlcc_embedded_value ocamlcc_embedded_array_get(
    ocamlcc_embedded_value arr,
    ocamlcc_embedded_value idx,
    bool checked)
{
    (void)checked;
    return ocamlcc_embedded_field_owned(arr, (uint32_t)ocamlcc_embedded_to_int(idx));
}

ocamlcc_embedded_value ocamlcc_embedded_array_set(
    ocamlcc_embedded_value arr,
    ocamlcc_embedded_value idx,
    ocamlcc_embedded_value val,
    bool checked)
{
    (void)checked;
    return ocamlcc_embedded_set_field(arr, (uint32_t)ocamlcc_embedded_to_int(idx), val);
}

ocamlcc_embedded_value ocamlcc_embedded_string_length(ocamlcc_embedded_value s)
{
    return ocamlcc_embedded_int(ocamlcc_embedded_byte_length(s));
}

ocamlcc_embedded_value ocamlcc_embedded_string_get(
    ocamlcc_embedded_value s,
    ocamlcc_embedded_value idx,
    bool checked)
{
    (void)checked;
    int32_t i = ocamlcc_embedded_to_int(idx);
    const struct ocamlcc_embedded_header *hdr = header_of_kind(s, true);
    if (i < 0 || (uint32_t)i >= hdr->count)
        __builtin_trap();
    return ocamlcc_embedded_int((uint32_t)header_bytes(hdr)[(unsigned)i]);
}

ocamlcc_embedded_value ocamlcc_embedded_bytes_create(ocamlcc_embedded_value len_val)
{
    int32_t len = ocamlcc_embedded_to_int(len_val);
    if (len < 0 || (size_t)len > sizeof(((struct block *)0)->fields))
        __builtin_trap();
    struct block *block = allocate_slot(OCAMLCC_EMBEDDED_TAG_STRING,
                                        OCAMLCC_EMBEDDED_FLAG_BYTES, (uint16_t)len);
    if (len > 0)
        memset(block->fields, 0, (size_t)len);
    return publish_slot(block);
}

ocamlcc_embedded_value ocamlcc_embedded_bytes_set(
    ocamlcc_embedded_value b,
    ocamlcc_embedded_value idx,
    ocamlcc_embedded_value ch,
    bool checked)
{
    (void)checked;
    int32_t i = ocamlcc_embedded_to_int(idx);
    struct block *block = owned_block(b);
    if (block->hdr.flags != OCAMLCC_EMBEDDED_FLAG_BYTES || i < 0 || (uint32_t)i >= block->hdr.count)
        __builtin_trap();
    ((uint8_t *)block->fields)[(unsigned)i] = (uint8_t)(ocamlcc_embedded_to_int(ch) & 0xff);
    return ocamlcc_embedded_int(0);
}

ocamlcc_embedded_value ocamlcc_embedded_bytes_of_slice(const uint8_t *data, uint32_t len)
{
    if ((len > 0 && data == NULL) || len > OCAMLCC_EMBEDDED_MAX_BYTES)
        __builtin_trap();
    ocamlcc_embedded_value b = ocamlcc_embedded_bytes_create(ocamlcc_embedded_int(len));
    if (len > 0) {
        struct block *block = owned_block(b);
        memcpy(block->fields, data, len);
    }
    return b;
}

static ocamlcc_embedded_status check_output_buffer(const void *data, unsigned cap, unsigned len)
{
    if (len > 0 && data == NULL)
        return OCAMLCC_EMBEDDED_ERR_NULL;
    return len > cap ? OCAMLCC_EMBEDDED_ERR_RANGE : OCAMLCC_EMBEDDED_OK;
}

ocamlcc_embedded_status ocamlcc_embedded_bytes_copy_out(
    ocamlcc_embedded_value value,
    ocamlcc_embedded_bytes_buf *out)
{
    if (out == NULL)
        return OCAMLCC_EMBEDDED_ERR_NULL;
    const struct ocamlcc_embedded_header *hdr = header_of_kind(value, true);
    unsigned len = hdr->count;
    ocamlcc_embedded_status status = check_output_buffer(out->data, out->cap, len);
    if (status != OCAMLCC_EMBEDDED_OK)
        return status;
    if (len > 0)
        memcpy(out->data, header_bytes(hdr), len);
    out->len = len;
    return OCAMLCC_EMBEDDED_OK;
}

ocamlcc_embedded_value ocamlcc_embedded_int_array_of_slice(const int32_t *data, uint32_t len)
{
    if ((len > 0 && data == NULL) || len > OCAMLCC_EMBEDDED_MAX_FIELDS)
        __builtin_trap();
    ocamlcc_embedded_value elems[OCAMLCC_EMBEDDED_MAX_FIELDS];
    for (uint32_t i = 0; i < len; ++i)
        elems[i] = ocamlcc_embedded_int((uint32_t)data[i]);
    return ocamlcc_embedded_block(len, elems);
}

ocamlcc_embedded_status ocamlcc_embedded_int_array_copy_out(
    ocamlcc_embedded_value value,
    ocamlcc_embedded_int_array_buf *out)
{
    if (out == NULL)
        return OCAMLCC_EMBEDDED_ERR_NULL;
    const struct ocamlcc_embedded_header *hdr = header_of_kind(value, false);
    unsigned len = hdr->count;
    ocamlcc_embedded_status status = check_output_buffer(out->data, out->cap, len);
    if (status != OCAMLCC_EMBEDDED_OK)
        return status;
    const ocamlcc_embedded_value *fields = header_fields(hdr);
    for (unsigned i = 0; i < len; ++i)
        out->data[i] = ocamlcc_embedded_to_int(fields[i]);
    out->len = len;
    return OCAMLCC_EMBEDDED_OK;
}

ocamlcc_embedded_value ocamlcc_embedded_closure(
    ocamlcc_embedded_closure_fn fn,
    unsigned arity,
    unsigned env_count,
    const ocamlcc_embedded_value *env)
{
    unsigned count = 2u + env_count;
    if (arity == 0 || count > OCAMLCC_EMBEDDED_MAX_FIELDS)
        __builtin_trap();
    struct block *block = allocate_slot(OCAMLCC_EMBEDDED_TAG_CLOSURE,
                                        OCAMLCC_EMBEDDED_FLAG_CLOSURE, (uint16_t)count);
    memcpy(&block->fields[0], &fn, sizeof(fn));
    block->fields[1] = ocamlcc_embedded_int(arity);
    for (unsigned j = 0; j < env_count; ++j)
        block->fields[2u + j] = env[j];
    return publish_slot(block);
}

ocamlcc_embedded_value ocamlcc_embedded_closure_env(
    ocamlcc_embedded_value closure,
    unsigned index)
{
    const struct ocamlcc_embedded_header *hdr = read_header(closure);
    if (hdr->flags != OCAMLCC_EMBEDDED_FLAG_CLOSURE || 2u + index >= hdr->count)
        __builtin_trap();
    return header_fields(hdr)[2u + index];
}

static ocamlcc_embedded_value ocamlcc_embedded_pap_thunk(
    ocamlcc_embedded_value pap_clos,
    const ocamlcc_embedded_value *rest_args)
{
    const struct ocamlcc_embedded_header *hdr = read_header(pap_clos);
    if (hdr->flags != OCAMLCC_EMBEDDED_FLAG_CLOSURE || hdr->count < 3u)
        __builtin_trap();
    const ocamlcc_embedded_value *fields = header_fields(hdr);
    unsigned rest_argc = (unsigned)ocamlcc_embedded_to_int(fields[1]);
    unsigned saved_argc = hdr->count - 3u;
    unsigned total = saved_argc + rest_argc;
    if (total > 16u)
        __builtin_trap();
    ocamlcc_embedded_value orig_clos = fields[2];
    ocamlcc_embedded_retain(orig_clos);
    ocamlcc_embedded_value combined[16];
    for (unsigned i = 0; i < saved_argc; ++i) {
        combined[i] = fields[3u + i];
        ocamlcc_embedded_retain(combined[i]);
    }
    for (unsigned i = 0; i < rest_argc; ++i)
        combined[saved_argc + i] = rest_args[i];
    ocamlcc_embedded_release(pap_clos);
    return ocamlcc_embedded_apply(orig_clos, total, combined);
}

ocamlcc_embedded_value ocamlcc_embedded_apply(
    ocamlcc_embedded_value closure,
    unsigned argc,
    const ocamlcc_embedded_value *args)
{
    if (argc == 0)
        return closure;
    for (;;) {
        const struct ocamlcc_embedded_header *hdr = read_header(closure);
        if (hdr->flags != OCAMLCC_EMBEDDED_FLAG_CLOSURE || hdr->count < 2u)
            __builtin_trap();
        const ocamlcc_embedded_value *fields = header_fields(hdr);
        ocamlcc_embedded_closure_fn fn;
        memcpy(&fn, &fields[0], sizeof(fn));
        unsigned arity = (unsigned)ocamlcc_embedded_to_int(fields[1]);
        if (arity == 0)
            __builtin_trap();
        if (argc == arity)
            return fn(closure, args);
        if (argc > arity) {
            closure = fn(closure, args);
            args += arity;
            argc -= arity;
        } else {
            if (1u + argc > OCAMLCC_EMBEDDED_MAX_FIELDS)
                __builtin_trap();
            ocamlcc_embedded_value pap_env[OCAMLCC_EMBEDDED_MAX_FIELDS];
            pap_env[0] = closure;
            for (unsigned i = 0; i < argc; ++i)
                pap_env[1u + i] = args[i];
            return ocamlcc_embedded_closure(
                ocamlcc_embedded_pap_thunk, arity - argc, 1u + argc, pap_env);
        }
    }
}

static struct block *refcounted_block(ocamlcc_embedded_value value)
{
    if ((value & 1u) != 0)
        return NULL;
    if ((value & 3u) == 2u) {
        (void)const_header(value);
        return NULL;
    }
    return owned_block(value);
}

void ocamlcc_embedded_retain(ocamlcc_embedded_value value)
{
    struct block *block = refcounted_block(value);
    if (block == NULL)
        return;
    if (block->hdr.refs >= OCAMLCC_EMBEDDED_REFS_IMMORTAL - 1u)
        __builtin_trap();
    ++block->hdr.refs;
    ++retains;
}

void ocamlcc_embedded_release(ocamlcc_embedded_value value)
{
    struct block *block = refcounted_block(value);
    if (block == NULL)
        return;
    if (--block->hdr.refs == 0) {
        --live;
        release_children_iter(block);
    }
}

ocamlcc_embedded_value ocamlcc_embedded_drop_reuse(ocamlcc_embedded_value value)
{
    struct block *block = refcounted_block(value);
    if (block == NULL)
        return 0;
    if (block->hdr.refs == 1) {
        release_children_iter(block);
        return (ocamlcc_embedded_value)block;
    }
    --block->hdr.refs;
    return 0;
}

static struct block *reuse_block(ocamlcc_embedded_value token)
{
    struct block *block = owned_block(token);
    if (block->hdr.refs != 1 || block->hdr.count != 0)
        __builtin_trap();
    return block;
}

void ocamlcc_embedded_free_reuse(ocamlcc_embedded_value token)
{
    if (token == 0)
        return;
    struct block *block = reuse_block(token);
    block->hdr.refs = 0;
    --live;
}

ocamlcc_embedded_value ocamlcc_embedded_alloc_reuse_tagged(
    ocamlcc_embedded_value primary,
    ocamlcc_embedded_value fallback,
    unsigned tag,
    unsigned count,
    const ocamlcc_embedded_value *fields)
{
    if (tag > 255u || count > OCAMLCC_EMBEDDED_MAX_FIELDS)
        __builtin_trap();
    ocamlcc_embedded_value token = primary;
    if (token != 0) {
        ocamlcc_embedded_free_reuse(fallback);
    } else if (fallback != 0) {
        token = fallback;
    } else {
        return ocamlcc_embedded_block_tagged(tag, count, fields);
    }
    struct block *block = reuse_block(token);
    block->hdr.tag = (uint8_t)tag;
    block->hdr.flags = OCAMLCC_EMBEDDED_FLAG_FIELDS;
    block->hdr.count = (uint16_t)count;
    initialize_fields(block, fields);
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
