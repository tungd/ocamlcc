/*
 * arc.h — Perceus-style Automatic Reference Counting (design doc §4.2).
 *
 * Object layout: the header precedes the user data pointer. Reference
 * counts use C11 atomics for thread-safe multi-queue Mobile FFI; the
 * 0xFFFFFFFF sentinel marks immortal/static objects.
 */
#ifndef OCAMLCC_ARC_H
#define OCAMLCC_ARC_H

#include <stdatomic.h>
#include <stddef.h>
#include <stdint.h>

#define ARC_IMMORTAL 0xFFFFFFFFu

/* Object tags >= 245 are reserved for runtime-managed objects; OCaml
 * algebraic constructors use 0..243 (244 is Forcing_tag). */
#define ARC_TAG_ARRAY       245u
#define ARC_TAG_PAP         246u
#define ARC_TAG_CLOSURE     247u
#define ARC_TAG_OBJECT      248u
#define ARC_TAG_WEAK        249u
#define ARC_TAG_FIBER       250u
#define ARC_TAG_STRING      252u
#define ARC_TAG_FLOAT       253u
#define ARC_TAG_FLOAT_ARRAY 254u
#define ARC_TAG_CUSTOM      255u
#define ARC_TAG_LAZY        256u
#define ARC_TAG_FORCING     257u
#define ARC_TAG_FORWARD     258u

#define ARC_CUSTOM_INT32     0u
#define ARC_CUSTOM_INT64     1u
#define ARC_CUSTOM_NATIVEINT 2u
#define ARC_CUSTOM_MUTEX     3u
#define ARC_CUSTOM_COND      4u
#define ARC_CUSTOM_THREAD    5u
#define ARC_CUSTOM_BIGARRAY  6u
#define ARC_CUSTOM_BIGARRAY_BUFFER 7u
#define ARC_CUSTOM_FOREIGN   8u

/* The top scan-count bit is spare when the payload cannot hold 32768
 * fields. Larger blocks retain the full scan count. */
#define ARC_FLAG_WEAK_TARGET 0x8000u

typedef struct ArcHeader {
    _Atomic uint32_t refcount;    /* 0xFFFFFFFF = immortal/static */
    uint16_t         tag;         /* constructor tag / object kind */
    _Atomic uint16_t scan_fields; /* pointer-field count and weak-target hint */
    uint32_t         byte_size;   /* total size, for slab reuse */
    /* Cycle state, or a string length / custom kind on unscanned values.
     * Concurrent slab registrations and large-root vector swaps may write
     * this word while another owner checks the buffered bit. */
    _Atomic uint32_t reserved;
} ArcHeader;

_Static_assert(sizeof(ArcHeader) == 16u, "ArcHeader must remain 16 bytes");
_Static_assert(offsetof(ArcHeader, refcount) == 0 &&
               offsetof(ArcHeader, tag) == 4 && offsetof(ArcHeader, reserved) == 12,
               "ArcHeader offsets used by inline reference counting");


static inline int arc_scan_bit_available(uint32_t byte_size)
{
    return byte_size < ARC_FLAG_WEAK_TARGET * 8u;
}

static inline int arc_has_spare_scan_bit(const ArcHeader *header)
{
    return arc_scan_bit_available(header->byte_size);
}

static inline uint16_t arc_decode_scan(uint32_t byte_size, uint16_t count)
{
    if (arc_scan_bit_available(byte_size))
        return (uint16_t)(count & ~ARC_FLAG_WEAK_TARGET);
    return count;
}

static inline uint16_t arc_scan_count(const ArcHeader *header)
{
    uint16_t count = atomic_load_explicit(&header->scan_fields, memory_order_relaxed);
    return arc_decode_scan(header->byte_size, count);
}

typedef struct ArcClosure {
    void    *code;   /* entry point owns clos and arg0 through arg_{arity-1} */
    uint64_t arity;  /* expected parameter count (>= 1) */
    uint64_t env[];  /* captured free variables */
} ArcClosure;

typedef struct ArcPap {
    ArcClosure *orig;        /* underlying closure */
    uint64_t    total_arity; /* orig->arity */
    uint64_t    n_applied;   /* number of arguments captured so far */
    int64_t     args[];      /* captured arguments */
} ArcPap;

void *arc_alloc(uint16_t tag, uint16_t scan_fields, uint32_t byte_size);
/* A scanned tag-zero pair. Consumes one reference for each field. */
int64_t *arc_alloc_pair(int64_t first, int64_t second);
void *arc_alloc_bytes(uint64_t len);
/* Raw arc_alloc arrays can contain pointers; these generated-array
 * entry points use the immediate-only fast path until a pointer store. */
void *arc_alloc_array(uint64_t len, int64_t init);
void *ocamlcc_alloc_immediate_array(uint32_t byte_size);
void ocamlcc_addr_array_set(int64_t arr, int64_t idx_val, int64_t value);
void  arc_retain(void *obj);
void  arc_release(void *obj);
void  ocamlcc_release_dead(void *obj);
void  arc_retain_val(int64_t val);
void  arc_release_val(int64_t val);
void *arc_drop_reuse(int64_t val);
/* Consumes the parent after loading its first n immutable fields once
 * each. The loads become owned. Optionally return a drop-reuse token. */
void *arc_take_fields(int64_t *obj, uint32_t n, int reuse);
void *arc_alloc_reuse(void *reuse_tok, uint16_t tag, uint16_t scan_fields, uint32_t byte_size);
void *arc_alloc_reuse_or(void *primary, void *fallback, uint16_t tag,
                         uint16_t scan_fields, uint32_t byte_size);
void  arc_free_reuse(void *reuse_tok);
/* Tagged, advisory sharing test for choosing a traversal. A concurrent
 * retain or release can change the count immediately after the load. */
int64_t ocamlcc_arc_is_shared(int64_t val);
int64_t arc_live_objects(void);
int64_t arc_reuse_hits(void);
int64_t ocamlcc_arc_live(int64_t unit);
int64_t ocamlcc_arc_reuse(int64_t unit);
int64_t ocamlcc_arc_collect(int64_t unit);
int64_t ocamlcc_arc_collect_slice(int64_t budget_val);
int64_t ocamlcc_arc_sched_slice(int64_t unit);
int64_t ocamlcc_arc_slab_count(int64_t unit);
int64_t ocamlcc_arc_live_bytes(int64_t unit);
int64_t ocamlcc_arc_cycle_roots(int64_t unit);
int64_t ocamlcc_arc_local_magazine_slots(int64_t unit);
int64_t ocamlcc_process_rss_bytes(int64_t unit);
int64_t ocamlcc_process_peak_rss_bytes(int64_t unit);
int64_t ocamlcc_weak_table_cap(int64_t unit);

typedef struct {
    int64_t live_bytes;            /* Live object headers and payloads. */
    int64_t active_slabs;
    int64_t local_magazine_slots;  /* Calling thread only. */
    int64_t cycle_roots;
} ArcMemoryStats;

ArcMemoryStats arc_memory_stats(void);

/* Exception state uses per-thread storage on host runtimes and a direct
 * process slot in single-threaded freestanding builds. */
extern _Atomic uint32_t ocamlcc_exn_active;
#ifdef OCAMLCC_FREESTANDING
extern int64_t ocamlcc_exn_slot;
#endif
int64_t ocamlcc_get_exn(void);
void    ocamlcc_set_exn(int64_t exn);
void    ocamlcc_format_exn(int64_t ex, char *buf, size_t cap);
void    ocamlcc_raise_invalid_arg_oob(void);

/* Raise Invalid_argument for a coroutine/scheduler cross-call (e.g.
   Fiber.suspend inside a spawned fiber, Fiber.yield inside a coroutine). */
void ocamlcc_fiber_raise_invalid(void);

/* Raise Sys_error when a PAL pipe cannot be created. */
void ocamlcc_raise_sys_error_pipe(void);
int64_t caml_fresh_oo_id(int64_t ignored);
int64_t caml_alloc_dummy(int64_t size_val);
int64_t caml_alloc_dummy_float(int64_t size_val);
int64_t caml_alloc_dummy_lazy(int64_t size_val);
int64_t caml_update_dummy(int64_t dummy_val, int64_t new_val);
int64_t caml_update_dummy_lazy(int64_t dummy_val, int64_t new_val);

int64_t ocamlcc_weak_create(int64_t len);
int64_t ocamlcc_weak_length(int64_t weak_val);
int64_t ocamlcc_weak_set(int64_t weak_val, int64_t idx, int64_t opt_val);
int64_t ocamlcc_weak_get(int64_t weak_val, int64_t idx);
int64_t ocamlcc_weak_get_copy(int64_t weak_val, int64_t idx);
int64_t ocamlcc_weak_check(int64_t weak_val, int64_t idx);

int64_t ocamlcc_print_int_val(int64_t val);
int64_t ocamlcc_print_char_val(int64_t val);
int64_t ocamlcc_print_float_val(int64_t val);
int64_t ocamlcc_print_string_val(int64_t val);
int64_t ocamlcc_prerr_string_val(int64_t val);
int64_t ocamlcc_print_endline_val(int64_t val);
void    ocamlcc_exit_val(int64_t val) __attribute__((noreturn));

int64_t ocamlcc_alloc_float(double d);
void ocamlcc_store_boxed_float(int64_t *slot, double value);
int64_t ocamlcc_ba_uint8_copy(const void *data, uint64_t len);

int64_t ocamlcc_alloc_custom(uint32_t kind, uint64_t bits);

/* Named values: the OCaml side registers through the stdlib's
   Callback.register (caml_register_named_value); C stubs look values up
   with caml_named_value, which returns NULL when absent.  Registered
   values are retained for the process lifetime. */
void           caml_register_named_value(const char *name, int64_t v);
const int64_t *caml_named_value(const char *name);
int64_t ocamlcc_gen_makearray(int64_t n, const int64_t *elems);
int64_t ocamlcc_gen_array_get(int64_t safe, int64_t arr, int64_t idx_val);
int64_t ocamlcc_gen_array_set(int64_t safe, int64_t arr, int64_t idx_val, int64_t v);

/* Borrowed inputs and tagged indices. CamlinternalBulkOps validates the slices. */
int64_t ocamlcc_bulk_array_sub(int64_t src, int64_t off, int64_t len);
int64_t ocamlcc_bulk_array_blit(int64_t src, int64_t src_off, int64_t dst,
                               int64_t dst_off, int64_t len);
int64_t ocamlcc_bulk_array_fill(int64_t dst, int64_t off, int64_t len, int64_t value);

int64_t caml_format_float(int64_t fmt_val, int64_t float_val);
int64_t caml_float_of_string(int64_t s_val);

int64_t caml_int32_to_float(int64_t v);
int64_t caml_int32_of_float(int64_t v);
int64_t caml_int32_bits_of_float(int64_t v);
int64_t caml_int32_float_of_bits(int64_t v);
int64_t caml_int64_to_float(int64_t v);
int64_t caml_int64_of_float(int64_t v);
int64_t caml_int64_bits_of_float(int64_t v);
int64_t caml_int64_float_of_bits(int64_t v);
int64_t caml_nativeint_to_float(int64_t v);
int64_t caml_nativeint_of_float(int64_t v);

int64_t caml_sqrt_float(int64_t v);
int64_t caml_floor_float(int64_t v);
int64_t caml_ceil_float(int64_t v);
int64_t caml_fmod_float(int64_t a, int64_t b);
int64_t caml_copysign_float(int64_t a, int64_t b);
int64_t caml_classify_float(int64_t v);

int64_t caml_compare(int64_t a, int64_t b);
int64_t caml_equal(int64_t a, int64_t b);
int64_t caml_notequal(int64_t a, int64_t b);
int64_t caml_lessthan(int64_t a, int64_t b);
int64_t caml_lessequal(int64_t a, int64_t b);
int64_t caml_greaterthan(int64_t a, int64_t b);
int64_t caml_greaterequal(int64_t a, int64_t b);
int64_t caml_hash(int64_t count, int64_t limit, int64_t seed, int64_t obj);

/* Public C application borrows clos and consumes the arguments. */
int64_t ocamlcc_apply1(int64_t clos, int64_t a0);
int64_t ocamlcc_apply2(int64_t clos, int64_t a0, int64_t a1);
int64_t ocamlcc_apply3(int64_t clos, int64_t a0, int64_t a1, int64_t a2);
int64_t ocamlcc_apply4(int64_t clos, int64_t a0, int64_t a1, int64_t a2, int64_t a3);
int64_t ocamlcc_apply_n(int64_t clos, int64_t argc, int64_t *argv);
/* Raw application consumes clos and the arguments. The thread is a mutator. */
int64_t ocamlcc_apply1_raw(int64_t clos, int64_t a0);
int64_t ocamlcc_apply2_raw(int64_t clos, int64_t a0, int64_t a1);
int64_t ocamlcc_apply3_raw(int64_t clos, int64_t a0, int64_t a1, int64_t a2);
int64_t ocamlcc_apply4_raw(int64_t clos, int64_t a0, int64_t a1, int64_t a2, int64_t a3);
int64_t ocamlcc_apply_n_raw(int64_t clos, int64_t argc, int64_t *argv);

/* Mutator-gate hooks used at C->OCaml FFI entrypoints so ocamlcc_arc_collect
   drains active FFI mutators safely. C hosts must not drop/mutate cycle-
   candidate objects directly outside ocamlcc_apply* during collection. */
int  arc_mutator_enter(void);
void arc_mutator_leave(int entered);

/* Threads. While this is zero, one thread runs all OCaml code, and mutable
 * fields need no lock. It starts at one, so a C host needs to do nothing.
 * The entry point of an OCaml executable clears it, and Domain.spawn or
 * Thread.create sets it again before the new thread starts.
 *
 * Call arc_threads_begin on an OCaml thread before C code gives a callback
 * to a thread that C created. Entering the runtime from such a thread also
 * sets the flag, but an OCaml thread that is between a load and its retain
 * at that moment would not see it. */
extern _Atomic uint32_t ocamlcc_threads_started;
void arc_threads_begin(void);
/* The calling thread is the only one that uses this runtime so far. */
void arc_single_thread(void);

/* Makes a value that is never freed immortal, so later uses write no count.
 * The value is one that a module holds until exit. The path selects a field
 * of it, then a field of that, 16 bits a level from the low end, each an
 * index plus one. All of them must be immutable. Every value on the path is
 * included, and what a closure captures. Does nothing for a value that
 * another thread might be using. */
int64_t ocamlcc_pin_path(int64_t root, int64_t path);

/* Both work with or without other threads. The slot is a field of a block
 * that the caller keeps alive. Load returns an owned value. Exchange takes
 * ownership of the new value and returns the old one, still owned. */
int64_t ocamlcc_load_shared(int64_t *slot);
int64_t arc_exchange_slot(int64_t *slot, int64_t value);
/* Exchange, then release the old value. */
void ocamlcc_store_shared(int64_t *slot, int64_t value);

#endif /* OCAMLCC_ARC_H */
