/* Native implementations of standard-library primitives and Bigarray. */
#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE 1
#endif
#include "arc_internal.h"

#define OCAMLCC_CAML_ALLOC 1
#include "caml/custom.h"
#include <errno.h>
#include <fcntl.h>
#include <math.h>
#include <sched.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <time.h>
#include <unistd.h>
#if (defined(__APPLE__) || defined(__linux__)) && !defined(OCAMLCC_FREESTANDING)
#include <sys/resource.h>
#ifdef __APPLE__
#include <mach/mach.h>
#endif
#endif

static int ba_compare(const ArcBigarray *, const ArcBigarray *, int);
static uint32_t ba_hash(const ArcBigarray *);

static _Atomic int64_t lexing_engine;

int64_t ocamlcc_lexing_install_engine(int64_t engine)
{
    int64_t empty = 0;
    arc_retain_val(engine);
    if (!atomic_compare_exchange_strong_explicit(&lexing_engine, &empty, engine,
            memory_order_release, memory_order_relaxed))
        arc_release_val(engine);
    return 1;
}

static int64_t apply_lexing_engine(bool with_memory, int64_t tables,
                                  int64_t state, int64_t buffer)
{
    int64_t engine = atomic_load_explicit(&lexing_engine, memory_order_acquire);
    if (engine == 0)
        pal_abort();
    /* C primitives borrow their arguments. The OCaml closure takes owners. */
    arc_retain_val(engine);
    arc_retain_val(tables);
    arc_retain_val(buffer);
    return ocamlcc_apply4_raw(engine, tag_int(with_memory), tables, state, buffer);
}

int64_t caml_lex_engine(int64_t tables, int64_t state, int64_t buffer)
{
    return apply_lexing_engine(false, tables, state, buffer);
}

int64_t caml_new_lex_engine(int64_t tables, int64_t state, int64_t buffer)
{
    return apply_lexing_engine(true, tables, state, buffer);
}

static _Atomic int64_t g_next_oo_id = 0;

int64_t caml_fresh_oo_id(int64_t ignored)
{
    (void)ignored;
    int64_t id = atomic_fetch_add_explicit(&g_next_oo_id, 1, memory_order_relaxed);
    return tag_int(id);
}

int64_t caml_set_oo_id(int64_t obj)
{
    ((int64_t *)(uintptr_t)obj)[1] = caml_fresh_oo_id(1);
    arc_retain_val(obj);
    return obj;
}

DEFINE_IMMORTAL_STR(g_inv_arg_fn_str, "compare: functional value");
DEFINE_IMMORTAL_STR(g_inv_arg_bytes_str, "Bytes.create");
DEFINE_IMMORTAL_STR(g_inv_arg_array_str, "Array.make");
void *arc_alloc_bytes(uint64_t len)
{
    if (len > (uint64_t)UINT32_MAX - 1u - (uint64_t)sizeof(ArcHeader)) {
        raise_invalid_arg_imm(g_inv_arg_bytes_str.str);
        return (void *)(uintptr_t)1;
    }
    char *s = arc_alloc((uint16_t)ARC_TAG_STRING, 0u, (uint32_t)(len + 1u));
    ArcHeader *hdr = (ArcHeader *)s - 1;
    hdr->reserved = (uint32_t)len;
    s[len] = '\0';
    return s;
}

/* CamlinternalBulkOps checks the slices before entering these helpers.
   Bytes and strings have the same payload layout and may alias. */
int64_t ocamlcc_bulk_blit_bytes(int64_t src, int64_t src_off, int64_t dst,
                               int64_t dst_off, int64_t len)
{
    pal_memmove((char *)(uintptr_t)dst + (dst_off >> 1),
                (const char *)(uintptr_t)src + (src_off >> 1),
                (size_t)(len >> 1));
    return 1;
}

int64_t ocamlcc_bulk_fill_bytes(int64_t dst, int64_t off, int64_t len, int64_t ch)
{
    pal_memset((char *)(uintptr_t)dst + (off >> 1),
               (uint8_t)(ch >> 1), (size_t)(len >> 1));
    return 1;
}

void *arc_alloc_array(uint64_t len, int64_t init)
{
    if (len > ((uint64_t)UINT32_MAX - (uint64_t)sizeof(ArcHeader)) / 8u) {
        arc_release_val(init);
        raise_invalid_arg_imm(g_inv_arg_array_str.str);
        return (void *)(uintptr_t)1;
    }
    if (len > 0 && is_heap_ptr(init)) {
        const ArcHeader *ihdr = (const ArcHeader *)(uintptr_t)init - 1;
        if (ihdr->tag == (uint16_t)ARC_TAG_FLOAT) {
            uint64_t bits;
            pal_memcpy(&bits, (const void *)(uintptr_t)init, sizeof(bits));
            uint64_t *farr = (uint64_t *)arc_alloc((uint16_t)ARC_TAG_FLOAT_ARRAY,
                                                    0u, (uint32_t)(len * 8u));
            for (uint64_t i = 0; i < len; i++)
                farr[i] = bits;
            arc_release_val(init);
            return farr;
        }
    }
    uint16_t scan = len != 0 && is_heap_ptr(init) ? 1u : 0u;
    int64_t *arr = alloc_object(ARC_TAG_ARRAY, scan, (uint32_t)(len * 8u));
    if (len == 0) {
        arc_release_val(init);
        return arr;
    }
    if (len > 1 && is_heap_ptr(init)) {
        ArcHeader *ihdr = (ArcHeader *)(uintptr_t)init - 1;
        uint32_t rc = atomic_load_explicit(&ihdr->refcount, memory_order_relaxed);
        if (rc != ARC_IMMORTAL) {
            uint64_t extra = len - 1u;
            if (extra >= (uint64_t)(ARC_IMMORTAL - rc))
                pal_abort();
            refcount_add(ihdr, rc, (uint32_t)extra);
        }
    }
    for (uint64_t i = 0; i < len; i++)
        arr[i] = init;
    return arr;
}

/* ------------------------------------------------------------------ */
/* Tagged wrappers around minimal builtins.c I/O & exit                */
/* ------------------------------------------------------------------ */

extern void ocamlcc_print_int(int64_t n);
extern void ocamlcc_print_string(const char *s, size_t len);
extern void ocamlcc_print_endline(const char *s, size_t len);
extern void ocamlcc_exit(int64_t code) __attribute__((noreturn));

int64_t ocamlcc_print_int_val(int64_t val)
{
    ocamlcc_print_int(val >> 1);
    return 1;
}

int64_t ocamlcc_print_char_val(int64_t val)
{
    char ch = (char)(val >> 1);
    ocamlcc_print_string(&ch, 1u);
    return 1;
}

int64_t ocamlcc_print_string_val(int64_t val)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)val - 1;
    ocamlcc_print_string((const char *)(uintptr_t)val, (size_t)hdr->reserved);
    return 1;
}

int64_t ocamlcc_prerr_string_val(int64_t val)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)val - 1;
    pal_stderr_write((const void *)(uintptr_t)val, (size_t)hdr->reserved);
    return 1;
}

static int64_t copy_bytes(const void *source, size_t length)
{
    char *copy = arc_alloc_bytes(length);
    if (length != 0 && (uintptr_t)copy != 1u)
        pal_memcpy(copy, source, length);
    return (int64_t)(uintptr_t)copy;
}

static int64_t alloc_cstr_z(const char *source)
{
    size_t length = 0;
    if (source != NULL)
        while (source[length] != '\0')
            length++;
    return copy_bytes(source, length);
}

static int64_t box_c_strings(char *const *strings, size_t count)
{
    int64_t *array = arc_alloc(ARC_TAG_ARRAY, 0u, (uint32_t)((uint64_t)count * 8u));
    for (size_t i = 0; i < count; i++)
        array[i] = alloc_cstr_z(strings[i]);
    return (int64_t)(uintptr_t)array;
}

static int64_t make_single_field_block(uint16_t tag, int64_t value)
{
    int64_t *block = arc_alloc(tag, 1u, 8u);
    arc_retain_val(value);
    block[0] = value;
    return (int64_t)(uintptr_t)block;
}

static void raise_failure_cstr(const char *msg, size_t len)
{
    raise_string_arg((int64_t)(uintptr_t)ocamlcc_global_Failure, copy_bytes(msg, len));
}

void ocamlcc_store_boxed_float(int64_t *slot, double value)
{
    if (arc_has_threads()) {
        ocamlcc_store_shared(slot, ocamlcc_alloc_float(value));
        return;
    }
    int64_t old = *slot;
    if (is_heap_ptr(old)) {
        ArcHeader *hdr = (ArcHeader *)(uintptr_t)old - 1;
        /* A strong alias or a possible Weak.get must still see the old box. */
        if (hdr->tag == ARC_TAG_FLOAT &&
            atomic_load_explicit(&hdr->refcount, memory_order_acquire) == 1u &&
            !might_be_weak_target(hdr)) {
            *(double *)(uintptr_t)old = value;
            return;
        }
    }
    *slot = ocamlcc_alloc_float(value);
    arc_release_val(old);
}

/* ---- Named values (Callback.register / caml_named_value) ---- */

struct arc_named_value {
    const char *name;
    int64_t v;
    struct arc_named_value *next;
};

static struct arc_named_value *g_named_values = NULL;

void caml_register_named_value(const char *name, int64_t v)
{
    struct arc_named_value *nv = malloc(sizeof *nv);
    const char *copy = strdup(name);
    if (nv == NULL || copy == NULL) {
        raise_failure_cstr("Callback.register", 16u);
        return;
    }
    /* Registered values are held for the process lifetime. */
    arc_retain_val(v);
    nv->name = copy;
    nv->v = v;
    nv->next = g_named_values;
    g_named_values = nv;
}

static inline double unbox_float(int64_t v)
{
    double d;
    pal_memcpy(&d, (const void *)(uintptr_t)v, sizeof(double));
    return d;
}

static inline bool is_boxed_integer(uint32_t kind)
{
    return kind == ARC_CUSTOM_INT32 || kind == ARC_CUSTOM_INT64 || kind == ARC_CUSTOM_NATIVEINT;
}

static inline int64_t unbox_custom_i64(int64_t v)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
    if (hdr->reserved == ARC_CUSTOM_INT32) {
        int32_t w;
        pal_memcpy(&w, (const void *)(uintptr_t)v, sizeof(w));
        return (int64_t)w;
    }
    int64_t l;
    pal_memcpy(&l, (const void *)(uintptr_t)v, sizeof(l));
    return l;
}

int64_t ocamlcc_gen_makearray(int64_t n, const int64_t *elems)
{
    if (n <= 0)
        return (int64_t)(uintptr_t)arc_alloc((uint16_t)ARC_TAG_ARRAY, 0u, 0u);
    if (is_heap_ptr(elems[0])) {
        const ArcHeader *h0 = (const ArcHeader *)(uintptr_t)elems[0] - 1;
        if (h0->tag == (uint16_t)ARC_TAG_FLOAT) {
            double *farr = (double *)arc_alloc(
                (uint16_t)ARC_TAG_FLOAT_ARRAY, 0u, (uint32_t)((uint64_t)n * 8u));
            for (int64_t i = 0; i < n; i++) {
                farr[i] = unbox_float(elems[i]);
                arc_release_val(elems[i]);
            }
            return (int64_t)(uintptr_t)farr;
        }
    }
    int64_t *arr = ocamlcc_alloc_immediate_array((uint32_t)((uint64_t)n * 8u));
    int has_pointer = 0;
    for (int64_t i = 0; i < n; i++) {
        arr[i] = elems[i];
        has_pointer |= is_heap_ptr(elems[i]);
    }
    if (has_pointer)
        array_enable_scan((ArcHeader *)arr - 1);
    return (int64_t)(uintptr_t)arr;
}

int64_t ocamlcc_gen_array_get(int64_t safe, int64_t arr, int64_t idx_val)
{
    uint64_t idx = (uint64_t)(idx_val >> 1);
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)arr - 1;
    uint64_t len = (uint64_t)(hdr->byte_size >> 3);
    if (safe && idx >= len) {
        ocamlcc_raise_invalid_arg_oob();
        return 1;
    }
    if (hdr->tag == (uint16_t)ARC_TAG_FLOAT_ARRAY) {
        const double *farr = (const double *)(uintptr_t)arr;
        return ocamlcc_alloc_float(farr[idx]);
    }
    return arc_load_slot((int64_t *)(uintptr_t)arr + idx);
}

static inline void array_replace_owned(ArcHeader *hdr, int64_t *slot, int64_t value)
{
    if (is_heap_ptr(value))
        array_enable_scan(hdr);
    ocamlcc_store_shared(slot, value);
}

void ocamlcc_addr_array_set(int64_t arr, int64_t idx_val, int64_t value)
{
    ArcHeader *hdr = (ArcHeader *)(uintptr_t)arr - 1;
    int64_t *slot = (int64_t *)(uintptr_t)arr + (idx_val >> 1);
    array_replace_owned(hdr, slot, value);
}

int64_t ocamlcc_gen_array_set(int64_t safe, int64_t arr, int64_t idx_val, int64_t v)
{
    uint64_t idx = (uint64_t)(idx_val >> 1);
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)arr - 1;
    uint64_t len = (uint64_t)(hdr->byte_size >> 3);
    if (safe && idx >= len) {
        arc_release_val(v);
        ocamlcc_raise_invalid_arg_oob();
        return 1;
    }
    if (hdr->tag == (uint16_t)ARC_TAG_FLOAT_ARRAY) {
        double *farr = (double *)(uintptr_t)arr;
        farr[idx] = unbox_float(v);
        arc_release_val(v);
        return 1;
    }
    ocamlcc_addr_array_set(arr, idx_val, v);
    return 1;
}

static int array_is_flat_float(int64_t value)
{
    return ((const ArcHeader *)(uintptr_t)value - 1)->tag == ARC_TAG_FLOAT_ARRAY;
}

/* A marked array can still have immediate-only ranges. */
static int array_words_are_immediate(int64_t arr, const int64_t *words, size_t count)
{
    if (arc_scan_count((const ArcHeader *)(uintptr_t)arr - 1) == 0u)
        return 1;
    uint64_t tags = 1u;
    for (size_t i = 0; i < count; i++)
        tags &= (uint64_t)words[i];
    return (int)(tags & 1u);
}

static inline void array_replace_borrowed(int64_t *slot, int64_t value)
{
    if (!arc_has_threads() && *slot == value)
        return;
    arc_retain_val(value);
    ocamlcc_store_shared(slot, value);
}

/* Copy words that other threads may change. Returns one of the pointers. */
static int64_t copy_shared_words(int64_t *to, int64_t *from, size_t count)
{
    int64_t pointer = 1;
    for (size_t i = 0; i < count; i++) {
        to[i] = ocamlcc_load_shared(&from[i]);
        if (is_heap_ptr(to[i]))
            pointer = to[i];
    }
    return pointer;
}

/* Another thread can store the first pointer of an array at any time, so
 * serialize every threaded store through the slot lock. */
static void replace_shared_word(ArcHeader *dst, int64_t *to, int64_t *from)
{
    int64_t value = ocamlcc_load_shared(from);
    array_replace_owned(dst, to, value);
}

int64_t ocamlcc_bulk_array_sub(int64_t src, int64_t off, int64_t len)
{
    size_t count = (size_t)(len >> 1);
    size_t start = (size_t)(off >> 1);
    int flat_float = array_is_flat_float(src);
    if (arc_has_threads() && !flat_float) {
        int64_t *copy = ocamlcc_alloc_immediate_array((uint32_t)(count * sizeof(*copy)));
        if (is_heap_ptr(copy_shared_words(copy, (int64_t *)(uintptr_t)src + start, count)))
            array_enable_scan((ArcHeader *)copy - 1);
        return (int64_t)(uintptr_t)copy;
    }
    const void *from = (const char *)(uintptr_t)src + start * sizeof(int64_t);
    int needs_retain = !flat_float && !array_words_are_immediate(src, from, count);
    uint16_t tag = flat_float ? ARC_TAG_FLOAT_ARRAY : ARC_TAG_ARRAY;
    int64_t *copy = alloc_object(tag, (uint16_t)needs_retain,
                                 (uint32_t)(count * sizeof(*copy)));
    pal_memcpy(copy, from, count * sizeof(*copy));
    if (needs_retain)
        for (size_t i = 0; i < count; i++)
            arc_retain_val(copy[i]);
    return (int64_t)(uintptr_t)copy;
}

int64_t ocamlcc_bulk_array_blit(int64_t src, int64_t src_off, int64_t dst,
                              int64_t dst_off, int64_t len)
{
    size_t count = (size_t)(len >> 1);
    if (count == 0 || (src == dst && src_off == dst_off))
        return 1;

    int src_float = array_is_flat_float(src);
    int dst_float = array_is_flat_float(dst);
    if (src_float != dst_float) {
        /* Preserve the generic boxed/flat conversion for mixed layouts. */
        for (size_t i = 0; i < count; i++) {
            int64_t delta = (int64_t)i * 2;
            int64_t value = ocamlcc_gen_array_get(0, src, src_off + delta);
            ocamlcc_gen_array_set(0, dst, dst_off + delta, value);
        }
        return 1;
    }

    const void *src_slice = (const char *)(uintptr_t)src + (src_off >> 1) * 8;
    void *dst_slice = (char *)(uintptr_t)dst + (dst_off >> 1) * 8;
    const int64_t *from = src_slice;
    int64_t *to = dst_slice;
    if (arc_has_threads() && !src_float) {
        ArcHeader *hdr = (ArcHeader *)(uintptr_t)dst - 1;
        int64_t *words = (int64_t *)(uintptr_t)src + (src_off >> 1);
        bool backwards = src == dst && dst_off > src_off;
        for (size_t n = 0; n < count; n++) {
            size_t i = backwards ? count - 1u - n : n;
            replace_shared_word(hdr, &to[i], &words[i]);
        }
        return 1;
    }
    int immediate = src_float || array_words_are_immediate(src, from, count);
    if (immediate && (src_float || array_words_are_immediate(dst, to, count))) {
        pal_memmove(dst_slice, src_slice, count * sizeof(*to));
        return 1;
    }
    if (!immediate)
        array_enable_scan((ArcHeader *)(uintptr_t)dst - 1);
    if (src == dst && dst_off > src_off) {
        for (size_t i = count; i > 0; i--)
            array_replace_borrowed(&to[i - 1], from[i - 1]);
    } else {
        for (size_t i = 0; i < count; i++)
            array_replace_borrowed(&to[i], from[i]);
    }
    return 1;
}

int64_t ocamlcc_bulk_array_fill(int64_t dst, int64_t off, int64_t len, int64_t value)
{
    size_t count = (size_t)(len >> 1);
    if (count == 0)
        return 1;

    if (array_is_flat_float(dst)) {
        double *to = (double *)(uintptr_t)dst + (off >> 1);
        double unboxed = unbox_float(value);
        for (size_t i = 0; i < count; i++)
            to[i] = unboxed;
    } else {
        int64_t *to = (int64_t *)(uintptr_t)dst + (off >> 1);
        if (!arc_has_threads() && (value & 1) && array_words_are_immediate(dst, to, count)) {
            for (size_t i = 0; i < count; i++)
                to[i] = value;
        } else {
            if (is_heap_ptr(value))
                array_enable_scan((ArcHeader *)(uintptr_t)dst - 1);
            for (size_t i = 0; i < count; i++)
                array_replace_borrowed(&to[i], value);
        }
    }
    return 1;
}

extern int ocamlcc_snprintf_double(char *out, size_t cap, const char *fmt,
                                   size_t fmt_len, double d);
extern int ocamlcc_parse_double(const char *s, size_t len, double *out);

int64_t ocamlcc_print_float_val(int64_t val)
{
    char buf[64];
    int n = ocamlcc_snprintf_double(buf, sizeof(buf), "%.12g", 5u, unbox_float(val));
    if (n > 0)
        ocamlcc_print_string(buf, (size_t)n);
    return 1;
}

int64_t caml_format_float(int64_t fmt_val, int64_t float_val)
{
    const ArcHeader *fh = (const ArcHeader *)(uintptr_t)fmt_val - 1;
    char buf[512];
    int n = ocamlcc_snprintf_double(
        buf, sizeof(buf), (const char *)(uintptr_t)fmt_val,
        (size_t)fh->reserved, unbox_float(float_val));
    return copy_bytes(buf, n < 0 ? 0u : (size_t)n);
}

int64_t caml_float_of_string(int64_t s_val)
{
    const ArcHeader *sh = (const ArcHeader *)(uintptr_t)s_val - 1;
    double d = 0.0;
    if (!ocamlcc_parse_double((const char *)(uintptr_t)s_val,
                              (size_t)sh->reserved, &d)) {
        raise_failure_cstr("float_of_string", 15u);
        return 1;
    }
    return ocamlcc_alloc_float(d);
}

#define BOXED_FLOAT_CONVERSION(name, kind, type)                               \
    int64_t caml_##name##_to_float(int64_t v)                                  \
    {                                                                         \
        return ocamlcc_alloc_float((double)(type)unbox_custom_i64(v));         \
    }                                                                         \
    int64_t caml_##name##_of_float(int64_t v)                                  \
    {                                                                         \
        return ocamlcc_alloc_custom(kind, (uint64_t)(int64_t)(type)unbox_float(v)); \
    }

BOXED_FLOAT_CONVERSION(int32, ARC_CUSTOM_INT32, int32_t)
BOXED_FLOAT_CONVERSION(int64, ARC_CUSTOM_INT64, int64_t)
BOXED_FLOAT_CONVERSION(nativeint, ARC_CUSTOM_NATIVEINT, int64_t)
#undef BOXED_FLOAT_CONVERSION

int64_t caml_int32_bits_of_float(int64_t v)
{
    double d = unbox_float(v);
    float f = (float)d;
    uint32_t bits = 0;
    pal_memcpy(&bits, &f, sizeof(bits));
    return ocamlcc_alloc_custom(ARC_CUSTOM_INT32, (uint64_t)(int64_t)(int32_t)bits);
}

int64_t caml_int32_float_of_bits(int64_t v)
{
    uint32_t bits = (uint32_t)(int32_t)unbox_custom_i64(v);
    float f = 0.0f;
    pal_memcpy(&f, &bits, sizeof(f));
    return ocamlcc_alloc_float((double)f);
}

int64_t caml_int64_bits_of_float(int64_t v)
{
    uint64_t bits = 0;
    pal_memcpy(&bits, (const void *)(uintptr_t)v, sizeof(bits));
    return ocamlcc_alloc_custom(ARC_CUSTOM_INT64, bits);
}

int64_t caml_int64_float_of_bits(int64_t v)
{
    double d = 0.0;
    uint64_t bits = (uint64_t)unbox_custom_i64(v);
    pal_memcpy(&d, &bits, sizeof(d));
    return ocamlcc_alloc_float(d);
}

int64_t caml_classify_float(int64_t v)
{
    switch (fpclassify(unbox_float(v))) {
    case FP_NORMAL: return tag_int(0);
    case FP_SUBNORMAL: return tag_int(1);
    case FP_ZERO: return tag_int(2);
    case FP_INFINITE: return tag_int(3);
    default: return tag_int(4); /* FP_NAN */
    }
}

int64_t ocamlcc_print_endline_val(int64_t val)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)val - 1;
    ocamlcc_print_endline((const char *)(uintptr_t)val, (size_t)hdr->reserved);
    return 1;
}

void ocamlcc_exit_val(int64_t val)
{
    ocamlcc_exit(val >> 1);
}

/* ------------------------------------------------------------------ */
/* Bytes / String runtime primitives                                   */
/* ------------------------------------------------------------------ */

static int bytes_compare_raw(int64_t a, int64_t b)
{
    if (a == b)
        return 0;
    const ArcHeader *ha = (const ArcHeader *)(uintptr_t)a - 1;
    const ArcHeader *hb = (const ArcHeader *)(uintptr_t)b - 1;
    uint32_t la = ha->reserved;
    uint32_t lb = hb->reserved;
    uint32_t minlen = (la < lb) ? la : lb;
    const uint8_t *sa = (const uint8_t *)(uintptr_t)a;
    const uint8_t *sb = (const uint8_t *)(uintptr_t)b;
    for (uint32_t i = 0; i < minlen; i++) {
        if (sa[i] != sb[i])
            return (sa[i] < sb[i]) ? -1 : 1;
    }
    if (la != lb)
        return (la < lb) ? -1 : 1;
    return 0;
}

int64_t ocamlcc_bulk_equal_bytes(int64_t a, int64_t b)
{
    const ArcHeader *ha = (const ArcHeader *)(uintptr_t)a - 1;
    const ArcHeader *hb = (const ArcHeader *)(uintptr_t)b - 1;
    return tag_int(a == b || (ha->reserved == hb->reserved && bytes_compare_raw(a, b) == 0));
}

int64_t ocamlcc_bulk_compare_bytes(int64_t a, int64_t b)
{
    return tag_int(bytes_compare_raw(a, b));
}

/* ------------------------------------------------------------------ */
/* Polymorphic structural comparison & bounded hashing                 */
/* ------------------------------------------------------------------ */

/* C recursion depth is bounded so cyclic records cannot smash the C
 * stack; the shared step budget bounds tail-iterated cycles (e.g. cyclic
 * lists), which would otherwise spin forever without growing the stack. */
#define COMPARE_MAX_DEPTH 10000
#define COMPARE_MAX_STEPS 100000000LL

DEFINE_IMMORTAL_STR(g_inv_arg_cyc_str, "compare: cyclic structure");

enum { CMP_LESS = -1, CMP_EQUAL = 0, CMP_GREATER = 1, CMP_UNORDERED = 2, CMP_TAIL = 3 };

static int is_nan_bits(uint64_t bits)
{
    return (bits & 0x7fffffffffffffffULL) > 0x7ff0000000000000ULL;
}

static __attribute__((noinline)) int compare_f64_raw(double da, double db, int total)
{
    uint64_t ba = 0, bb = 0;
    pal_memcpy(&ba, &da, sizeof(ba));
    pal_memcpy(&bb, &db, sizeof(bb));
    int na = is_nan_bits(ba);
    int nb = is_nan_bits(bb);
    if (!total && (na || nb))
        return CMP_UNORDERED;
    if (na) {
        if (nb)
            return CMP_EQUAL;
        return -1;
    }
    if (nb)
        return 1;
    if (da < db)
        return -1;
    if (da > db)
        return 1;
    return 0;
}

static __attribute__((noinline)) int compare_float_arrays_raw(
    int64_t a, int64_t b, uint32_t fa, uint32_t fb, int total)
{
    if (fa != fb)
        return (fa < fb) ? -1 : 1;
    const double *pa = (const double *)(uintptr_t)a;
    const double *pb = (const double *)(uintptr_t)b;
    for (uint32_t i = 0; i < fa; i++) {
        int c = compare_f64_raw(pa[i], pb[i], total);
        if (c != 0)
            return c;
    }
    return 0;
}

static int64_t follow_forward(int64_t v, int64_t *steps)
{
    while (is_heap_ptr(v) &&
           arc_load_tag((const ArcHeader *)(uintptr_t)v - 1) == (uint16_t)ARC_TAG_FORWARD) {
        if (*steps <= 0) {
            raise_invalid_arg_imm(g_inv_arg_cyc_str.str);
            return 0;
        }
        (*steps)--;
        v = ((const int64_t *)(uintptr_t)v)[0];
    }
    return v;
}

static const struct custom_operations *foreign_custom_ops(int64_t v)
{
    if (!is_heap_ptr(v))
        return NULL;
    const ArcHeader *header = (const ArcHeader *)(uintptr_t)v - 1;
    if (arc_load_tag(header) != ARC_TAG_CUSTOM || header->reserved != ARC_CUSTOM_FOREIGN)
        return NULL;
    return Custom_ops_val(v);
}

/* A field that is read during a traversal. Its value stays alive with the
 * block that holds it unless another thread can replace it. */
static inline int64_t enter_field(int64_t *slot, bool threads)
{
    return threads ? ocamlcc_load_shared(slot) : *slot;
}

static inline void leave_field(int64_t value, bool threads)
{
    if (threads)
        arc_release_val(value);
}

static int val_compare_raw(int64_t a, int64_t b, int total, int depth, int64_t *steps);

/* Returns CMP_TAIL to continue with the last fields, stored in [next]. */
static inline __attribute__((always_inline)) int compare_blocks(
    int64_t a, int64_t b, int total, int depth, int64_t *steps, const bool threads,
    int64_t next[2])
{
    if (*steps <= 0) {
        raise_invalid_arg_imm(g_inv_arg_cyc_str.str);
        return 1;
    }
    (*steps)--;
    a = follow_forward(a, steps);
    if (ocamlcc_get_exn() != 0) return 1;
    b = follow_forward(b, steps);
    if (ocamlcc_get_exn() != 0) return 1;
    if (a == b && (total || !is_heap_ptr(a)))
        return 0;
    int ia = (a & 1) != 0;
    int ib = (b & 1) != 0;
    if (ia && ib)
        return (a < b) ? -1 : 1;
    if (ia || ib) {
        const struct custom_operations *ops = foreign_custom_ops(ia ? b : a);
        if (ops != NULL && ops->compare_ext != NULL)
            return ops->compare_ext(a, b);
        return ia ? -1 : 1;
    }

    const ArcHeader *ha = (const ArcHeader *)(uintptr_t)a - 1;
    const ArcHeader *hb = (const ArcHeader *)(uintptr_t)b - 1;
    uint16_t raw_a = arc_load_tag(ha);
    uint16_t raw_b = arc_load_tag(hb);
    uint16_t ta = raw_a == ARC_TAG_ARRAY || (raw_a == ARC_TAG_FLOAT_ARRAY && ha->byte_size == 0) ? 0 : raw_a;
    uint16_t tb = raw_b == ARC_TAG_ARRAY || (raw_b == ARC_TAG_FLOAT_ARRAY && hb->byte_size == 0) ? 0 : raw_b;
    /* A partial application also represents an OCaml function. */
    if ((ta == ARC_TAG_CLOSURE || ta == ARC_TAG_PAP) &&
        (tb == ARC_TAG_CLOSURE || tb == ARC_TAG_PAP)) {
        raise_invalid_arg_imm(g_inv_arg_fn_str.str);
        return 1;
    }
    if (ta != tb)
        return (ta < tb) ? -1 : 1;

    if (ta == (uint16_t)ARC_TAG_STRING)
        return bytes_compare_raw(a, b);
    if (ta == (uint16_t)ARC_TAG_FLOAT)
        return compare_f64_raw(unbox_float(a), unbox_float(b), total);
    if (ta == (uint16_t)ARC_TAG_FLOAT_ARRAY) {
        return compare_float_arrays_raw(
            a, b, ha->byte_size / 8u, hb->byte_size / 8u, total);
    }
    if (ta == (uint16_t)ARC_TAG_CUSTOM) {
        if (ha->reserved != hb->reserved)
            return (ha->reserved < hb->reserved) ? -1 : 1;
        if (ha->reserved == ARC_CUSTOM_FOREIGN) {
            const struct custom_operations *left = Custom_ops_val(a);
            const struct custom_operations *right = Custom_ops_val(b);
            if (left != right) {
                int order = strcmp(left->identifier, right->identifier);
                if (order != 0)
                    return order;
            }
            if (left->compare != NULL)
                return left->compare(a, b);
        }
        if (ha->reserved == ARC_CUSTOM_BIGARRAY)
            return ba_compare((void *)(uintptr_t)a, (void *)(uintptr_t)b, total);
        if (is_boxed_integer(ha->reserved)) {
            int64_t va = unbox_custom_i64(a);
            int64_t vb = unbox_custom_i64(b);
            return (va < vb) ? -1 : (va > vb ? 1 : 0);
        }
        raise_invalid_arg_imm(g_inv_arg_fn_str.str);
        return 1;
    }

    /* Objects and extension constructors compare by their unique OID,
       without following method tables or potentially cyclic fields. */
    if (ta == 248u && ha->byte_size >= 16 && hb->byte_size >= 16) {
        int64_t x = ((const int64_t *)(uintptr_t)a)[1];
        int64_t y = ((const int64_t *)(uintptr_t)b)[1];
        return x < y ? -1 : x > y ? 1 : 0;
    }

    if (ta == (uint16_t)ARC_TAG_ARRAY || ta == 248u || ta < 245u) {
        uint32_t fa = ha->byte_size / 8u;
        uint32_t fb = hb->byte_size / 8u;
        if (fa != fb)
            return (fa < fb) ? -1 : 1;
        if (fa == 0u)
            return 0;
        if (depth >= COMPARE_MAX_DEPTH) {
            raise_invalid_arg_imm(g_inv_arg_cyc_str.str);
            return 1;
        }
        int64_t *pa = (int64_t *)(uintptr_t)a;
        int64_t *pb = (int64_t *)(uintptr_t)b;
        for (uint32_t i = 0; i + 1u < fa; i++) {
            int64_t x = enter_field(&pa[i], threads), y = enter_field(&pb[i], threads);
            int c = val_compare_raw(x, y, total, depth + 1, steps);
            leave_field(x, threads);
            leave_field(y, threads);
            if (c != 0)
                return c;
        }
        /* Tail-iterate on the last field so long lists compare in O(1) stack. */
        next[0] = enter_field(&pa[fa - 1u], threads);
        next[1] = enter_field(&pb[fb - 1u], threads);
        return CMP_TAIL;
    }

    /* Runtime handles compare by identity. */
    uintptr_t ua = (uintptr_t)a;
    uintptr_t ub = (uintptr_t)b;
    return ua < ub ? -1 : ua > ub ? 1 : 0;
}

static inline __attribute__((always_inline)) int compare_values(
    int64_t a, int64_t b, int total, int depth, int64_t *steps, const bool threads)
{
    int64_t held[2] = { 1, 1 }, next[2] = { 1, 1 };
    for (;;) {
        int order = compare_blocks(a, b, total, depth, steps, threads, next);
        leave_field(held[0], threads);
        leave_field(held[1], threads);
        if (order != CMP_TAIL)
            return order;
        a = held[0] = next[0];
        b = held[1] = next[1];
    }
}

static __attribute__((noinline)) int compare_shared_values(
    int64_t a, int64_t b, int total, int depth, int64_t *steps)
{
    return compare_values(a, b, total, depth, steps, true);
}

static int val_compare_raw(int64_t a, int64_t b, int total, int depth, int64_t *steps)
{
    if (arc_has_threads())
        return compare_shared_values(a, b, total, depth, steps);
    return compare_values(a, b, total, depth, steps, false);
}

static int val_compare(int64_t a, int64_t b, int total)
{
    /* Tagging preserves signed order. Two immediates cannot be forwarding
     * pointers or invoke a custom comparison, even at a polymorphic call. */
    if ((a & b & 1) != 0)
        return (a > b) - (a < b);
    int64_t steps = COMPARE_MAX_STEPS;
    return val_compare_raw(a, b, total, 0, &steps);
}

int64_t caml_compare(int64_t a, int64_t b)
{
    int c = val_compare(a, b, 1);
    return tag_int((int64_t)c);
}

#define COMPARE_PREDICATE(name, check) \
    int64_t caml_##name(int64_t a, int64_t b) \
    { \
        int order = val_compare(a, b, 0); \
        return (check) ? 3 : 1; \
    }

COMPARE_PREDICATE(equal, order == CMP_EQUAL)
COMPARE_PREDICATE(notequal, order != CMP_EQUAL)
COMPARE_PREDICATE(lessthan, order == CMP_LESS)
COMPARE_PREDICATE(lessequal, order == CMP_LESS || order == CMP_EQUAL)
COMPARE_PREDICATE(greaterthan, order == CMP_GREATER)
COMPARE_PREDICATE(greaterequal, order == CMP_GREATER || order == CMP_EQUAL)
#undef COMPARE_PREDICATE

static uint32_t hash_mix32(uint32_t h, uint32_t d)
{
    d *= 0xcc9e2d51u;
    d = (d << 15) | (d >> 17);
    d *= 0x1b873593u;
    h ^= d;
    h = (h << 13) | (h >> 19);
    return h * 5u + 0xe6546b64u;
}

static uint32_t hash_mix_intnat(uint32_t h, int64_t d)
{
    uint32_t n = (uint32_t)(((uint64_t)(d >> 32)) ^ ((uint64_t)(d >> 63)) ^
                            (uint64_t)d);
    return hash_mix32(h, n);
}

static uint32_t hash_mix_int64(uint32_t h, int64_t d)
{
    uint32_t lo = (uint32_t)d;
    uint32_t hi = (uint32_t)((uint64_t)d >> 32);
    h = hash_mix32(h, lo);
    return hash_mix32(h, hi);
}

static uint32_t hash_mix_f64(uint32_t h, double d)
{
    uint64_t bits = 0;
    pal_memcpy(&bits, &d, sizeof(bits));
    uint32_t lo = (uint32_t)bits;
    uint32_t hi = (uint32_t)(bits >> 32);
    if ((hi & 0x7FF00000u) == 0x7FF00000u && (lo | (hi & 0xFFFFFu)) != 0u) {
        hi = 0x7FF00000u;
        lo = 0x00000001u;
    } else if (hi == 0x80000000u && lo == 0u) {
        hi = 0u;
    }
    h = hash_mix32(h, lo);
    return hash_mix32(h, hi);
}

static uint32_t hash_mix_string(uint32_t h, int64_t v)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
    uint32_t len = hdr->reserved;
    const uint8_t *s = (const uint8_t *)(uintptr_t)v;
    uint32_t i = 0;
    while (i + 4u <= len) {
        uint32_t w = (uint32_t)s[i] |
                     ((uint32_t)s[i + 1u] << 8) |
                     ((uint32_t)s[i + 2u] << 16) |
                     ((uint32_t)s[i + 3u] << 24);
        h = hash_mix32(h, w);
        i += 4u;
    }
    uint32_t rem = 0;
    switch (len & 3u) {
    case 3u: rem |= (uint32_t)s[i + 2u] << 16; /* fallthrough */
    case 2u: rem |= (uint32_t)s[i + 1u] << 8;  /* fallthrough */
    case 1u:
        rem |= (uint32_t)s[i];
        h = hash_mix32(h, rem);
        break;
    default:
        break;
    }
    h ^= len;
    return h;
}

static uint32_t hash_final_mix(uint32_t h)
{
    h ^= h >> 16;
    h *= 0x85ebca6bu;
    h ^= h >> 13;
    h *= 0xc2b2ae35u;
    h ^= h >> 16;
    return h;
}

int64_t caml_hash(int64_t count_val, int64_t limit_val,
                  int64_t seed_val, int64_t obj)
{
    int64_t num = count_val >> 1;
    int64_t sz = limit_val >> 1;
    if (sz < 0 || sz > 256)
        sz = 256;
    uint32_t h = (uint32_t)(seed_val >> 1);

    bool threads = arc_has_threads();
    int64_t queue[256];
    int64_t rd = 0;
    int64_t wr = 1;
    queue[0] = obj;

    while (rd < wr && num > 0) {
        int64_t v = queue[rd++];
    again:
        if ((v & 1) != 0) {
            h = hash_mix_intnat(h, v);
            num--;
        } else {
            const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
            uint16_t tag = arc_load_tag(hdr);
            if (tag == (uint16_t)ARC_TAG_STRING) {
                h = hash_mix_string(h, v);
                num--;
            } else if (tag == (uint16_t)ARC_TAG_FLOAT) {
                h = hash_mix_f64(h, unbox_float(v));
                num--;
            } else if (tag == (uint16_t)ARC_TAG_FLOAT_ARRAY && hdr->byte_size == 0) {
                h = hash_mix32(h, 0);
            } else if (tag == (uint16_t)ARC_TAG_FLOAT_ARRAY) {
                uint32_t nf = hdr->byte_size / 8u;
                const double *fa = (const double *)(uintptr_t)v;
                for (uint32_t i = 0; i < nf; i++) {
                    h = hash_mix_f64(h, fa[i]);
                    num--;
                    if (num <= 0)
                        break;
                }
            } else if (tag == (uint16_t)ARC_TAG_FORWARD) {
                int64_t steps = 1000;
                int ok = 0;
                while (steps > 0) {
                    v = ((const int64_t *)(uintptr_t)v)[0];
                    if ((v & 1) != 0 ||
                        arc_load_tag((const ArcHeader *)(uintptr_t)v - 1) != (uint16_t)ARC_TAG_FORWARD) {
                        ok = 1;
                        break;
                    }
                    steps--;
                }
                if (ok)
                    goto again;
            } else if (tag == 248u) {
                /* Object_tag / exception constructor: mix Oid_val = Field(v, 1) */
                const int64_t *fields = (const int64_t *)(uintptr_t)v;
                h = hash_mix_intnat(h, fields[1]);
                num--;
            } else if (tag == (uint16_t)ARC_TAG_CUSTOM) {
                if (hdr->reserved == ARC_CUSTOM_INT32 ||
                    hdr->reserved == ARC_CUSTOM_NATIVEINT) {
                    h = hash_mix_intnat(h, unbox_custom_i64(v));
                    num--;
                } else if (hdr->reserved == ARC_CUSTOM_BIGARRAY) {
                    h = hash_mix_intnat(h, ba_hash((void *)(uintptr_t)v));
                    num--;
                } else if (hdr->reserved == ARC_CUSTOM_INT64) {
                    h = hash_mix_int64(h, unbox_custom_i64(v));
                    num--;
                } else if (hdr->reserved == ARC_CUSTOM_FOREIGN && Custom_ops_val(v)->hash != NULL) {
                    h = hash_mix32(h, (uint32_t)Custom_ops_val(v)->hash(v));
                    num--;
                }
            } else if (tag == (uint16_t)ARC_TAG_ARRAY || tag < 245u) {
                uint32_t wosize = hdr->byte_size / 8u;
                h = hash_mix32(h, (wosize << 10) | (uint32_t)(tag == ARC_TAG_ARRAY ? 0 : tag));
                int64_t *fields = (int64_t *)(uintptr_t)v;
                for (uint32_t i = 0u; i < wosize; i++) {
                    if (wr >= sz)
                        break;
                    queue[wr++] = enter_field(&fields[i], threads);
                }
            } else if (tag == (uint16_t)ARC_TAG_CLOSURE) {
                const ArcClosure *c = (const ArcClosure *)(uintptr_t)v;
                h = hash_mix32(h, (uint32_t)ARC_TAG_CLOSURE);
                h = hash_mix_intnat(h, (int64_t)(uintptr_t)c->code);
                num--;
            } else if (tag == (uint16_t)ARC_TAG_LAZY ||
                       tag == (uint16_t)ARC_TAG_FORCING) {
                uint32_t otag = (tag == (uint16_t)ARC_TAG_LAZY) ? 246u : 244u;
                uint32_t wosize = hdr->byte_size / 8u;
                h = hash_mix32(h, (wosize << 10) | otag);
                int64_t *fields = (int64_t *)(uintptr_t)v;
                for (uint32_t i = 0u; i < wosize; i++) {
                    if (wr >= sz)
                        break;
                    queue[wr++] = enter_field(&fields[i], threads);
                }
            } else {
                /* Abstract/Channel/Other: do nothing */
            }
        }
    }

    for (int64_t i = 1; i < wr; i++)
        leave_field(queue[i], threads);
    h = hash_final_mix(h);
    return tag_int((int64_t)(h & 0x3fffffffu));
}

/* ------------------------------------------------------------------ */
/* Batch 1 Stdlib Primitives: Atomics, Bytes/Array, Channels, Runtime */
/* ------------------------------------------------------------------ */

static void raise_sys_error_cstr(const char *msg)
{
    raise_string_arg((int64_t)(uintptr_t)ocamlcc_global_Sys_error, alloc_cstr_z(msg));
}

static void raise_sys_error_errno(int err)
{
    const char *m = strerror(err);
    raise_sys_error_cstr(m != NULL ? m : "system error");
}

static int64_t syscall_unit(int status)
{
    if (status != 0)
        raise_sys_error_errno(errno);
    return 1;
}

/* ---- Channel descriptor bridge ----
   Channels are CamlinternalChannel records whose first field is the fd.
   Opening goes through closures registered by CamlinternalChannel so the
   created channels take part in its at-exit flush bookkeeping. */

int64_t ocamlcc_channel_descriptor(int64_t channel)
{
    return ((const int64_t *)(uintptr_t)channel)[0];
}

static int64_t g_open_descriptor_out_fn = 0;
static int64_t g_open_descriptor_in_fn = 0;

int64_t ocamlcc_register_channel_openers(int64_t out_fn, int64_t in_fn)
{
    arc_retain_val(out_fn);
    arc_retain_val(in_fn);
    int64_t prev_out = g_open_descriptor_out_fn;
    int64_t prev_in = g_open_descriptor_in_fn;
    g_open_descriptor_out_fn = out_fn;
    g_open_descriptor_in_fn = in_fn;
    if (prev_out != 0)
        arc_release_val(prev_out);
    if (prev_in != 0)
        arc_release_val(prev_in);
    return 1;
}

int64_t ocamlcc_open_descriptor_out(int64_t fd)
{
    if (g_open_descriptor_out_fn == 0)
        pal_abort();
    return ocamlcc_apply1(g_open_descriptor_out_fn, fd);
}

int64_t ocamlcc_open_descriptor_in(int64_t fd)
{
    if (g_open_descriptor_in_fn == 0)
        pal_abort();
    return ocamlcc_apply1(g_open_descriptor_in_fn, fd);
}

/* ---- Named values / exit ---- */

static ArcSpinLock g_named_lock = { 0u };
static int64_t g_do_at_exit_fn = 0;

int64_t ocamlcc_set_at_exit_fn(int64_t val)
{
    arc_lock(&g_named_lock);
    int64_t old = g_do_at_exit_fn;
    arc_retain_val(val);
    g_do_at_exit_fn = val;
    arc_unlock(&g_named_lock);
    if (old != 0)
        arc_release_val(old);
    return 1;
}

static void flush_standard_stream(int fd)
{
    if (fd == STDOUT_FILENO)
        fflush(stdout);
    else if (fd == STDERR_FILENO)
        fflush(stderr);
}

void ocamlcc_run_at_exit(void)
{
    arc_lock(&g_named_lock);
    int64_t fn = g_do_at_exit_fn;
    if (fn != 0)
        arc_retain_val(fn);
    arc_unlock(&g_named_lock);
    if (fn != 0) {
        int64_t r = ocamlcc_apply1_raw(fn, 1);
        arc_release_val(r);
        if (ocamlcc_get_exn() != 0)
            ocamlcc_set_exn(0);
    }
    flush_standard_stream(STDOUT_FILENO);
    flush_standard_stream(STDERR_FILENO);
}

#ifndef OCAMLCC_FREESTANDING
/* Without Printexc in the linked units there is no registered handler.
 * These immortal blocks use the Known_location layout in Codegen_ctx. */
static void print_uncaught_trace(FILE *out)
{
    FiberShadowStack *trace = &arc_fiber_current()->trace;
    for (uint64_t *entry = trace->base; entry != trace->next; ++entry) {
        const int64_t *site = (const int64_t *)(uintptr_t)(*entry - 1u);
        bool first = entry == trace->base;
        const char *action = site[0] != 1
            ? (first ? "Raised at" : "Re-raised at")
            : (first ? "Raised by primitive operation at" : "Called from");
        fprintf(out, "%s %s in file \"%s\", line%s %d", action,
                (const char *)(uintptr_t)site[8], (const char *)(uintptr_t)site[1],
                site[2] == site[5] ? "" : "s", (int)(site[2] >> 1));
        if (site[2] != site[5])
            fprintf(out, "-%d", (int)(site[5] >> 1));
        fprintf(out, ", characters %d-%d\n", (int)(site[3] >> 1), (int)(site[6] >> 1));
    }
}
#endif

_Noreturn void ocamlcc_uncaught_exception(void)
{
#ifdef OCAMLCC_FREESTANDING
    pal_abort();
#else
    int64_t exn = ocamlcc_get_exn();
    ocamlcc_set_exn(0);
    const int64_t *handler = caml_named_value("Printexc.handle_uncaught_exception");
    if (handler != NULL) {
        /* The registered handler snapshots the trace before running at_exit.
         * The closure application consumes both the closure and the exception. */
        arc_retain_val(*handler);
        arc_release_val(ocamlcc_apply2_raw(*handler, exn, tag_int(false)));
    } else {
        char message[512];
        ocamlcc_format_exn(exn, message, sizeof(message));
        /* As in stock OCaml, buffered output comes before the message.
         * A hook can raise and reset the trace, so format it first. */
        char *trace = NULL;
        size_t trace_len = 0;
        FILE *out = open_memstream(&trace, &trace_len);
        if (out != NULL) {
            print_uncaught_trace(out);
            fclose(out);
        }
        ocamlcc_run_at_exit();
        fprintf(stderr, "Fatal error: exception %s\n", message);
        if (trace != NULL)
            fwrite(trace, 1, trace_len, stderr);
        free(trace);
        arc_release_val(exn);
    }
    exit(2);
#endif
}

void caml_sys_exit(int64_t code_val)
{
    ocamlcc_exit_val(code_val);
}

static inline void mark_obj_pointer_store(int64_t obj_val, int64_t new_val)
{
    if (!is_heap_ptr(new_val))
        return;
    ArcHeader *hdr = (ArcHeader *)(uintptr_t)obj_val - 1;
    if (hdr->tag == ARC_TAG_ARRAY) {
        array_enable_scan(hdr);
    } else if ((hdr->tag < ARC_TAG_ARRAY || hdr->tag == 248u) &&
               arc_scan_count(hdr) == 0u) {
        /* Obj and computed atomic stores can add a pointer to an ordinary
         * block originally constructed with a zero scan count. Preserve the
         * weak-target hint when restoring the full scan count. */
        atomic_fetch_or_explicit(&hdr->scan_fields, (uint16_t)(hdr->byte_size / 8u),
                                 memory_order_relaxed);
    }
}

/* ---- Atomics ---- */

/* Integer fetch-add owns no pointers, so it needs no slot lock. */

int64_t caml_atomic_load_field(int64_t obj_val, int64_t idx_val)
{
    return arc_load_slot((int64_t *)(uintptr_t)obj_val + (idx_val >> 1));
}

int64_t caml_atomic_cas_field(int64_t obj_val, int64_t idx_val,
                              int64_t expected_val, int64_t desired_val)
{
    arc_retain_val(desired_val);
    /* Publish the scan bit before any successful pointer store. */
    mark_obj_pointer_store(obj_val, desired_val);
    bool changed = arc_compare_exchange_slot(
        (int64_t *)(uintptr_t)obj_val + (idx_val >> 1), expected_val, desired_val);
    arc_release_val(changed ? expected_val : desired_val);
    return changed ? 3 : 1;
}

int64_t caml_atomic_exchange_field(int64_t obj_val, int64_t idx_val,
                                   int64_t desired_val)
{
    arc_retain_val(desired_val);
    mark_obj_pointer_store(obj_val, desired_val);
    return arc_exchange_slot((int64_t *)(uintptr_t)obj_val + (idx_val >> 1), desired_val);
}

int64_t caml_atomic_fetch_add_field(int64_t obj_val, int64_t idx_val,
                                    int64_t incr_val)
{
    int64_t idx = idx_val >> 1;
    _Atomic int64_t *slot = ((_Atomic int64_t *)(uintptr_t)obj_val) + idx;
    int64_t delta = (incr_val >> 1) * 2LL; /* preserve tagged low bit 1 */
    return atomic_fetch_add_explicit(slot, delta, memory_order_acq_rel);
}

static inline uint32_t arr_len_of(int64_t arr)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)arr - 1;
    return hdr->byte_size / 8u;
}

/* ---- Raw POSIX fd hooks (channel buffering lives in CamlinternalChannel) ---- */

int64_t caml_sys_open(int64_t path_val, int64_t flags_val, int64_t perm_val)
{
    const char *path = (const char *)(uintptr_t)path_val;
    bool reading = false, writing = false;
    int flags = 0;
    int64_t cur = flags_val;
    while (cur != 1) {
        const int64_t *cons = (const int64_t *)(uintptr_t)cur;
        int64_t ftag = cons[0] >> 1;
        switch (ftag) {
        case 0: reading = true; break;
        case 1: writing = true; break;
        case 2: flags |= O_APPEND; break;
        case 3: flags |= O_CREAT; break;
        case 4: flags |= O_TRUNC; break;
        case 5: flags |= O_EXCL; break;
        case 8: flags |= O_NONBLOCK; break;
        default: break;
        }
        cur = cons[1];
    }
    flags |= writing ? (reading ? O_RDWR : O_WRONLY) : O_RDONLY;
    int fd;
    do {
        fd = open(path, flags, (mode_t)(int)(perm_val >> 1));
    } while (fd < 0 && errno == EINTR);
    if (fd < 0) {
        raise_sys_error_errno(errno);
        return 1;
    }
    return tag_int((int64_t)fd);
}

int64_t ocamlcc_raw_fd_read(int64_t fd_val, int64_t buf_val,
                            int64_t ofs_val, int64_t len_val)
{
    size_t len;
    uint8_t *buffer = checked_bytes_slice(buf_val, ofs_val, len_val, &len);
    if (buffer == NULL)
        return 1;
    int64_t r = len == 0 ? 0 : pal_fd_read((int)(fd_val >> 1), buffer, len);
    if (r < 0) {
        raise_sys_error_errno(errno);
        return 1;
    }
    return tag_int(r);
}

int64_t ocamlcc_raw_fd_write(int64_t fd_val, int64_t buf_val,
                             int64_t ofs_val, int64_t len_val)
{
    size_t len;
    uint8_t *buffer = checked_bytes_slice(buf_val, ofs_val, len_val, &len);
    if (buffer != NULL) {
        int fd = (int)(fd_val >> 1);
        while (len > 0) {
            int64_t n = pal_fd_write(fd, buffer, len);
            if (n <= 0) {
                /* A nonempty write must advance the cursor or stop. */
                raise_sys_error_errno(n < 0 ? errno : EIO);
                return 1;
            }
            buffer += n;
            len -= (size_t)n;
        }
    }
    return 1;
}

int64_t ocamlcc_raw_fd_lseek(int64_t fd_val, int64_t off_val, int64_t whence_val)
{
    int whence = (int)(whence_val >> 1);
    int how = whence == 1 ? SEEK_CUR : (whence == 2 ? SEEK_END : SEEK_SET);
    off_t pos = lseek((int)(fd_val >> 1), (off_t)unbox_custom_i64(off_val), how);
    if (pos == (off_t)-1)
        return syscall_unit(-1);
    return ocamlcc_alloc_custom(ARC_CUSTOM_INT64, (uint64_t)pos);
}

int64_t ocamlcc_raw_fd_size(int64_t fd_val)
{
    struct stat st;
    if (fstat((int)(fd_val >> 1), &st) != 0)
        return syscall_unit(-1);
    return ocamlcc_alloc_custom(ARC_CUSTOM_INT64, (uint64_t)st.st_size);
}

int64_t ocamlcc_raw_fd_close(int64_t fd_val)
{
    return syscall_unit(close((int)(fd_val >> 1)));
}

int64_t ocamlcc_raw_fd_isatty(int64_t fd_val)
{
    return isatty((int)(fd_val >> 1)) ? 3 : 1;
}

int64_t ocamlcc_stdio_flush(int64_t fd_val)
{
    flush_standard_stream((int)(fd_val >> 1));
    return 1;
}

/* ------------------------------------------------------------------ */
/* Batch 2 Stdlib Primitives: Obj, String Hash, Sys, Backtrace, Math, */
/* Digest, Sync, Floatarray                                           */
/* ------------------------------------------------------------------ */

extern int         ocamlcc_c_hexstring_of_float(char *out, size_t cap, double d, int64_t prec, char sign);
extern int         ocamlcc_c_system(const char *cmd, int *err_out);
extern int         ocamlcc_c_readdir_alloc(const char *path, char ***out_names, size_t *out_cnt, int *err_out);
extern void        ocamlcc_c_readdir_free(char **names, size_t cnt);

extern void *ocamlcc_c_mutex_new(void);
extern void *ocamlcc_c_cond_new(void);

extern int   ocamlcc_c_random_bytes(uint8_t *buf, size_t len);

/* ---- Obj / String Hash / Hexfloat / Atomic contended ---- */

static uint16_t ocaml_object_tag(uint16_t tag)
{
    switch (tag) {
    case ARC_TAG_ARRAY: return 0;
    case ARC_TAG_PAP: return ARC_TAG_CLOSURE;
    case ARC_TAG_LAZY: return 246;
    case ARC_TAG_FORCING: return 244;
    case ARC_TAG_FORWARD: return 250;
    default: return tag;
    }
}

int64_t caml_obj_tag(int64_t v)
{
    if (!is_heap_ptr(v))
        return tag_int(1000); /* Int_tag */
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
    return tag_int(ocaml_object_tag(arc_load_tag(hdr)));
}

int64_t caml_hexstring_of_float(int64_t f_val, int64_t prec_val, int64_t sign_val)
{
    char buf[128];
    int n = ocamlcc_c_hexstring_of_float(
        buf, sizeof(buf), unbox_float(f_val), prec_val >> 1, (char)(sign_val >> 1));
    return copy_bytes(buf, n < 0 ? 0u : (size_t)n);
}

int64_t caml_atomic_make_contended(int64_t v)
{
    return make_single_field_block(0u, v);
}

/* ---- Sys / Env / FS / Runtime (constants/backtraces/Callback in CamlinternalSys) ---- */

#include "signals.inc"

static int    g_argc = 0;
static char **g_argv = NULL;

void ocamlcc_set_argv(int argc, char **argv)
{
#ifndef OCAMLCC_FREESTANDING
    pthread_once(&initial_thread_once, record_initial_thread);
#endif
    g_argc = argc;
    g_argv = argv;
#ifndef OCAMLCC_FREESTANDING
    const char *params = getenv("OCAMLRUNPARAM");
    while (params != NULL && *params != 0) {
        if (*params == 'b')
            caml_record_backtrace(tag_int(params[1] != '=' || params[2] != '0'));
        params = strchr(params, ',');
        if (params != NULL)
            params++;
    }
#endif
}

int64_t ocamlcc_sys_is_win32(int64_t ignored)
{
    (void)ignored;
#ifdef _WIN32
    return 3;
#else
    return 1;
#endif
}

int64_t caml_sys_argv(int64_t ignored)
{
    (void)ignored;
    if (g_argc > 0 && g_argv != NULL)
        return box_c_strings(g_argv, (size_t)g_argc);
    char *empty[] = {""};
    return box_c_strings(empty, 1u);
}

int64_t caml_sys_getenv(int64_t name_val)
{
    const char *v = getenv((const char *)(uintptr_t)name_val);
    if (v == NULL) {
        ocamlcc_set_exn((int64_t)(uintptr_t)ocamlcc_global_Not_found);
        return 1;
    }
    return alloc_cstr_z(v);
}

int64_t caml_sys_getenv_opt(int64_t name_val)
{
    const char *v = getenv((const char *)(uintptr_t)name_val);
    if (v == NULL)
        return 1; /* None */
    int64_t *some = (int64_t *)arc_alloc(0u, 1u, 8u);
    some[0] = alloc_cstr_z(v);
    return (int64_t)(uintptr_t)some;
}

int64_t caml_sys_file_exists(int64_t path_val)
{
    return access((const char *)(uintptr_t)path_val, F_OK) == 0 ? 3 : 1;
}

static int64_t file_has_kind(int64_t path_val, bool directory)
{
    struct stat st;
    if (stat((const char *)(uintptr_t)path_val, &st) != 0)
        return syscall_unit(-1);
    return (directory ? S_ISDIR(st.st_mode) : S_ISREG(st.st_mode)) ? 3 : 1;
}

int64_t caml_sys_is_directory(int64_t path_val)
{
    return file_has_kind(path_val, true);
}

int64_t caml_sys_is_regular_file(int64_t path_val)
{
    return file_has_kind(path_val, false);
}

#define SYS_PATH_OPERATION(name, operation) \
    int64_t caml_sys_##name(int64_t path) \
    { \
        return syscall_unit(operation((const char *)(uintptr_t)path)); \
    }

SYS_PATH_OPERATION(remove, unlink)
SYS_PATH_OPERATION(chdir, chdir)
SYS_PATH_OPERATION(rmdir, rmdir)
#undef SYS_PATH_OPERATION

int64_t caml_sys_rename(int64_t old_val, int64_t new_val)
{
    return syscall_unit(rename((const char *)(uintptr_t)old_val, (const char *)(uintptr_t)new_val));
}

int64_t caml_sys_mkdir(int64_t path_val, int64_t mode_val)
{
    return syscall_unit(mkdir((const char *)(uintptr_t)path_val, (mode_t)(int)(mode_val >> 1)));
}

int64_t caml_sys_getcwd(int64_t ignored)
{
    (void)ignored;
    char *p = getcwd(NULL, 0);
    if (p == NULL)
        return syscall_unit(-1);
    int64_t s = alloc_cstr_z(p);
    free(p);
    return s;
}

int64_t caml_sys_read_directory(int64_t path_val)
{
    char **names = NULL;
    size_t cnt = 0u;
    int err = 0;
    if (ocamlcc_c_readdir_alloc((const char *)(uintptr_t)path_val, &names, &cnt, &err) != 0) {
        raise_sys_error_errno(err);
        return 1;
    }
    int64_t arr = box_c_strings(names, cnt);
    ocamlcc_c_readdir_free(names, cnt);
    return arr;
}

int64_t caml_sys_system_command(int64_t cmd_val)
{
    int err = 0;
    int rc = ocamlcc_c_system((const char *)(uintptr_t)cmd_val, &err);
    if (rc < 0) {
        raise_sys_error_errno(err);
        return 1;
    }
    return tag_int((int64_t)rc);
}

int64_t caml_sys_time(int64_t ignored)
{
    (void)ignored;
    return ocamlcc_alloc_float((double)clock() / (double)CLOCKS_PER_SEC);
}

int64_t caml_sys_close(int64_t fd_val)
{
    return ocamlcc_raw_fd_close(fd_val);
}

int64_t caml_sys_random_seed(int64_t ignored)
{
    (void)ignored;
    uint32_t words[4];
    if (ocamlcc_c_random_bytes((uint8_t *)words, sizeof(words)) != 0) {
        uint64_t ns = pal_monotonic_ns();
        words[0] = (uint32_t)ns;
        words[1] = (uint32_t)(ns >> 16);
        words[2] = (uint32_t)(ns * 6364136223846793005ULL);
        words[3] = (uint32_t)((ns >> 32) ^ 0x9e3779b9ULL);
    }
    int64_t *arr = (int64_t *)arc_alloc((uint16_t)ARC_TAG_ARRAY, 0u, 32u);
    for (int i = 0; i < 4; i++)
        arr[i] = tag_int((int64_t)(words[i] & 0x3fffffffu));
    return (int64_t)(uintptr_t)arr;
}

/* ---- libm math ---- */

#define MATH_1(ocaml, c) \
    int64_t caml_##ocaml##_float(int64_t v) { return ocamlcc_alloc_float(c(unbox_float(v))); }
#define MATH_2(ocaml, c) \
    int64_t caml_##ocaml##_float(int64_t a, int64_t b) { \
        return ocamlcc_alloc_float(c(unbox_float(a), unbox_float(b))); \
    }
#define MATH_3(ocaml, c) \
    int64_t caml_##ocaml##_float(int64_t a, int64_t b, int64_t d) { \
        return ocamlcc_alloc_float(c(unbox_float(a), unbox_float(b), unbox_float(d))); \
    }
#include "math_primitives.inc"
#undef MATH_1
#undef MATH_2
#undef MATH_3

int64_t caml_signbit_float(int64_t v)
{
    return signbit(unbox_float(v)) ? 3 : 1;
}

int64_t caml_frexp_float(int64_t v)
{
    int e = 0;
    double m = frexp(unbox_float(v), &e);
    int64_t *pair = (int64_t *)arc_alloc(0u, 2u, 16u);
    pair[0] = ocamlcc_alloc_float(m);
    pair[1] = tag_int((int64_t)e);
    return (int64_t)(uintptr_t)pair;
}

int64_t caml_ldexp_float(int64_t v, int64_t e_val)
{
    return ocamlcc_alloc_float(ldexp(unbox_float(v), (int)(e_val >> 1)));
}

int64_t caml_modf_float(int64_t v)
{
    double ip = 0.0;
    double fp = modf(unbox_float(v), &ip);
    int64_t *pair = (int64_t *)arc_alloc(0u, 2u, 16u);
    pair[0] = ocamlcc_alloc_float(fp);
    pair[1] = ocamlcc_alloc_float(ip);
    return (int64_t)(uintptr_t)pair;
}

/* ---- Sync: Mutex & Condition ---- */

static pthread_mutex_t *mutex_of_value(int64_t value)
{
    return (pthread_mutex_t *)(uintptr_t)unbox_custom_i64(value);
}

static pthread_cond_t *condition_of_value(int64_t value)
{
    return (pthread_cond_t *)(uintptr_t)unbox_custom_i64(value);
}

static int pause_mutator(void)
{
    int active = tls_os_mutator_active;
    arc_mutator_leave(active);
    return active;
}

static void resume_mutator(int active)
{
    if (active)
        (void)arc_mutator_enter();
}

static int64_t pthread_unit(int error)
{
    if (error != 0)
        raise_sys_error_errno(error);
    return 1;
}

int64_t caml_ml_mutex_new(int64_t ignored)
{
    (void)ignored;
    void *m = ocamlcc_c_mutex_new();
    if (m == NULL) pal_abort();
    return ocamlcc_alloc_custom(ARC_CUSTOM_MUTEX, (uint64_t)(uintptr_t)m);
}

int64_t caml_ml_mutex_lock(int64_t m_val)
{
    pthread_mutex_t *m = mutex_of_value(m_val);
    int entered = pause_mutator();
    int rc = pthread_mutex_lock(m);
    resume_mutator(entered);
    return pthread_unit(rc);
}

int64_t caml_ml_mutex_try_lock(int64_t m_val)
{
    return pthread_mutex_trylock(mutex_of_value(m_val)) == 0 ? 3 : 1;
}

int64_t caml_ml_mutex_unlock(int64_t m_val)
{
    return pthread_unit(pthread_mutex_unlock(mutex_of_value(m_val)));
}

int64_t caml_ml_condition_new(int64_t ignored)
{
    (void)ignored;
    void *c = ocamlcc_c_cond_new();
    if (c == NULL) pal_abort();
    return ocamlcc_alloc_custom(ARC_CUSTOM_COND, (uint64_t)(uintptr_t)c);
}

int64_t caml_ml_condition_wait(int64_t c_val, int64_t m_val)
{
    pthread_cond_t *c = condition_of_value(c_val);
    pthread_mutex_t *m = mutex_of_value(m_val);
    int entered = pause_mutator();
    int rc = pthread_cond_wait(c, m);
    resume_mutator(entered);
    return pthread_unit(rc);
}

int64_t caml_ml_condition_signal(int64_t c_val)
{
    (void)pthread_cond_signal(condition_of_value(c_val));
    return 1;
}

int64_t caml_ml_condition_broadcast(int64_t c_val)
{
    (void)pthread_cond_broadcast(condition_of_value(c_val));
    return 1;
}

/* ---- Sync: OS threads running OCaml closures ---- */

static _Thread_local int64_t tls_thread_block;
static _Atomic int32_t next_thread_id = 1; /* 0 marks the initial thread */
void ocamlcc_c_thread_free(void *p)
{
    free(p);
}

static void *thread_worker(void *p)
{
    int64_t block = (int64_t)(uintptr_t)p;
    OcamlccThreadCtx *ctx = (OcamlccThreadCtx *)(uintptr_t)unbox_custom_i64(block);
    int entered = arc_mutator_enter();
    tls_thread_block = block;
    int64_t fn = ctx->fn;
    ctx->fn = 0;
    int64_t r = ocamlcc_apply1_raw(fn, 1); /* Val_unit */
    int64_t ex = ocamlcc_get_exn();
    if (ex != 0) {
        ocamlcc_set_exn(0);
        ctx->exn = ex;
    } else {
        ctx->result = r;
    }
    tls_thread_block = 0;
    arc_release_val(block); /* the worker's reference; may free the handle */
    arc_mutator_leave(entered);
    return NULL;
}

int64_t caml_ml_thread_spawn(int64_t fn)
{
    pthread_once(&initial_thread_once, record_initial_thread);
    arc_threads_begin();
    OcamlccThreadCtx *ctx = malloc(sizeof *ctx);
    if (ctx == NULL)
        pal_abort();
    arc_retain_val(fn);
    ctx->fn = fn;
    ctx->result = 0;
    ctx->exn = 0;
    ctx->id = atomic_fetch_add_explicit(&next_thread_id, 1, memory_order_relaxed);
    int64_t block = ocamlcc_alloc_custom(ARC_CUSTOM_THREAD, (uint64_t)(uintptr_t)ctx);
    arc_retain_val(block); /* the worker's reference */
    /* Match the 8 MiB main-thread stack on hosts (e.g. macOS) whose default
     * pthread stack is only 512 KiB, since OCaml frames run on the C stack. */
    pthread_attr_t attr;
    pthread_attr_t *attr_ptr = NULL;
    if (pthread_attr_init(&attr) == 0) {
        size_t stack_sz = 0;
        const size_t min_stack_sz = (size_t)8u * 1024u * 1024u;
        if (pthread_attr_getstacksize(&attr, &stack_sz) == 0 && stack_sz < min_stack_sz) {
            (void)pthread_attr_setstacksize(&attr, min_stack_sz);
        }
        attr_ptr = &attr;
    }
    int rc = pthread_create(&ctx->tid, attr_ptr, thread_worker, (void *)(uintptr_t)block);
    if (attr_ptr != NULL)
        pthread_attr_destroy(attr_ptr);
    if (rc != 0) {
        arc_release_val(block);
        arc_release_val(block);
        raise_sys_error_errno(EAGAIN);
        return 0;
    }
    return block;
}

static int thread_join_ctx(OcamlccThreadCtx *ctx)
{
    int entered = pause_mutator();
    int rc = pthread_join(ctx->tid, NULL);
    resume_mutator(entered);
    return rc;
}

static int64_t thread_join(int64_t t_val, bool propagate)
{
    OcamlccThreadCtx *ctx = (OcamlccThreadCtx *)(uintptr_t)unbox_custom_i64(t_val);
    int rc = thread_join_ctx(ctx);
    if (rc != 0) {
        raise_sys_error_errno(rc);
        return 0;
    }
    if (propagate) {
        if (ctx->exn != 0) {
            int64_t ex = ctx->exn;
            ctx->exn = 0;
            ocamlcc_set_exn(ex);
            return 0;
        }
        int64_t result = ctx->result;
        ctx->result = 0;
        return result;
    }
    arc_release_val(ctx->result);
    ctx->result = 0;
    arc_release_val(ctx->exn);
    ctx->exn = 0;
    return 1;
}

int64_t caml_ml_thread_join(int64_t t_val) { return thread_join(t_val, false); }
int64_t caml_ml_thread_join_value(int64_t t_val) { return thread_join(t_val, true); }

int64_t caml_ml_thread_self(int64_t unit)
{
    (void)unit;
    pthread_once(&initial_thread_once, record_initial_thread);
    int64_t block = tls_thread_block;
    if (block == 0) {
        /* A thread that was not created by caml_ml_thread_spawn: give it a
         * lazily allocated handle. One handle lives for the thread's whole
         * life so Thread.self stays valid and stable. */
        OcamlccThreadCtx *ctx = malloc(sizeof *ctx);
        if (ctx == NULL)
            pal_abort();
        ctx->tid = pthread_self();
        ctx->fn = 0;
        ctx->result = 0;
        ctx->exn = 0;
        ctx->id = pthread_equal(pthread_self(), initial_thread)
            ? 0
            : atomic_fetch_add_explicit(&next_thread_id, 1, memory_order_relaxed);
        block = ocamlcc_alloc_custom(ARC_CUSTOM_THREAD, (uint64_t)(uintptr_t)ctx);
        arc_retain_val(block); /* permanent for this thread */
        tls_thread_block = block;
    }
    arc_retain_val(block);
    return block;
}

int64_t caml_ml_thread_id(int64_t t_val)
{
    OcamlccThreadCtx *ctx = (OcamlccThreadCtx *)(uintptr_t)unbox_custom_i64(t_val);
    return ((int64_t)ctx->id << 1) | 1;
}

int64_t caml_ml_thread_yield(int64_t unit)
{
    (void)unit;
    sched_yield();
    return 1;
}

int64_t caml_ml_thread_delay_us(int64_t us_val)
{
    int64_t us = us_val >> 1;
    if (us < 0)
        us = 0;
    struct timespec ts;
    ts.tv_sec = (time_t)(us / 1000000);
    ts.tv_nsec = (long)(us % 1000000) * 1000;
    int entered = pause_mutator();
    while (nanosleep(&ts, &ts) != 0 && errno == EINTR) {
    }
    resume_mutator(entered);
    return 1;
}

int64_t caml_ml_thread_set_name(int64_t name_val)
{
    const char *name = (const char *)(uintptr_t)name_val;
#ifdef __APPLE__
    (void)pthread_setname_np(name);
#else
    (void)pthread_setname_np(pthread_self(), name);
#endif
    return 1;
}

int64_t caml_ml_cpu_relax(int64_t unit)
{
    (void)unit;
    cpu_relax();
    return 1;
}

int64_t caml_ml_cpu_count(int64_t unit)
{
    (void)unit;
    long n = sysconf(_SC_NPROCESSORS_ONLN);
    if (n < 1)
        n = 1;
    return (n << 1) | 1;
}

/* ---- Computed field ops & channel/bigarray helpers ---- */

int64_t caml_obj_field(int64_t obj_val, int64_t idx_val)
{
    return arc_load_slot((int64_t *)(uintptr_t)obj_val + (idx_val >> 1));
}

int64_t caml_obj_set_field(int64_t obj_val, int64_t idx_val, int64_t new_val)
{
    arc_retain_val(new_val);
    mark_obj_pointer_store(obj_val, new_val);
    ocamlcc_store_shared((int64_t *)(uintptr_t)obj_val + (idx_val >> 1), new_val);
    return 1;
}

#include "bigarray.inc"


/* ---- Lazy & Obj primitives ---- */

static inline uint16_t map_ocaml_tag_to_arc(int64_t ocaml_tag)
{
    if (ocaml_tag == 246) return (uint16_t)ARC_TAG_LAZY;
    if (ocaml_tag == 244) return (uint16_t)ARC_TAG_FORCING;
    if (ocaml_tag == 250) return (uint16_t)ARC_TAG_FORWARD;
    return (uint16_t)ocaml_tag;
}

int64_t caml_lazy_make_block(int64_t fn_val)
{
    return make_single_field_block(ARC_TAG_LAZY, fn_val);
}

int64_t caml_lazy_make_forward(int64_t v_val)
{
    return make_single_field_block(ARC_TAG_FORWARD, v_val);
}

int64_t caml_lazy_update_to_forcing(int64_t blk_val)
{
    if (!is_heap_ptr(blk_val))
        return tag_int(1);
    ArcHeader *hdr = (ArcHeader *)(uintptr_t)blk_val - 1;
    uint16_t lazy = ARC_TAG_LAZY;
    /* Only one thread may take the closure. */
    return tag_int(!__atomic_compare_exchange_n(&hdr->tag, &lazy, (uint16_t)ARC_TAG_FORCING, false,
                                                __ATOMIC_ACQ_REL, __ATOMIC_ACQUIRE));
}

static int64_t set_lazy_tag(int64_t blk_val, uint16_t tag)
{
    if (is_heap_ptr(blk_val))
        __atomic_store_n(&((ArcHeader *)(uintptr_t)blk_val - 1)->tag, tag, __ATOMIC_RELEASE);
    return 1;
}

int64_t caml_lazy_reset_to_lazy(int64_t blk_val)
{
    return set_lazy_tag(blk_val, ARC_TAG_LAZY);
}

int64_t caml_lazy_update_to_forward(int64_t blk_val)
{
    return set_lazy_tag(blk_val, ARC_TAG_FORWARD);
}

int64_t caml_obj_block(int64_t tag_val, int64_t size_val)
{
    int64_t t = tag_val >> 1;
    int64_t sz = size_val >> 1;
    if (sz < 0 || sz > 0xffff || t < 0 || t > 255 ||
        t == 247 /* Closure_tag */ || t == 249 /* Infix_tag */ ||
        t == 255 /* Custom_tag */ || (t == 252 /* String_tag */ && sz == 0)) {
        ocamlcc_raise_invalid_arg_oob();
        return 1;
    }
    uint16_t atag = map_ocaml_tag_to_arc(t);
    if (sz == 0)
        return (int64_t)(uintptr_t)arc_alloc(atag, 0u, 0u);
    if (atag == (uint16_t)ARC_TAG_FLOAT_ARRAY) {
        double *p = (double *)arc_alloc(atag, 0u, (uint32_t)((uint64_t)sz * 8u));
        pal_memset(p, 0, (size_t)sz * 8u);
        return (int64_t)(uintptr_t)p;
    }
    uint16_t scan = (atag == (uint16_t)ARC_TAG_ARRAY || is_unscanned_leaf_tag(atag))
                        ? 0u
                        : (uint16_t)sz;
    int64_t *p = alloc_object(atag, scan, (uint32_t)((uint64_t)sz * 8u));
    for (int64_t i = 0; i < sz; i++)
        p[i] = 1;
    return (int64_t)(uintptr_t)p;
}

int64_t dup_with_tag(int64_t v, int override_tag, uint16_t new_atag)
{
    if (!is_heap_ptr(v))
        return v;
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
    uint16_t src_tag = arc_load_tag(hdr);

    if (src_tag == (uint16_t)ARC_TAG_STRING)
        return copy_bytes((const void *)(uintptr_t)v, hdr->reserved);
    if (src_tag == (uint16_t)ARC_TAG_FLOAT)
        return ocamlcc_alloc_float(unbox_float(v));
    if (src_tag == ARC_TAG_CUSTOM && is_boxed_integer(hdr->reserved))
        return ocamlcc_alloc_custom(hdr->reserved, *(const uint64_t *)(uintptr_t)v);
    if (src_tag == ARC_TAG_CUSTOM || src_tag == ARC_TAG_WEAK || src_tag == ARC_TAG_FIBER) {
        /* These objects own resources or intrusive state. Share the handle. */
        arc_retain_val(v);
        return v;
    }

    uint16_t tag = override_tag ? new_atag : src_tag;
    void *dst;
    if (src_tag == ARC_TAG_FLOAT_ARRAY) {
        dst = arc_alloc(tag, 0u, hdr->byte_size);
    } else if (src_tag == ARC_TAG_CLOSURE || src_tag == ARC_TAG_PAP) {
        dst = arc_alloc(src_tag, arc_scan_count(hdr), hdr->byte_size);
    } else {
        /* Obj.with_tag on a word block can target an ordinary block or array. */
        if (tag >= 245u && tag != ARC_TAG_ARRAY && tag != 248u)
            tag = src_tag;
        uint32_t count = src_tag == ARC_TAG_ARRAY ? hdr->byte_size / 8u : arc_scan_count(hdr);
        uint32_t pointers = src_tag == ARC_TAG_ARRAY ? array_pointer_slots(hdr) : count;
        uint16_t scan = tag == ARC_TAG_ARRAY ? (uint16_t)(pointers != 0u)
            : (count > UINT16_MAX ? UINT16_MAX : (uint16_t)count);
        dst = alloc_object(tag, scan, hdr->byte_size);
    }
    if (arc_has_threads() && src_tag != ARC_TAG_FLOAT_ARRAY &&
        src_tag != ARC_TAG_CLOSURE && src_tag != ARC_TAG_PAP) {
        int64_t pointer = copy_shared_words(dst, (int64_t *)(uintptr_t)v, hdr->byte_size / 8u);
        mark_obj_pointer_store((int64_t)(uintptr_t)dst, pointer);
        return (int64_t)(uintptr_t)dst;
    }
    if (hdr->byte_size > 0u)
        pal_memcpy(dst, (const void *)(uintptr_t)v, hdr->byte_size);
    if (src_tag == ARC_TAG_PAP) {
        const ArcPap *pap = dst;
        arc_retain_val((int64_t)(uintptr_t)pap->orig);
        for (uint64_t i = 0; i < pap->n_applied; i++)
            arc_retain_val(pap->args[i]);
    } else {
        arc_retain_word_children(hdr, dst);
    }
    return (int64_t)(uintptr_t)dst;
}

int64_t caml_obj_dup(int64_t v)
{
    return dup_with_tag(v, 0, 0u);
}

int64_t caml_obj_with_tag(int64_t tag_val, int64_t v)
{
    return dup_with_tag(v, 1, map_ocaml_tag_to_arc(tag_val >> 1));
}

int64_t caml_floatarray_get(int64_t fa, int64_t idx_val)
{
    return ocamlcc_gen_array_get(3, fa, idx_val);
}

int64_t caml_floatarray_set(int64_t fa, int64_t idx_val, int64_t v)
{
    return ocamlcc_gen_array_set(3, fa, idx_val, v);
}

int64_t caml_obj_add_offset(int64_t v, int64_t off_val)
{
    int32_t off = (int32_t)unbox_custom_i64(off_val);
    return (int64_t)((uintptr_t)v + (intptr_t)off);
}

typedef struct ReachableWords {
    CCVec work;
    CCVec held; /* owned, because another thread can detach them */
    ArcPointerSet visited;
} ReachableWords;

static void rw_push_val(int64_t val, void *ctx)
{
    ReachableWords *walk = ctx;
    if (!is_heap_ptr(val))
        return;
    ArcHeader *hdr = (ArcHeader *)(uintptr_t)val - 1;
    if (atomic_load_explicit(&hdr->refcount, memory_order_relaxed) != ARC_IMMORTAL &&
        pointer_set_insert(&walk->visited, (uintptr_t)hdr, LARGE_PAGE_ALIGN / sizeof(uintptr_t), false) == 1)
        ccvec_push(&walk->work, hdr);
}

static uint64_t reachable_block_words(uint32_t byte_size)
{
    return ((uint64_t)byte_size + sizeof(ArcHeader) + 7u) / 8u;
}

int64_t caml_obj_reachable_words(int64_t v)
{
    ReachableWords walk = {0};
    rw_push_val(v, &walk);
    uint64_t words = 0u;
    while (walk.work.len > 0u) {
        ArcHeader *cur = walk.work.data[--walk.work.len];
        uint16_t cur_tag = arc_load_tag(cur);
        words += reachable_block_words(cur->byte_size);
        if (cur_tag == ARC_TAG_CUSTOM && cur->reserved == ARC_CUSTOM_BIGARRAY) {
            ArcBigarray *array = (ArcBigarray *)(cur + 1);
            rw_push_val((int64_t)(uintptr_t)array->backing, &walk);
        } else if (arc_has_threads() && cur_tag != ARC_TAG_PAP && cur_tag != ARC_TAG_FIBER) {
            ArcWordChildren children = arc_word_children(cur, cur + 1);
            for (uint32_t i = 0; i < children.count; i++) {
                int64_t child = ocamlcc_load_shared((int64_t *)&children.words[i]);
                size_t queued = walk.work.len;
                rw_push_val(child, &walk);
                if (walk.work.len != queued)
                    ccvec_push(&walk.held, (ArcHeader *)(uintptr_t)child - 1);
                else
                    arc_release_val(child);
            }
        } else if (cur_tag != ARC_TAG_FIBER) {
            cc_visit_children(cur, rw_push_val, &walk);
        }
    }

    for (size_t i = 0; i < walk.held.len; i++)
        arc_release(walk.held.data[i] + 1);
    ccvec_free(&walk.held);
    ccvec_free(&walk.work);
    if (walk.visited.keys != NULL)
        pal_page_free(walk.visited.keys, walk.visited.capacity * sizeof(uintptr_t));
    return tag_int((int64_t)words);
}

int64_t caml_obj_raw_field(int64_t obj_val, int64_t idx_val)
{
    int64_t idx = idx_val >> 1;
    const int64_t *fields = (const int64_t *)(uintptr_t)obj_val;
    return ocamlcc_alloc_custom(ARC_CUSTOM_NATIVEINT, (uint64_t)fields[idx]);
}

int64_t caml_obj_set_raw_field(int64_t obj_val, int64_t idx_val, int64_t raw_val)
{
    int64_t idx = idx_val >> 1;
    int64_t *fields = (int64_t *)(uintptr_t)obj_val;
    fields[idx] = unbox_custom_i64(raw_val);
    return 1;
}

int64_t caml_memprof_start(int64_t rate, int64_t sz, int64_t tracker)
{
    (void)rate; (void)sz; (void)tracker;
    raise_failure_cstr("Gc.Memprof: unsupported", 23u);
    return 1;
}

int64_t caml_ml_gc_ramp_up(int64_t fn)
{
    arc_retain_val(fn);
    int64_t res = ocamlcc_apply1_raw(fn, 1);
    if (ocamlcc_get_exn() != 0)
        return 1;
    int64_t *pair = (int64_t *)arc_alloc(0u, 2u, 16u);
    pair[0] = res;
    pair[1] = tag_int(0);
    return (int64_t)(uintptr_t)pair;
}

/* Keep the compatibility symbols for operations with no ARC implementation. */
#define IGNORED_VALUE(name) int64_t name __attribute__((unused))
#define UNUSED_STUB(name, ...) \
    int64_t caml_##name(__VA_ARGS__) { return 1; }
#define EPHEMERON_STUB(name, ...) \
    int64_t caml_ephe_##name(__VA_ARGS__) \
    { \
        raise_failure_cstr("Ephemeron: unsupported", 22u); \
        return 1; \
    }

UNUSED_STUB(memprof_is_sampling, IGNORED_VALUE(unit))
UNUSED_STUB(memprof_stop, IGNORED_VALUE(unit))
UNUSED_STUB(memprof_discard, IGNORED_VALUE(tracker))
UNUSED_STUB(ml_gc_ramp_down, IGNORED_VALUE(words))
UNUSED_STUB(gc_tweak_set, IGNORED_VALUE(key), IGNORED_VALUE(value))
UNUSED_STUB(gc_tweak_get, IGNORED_VALUE(key))
UNUSED_STUB(gc_tweak_list_active, IGNORED_VALUE(unit))
EPHEMERON_STUB(create, IGNORED_VALUE(count))
EPHEMERON_STUB(get_key, IGNORED_VALUE(ephe), IGNORED_VALUE(index))
EPHEMERON_STUB(get_key_copy, IGNORED_VALUE(ephe), IGNORED_VALUE(index))
EPHEMERON_STUB(set_key, IGNORED_VALUE(ephe), IGNORED_VALUE(index), IGNORED_VALUE(key))
EPHEMERON_STUB(unset_key, IGNORED_VALUE(ephe), IGNORED_VALUE(index))
EPHEMERON_STUB(check_key, IGNORED_VALUE(ephe), IGNORED_VALUE(index))
EPHEMERON_STUB(blit_key, IGNORED_VALUE(src), IGNORED_VALUE(src_pos),
               IGNORED_VALUE(dst), IGNORED_VALUE(dst_pos), IGNORED_VALUE(count))
EPHEMERON_STUB(get_data, IGNORED_VALUE(ephe))
EPHEMERON_STUB(get_data_copy, IGNORED_VALUE(ephe))
EPHEMERON_STUB(set_data, IGNORED_VALUE(ephe), IGNORED_VALUE(data))
EPHEMERON_STUB(unset_data, IGNORED_VALUE(ephe))
EPHEMERON_STUB(check_data, IGNORED_VALUE(ephe))
EPHEMERON_STUB(blit_data, IGNORED_VALUE(src), IGNORED_VALUE(dst))
#undef EPHEMERON_STUB
#undef UNUSED_STUB
#undef IGNORED_VALUE

static const int64_t *method_table(int64_t obj, size_t min_words)
{
    if (!is_heap_ptr(obj))
        return NULL;
    const int64_t *self = (const int64_t *)(uintptr_t)obj;
    const ArcHeader *object = (const ArcHeader *)self - 1;
    if (object->tag != ARC_TAG_OBJECT || object->byte_size < min_words * sizeof *self ||
        !is_heap_ptr(self[0]))
        return NULL;
    return (const int64_t *)(uintptr_t)self[0];
}

int64_t caml_get_public_method(int64_t obj, int64_t tag)
{
    const int64_t *methods = method_table(obj, 2);
    if (methods == NULL)
        return 0;
    /* The public prefix is [count; cache mask; method; label; ...]. */
    const ArcHeader *table = (const ArcHeader *)methods - 1;
    size_t words = table->byte_size / sizeof *methods;
    if ((table->tag != ARC_TAG_ARRAY && table->tag != 0) || words < 2)
        return 0;
    size_t count = (size_t)(methods[0] >> 1);
    if (!(methods[0] & 1) || count > (words - 2) / 2)
        return 0;

    size_t low = 0, high = count;
    while (low < high) {
        size_t mid = low + (high - low) / 2;
        if (methods[3 + 2 * mid] < tag)
            low = mid + 1;
        else
            high = mid;
    }
    if (low == count || methods[3 + 2 * low] != tag)
        return 0;
    int64_t method = methods[2 + 2 * low];
    arc_retain_val(method);
    return method;
}

int64_t ocamlcc_public_method(int64_t obj, int64_t tag)
{
    int64_t method = caml_get_public_method(obj, tag);
    if (is_heap_ptr(method))
        return method;
    static const char message[] = "object method unavailable";
    raise_failure_cstr(message, sizeof message - 1);
    return 1;
}

int64_t ocamlcc_self_method(int64_t obj, int64_t label)
{
    const int64_t *methods = method_table(obj, 1);
    if (methods == NULL)
        return 0;
    const ArcHeader *table = (const ArcHeader *)methods - 1;
    size_t words = table->byte_size / sizeof *methods;
    size_t slot = (size_t)((uint64_t)label >> 1);
    if (slot >= words)
        return 0;
    int64_t method = methods[slot];
    arc_retain_val(method);
    return method;
}

int64_t caml_get_continuation_callstack(int64_t cont, int64_t n)
{
    (void)cont; (void)n;
    return (int64_t)(uintptr_t)arc_alloc((uint16_t)ARC_TAG_ARRAY, 0u, 0u);
}

/* Thin object-introspection helpers for pure OCaml Marshal */

int64_t ocamlcc_has_threads(int64_t unit)
{
    (void)unit;
    return tag_int(arc_has_threads());
}

int64_t ocamlcc_ptr_id(int64_t v)
{
    if (!is_heap_ptr(v))
        return tag_int(0);
    return tag_int((int64_t)((uint64_t)(uintptr_t)v >> 3));
}

int64_t ocamlcc_marshal_kind(int64_t v)
{
    if (!is_heap_ptr(v))
        return tag_int(-1);
    const ArcHeader *h = (const ArcHeader *)(uintptr_t)v - 1;
    uint16_t tag = arc_load_tag(h);
    if (tag == (uint16_t)ARC_TAG_CUSTOM) {
        if (h->reserved == ARC_CUSTOM_INT32) return tag_int(300);
        if (h->reserved == ARC_CUSTOM_INT64) return tag_int(301);
        if (h->reserved == ARC_CUSTOM_NATIVEINT) return tag_int(302);
        if (h->reserved == ARC_CUSTOM_BIGARRAY) return tag_int(306);
        return tag_int(251);
    }
    if (tag <= ARC_TAG_OBJECT || tag == ARC_TAG_LAZY || tag == ARC_TAG_FORWARD ||
        (tag >= ARC_TAG_STRING && tag <= ARC_TAG_FLOAT_ARRAY))
        return tag_int(ocaml_object_tag(tag));
    return tag_int(251); /* Abstract_tag */
}

int64_t ocamlcc_process_rss_bytes(int64_t unit)
{
    (void)unit;
#if (defined(__APPLE__) || defined(__linux__)) && !defined(OCAMLCC_FREESTANDING)
#ifdef __APPLE__
    mach_task_basic_info_data_t info;
    mach_msg_type_number_t count = MACH_TASK_BASIC_INFO_COUNT;
    if (task_info(mach_task_self(), MACH_TASK_BASIC_INFO, (task_info_t)&info, &count) == KERN_SUCCESS)
        return tag_int((int64_t)info.resident_size);
#else
    FILE *statm = fopen("/proc/self/statm", "r");
    if (statm != NULL) {
        unsigned long pages = 0, resident = 0;
        int fields = fscanf(statm, "%lu %lu", &pages, &resident);
        fclose(statm);
        long page_size = sysconf(_SC_PAGESIZE);
        if (fields == 2 && page_size > 0)
            return tag_int((int64_t)((uint64_t)resident * (uint64_t)page_size));
    }
#endif
#endif
    return tag_int(0);
}

int64_t ocamlcc_process_peak_rss_bytes(int64_t unit)
{
    (void)unit;
#if (defined(__APPLE__) || defined(__linux__)) && !defined(OCAMLCC_FREESTANDING)
    struct rusage usage = {0};
    if (getrusage(RUSAGE_SELF, &usage) == 0) {
        uint64_t peak = (uint64_t)usage.ru_maxrss;
#ifdef __linux__
        peak *= 1024u;
#endif
        return tag_int((int64_t)peak);
    }
#endif
    return tag_int(0);
}

#include "caml_compat.inc"
