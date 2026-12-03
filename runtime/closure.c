/* closure.c — generic closure and partial-application (PAP) dispatch.
 *
 * Closures carry their compiled entry point and total arity; exact-arity
 * indirect calls invoke code(clos, args...) directly, partial applications
 * build an ArcPap, and over-applications saturate the closure then apply
 * the remaining arguments to the returned closure. */
#include "arc.h"
#include "pal.h"

#include "fiber.h"

#define MAX_CLOSURE_ARITY 32

/* The compiler's exact-arity tail path reads these fields directly. */
_Static_assert(sizeof(ArcHeader) == 16 && offsetof(ArcHeader, tag) == 4 &&
               ARC_TAG_CLOSURE == 247 &&
               offsetof(ArcClosure, code) == 0 && offsetof(ArcClosure, arity) == 8,
               "closure layout used by native tail calls");

/* Expand the same argument prefix as C types, formals, or values. */
#define PREFIX_1(M) M(0)
#define PREFIX_2(M) PREFIX_1(M) M(1)
#define PREFIX_3(M) PREFIX_2(M) M(2)
#define PREFIX_4(M) PREFIX_3(M) M(3)
#define PREFIX_5(M) PREFIX_4(M) M(4)
#define PREFIX_6(M) PREFIX_5(M) M(5)
#define PREFIX_7(M) PREFIX_6(M) M(6)
#define PREFIX_8(M) PREFIX_7(M) M(7)
#define PREFIX_9(M) PREFIX_8(M) M(8)
#define PREFIX_10(M) PREFIX_9(M) M(9)
#define PREFIX_11(M) PREFIX_10(M) M(10)
#define PREFIX_12(M) PREFIX_11(M) M(11)
#define PREFIX_13(M) PREFIX_12(M) M(12)
#define PREFIX_14(M) PREFIX_13(M) M(13)
#define PREFIX_15(M) PREFIX_14(M) M(14)
#define PREFIX_16(M) PREFIX_15(M) M(15)
#define PREFIX_17(M) PREFIX_16(M) M(16)
#define PREFIX_18(M) PREFIX_17(M) M(17)
#define PREFIX_19(M) PREFIX_18(M) M(18)
#define PREFIX_20(M) PREFIX_19(M) M(19)
#define PREFIX_21(M) PREFIX_20(M) M(20)
#define PREFIX_22(M) PREFIX_21(M) M(21)
#define PREFIX_23(M) PREFIX_22(M) M(22)
#define PREFIX_24(M) PREFIX_23(M) M(23)
#define PREFIX_25(M) PREFIX_24(M) M(24)
#define PREFIX_26(M) PREFIX_25(M) M(25)
#define PREFIX_27(M) PREFIX_26(M) M(26)
#define PREFIX_28(M) PREFIX_27(M) M(27)
#define PREFIX_29(M) PREFIX_28(M) M(28)
#define PREFIX_30(M) PREFIX_29(M) M(29)
#define PREFIX_31(M) PREFIX_30(M) M(30)
#define PREFIX_32(M) PREFIX_31(M) M(31)

#define ARITIES(M) \
    M(1) M(2) M(3) M(4) M(5) M(6) M(7) M(8) \
    M(9) M(10) M(11) M(12) M(13) M(14) M(15) M(16) \
    M(17) M(18) M(19) M(20) M(21) M(22) M(23) M(24) \
    M(25) M(26) M(27) M(28) M(29) M(30) M(31) M(32)

#define ARGUMENT_TYPE(i) , int64_t
#define ENTRY(n, c) ((int64_t (*)(int64_t PREFIX_##n(ARGUMENT_TYPE)))(c)->code)
#define INDEXED_ARGUMENT(i) , a[i]
#define CALL_CASE(n) case n: return ENTRY(n, c)(cv PREFIX_##n(INDEXED_ARGUMENT));

static int64_t invoke_closure(ArcClosure *c, uint64_t arity, const int64_t *a)
{
    int64_t cv = (int64_t)(uintptr_t)c;
    switch (arity) {
    ARITIES(CALL_CASE)
    default:
        arc_release(c);
        for (uint64_t i = 0; i < arity; i++)
            arc_release_val(a[i]);
        ocamlcc_fiber_raise_invalid();
        return 1;
    }
}

/* The PAP takes the original closure and newly supplied arguments.
 * Previously applied arguments remain shared with the old PAP. */
static ArcPap *alloc_pap(ArcClosure *orig, uint64_t total_arity,
                         uint64_t prev_n, const int64_t *prev_args,
                         uint64_t add_n, const int64_t *add_args)
{
    uint64_t n = prev_n + add_n;
    ArcPap *pap = arc_alloc((uint16_t)ARC_TAG_PAP,
                            (uint16_t)(1u + n),
                            (uint32_t)(sizeof(ArcPap) + n * sizeof(int64_t)));
    pap->orig = orig;
    pap->total_arity = total_arity;
    pap->n_applied = n;
    for (uint64_t i = 0; i < prev_n; i++) {
        arc_retain_val(prev_args[i]);
        pap->args[i] = prev_args[i];
    }
    for (uint64_t i = 0; i < add_n; i++)
        pap->args[prev_n + i] = add_args[i];
    return pap;
}

static ArcPap *extend_pap(ArcPap *p, uint64_t n, const int64_t *args)
{
    arc_retain(p->orig);
    ArcPap *next = alloc_pap(p->orig, p->total_arity, p->n_applied, p->args, n, args);
    arc_release(p);
    return next;
}

/* A generated tail-apply entry owns this stack buffer. A nonzero arity
 * transfers the closure and arguments back to that entry for a native jump. */
typedef struct PendingTailCall {
    uint64_t arity;
    int64_t closure;
    int64_t args[];
} PendingTailCall;

_Static_assert(offsetof(PendingTailCall, arity) == 0 &&
               offsetof(PendingTailCall, closure) == 8 &&
               offsetof(PendingTailCall, args) == 16,
               "pending application layout used by native tail calls");

static int64_t apply_n(int64_t clos, int64_t argc, int64_t *argv,
                       PendingTailCall *pending, uint64_t max_arity)
{
    int64_t buf[MAX_CLOSURE_ARITY];
    while (argc > 0) {
        if (clos == 0 || (clos & 1))
            pal_abort();
        ArcHeader *hdr = (ArcHeader *)(uintptr_t)clos - 1;
        uint64_t n = (uint64_t)argc;
        uint64_t arity, needed;
        ArcClosure *c;
        const int64_t *args = argv;
        switch (hdr->tag) {
        case ARC_TAG_CLOSURE:
            c = (ArcClosure *)(uintptr_t)clos;
            arity = needed = c->arity;
            if (n < needed)
                return (int64_t)(uintptr_t)alloc_pap(c, arity, 0, NULL, n, argv);
            break;
        case ARC_TAG_PAP: {
            ArcPap *p = (ArcPap *)(uintptr_t)clos;
            arity = p->total_arity;
            needed = arity - p->n_applied;
            if (n < needed)
                return (int64_t)(uintptr_t)extend_pap(p, n, argv);
            if (arity > MAX_CLOSURE_ARITY) {
                arc_release(p);
                for (uint64_t i = 0; i < n; i++)
                    arc_release_val(argv[i]);
                ocamlcc_fiber_raise_invalid();
                return 1;
            }
            c = p->orig;
            arc_retain(c);
            for (uint64_t i = 0; i < p->n_applied; i++) {
                buf[i] = p->args[i];
                arc_retain_val(buf[i]);
            }
            for (uint64_t i = 0; i < needed; i++)
                buf[p->n_applied + i] = argv[i];
            arc_release(p);
            args = buf;
            break;
        }
        default:
            pal_abort();
        }

        if (n == needed) {
            if (pending != NULL && arity > 0 && arity <= max_arity) {
                pending->arity = arity;
                pending->closure = (int64_t)(uintptr_t)c;
                for (uint64_t i = 0; i < arity; i++)
                    pending->args[i] = args[i];
                return 1;
            }
            return invoke_closure(c, arity, args);
        }

        argv += needed;
        argc -= (int64_t)needed;
        arc_fiber_push_batch(argv, (size_t)argc, 0);
        clos = invoke_closure(c, arity, args);
        arc_fiber_pop(argc);
        if (ocamlcc_get_exn() != 0) {
            for (int64_t i = 0; i < argc; i++)
                arc_release_val(argv[i]);
            return 1;
        }
    }
    return clos;
}

int64_t ocamlcc_apply_n_raw(int64_t clos, int64_t argc, int64_t *argv)
{
    return apply_n(clos, argc, argv, NULL, 0);
}

int64_t ocamlcc_prepare_tail_call(int64_t clos, int64_t argc, int64_t *argv,
                                  PendingTailCall *pending, uint64_t max_arity)
{
    pending->arity = 0;
    return apply_n(clos, argc, argv, pending, max_arity);
}

static ArcClosure *exact_closure(int64_t clos, uint64_t arity)
{
    if (clos == 0 || (clos & 1))
        return NULL;
    ArcClosure *c = (ArcClosure *)(uintptr_t)clos;
    return (((ArcHeader *)c - 1)->tag == ARC_TAG_CLOSURE && c->arity == arity)
        ? c : NULL;
}

#define FORMAL(i) , int64_t a##i
#define ARGUMENT(i) , a##i
#define ARRAY_ELEMENT(i) a##i,

#define FAST_APPLY(n)                                                           \
    int64_t ocamlcc_apply##n##_raw(int64_t clos PREFIX_##n(FORMAL))              \
    {                                                                           \
        ArcClosure *c = exact_closure(clos, n);                                  \
        if (c != NULL)                                                          \
            return ENTRY(n, c)(clos PREFIX_##n(ARGUMENT));                     \
        int64_t argv[n] = { PREFIX_##n(ARRAY_ELEMENT) };                        \
        return ocamlcc_apply_n_raw(clos, n, argv);                               \
    }                                                                           \
    int64_t ocamlcc_apply##n(int64_t clos PREFIX_##n(FORMAL))                    \
    {                                                                           \
        int entered = arc_mutator_enter();                                      \
        arc_retain_val(clos);                                                   \
        int64_t result = ocamlcc_apply##n##_raw(clos PREFIX_##n(ARGUMENT));      \
        arc_mutator_leave(entered);                                             \
        return result;                                                          \
    }

FAST_APPLY(1)
FAST_APPLY(2)
FAST_APPLY(3)
FAST_APPLY(4)

int64_t ocamlcc_apply_n(int64_t clos, int64_t argc, int64_t *argv)
{
    int entered = arc_mutator_enter();
    arc_retain_val(clos);
    int64_t res = ocamlcc_apply_n_raw(clos, argc, argv);
    arc_mutator_leave(entered);
    return res;
}
