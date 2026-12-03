#include <stdint.h>

#define OCAMLCC_CAML_ALLOC 1
#include "caml/callback.h"
#include "fiber.h"

double ffi_double(double number) {
    return number * 2.0;
}

int64_t ffi_mixed(intptr_t offset, double scale, int32_t narrow,
                  int64_t wide, intptr_t native) {
    return (int64_t)((double)offset / scale) + narrow + wide + native;
}

intptr_t ffi_step(intptr_t number) {
    return number - 3;
}

intptr_t ffi_digits_native(int64_t a, int64_t b, int64_t c, int64_t d, int64_t e,
                           int64_t f, int64_t g, int64_t h, intptr_t i) {
    const int64_t tagged[] = {a, b, c, d, e, f, g, h};
    intptr_t prefix = 0;
    for (unsigned j = 0; j < sizeof tagged / sizeof *tagged; j++)
        prefix = prefix * 10 + (tagged[j] >> 1);
    return prefix * 10 + i;
}

int64_t ffi_null_value(int64_t unit) {
    (void)unit;
    return 0;
}

int64_t ffi_observe(int64_t value) {
    (void)value;
    return 1;
}

static value named_values_match(const value *args) {
    (void)args;
    const value *first = caml_named_value("ffi.first");
    const value *second = caml_named_value("ffi.second");
    return Val_bool(first && second && *first == Val_int(23) && *second == Val_int(42)
                    && caml_named_value("ffi.absent") == NULL);
}

int64_t ffi_named_values_match(int64_t unit) {
    return ocamlcc_caml_call(named_values_match, (const value[]){unit});
}

int64_t ffi_suspend_noalloc(int64_t unit) {
    Fiber *fiber = arc_fiber_current();
    if (fiber->caller == NULL || fiber->effect_owner != 0 ||
        fiber->owns_finalizer_dispatch)
        return unit;
    return ocamlcc_fiber_suspend(unit);
}
