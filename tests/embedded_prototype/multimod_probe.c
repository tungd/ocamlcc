#include "keymap_generated.h"

#include <stdio.h>

static int check_int(const char *label, ocamlcc_embedded_value got, int32_t expected)
{
    int32_t actual = ocamlcc_embedded_to_int(got);
    if (actual != expected) {
        fprintf(stderr, "FAIL %s: expected %ld, got %ld\n", label, (long)expected, (long)actual);
        return 0;
    }
    return 1;
}

int main(void)
{
    if (!check_int("lookup_code(0)", ocamlcc_embedded_Keymap_lookup_5fcode(ocamlcc_embedded_int(0)), 4))
        return 1;
    if (!check_int("lookup_code(2)", ocamlcc_embedded_Keymap_lookup_5fcode(ocamlcc_embedded_int(2)), 101))
        return 1;
    if (!check_int("lookup_code(3)", ocamlcc_embedded_Keymap_lookup_5fcode(ocamlcc_embedded_int(3)), 0))
        return 1;
    if (!check_int("eval_default(10)", ocamlcc_embedded_Keymap_eval_5fdefault(ocamlcc_embedded_int(10)), 14))
        return 1;
    if (ocamlcc_embedded_measure().allocations != 0 || ocamlcc_embedded_measure().live != 0) {
        fprintf(stderr, "FAIL flash multi-module allocated %u slots, live=%u\n",
                ocamlcc_embedded_measure().allocations, ocamlcc_embedded_measure().live);
        return 1;
    }
    if (!check_int("make_and_decode(42)", ocamlcc_embedded_Keymap_make_5fand_5fdecode(ocamlcc_embedded_int(42)), 42))
        return 1;
    if (ocamlcc_embedded_measure().live != 0) {
        fprintf(stderr, "FAIL live after make_and_decode: %u\n", ocamlcc_embedded_measure().live);
        return 1;
    }
    printf("Multimod probe PASS live=0 allocs=%u\n", ocamlcc_embedded_measure().allocations);
    return 0;
}
