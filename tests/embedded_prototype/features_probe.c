#include "features_generated.h"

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
    /* Variants / ADTs + Switch + or-patterns */
    ocamlcc_embedded_value idle = ocamlcc_embedded_int(0);
    ocamlcc_embedded_value reset = ocamlcc_embedded_int(1);
    ocamlcc_embedded_value set_v = ocamlcc_embedded_Features_make_5fset(ocamlcc_embedded_int(42));
    ocamlcc_embedded_value rng_v = ocamlcc_embedded_Features_make_5frange(
        ocamlcc_embedded_int(10), ocamlcc_embedded_int(35));

    if (!check_int("idle", ocamlcc_embedded_Features_eval(idle, ocamlcc_embedded_int(7)), 7))
        return 1;
    if (!check_int("reset", ocamlcc_embedded_Features_eval(reset, ocamlcc_embedded_int(7)), 7))
        return 1;
    if (!check_int("set", ocamlcc_embedded_Features_eval(set_v, ocamlcc_embedded_int(7)), 49))
        return 1;
    if (!check_int("range", ocamlcc_embedded_Features_eval(rng_v, ocamlcc_embedded_int(7)), 32))
        return 1;
    if (ocamlcc_embedded_measure().live != 0) {
        fprintf(stderr, "FAIL live after eval: %u\n", ocamlcc_embedded_measure().live);
        return 1;
    }

    /* Full 31-bit arithmetic / bitwise / shift / compare */
    if (!check_int("arith(10,3)",
                   ocamlcc_embedded_Features_arith(ocamlcc_embedded_int(10), ocamlcc_embedded_int(3)),
                   -3))
        return 1;
    if (!check_int("arith(-5,3)",
                   ocamlcc_embedded_Features_arith(ocamlcc_embedded_int((uint32_t)-5), ocamlcc_embedded_int(3)),
                   0))
        return 1;

    /* Bounded-stack self-tail recursion */
    if (!check_int("sum_to(10000)",
                   ocamlcc_embedded_Features_sum_5fto(ocamlcc_embedded_int(10000), ocamlcc_embedded_int(0)),
                   50005000))
        return 1;

    /* Deep chain allocation + iterative O(1)-stack release */
    ocamlcc_embedded_value chain =
        ocamlcc_embedded_Features_build_5fchain(ocamlcc_embedded_int(200), ocamlcc_embedded_int(0));
    if (ocamlcc_embedded_measure().live != 200) {
        fprintf(stderr, "FAIL chain live=%u expected 200\n", ocamlcc_embedded_measure().live);
        return 1;
    }
    ocamlcc_embedded_retain(chain);
    if (!check_int("sum_chain(200)",
                   ocamlcc_embedded_Features_sum_5fchain(chain, ocamlcc_embedded_int(0)),
                   20100))
        return 1;
    if (ocamlcc_embedded_measure().live != 200) {
        fprintf(stderr, "FAIL chain live after retained sum=%u expected 200\n",
                ocamlcc_embedded_measure().live);
        return 1;
    }
    ocamlcc_embedded_release(chain);
    if (ocamlcc_embedded_measure().live != 0) {
        fprintf(stderr, "FAIL chain live after release=%u expected 0\n",
                ocamlcc_embedded_measure().live);
        return 1;
    }

    printf("Features probe PASS live=0 peak=%u\n", ocamlcc_embedded_measure().peak);
    return 0;
}
