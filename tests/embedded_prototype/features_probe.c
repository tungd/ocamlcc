#include "features_generated.h"

#include <stdio.h>

static int32_t g_matrix = 0x1234;
static uint8_t g_last_report[4];
static unsigned g_report_len = 0;

ocamlcc_embedded_value host_read_matrix(ocamlcc_embedded_value unit_arg)
{
    (void)unit_arg;
    return ocamlcc_embedded_int((uint32_t)g_matrix);
}

ocamlcc_embedded_value host_send_report(ocamlcc_embedded_value bytes_val)
{
    unsigned len = ocamlcc_embedded_byte_length(bytes_val);
    const uint8_t *ptr = ocamlcc_embedded_bytes_ptr(bytes_val);
    g_report_len = len;
    for (unsigned i = 0; i < len && i < 4; ++i)
        g_last_report[i] = ptr[i];
    return ocamlcc_embedded_int(0);
}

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

    /* Flash-resident constants (.rodata): zero arena allocations */
    unsigned allocs_before = ocamlcc_embedded_measure().allocations;
    if (!check_int("keymap_len", ocamlcc_embedded_Features_keymap_5flen(ocamlcc_embedded_int(0)), 4))
        return 1;
    if (!check_int("lookup_eval(0)",
                   ocamlcc_embedded_Features_lookup_5feval(ocamlcc_embedded_int(0), ocamlcc_embedded_int(10)),
                   14))
        return 1;
    if (!check_int("lookup_eval(2)",
                   ocamlcc_embedded_Features_lookup_5feval(ocamlcc_embedded_int(2), ocamlcc_embedded_int(10)),
                   25))
        return 1;
    if (!check_int("lookup_eval(3)",
                   ocamlcc_embedded_Features_lookup_5feval(ocamlcc_embedded_int(3), ocamlcc_embedded_int(10)),
                   10))
        return 1;
    if (!check_int("name_len", ocamlcc_embedded_Features_name_5flen(ocamlcc_embedded_int(0)), 9))
        return 1;
    if (!check_int("name_byte(0)",
                   ocamlcc_embedded_Features_name_5fbyte(ocamlcc_embedded_int(0)),
                   'r'))
        return 1;
    if (!check_int("name_byte(8)",
                   ocamlcc_embedded_Features_name_5fbyte(ocamlcc_embedded_int(8)),
                   'b'))
        return 1;
    ocamlcc_embedded_value name_val = ocamlcc_embedded_Features_device_5fname();
    ocamlcc_embedded_retain(name_val);
    ocamlcc_embedded_release(name_val);
    if (ocamlcc_embedded_drop_reuse(name_val) != 0) {
        fprintf(stderr, "FAIL drop_reuse on flash constant returned non-zero\n");
        return 1;
    }
    if (ocamlcc_embedded_measure().allocations != allocs_before ||
        ocamlcc_embedded_measure().live != 0) {
        fprintf(stderr, "FAIL flash constants allocated %u slots, live=%u\n",
                ocamlcc_embedded_measure().allocations - allocs_before,
                ocamlcc_embedded_measure().live);
        return 1;
    }

    /* Mutable record fields, refs, mutable arrays, bytes, and for-loops */
    ocamlcc_embedded_value ctr = ocamlcc_embedded_Features_make_5fcounter(ocamlcc_embedded_int(2));
    ocamlcc_embedded_retain(ctr);
    if (!check_int("bump 1", ocamlcc_embedded_Features_bump_5fcounter(ctr), 1))
        return 1;
    ocamlcc_embedded_retain(ctr);
    if (!check_int("bump 2", ocamlcc_embedded_Features_bump_5fcounter(ctr), 2))
        return 1;
    if (!check_int("bump 3 (clamped)", ocamlcc_embedded_Features_bump_5fcounter(ctr), 2))
        return 1;
    if (!check_int("array_loop_sum(3)",
                   ocamlcc_embedded_Features_array_5floop_5fsum(ocamlcc_embedded_int(3)),
                   46))
        return 1;
    if (!check_int("hid_packet_checksum",
                   ocamlcc_embedded_Features_hid_5fpacket_5fchecksum(
                       ocamlcc_embedded_int(2), ocamlcc_embedded_int(4), ocamlcc_embedded_int(5)),
                   19))
        return 1;
    if (ocamlcc_embedded_measure().live != 0) {
        fprintf(stderr, "FAIL live after mutable tests=%u expected 0\n",
                ocamlcc_embedded_measure().live);
        return 1;
    }

    /* Tagged external C calls (OCaml -> C) */
    if (!check_int("poll_and_send",
                   ocamlcc_embedded_Features_poll_5fand_5fsend(ocamlcc_embedded_int(0)),
                   0x1234))
        return 1;
    if (g_report_len != 4 || g_last_report[0] != 0x34 || g_last_report[1] != 0x12 ||
        ocamlcc_embedded_measure().live != 0) {
        fprintf(stderr, "FAIL external C report len=%u b0=0x%x b1=0x%x live=%u\n",
                g_report_len, g_last_report[0], g_last_report[1],
                ocamlcc_embedded_measure().live);
        return 1;
    }

    /* Closures, partial application, over-application, heap-capturing lambdas */
    /* test_closures(5): r1=7, r2=13+23=36, r3=15, r4=12+13=25 => 83 */
    if (!check_int("test_closures(5)",
                   ocamlcc_embedded_Features_test_5fclosures(ocamlcc_embedded_int(5)),
                   83))
        return 1;
    if (ocamlcc_embedded_measure().live != 0) {
        fprintf(stderr, "FAIL live after closures=%u expected 0\n",
                ocamlcc_embedded_measure().live);
        return 1;
    }

    if (!check_int("test_tail_mod_cons",
                   ocamlcc_embedded_Features_test_5ftail_5fmod_5fcons(ocamlcc_embedded_int(0)),
                   21))
        return 1;
    if (ocamlcc_embedded_measure().live != 0) {
        fprintf(stderr, "FAIL live after tail_mod_cons=%u expected 0\n",
                ocamlcc_embedded_measure().live);
        return 1;
    }

    printf("Features probe PASS live=0 peak=%u\n", ocamlcc_embedded_measure().peak);
    return 0;
}
