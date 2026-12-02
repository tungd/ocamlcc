#include "hid_typed.h"

#include <stdio.h>
#include <string.h>

int main(void)
{
    /* bytes input view -> int */
    const uint8_t pkt[4] = { 10, 20, 30, 40 };
    ocamlcc_embedded_bytes_view bv = { pkt, 4 };
    int32_t sum = 0;
    if (hid_checksum(bv, &sum) != OCAMLCC_EMBEDDED_OK || sum != 100) {
        fprintf(stderr, "FAIL hid_checksum sum=%ld\n", (long)sum);
        return 1;
    }

    /* bytes output buffer + ERR_RANGE check */
    uint8_t small[4];
    ocamlcc_embedded_bytes_buf small_buf = { small, sizeof(small), 0 };
    if (hid_make_report(2, 4, &small_buf) != OCAMLCC_EMBEDDED_ERR_RANGE ||
        ocamlcc_embedded_measure().live != 0) {
        fprintf(stderr, "FAIL hid_make_report small buffer check live=%u\n",
                ocamlcc_embedded_measure().live);
        return 1;
    }

    uint8_t rep[8];
    ocamlcc_embedded_bytes_buf rep_buf = { rep, sizeof(rep), 0 };
    if (hid_make_report(2, 4, &rep_buf) != OCAMLCC_EMBEDDED_OK ||
        rep_buf.len != 8 || rep[0] != 2 || rep[1] != 0 || rep[2] != 4) {
        fprintf(stderr, "FAIL hid_make_report len=%u b0=%u b2=%u\n",
                rep_buf.len, rep[0], rep[2]);
        return 1;
    }

    /* flash .rodata string output */
    uint8_t name[16];
    ocamlcc_embedded_bytes_buf name_buf = { name, sizeof(name), 0 };
    if (hid_device_name(&name_buf) != OCAMLCC_EMBEDDED_OK ||
        name_buf.len != 10 || memcmp(name, "rp2040-hid", 10) != 0) {
        fprintf(stderr, "FAIL hid_device_name len=%u\n", name_buf.len);
        return 1;
    }

    /* int array input view + output buffer */
    const int32_t keys[3] = { 4, 5, 6 };
    ocamlcc_embedded_int_array_view av = { keys, 3 };
    int32_t ksum = 0;
    if (hid_sum_keys(av, &ksum) != OCAMLCC_EMBEDDED_OK || ksum != 15) {
        fprintf(stderr, "FAIL hid_sum_keys=%ld\n", (long)ksum);
        return 1;
    }

    int32_t decoded[4];
    ocamlcc_embedded_int_array_buf dbuf = { decoded, 4, 0 };
    if (hid_decode_keys(0x030201, &dbuf) != OCAMLCC_EMBEDDED_OK ||
        dbuf.len != 3 || decoded[0] != 1 || decoded[1] != 2 || decoded[2] != 3) {
        fprintf(stderr, "FAIL hid_decode_keys len=%u\n", dbuf.len);
        return 1;
    }

    if (ocamlcc_embedded_measure().live != 0) {
        fprintf(stderr, "FAIL hid_probe live=%u\n", ocamlcc_embedded_measure().live);
        return 1;
    }
    printf("HID bindgen probe PASS live=0 peak=%u\n", ocamlcc_embedded_measure().peak);
    return 0;
}
