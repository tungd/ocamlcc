/* This translation unit is also the Clang input for the pinned source checks. */
#include <assert.h>
#include <stdint.h>
#include <stdio.h>
#include "lsquic_packet_common.h"
#include "lsquic_varint.h"
#include "../packages/ports/webs-http3/h3_bounds.h"

static void round_trip(uint64_t value, uint64_t bits)
{
    unsigned char packet[12] = {0};
    size_t width = 1u << bits;
    uint64_t decoded;
    vint_write(packet, value, bits, width);
    assert(lsquic_varint_read(packet, packet + width, &decoded) == (int)width);
    assert(decoded == value);
    for (size_t n = 0; n < width; ++n)
        assert(lsquic_varint_read(packet, packet + n, &decoded) < 0);
    assert(h3_ping_id(packet, width + 4) ==
           (value < (UINT64_C(1) << 60) ? value * 4 : UINT64_MAX));
}

int main(void)
{
    for (uint64_t bits = 0; bits <= 3; ++bits) {
        uint64_t largest = (UINT64_C(1) << ((8u << bits) - 2)) - 1;
        assert(vint_size(largest) == (1u << bits));
        round_trip(0, bits);
        round_trip(1, bits);
        round_trip(largest, bits);
        if (bits < 3) round_trip(largest + 1, bits + 1);
    }
    round_trip((UINT64_C(1) << 60) - 1, 3);
    round_trip(UINT64_C(1) << 60, 3);
    puts("PASS pinned LSQUIC varint round trips and HTTP/3 heartbeat IDs");
    return 0;
}
