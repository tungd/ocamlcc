/* Exercise buffer assembly around the verified arithmetic, including short writes
 * and truncated datagrams, without needing a TLS stack or a socket. */
#include <assert.h>
#include <limits.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "../packages/ports/nghttp2/h2_bounds.h"
#include "../packages/ports/webs-http3/h3_bounds.h"

static void test_short_writes(void)
{
    static const char frame[] = "123456789payload";
    for (size_t len = 0; len <= 7; ++len) {
        size_t total = 9 + len;
        for (size_t written = 0; written <= total; ++written) {
            size_t left = h2_header_left(written);
            size_t skip = h2_data_skip(written);
            char tail[sizeof frame];
            assert(left <= 9 && skip <= len);
            memcpy(tail, frame + 9 - left, left);
            memcpy(tail + left, frame + 9 + skip, len - skip);
            assert(left + len - skip == total - written);
            assert(memcmp(tail, frame + written, total - written) == 0);
        }
    }
    assert(h2_read_size(4, 3, 1) == SIZE_MAX);
    assert(h2_read_size(1, SIZE_MAX, SIZE_MAX) == 0xffffffu);
    assert(!h2_frame_fits(1, 4, 4) && h2_frame_fits(1, 4, 3));
    assert(h2_header_total(1, SIZE_MAX, 1, 100) == 0);
    assert(h2_header_total(1, 10, 7, 50) == 50);
}

static void test_heartbeats(void)
{
    uint8_t packet[13] = {0};
    const size_t widths[] = {1, 2, 4, 8};
    assert(h3_ping_id(NULL, 0) == UINT64_MAX);
    for (unsigned first = 0; first < 256; ++first) {
        packet[0] = (uint8_t)first;
        size_t width = widths[first / 64];
        for (size_t i = 1; i < sizeof packet; ++i)
            packet[i] = (uint8_t)(first + 17 * i);
        uint64_t expected = first % 64;
        for (size_t i = 1; i < width; ++i)
            expected = expected * 256 + packet[i];
        for (size_t n = 1; n <= sizeof packet; ++n) {
            uint64_t id = h3_ping_id(packet, n);
            if (n != width + 4 || expected > UINT64_C(0xfffffffffffffff))
                assert(id == UINT64_MAX);
            else
                assert(id == expected * 4);
        }
    }
    memset(packet, 0xff, sizeof packet);
    packet[0] = 0xcf;
    assert(h3_ping_id(packet, 12) == UINT64_C(0x3ffffffffffffffc));
    packet[0] = 0xd0;
    assert(h3_ping_id(packet, 12) == UINT64_MAX);
}

int main(void)
{
    test_short_writes();
    test_heartbeats();
    assert(h3_field_fits(95, 32000, 512, 256));
    assert(!h3_field_fits(96, 0, 0, 1));
    assert(!h3_field_fits(0, 1, 1, SIZE_MAX));
    assert(h3_delay_ms(INT_MIN) == 0 && h3_delay_ms(INT_MAX) == 200);
    assert(h3_delay_ms(1) == 1 && h3_delay_ms(1001) == 2);
    puts("PASS transport budgets, short writes, heartbeat parsing and timers");
    return 0;
}
