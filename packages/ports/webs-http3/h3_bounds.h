#ifndef OCAMLCC_H3_BOUNDS_H
#define OCAMLCC_H3_BOUNDS_H

#include <stddef.h>
#include <stdint.h>

#define H3_MAX_FIELDS 96
#define H3_MAX_HEADERS 32768u
#define H3_MAX_PING 12u

static inline int h3_field_fits(int count, size_t used, size_t name, size_t value)
{
    return count >= 0 && count < H3_MAX_FIELDS && used <= H3_MAX_HEADERS &&
           name <= H3_MAX_HEADERS - used && value <= H3_MAX_HEADERS - used - name;
}

/* Round a positive LSQUIC tick up to milliseconds, capped at the idle poll. */
static inline int h3_delay_ms(int us)
{
    if (us > 200000) return 200;
    return us < 1 ? 0 : (us + 999) / 1000;
}

/* RFC 9000 §16 variable-length prefix and a four-byte heartbeat. */
static inline size_t h3_ping_prefix(uint8_t first, size_t size)
{
    size_t prefix = 1u << (first >> 6);
    return size <= H3_MAX_PING && prefix + 4 == size ? prefix : 0;
}

static inline uint64_t h3_append_octet(uint64_t high, uint8_t low)
{
    return (high << 8) | low;
}

static inline uint64_t h3_request_id(uint64_t quarter)
{
    /* RFC 9297 §2.1 limits the Quarter Stream ID to 60 bits. */
    return quarter < (UINT64_C(1) << 60) ? quarter * 4 : UINT64_MAX;
}

static inline uint64_t h3_ping_id(const uint8_t *p, size_t size)
{
    if (size == 0) return UINT64_MAX;
    size_t prefix = h3_ping_prefix(p[0], size);
    if (!prefix) return UINT64_MAX;
    uint64_t quarter = p[0] & 63u;
    for (size_t i = 1; i < prefix; ++i) quarter = h3_append_octet(quarter, p[i]);
    return h3_request_id(quarter);
}

#endif
