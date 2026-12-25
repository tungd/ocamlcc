#ifndef OCAMLCC_H2_BOUNDS_H
#define OCAMLCC_H2_BOUNDS_H

#include <stddef.h>
#include <stdint.h>

#define H2_HEADER_SIZE 9u
#define H2_MAX_DATA 0xffffffu

/* RFC 9113 §6.5.2 charges 32 extra bytes for each decoded field.
 * Zero can never be a successful total. */
static inline size_t h2_header_total(size_t used, size_t name, size_t value, uint32_t limit)
{
    if (used > limit || name > limit || value > limit) return 0;
    /* Three 32-bit lengths plus the field overhead fit in uint64_t. */
    uint64_t total = (uint64_t)used + name + value + 32u;
    return total <= limit ? (size_t)total : 0;
}

/* A DATA length fits in 24 bits. SIZE_MAX signals an invalid cursor. */
static inline size_t h2_read_size(size_t offset, size_t length, size_t capacity)
{
    size_t cap = capacity < H2_MAX_DATA ? capacity : H2_MAX_DATA;
    if (offset > length) return SIZE_MAX;
    return length - offset < cap ? length - offset : cap;
}

static inline int h2_frame_fits(size_t offset, size_t length, size_t data)
{
    return data <= H2_MAX_DATA && data == h2_read_size(offset, length, data);
}

/* Partition a short writev at the header / payload boundary. */
static inline size_t h2_header_left(size_t written)
{
    return written < H2_HEADER_SIZE ? H2_HEADER_SIZE - written : 0;
}

static inline size_t h2_data_skip(size_t written)
{
    return written > H2_HEADER_SIZE ? written - H2_HEADER_SIZE : 0;
}

#endif
