#if !defined(__APPLE__) && !defined(_WIN32)
#define _POSIX_C_SOURCE 200809L
#endif

#include <errno.h>
#include <fcntl.h>
#include <stdint.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

#include <caml/alloc.h>
#include <caml/memory.h>
#ifdef OCAMLCC_CAML_ALLOC
#define CAMLparam0() ((void)0)
#define Store_field(block, index, field) (Field(block, index) = (field))
#endif

#ifdef __APPLE__
#include <CommonCrypto/CommonDigest.h>

typedef CC_SHA256_CTX sha256_ctx;

static void sha256_init(sha256_ctx *ctx)
{
    CC_SHA256_Init(ctx);
}

static void sha256_update_bytes(sha256_ctx *ctx, const void *data, size_t len)
{
    const uint8_t *ptr = (const uint8_t *)data;
    while (len > 0) {
        size_t chunk = len > (size_t)(1U << 20) ? (size_t)(1U << 20) : len;
        CC_SHA256_Update(ctx, ptr, (CC_LONG)chunk);
        ptr += chunk;
        len -= chunk;
    }
}

static void sha256_final_bytes(uint8_t out[32], sha256_ctx *ctx)
{
    CC_SHA256_Final(out, ctx);
}
#else
typedef struct {
    uint32_t state[8];
    uint64_t count;
    uint8_t buf[64];
} sha256_ctx;

static const uint32_t sha256_k[64] = {
    0x428a2f98u, 0x71374491u, 0xb5c0fbcfu, 0xe9b5dba5u,
    0x3956c25bu, 0x59f111f1u, 0x923f82a4u, 0xab1c5ed5u,
    0xd807aa98u, 0x12835b01u, 0x243185beu, 0x550c7dc3u,
    0x72be5d74u, 0x80deb1feu, 0x9bdc06a7u, 0xc19bf174u,
    0xe49b69c1u, 0xefbe4786u, 0x0fc19dc6u, 0x240ca1ccu,
    0x2de92c6fu, 0x4a7484aau, 0x5cb0a9dcu, 0x76f988dau,
    0x983e5152u, 0xa831c66du, 0xb00327c8u, 0xbf597fc7u,
    0xc6e00bf3u, 0xd5a79147u, 0x06ca6351u, 0x14292967u,
    0x27b70a85u, 0x2e1b2138u, 0x4d2c6dfcu, 0x53380d13u,
    0x650a7354u, 0x766a0abbu, 0x81c2c92eu, 0x92722c85u,
    0xa2bfe8a1u, 0xa81a664bu, 0xc24b8b70u, 0xc76c51a3u,
    0xd192e819u, 0xd6990624u, 0xf40e3585u, 0x106aa070u,
    0x19a4c116u, 0x1e376c08u, 0x2748774cu, 0x34b0bcb5u,
    0x391c0cb3u, 0x4ed8aa4au, 0x5b9cca4fu, 0x682e6ff3u,
    0x748f82eeu, 0x78a5636fu, 0x84c87814u, 0x8cc70208u,
    0x90befffau, 0xa4506cebu, 0xbef9a3f7u, 0xc67178f2u,
};

static inline uint32_t rotr32(uint32_t x, unsigned n)
{
    return (x >> n) | (x << (32 - n));
}

static inline uint32_t load_be32(const uint8_t *p)
{
    return ((uint32_t)p[0] << 24) | ((uint32_t)p[1] << 16)
         | ((uint32_t)p[2] << 8) | (uint32_t)p[3];
}

static inline void store_be32(uint8_t *p, uint32_t v)
{
    p[0] = (uint8_t)(v >> 24);
    p[1] = (uint8_t)(v >> 16);
    p[2] = (uint8_t)(v >> 8);
    p[3] = (uint8_t)v;
}

static void sha256_transform(sha256_ctx *ctx, const uint8_t block[64])
{
    uint32_t w[64];
    for (int i = 0; i < 16; i++)
        w[i] = load_be32(block + 4 * i);
    for (int i = 16; i < 64; i++) {
        uint32_t s0 = rotr32(w[i - 15], 7) ^ rotr32(w[i - 15], 18) ^ (w[i - 15] >> 3);
        uint32_t s1 = rotr32(w[i - 2], 17) ^ rotr32(w[i - 2], 19) ^ (w[i - 2] >> 10);
        w[i] = w[i - 16] + s0 + w[i - 7] + s1;
    }
    uint32_t a = ctx->state[0], b = ctx->state[1], c = ctx->state[2], d = ctx->state[3];
    uint32_t e = ctx->state[4], f = ctx->state[5], g = ctx->state[6], h = ctx->state[7];
    for (int i = 0; i < 64; i++) {
        uint32_t S1 = rotr32(e, 6) ^ rotr32(e, 11) ^ rotr32(e, 25);
        uint32_t ch = (e & f) ^ ((~e) & g);
        uint32_t t1 = h + S1 + ch + sha256_k[i] + w[i];
        uint32_t S0 = rotr32(a, 2) ^ rotr32(a, 13) ^ rotr32(a, 22);
        uint32_t maj = (a & b) ^ (a & c) ^ (b & c);
        uint32_t t2 = S0 + maj;
        h = g; g = f; f = e; e = d + t1;
        d = c; c = b; b = a; a = t1 + t2;
    }
    ctx->state[0] += a; ctx->state[1] += b; ctx->state[2] += c; ctx->state[3] += d;
    ctx->state[4] += e; ctx->state[5] += f; ctx->state[6] += g; ctx->state[7] += h;
}

static void sha256_init(sha256_ctx *ctx)
{
    ctx->state[0] = 0x6a09e667u; ctx->state[1] = 0xbb67ae85u;
    ctx->state[2] = 0x3c6ef372u; ctx->state[3] = 0xa54ff53au;
    ctx->state[4] = 0x510e527fu; ctx->state[5] = 0x9b05688cu;
    ctx->state[6] = 0x1f83d9abu; ctx->state[7] = 0x5be0cd19u;
    ctx->count = 0;
}

static void sha256_update_bytes(sha256_ctx *ctx, const void *data, size_t len)
{
    const uint8_t *ptr = (const uint8_t *)data;
    size_t pending = (size_t)(ctx->count & 63u);
    ctx->count += (uint64_t)len;
    if (pending > 0 && pending + len >= 64u) {
        size_t take = 64u - pending;
        memcpy(ctx->buf + pending, ptr, take);
        sha256_transform(ctx, ctx->buf);
        ptr += take;
        len -= take;
        pending = 0;
    }
    while (len >= 64u) {
        sha256_transform(ctx, ptr);
        ptr += 64u;
        len -= 64u;
    }
    if (len > 0)
        memcpy(ctx->buf + pending, ptr, len);
}

static void sha256_final_bytes(uint8_t out[32], sha256_ctx *ctx)
{
    uint64_t total_bits = ctx->count * 8u;
    size_t pending = (size_t)(ctx->count & 63u);
    uint8_t pad[72];
    size_t pad_len = pending < 56u ? 56u - pending : 120u - pending;
    memset(pad, 0, pad_len);
    pad[0] = 0x80u;
    sha256_update_bytes(ctx, pad, pad_len);
    uint8_t len_be[8];
    store_be32(len_be, (uint32_t)(total_bits >> 32));
    store_be32(len_be + 4, (uint32_t)total_bits);
    sha256_update_bytes(ctx, len_be, 8u);
    for (int i = 0; i < 8; i++)
        store_be32(out + 4 * i, ctx->state[i]);
}
#endif

static value encode_hex_digest(const uint8_t digest[32])
{
    static const char hex[] = "0123456789abcdef";
    CAMLparam0();
    CAMLlocal1(out);
    out = caml_alloc_string(64);
    unsigned char *dst = Bytes_val(out);
    for (int i = 0; i < 32; i++) {
        dst[2 * i] = (unsigned char)hex[(digest[i] >> 4) & 0xf];
        dst[2 * i + 1] = (unsigned char)hex[digest[i] & 0xf];
    }
    CAMLreturn(out);
}

static value sha_error(const char *message)
{
    CAMLparam0();
    CAMLlocal2(text, result);
    text = caml_copy_string(message);
    result = caml_alloc_small(1, 1);
    Store_field(result, 0, text);
    CAMLreturn(result);
}

static value sha256_string_prim(value input)
{
    CAMLparam1(input);
    sha256_ctx ctx;
    uint8_t digest[32];
    sha256_init(&ctx);
    sha256_update_bytes(&ctx, String_val(input), (size_t)caml_string_length(input));
    sha256_final_bytes(digest, &ctx);
    CAMLreturn(encode_hex_digest(digest));
}

static value sha256_file_prim(value path)
{
    CAMLparam1(path);
    CAMLlocal2(hex, result);
    const char *name = String_val(path);
    if (memchr(name, '\0', (size_t)caml_string_length(path)) != NULL)
        CAMLreturn(sha_error("path contains NUL"));

    int fd = open(name, O_RDONLY);
    if (fd < 0)
        CAMLreturn(sha_error(strerror(errno)));

    struct stat info;
    if (fstat(fd, &info) != 0) {
        int err = errno;
        close(fd);
        CAMLreturn(sha_error(strerror(err)));
    }
    if (S_ISDIR(info.st_mode)) {
        close(fd);
        CAMLreturn(sha_error(strerror(EISDIR)));
    }

    sha256_ctx ctx;
    sha256_init(&ctx);
    uint8_t buf[65536];
    for (;;) {
        ssize_t n = read(fd, buf, sizeof(buf));
        if (n > 0) {
            sha256_update_bytes(&ctx, buf, (size_t)n);
        } else if (n == 0) {
            break;
        } else if (errno == EINTR) {
            continue;
        } else {
            int err = errno;
            close(fd);
            CAMLreturn(sha_error(strerror(err)));
        }
    }
    close(fd);

    uint8_t digest[32];
    sha256_final_bytes(digest, &ctx);
    hex = encode_hex_digest(digest);
    result = caml_alloc_small(1, 0);
    Store_field(result, 0, hex);
    CAMLreturn(result);
}

#ifdef OCAMLCC_CAML_ALLOC
static value arc_sha256_string(const value *args)
{
    return sha256_string_prim(args[0]);
}

static value arc_sha256_file(const value *args)
{
    return sha256_file_prim(args[0]);
}
#endif

CAMLprim value ocamlcc_sha256_string(value input)
{
#ifdef OCAMLCC_CAML_ALLOC
    return ocamlcc_caml_call(arc_sha256_string, (const value[]){input});
#else
    return sha256_string_prim(input);
#endif
}

CAMLprim value ocamlcc_sha256_file(value path)
{
#ifdef OCAMLCC_CAML_ALLOC
    return ocamlcc_caml_call(arc_sha256_file, (const value[]){path});
#else
    return sha256_file_prim(path);
#endif
}
