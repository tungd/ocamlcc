/* LSQUIC calls run synchronously in the
   scheduler's network fiber. Readers and writers pull under flow control. */
#include <arpa/inet.h>
#include <netinet/in.h>
#include <errno.h>
#include <fcntl.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>
#include <openssl/pem.h>
#include <openssl/ssl.h>
#include <lsxpack_header.h>
#include <lsquic.h>

enum { max_fields = 96, max_headers = 32768 };
struct fields {
    int count;
    size_t used;
    struct lsxpack_header headers[max_fields];
    char buf[max_headers];
};

static void *headers_new(void *ctx, lsquic_stream_t *s, int push)
{
    return calloc(1, sizeof(struct fields));
}

static struct lsxpack_header *prepare(void *obj, struct lsxpack_header *old, size_t size)
{
    struct fields *f = obj;
    if (old || f->count >= max_fields || size > sizeof(f->buf) - f->used) return NULL;
    struct lsxpack_header *h = &f->headers[f->count];
    lsxpack_header_prepare_decode(h, f->buf, f->used, sizeof(f->buf) - f->used);
    return h;
}

static int add_field(void *obj, struct lsxpack_header *h)
{
    struct fields *f = obj;
    if (h) {
        size_t len = lsxpack_header_get_dec_size(h);
        if (len > sizeof(f->buf) - f->used) return 1;
        f->used += len;
        ++f->count;
    }
    return 0;
}

static const struct lsquic_hset_if fields_if = {
    .hsi_create_header_set = headers_new, .hsi_prepare_decode = prepare,
    .hsi_process_header = add_field, .hsi_discard_header_set = free,
};

struct server {
    lsquic_engine_t *engine;
    struct sockaddr_storage local;
    socklen_t addrlen;
    int wildcard6;
    unsigned char packet[65535];
    SSL_CTX *tls;
    char pem[2048];
    struct stream *streams;
    int fd;
    long serial;
};

struct stream {
    struct stream *next;
    lsquic_stream_t *raw;
    long id;
    int readable, writable, opened, reset, authenticated;
    unsigned char ping[12];
    size_t ping_len;
};

static lsquic_conn_ctx_t *connected(void *ctx, lsquic_conn_t *conn) { return ctx; }
static void disconnected(lsquic_conn_t *conn) {}

static lsquic_stream_ctx_t *opened(void *ctx, lsquic_stream_t *raw)
{
    struct server *s = ctx;
    struct stream *r = calloc(1, sizeof(*r));
    if (!r) { lsquic_stream_close(raw); return NULL; }
    r->id = ++s->serial;
    r->raw = raw;
    r->next = s->streams;
    s->streams = r;
    lsquic_stream_wantread(raw, 1);
    return (lsquic_stream_ctx_t *)r;
}

static void readable(lsquic_stream_t *raw, lsquic_stream_ctx_t *ctx)
{
    lsquic_stream_wantread(raw, 0);
    if (ctx) ((struct stream *)ctx)->readable = 1;
}

static void writable(lsquic_stream_t *raw, lsquic_stream_ctx_t *ctx)
{
    lsquic_stream_wantwrite(raw, 0);
    if (ctx) ((struct stream *)ctx)->writable = 1;
}

static void closed(lsquic_stream_t *raw, lsquic_stream_ctx_t *ctx)
{
    if (ctx) ((struct stream *)ctx)->raw = NULL;
}

static void reset(lsquic_stream_t *raw, lsquic_stream_ctx_t *ctx, int how)
{
    if (ctx) ((struct stream *)ctx)->reset = 1;
}

static struct stream *session(lsquic_conn_t *conn, uint64_t id)
{
    struct server *s = (struct server *)lsquic_conn_get_ctx(conn);
    for (struct stream *r = s ? s->streams : NULL; r; r = r->next) {
        if (r->raw && !r->reset && lsquic_stream_conn(r->raw) == conn &&
            lsquic_stream_id(r->raw) == id && lsquic_stream_is_webtransport_session(r->raw))
            return r;
    }
    return NULL;
}

/* RFC 9297 quarter-stream ID followed by a four-byte heartbeat. */
static void datagram(lsquic_conn_t *conn, const void *data, size_t size)
{
    const unsigned char *p = data;
    if (size < 5 || size > 12) return;
    size_t prefix = 1u << (p[0] >> 6);
    if (prefix + 4 != size) return;
    uint64_t id = p[0] & 63;
    for (size_t i = 1; i < prefix; ++i) id = (id << 8) | p[i];
    struct stream *r = session(conn, id * 4);
    if (!r || !r->authenticated) return;
    memcpy(r->ping, p, size);
    r->ping_len = size;
    lsquic_conn_want_datagram_write(conn, 1);
}

static ssize_t send_ping(lsquic_conn_t *conn, void *out, size_t size)
{
    struct server *s = (struct server *)lsquic_conn_get_ctx(conn);
    lsquic_conn_want_datagram_write(conn, 0);
    for (struct stream *r = s->streams; r; r = r->next) {
        if (r->raw && r->ping_len && lsquic_stream_conn(r->raw) == conn) {
            size_t n = r->ping_len;
            r->ping_len = 0;
            if (n > size) return 0;
            memcpy(out, r->ping, n);
            return (ssize_t)n;
        }
    }
    return 0;
}

static const struct lsquic_stream_if stream_if = {
    .on_new_conn = connected, .on_conn_closed = disconnected,
    .on_new_stream = opened, .on_read = readable, .on_write = writable,
    .on_close = closed, .on_reset = reset,
    .on_datagram = datagram, .on_dg_write = send_ping,
};

/* On a multi-address Mac the IPv6 source chosen for a wildcard socket
   can differ from the AAAA on which the request arrived. */
union pktinfo {
    struct cmsghdr align;
    unsigned char data[CMSG_SPACE(sizeof(struct in6_pktinfo))];
};

static int packets(void *ctx, const struct lsquic_out_spec *spec, unsigned count)
{
    struct server *s = ctx;
    for (unsigned i = 0; i < count; ++i) {
        union pktinfo control;
        struct msghdr msg = { .msg_name = (void *)spec[i].dest_sa,
            .msg_namelen = s->addrlen, .msg_iov = spec[i].iov, .msg_iovlen = spec[i].iovlen };
        if (s->wildcard6 && spec[i].local_sa) {
            const struct sockaddr_in6 *local = (const struct sockaddr_in6 *)spec[i].local_sa;
            msg.msg_control = &control;
            msg.msg_controllen = sizeof(control.data);
            struct cmsghdr *c = CMSG_FIRSTHDR(&msg);
            c->cmsg_level = IPPROTO_IPV6;
            c->cmsg_type = IPV6_PKTINFO;
            c->cmsg_len = CMSG_LEN(sizeof(struct in6_pktinfo));
            struct in6_pktinfo info = { .ipi6_addr = local->sin6_addr };
            memcpy(CMSG_DATA(c), &info, sizeof(info));
        }
        if (sendmsg(s->fd, &msg, 0) < 0) return i ? (int)i : -1;
    }
    return (int)count;
}

static int alpn(SSL *ssl, const unsigned char **out, unsigned char *len,
                const unsigned char *in, unsigned int size, void *ctx)
{
    static const unsigned char h3[] = "\x02h3";
    int rc = SSL_select_next_proto((unsigned char **)out, len, h3, 3, in, size);
    return rc == OPENSSL_NPN_NEGOTIATED ? SSL_TLSEXT_ERR_OK : SSL_TLSEXT_ERR_ALERT_FATAL;
}

static SSL_CTX *tls(void *ctx, const struct sockaddr *local)
{
    return ((struct server *)ctx)->tls;
}

static SSL_CTX *certificate(void *ctx, const struct sockaddr *local, const char *name)
{
    return tls(ctx, local);
}

/* Fiber listeners on this scheduler share LSQUIC's process-wide state. */
static unsigned listeners;

static void destroy(struct server *s)
{
    if (s->engine) lsquic_engine_destroy(s->engine);
    if (s->tls) SSL_CTX_free(s->tls);
    if (s->fd >= 0) close(s->fd);
    while (s->streams) {
        struct stream *r = s->streams;
        s->streams = r->next;
        free(r);
    }
    free(s);
    if (--listeners == 0) lsquic_global_cleanup();
}

/* Ephemeral loopback identity for clients that pin the public certificate. */
static int identity(struct server *s)
{
    EVP_PKEY_CTX *gen = EVP_PKEY_CTX_new_id(EVP_PKEY_EC, NULL);
    EVP_PKEY *key = NULL;
    X509 *leaf = X509_new();
    BIO *pem = BIO_new(BIO_s_mem());
    X509_EXTENSION *san = X509V3_EXT_nconf_nid(NULL, NULL, NID_subject_alt_name, "DNS:localhost");
    int ok = gen && leaf && pem && san && X509_add_ext(leaf, san, -1) && EVP_PKEY_keygen_init(gen) > 0 &&
        EVP_PKEY_CTX_set_ec_paramgen_curve_nid(gen, NID_X9_62_prime256v1) > 0 &&
        EVP_PKEY_keygen(gen, &key) > 0 && X509_set_version(leaf, 2) &&
        ASN1_INTEGER_set(X509_get_serialNumber(leaf), 1) &&
        X509_gmtime_adj(X509_getm_notBefore(leaf), -600) &&
        X509_gmtime_adj(X509_getm_notAfter(leaf), 10 * 365 * 86400L) &&
        X509_NAME_add_entry_by_txt(X509_get_subject_name(leaf), "CN", MBSTRING_ASC,
                                  (const unsigned char *)"localhost", -1, -1, 0) &&
        X509_set_issuer_name(leaf, X509_get_subject_name(leaf)) &&
        X509_set_pubkey(leaf, key) && X509_sign(leaf, key, EVP_sha256()) > 0 &&
        SSL_CTX_use_certificate(s->tls, leaf) && SSL_CTX_use_PrivateKey(s->tls, key) &&
        PEM_write_bio_X509(pem, leaf) && BIO_read(pem, s->pem, sizeof(s->pem)-1) > 0;
    X509_EXTENSION_free(san);
    BIO_free(pem);
    X509_free(leaf);
    EVP_PKEY_free(key);
    EVP_PKEY_CTX_free(gen);
    return ok;
}

static SSL_CTX *new_tls(void)
{
    SSL_CTX *ctx = SSL_CTX_new(TLS_method());
    if (ctx) {
        SSL_CTX_set_min_proto_version(ctx, TLS1_3_VERSION);
        SSL_CTX_set_max_proto_version(ctx, TLS1_3_VERSION);
        SSL_CTX_set_alpn_select_cb(ctx, alpn, NULL);
    }
    return ctx;
}

static int no_password(char *buffer, int size, int writing, void *user) { return 0; }

/* Validate the complete replacement before affecting new handshakes.
   Connections in flight retain a reference to their old SSL_CTX. */
static int replace_tls(struct server *s, const char *chain, const char *key)
{
    SSL_CTX *next = new_tls();
    if (!next) return 0;
    SSL_CTX_set_default_passwd_cb(next, no_password);
    if (!SSL_CTX_use_certificate_chain_file(next, chain) ||
        !SSL_CTX_use_PrivateKey_file(next, key, SSL_FILETYPE_PEM) ||
        !SSL_CTX_check_private_key(next)) {
        SSL_CTX_free(next);
        return 0;
    }
    SSL_CTX_free(s->tls);
    s->tls = next;
    return 1;
}

static int bind_udp(struct server *s, const char *addr, int port)
{
    struct sockaddr_in6 *v6 = (struct sockaddr_in6 *)&s->local;
    struct sockaddr_in *v4 = (struct sockaddr_in *)&s->local;
    if (inet_pton(AF_INET6, addr, &v6->sin6_addr) == 1) {
        v6->sin6_family = AF_INET6;
        v6->sin6_port = htons(port);
        v6->sin6_len = s->addrlen = sizeof(*v6);
        s->wildcard6 = IN6_IS_ADDR_UNSPECIFIED(&v6->sin6_addr);
    } else if (inet_pton(AF_INET, addr, &v4->sin_addr) == 1) {
        v4->sin_family = AF_INET;
        v4->sin_port = htons(port);
        v4->sin_len = s->addrlen = sizeof(*v4);
    } else return -1;
    s->fd = socket(s->local.ss_family, SOCK_DGRAM, 0);
    if (s->fd < 0 || fcntl(s->fd, F_SETFD, FD_CLOEXEC) || fcntl(s->fd, F_SETFL, O_NONBLOCK)) return -1;
    int one = 1, size = 1 << 20;
    if (s->local.ss_family == AF_INET6 &&
        setsockopt(s->fd, IPPROTO_IPV6, IPV6_V6ONLY, &one, sizeof(one))) return -1;
    if (s->wildcard6 &&
        setsockopt(s->fd, IPPROTO_IPV6, IPV6_RECVPKTINFO, &one, sizeof(one))) return -1;
    setsockopt(s->fd, SOL_SOCKET, SO_RCVBUF, &size, sizeof(size));
    setsockopt(s->fd, SOL_SOCKET, SO_SNDBUF, &size, sizeof(size));
    if (bind(s->fd, (struct sockaddr *)&s->local, s->addrlen)) return -1;
    return getsockname(s->fd, (struct sockaddr *)&s->local, &s->addrlen);
}

static struct server *start(const char *addr, int port)
{
    unsigned flags = LSENG_SERVER | LSENG_HTTP;
    struct server *s = calloc(1, sizeof(*s));
    if (!s) return NULL;
    if (!listeners && lsquic_global_init(LSQUIC_GLOBAL_SERVER)) { free(s); return NULL; }
    ++listeners;
    s->fd = -1;
    if (bind_udp(s, addr, port)) goto fail;
    if (!port) {
        s->tls = new_tls();
        if (!s->tls || !identity(s)) goto fail;
    }

    struct lsquic_engine_settings settings;
    lsquic_engine_init_settings(&settings, flags);
    settings.es_versions = 1 << LSQVER_I001;
    settings.es_init_max_data = 4 << 20;
    settings.es_init_max_stream_data_bidi_remote = 1 << 20;
    settings.es_init_max_streams_bidi = 128;
    settings.es_max_header_list_size = max_headers;
    settings.es_webtransport_server = settings.es_datagrams = 1;
    struct lsquic_engine_api api = { .ea_settings = &settings, .ea_stream_if = &stream_if,
        .ea_stream_if_ctx = s, .ea_hsi_if = &fields_if, .ea_packets_out = packets, .ea_packets_out_ctx = s,
        .ea_cert_lu_ctx = s, .ea_lookup_cert = certificate, .ea_get_ssl_ctx = tls };
    s->engine = lsquic_engine_new(flags, &api);
    if (s->engine) return s;
fail:
    destroy(s);
    return NULL;
}

static int process(struct server *s)
{
    for (unsigned i = 0; i < 64; ++i) {
        struct sockaddr_storage peer, local = s->local;
        union pktinfo control;
        struct iovec vec = {s->packet, sizeof(s->packet)};
        struct msghdr msg = { .msg_name = &peer, .msg_namelen = sizeof(peer),
            .msg_iov = &vec, .msg_iovlen = 1 };
        if (s->wildcard6) {
            msg.msg_control = &control;
            msg.msg_controllen = sizeof(control.data);
        }
        ssize_t n = recvmsg(s->fd, &msg, 0);
        if (n < 0) break;
        if (s->wildcard6) {
            struct cmsghdr *c = CMSG_FIRSTHDR(&msg);
            if (!c || c->cmsg_level != IPPROTO_IPV6 || c->cmsg_type != IPV6_PKTINFO ||
                c->cmsg_len < CMSG_LEN(sizeof(struct in6_pktinfo))) continue;
            struct in6_pktinfo info;
            memcpy(&info, CMSG_DATA(c), sizeof(info));
            ((struct sockaddr_in6 *)&local)->sin6_addr = info.ipi6_addr;
        }
        lsquic_engine_packet_in(s->engine, s->packet, n, (struct sockaddr *)&local,
                               (struct sockaddr *)&peer, s, 0);
    }
    if (lsquic_engine_has_unsent_packets(s->engine)) lsquic_engine_send_unsent_packets(s->engine);
    lsquic_engine_process_conns(s->engine);
    int us;
    if (lsquic_engine_has_unsent_packets(s->engine)) return 1;
    if (!lsquic_engine_earliest_adv_tick(s->engine, &us) || us > 200000) return 200;
    return us < 1 ? 0 : (us + 999) / 1000;
}
