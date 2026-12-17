#define _DARWIN_C_SOURCE
#define __APPLE_USE_RFC_3542
/* No callbacks enter the OCaml runtime. Only step builds OCaml events.
   No OCaml or borrowed buffer is retained across a native call. */
#define OCAMLCC_CAML_ALLOC
#include <caml/alloc.h>
#include "engine.h"

#define Server(v) ((struct server *)(uintptr_t)Nativeint_val(v))

static value create(const value *args)
{
    struct server *s = start(String_val(args[0]), Int_val(args[1]));
    return caml_copy_nativeint((intnat)(uintptr_t)s);
}

static value local_cert(const value *args)
{
    return caml_copy_string(Server(args[0])->pem);
}

value arc_h3_create(value addr, value port)
{
    value args[] = {addr, port};
    return ocamlcc_caml_call(create, args);
}

value arc_h3_replace_tls(value handle, value chain, value key)
{
    return Val_bool(replace_tls(Server(handle), String_val(chain), String_val(key)));
}

value arc_h3_certificate(value handle) { return ocamlcc_caml_call(local_cert, &handle); }
value arc_h3_destroy(value handle) { destroy(Server(handle)); return Val_unit; }
value arc_h3_fd(value handle) { return Val_int(Server(handle)->fd); }
value arc_h3_port(value handle)
{
    const struct sockaddr_storage *addr = &Server(handle)->local;
    return Val_int(ntohs(addr->ss_family == AF_INET6 ?
        ((const struct sockaddr_in6 *)addr)->sin6_port : ((const struct sockaddr_in *)addr)->sin_port));
}

static value text(const char *src, size_t len)
{
    value result = caml_alloc_string(len);
    if (len) memcpy(Bytes_val(result), src, len);
    return result;
}

static value cons(value head, value tail)
{
    value cell = caml_alloc_small(2, 0);
    Field(cell, 0) = head;
    Field(cell, 1) = tail;
    return cell;
}

static value request_headers(struct fields *h)
{
    value list = Val_int(0);
    for (int i = h->count; i > 0; --i) {
        struct lsxpack_header *f = &h->headers[i-1];
        value field = caml_alloc_small(2, 0);
        Field(field, 0) = text(lsxpack_header_get_name(f), f->name_len);
        Field(field, 1) = text(lsxpack_header_get_value(f), f->val_len);
        list = cons(field, list);
    }
    free(h);
    return list;
}

enum event { REQUEST, CHANNEL, READY, CLOSED };
static value step(const value *args)
{
    struct server *s = Server(args[0]);
    int delay = process(s);
    value list = Val_int(0);
    struct stream **link = &s->streams;
    while (*link) {
        struct stream *r = *link;
        long id = r->id;
        value item;
        if (!r->raw || r->reset) {
            if (r->raw) {
                lsquic_stream_close(r->raw);
                link = &r->next;
                if (!r->opened) continue;
                r->opened = 0;
            } else {
                *link = r->next;
                int notify = r->opened;
                free(r);
                if (!notify) continue;
            }
            item = caml_alloc_small(1, CLOSED);
        } else {
            link = &r->next;
            if (!r->readable && !r->writable) continue;
            r->readable = r->writable = 0;
            if (r->opened) item = caml_alloc_small(1, READY);
            else if (lsquic_stream_is_webtransport_client_bidi_stream(r->raw)) {
                int session_id = lsquic_stream_get_webtransport_session_stream_id(r->raw);
                struct stream *parent = session(lsquic_stream_conn(r->raw), session_id);
                if (!parent) { lsquic_stream_close(r->raw); continue; }
                r->opened = 1;
                item = caml_alloc_small(2, CHANNEL);
                Field(item, 1) = Val_long(parent->id);
            } else {
                struct fields *h = lsquic_stream_get_hset(r->raw);
                if (!h) { lsquic_stream_close(r->raw); continue; }
                r->opened = 1;
                item = caml_alloc_small(2, REQUEST);
                Field(item, 1) = request_headers(h);
            }
        }
        Field(item, 0) = Val_long(id);
        list = cons(item, list);
    }
    value pair = caml_alloc_small(2, 0);
    Field(pair, 0) = Val_int(delay);
    Field(pair, 1) = list;
    return pair;
}

value arc_h3_step(value handle) { return ocamlcc_caml_call(step, &handle); }

static struct stream *find(value handle, value id)
{
    for (struct stream *r = Server(handle)->streams; r; r = r->next)
        if (r->id == Long_val(id) && r->raw && !r->reset) return r;
    return NULL;
}

value arc_h3_close(value handle, value id)
{
    struct stream *r = find(handle, id);
    if (r) lsquic_stream_close(r->raw);
    return Val_unit;
}

value arc_h3_authenticate(value handle, value id)
{
    struct stream *r = find(handle, id);
    if (r) r->authenticated = 1;
    return Val_unit;
}

value arc_h3_headers(value handle, value id, value fields, value wt)
{
    struct stream *r = find(handle, id);
    if (!r) return Val_false;
    struct fields h = {0};
    for (value p = fields; Is_block(p); p = Field(p, 1)) {
        value name = Field(Field(p, 0), 0), val = Field(Field(p, 0), 1);
        size_t n = caml_string_length(name), v = caml_string_length(val);
        if (h.count == max_fields || n + v > sizeof(h.buf) - h.used) return Val_false;
        memcpy(h.buf + h.used, String_val(name), n);
        memcpy(h.buf + h.used + n, String_val(val), v);
        lsxpack_header_set_offset2(&h.headers[h.count++], h.buf, h.used, n, h.used + n, v);
        h.used += n + v;
    }
    if (Bool_val(wt)) lsquic_stream_set_webtransport_session(r->raw);
    lsquic_http_headers_t headers = {.count = h.count, .headers = h.headers};
    return Val_bool(!lsquic_stream_send_headers(r->raw, &headers, 0) && !lsquic_stream_flush(r->raw));
}

value arc_h3_read(value handle, value id, value buffer)
{
    struct stream *r = find(handle, id);
    if (!r) return Val_int(-2);
    ssize_t n = lsquic_stream_read(r->raw, Bytes_val(buffer), caml_string_length(buffer));
    if (n < 0) {
        if (errno != EWOULDBLOCK && errno != EAGAIN) return Val_int(-2);
        lsquic_stream_wantread(r->raw, 1);
    }
    return Val_long(n);
}

value arc_h3_write(value handle, value id, value text, value address, value slice)
{
    struct stream *r = find(handle, id);
    if (!r) return Val_int(-1);
    const char *p = Nativeint_val(address) ? (const char *)(uintptr_t)Nativeint_val(address) : String_val(text);
    size_t off = Long_val(Field(slice, 0)), len = Long_val(Field(slice, 1));
    ssize_t n = lsquic_stream_write(r->raw, p + off, len);
    if (n >= 0 && (size_t)n < len) lsquic_stream_wantwrite(r->raw, 1);
    else if (n > 0 && lsquic_stream_flush(r->raw) < 0) return Val_int(-1);
    return Val_long(n);
}
