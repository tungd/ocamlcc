#define OCAMLCC_CAML_ALLOC
#include <caml/alloc.h>
#include <nghttp2/nghttp2.h>
#include <errno.h>
#include <unistd.h>
#include <stdlib.h>
#include <string.h>
#include <sys/uio.h>
#include "h2_bounds.h"

/* Each recv/send call builds an OCaml event list in its allocating scope.
 * Fibers consume it after nghttp2 returns. */
enum event_kind { HEADER, REQUEST, DATA, END, CLOSED, DRAINED };

struct headers {
    size_t count;
    nghttp2_nv fields[];
};

struct stream {
    struct stream *next;
    int32_t id;
    const uint8_t *chunk;
    value owner;
    size_t len, offset;
    int finished;
};

struct connection {
    nghttp2_session *session;
    value *events;
    struct stream *streams;
    uint8_t *out_buf;
    size_t out_cap, out_len, out_off;
    size_t headers_size;
    uint32_t max_headers;
    int fd, blocked;
};

static value string(const void *bytes, size_t len)
{
    value result = caml_alloc_string(len);
    if (len) memcpy(Bytes_val(result), bytes, len);
    return result;
}

static int emit(struct connection *c, enum event_kind kind, int32_t id,
                const void *first, size_t a, const void *second, size_t b)
{
    if (!c->events) return NGHTTP2_ERR_CALLBACK_FAILURE;
    unsigned fields = kind == HEADER ? 3 : kind == DATA ? 2 : 1;
    value item = caml_alloc_small(fields, kind);
    Field(item, 0) = Val_long(id);
    if (fields >= 2) Field(item, 1) = string(first, a);
    if (fields == 3) Field(item, 2) = string(second, b);
    value cell = caml_alloc_small(2, 0);
    Field(cell, 0) = item;
    Field(cell, 1) = Val_int(0);
    *c->events = cell;
    c->events = &Field(cell, 1);
    return 0;
}

static int on_begin(nghttp2_session *session, const nghttp2_frame *frame, void *user)
{
    (void)session;
    (void)frame;
    ((struct connection *)user)->headers_size = 0;
    return 0;
}

static int on_header(nghttp2_session *session, const nghttp2_frame *frame,
                     const uint8_t *name, size_t n, const uint8_t *val, size_t v,
                     uint8_t flags, void *user)
{
    (void)session;
    (void)flags;
    struct connection *c = user;
    size_t total = h2_header_total(c->headers_size, n, v, c->max_headers);
    if (!total) return NGHTTP2_ERR_TEMPORAL_CALLBACK_FAILURE;
    c->headers_size = total;
    return emit(c, HEADER, frame->hd.stream_id, name, n, val, v);
}

static int on_frame(nghttp2_session *session, const nghttp2_frame *frame, void *user)
{
    (void)session;
    int32_t id = frame->hd.stream_id;
    if (frame->hd.type == NGHTTP2_HEADERS && frame->headers.cat == NGHTTP2_HCAT_REQUEST) {
        int err = emit(user, REQUEST, id, NULL, 0, NULL, 0);
        if (err) return err;
    }
    if ((frame->hd.type == NGHTTP2_HEADERS || frame->hd.type == NGHTTP2_DATA) &&
        (frame->hd.flags & NGHTTP2_FLAG_END_STREAM))
        return emit(user, END, id, NULL, 0, NULL, 0);
    return 0;
}

static int on_data(nghttp2_session *session, uint8_t flags, int32_t id,
                   const uint8_t *data, size_t len, void *user)
{
    (void)flags;
    /* Each stream gets its own receive window. A stalled body must not
     * withhold the connection's credit from unrelated streams. */
    if (nghttp2_session_consume_connection(session, len) != 0)
        return NGHTTP2_ERR_CALLBACK_FAILURE;
    return emit(user, DATA, id, data, len, NULL, 0);
}

static void clear_chunk(struct stream *stream)
{
    arc_release_val(stream->owner);
    stream->owner = Val_unit;
    stream->chunk = NULL;
    stream->offset = stream->len = 0;
}

/* A submitted request may not yet have an nghttp2 stream object. */
static struct stream **find(struct connection *c, int32_t id)
{
    struct stream **link = &c->streams;
    while (*link && (*link)->id != id) link = &(*link)->next;
    return link;
}

static int on_close(nghttp2_session *session, int32_t id, uint32_t code, void *user)
{
    (void)session;
    (void)code;
    struct stream **link = find(user, id);
    if (*link) {
        struct stream *stream = *link;
        *link = stream->next;
        clear_chunk(stream);
        free(stream);
    }
    return emit(user, CLOSED, id, NULL, 0, NULL, 0);
}

static int queue_pending(struct connection *c, const uint8_t *a, size_t alen,
                         const uint8_t *b, size_t blen)
{
    size_t need = alen + blen;
    if (need == 0) return 0;
    /* send_data flushes the previous tail before calling writev. */
    if (need > c->out_cap) {
        uint8_t *next = realloc(c->out_buf, need);
        if (!next) return NGHTTP2_ERR_CALLBACK_FAILURE;
        c->out_buf = next;
        c->out_cap = need;
    }
    if (alen) memcpy(c->out_buf, a, alen);
    if (blen) memcpy(c->out_buf + alen, b, blen);
    c->out_len = need;
    return 0;
}

static int flush_pending(struct connection *c)
{
    while (c->out_off < c->out_len) {
        ssize_t n;
        do n = write(c->fd, c->out_buf + c->out_off, c->out_len - c->out_off);
        while (n < 0 && errno == EINTR);
        if (n > 0) {
            c->out_off += (size_t)n;
        } else if (n < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) {
            c->blocked = 1;
            return NGHTTP2_ERR_WOULDBLOCK;
        } else {
            return NGHTTP2_ERR_CALLBACK_FAILURE;
        }
    }
    c->out_off = c->out_len = 0;
    return 0;
}

static ssize_t read_data(nghttp2_session *session, int32_t id, uint8_t *buf,
                              size_t size, uint32_t *flags,
                              nghttp2_data_source *source, void *user)
{
    (void)session;
    struct connection *c = user;
    struct stream *stream = source->ptr;
    if (!stream->chunk && !stream->finished) return NGHTTP2_ERR_DEFERRED;
    size = h2_read_size(stream->offset, stream->len, size);
    if (size == SIZE_MAX) return NGHTTP2_ERR_CALLBACK_FAILURE;
    if (size == stream->len - stream->offset && stream->finished) {
        *flags |= NGHTTP2_DATA_FLAG_EOF;
        if (stream->finished == 2) *flags |= NGHTTP2_DATA_FLAG_NO_END_STREAM;
    }
    if (size && c->fd >= 0) {
        *flags |= NGHTTP2_DATA_FLAG_NO_COPY;
    } else if (size) {
        memcpy(buf, stream->chunk + stream->offset, size);
        stream->offset += size;
        if (stream->offset == stream->len) {
            clear_chunk(stream);
            if (emit(c, DRAINED, id, NULL, 0, NULL, 0))
                return NGHTTP2_ERR_CALLBACK_FAILURE;
        }
    }
    return (ssize_t)size;
}

static int send_data(nghttp2_session *session, nghttp2_frame *frame,
                     const uint8_t *framehd, size_t length,
                     nghttp2_data_source *source, void *user)
{
    (void)session;
    struct connection *c = user;
    if (frame->data.padlen) return NGHTTP2_ERR_CALLBACK_FAILURE;
    int err = flush_pending(c);
    if (err) return err;
    struct stream *stream = source->ptr;
    if (!h2_frame_fits(stream->offset, stream->len, length) || (length && !stream->chunk))
        return NGHTTP2_ERR_CALLBACK_FAILURE;
    const uint8_t *payload = length ? stream->chunk + stream->offset : NULL;
    struct iovec iov[2] = {
        { .iov_base = (void *)framehd, .iov_len = H2_HEADER_SIZE },
        { .iov_base = (void *)payload, .iov_len = length },
    };
    ssize_t n;
    do n = writev(c->fd, iov, length ? 2 : 1); while (n < 0 && errno == EINTR);
    if (n < 0) {
        if (errno == EAGAIN || errno == EWOULDBLOCK) {
            c->blocked = 1;
            return NGHTTP2_ERR_WOULDBLOCK;
        }
        return NGHTTP2_ERR_CALLBACK_FAILURE;
    }
    size_t written = (size_t)n;
    size_t total = H2_HEADER_SIZE + length;
    if (written > total) return NGHTTP2_ERR_CALLBACK_FAILURE;
    if (written < total) {
        size_t hd_len = h2_header_left(written);
        size_t data_skip = h2_data_skip(written);
        const uint8_t *hd_rem = framehd + (H2_HEADER_SIZE - hd_len);
        const uint8_t *data_rem = payload ? payload + data_skip : NULL;
        if (queue_pending(c, hd_rem, hd_len, data_rem, length - data_skip) != 0)
            return NGHTTP2_ERR_CALLBACK_FAILURE;
    }
    stream->offset += length;
    if (stream->offset == stream->len && stream->chunk) {
        clear_chunk(stream);
        if (emit(c, DRAINED, frame->hd.stream_id, NULL, 0, NULL, 0) != 0)
            return NGHTTP2_ERR_CALLBACK_FAILURE;
    }
    return 0;
}

static ssize_t write_socket(nghttp2_session *session, const uint8_t *bytes,
                                  size_t length, int flags, void *user)
{
    (void)session;
    (void)flags;
    struct connection *c = user;
    int err = flush_pending(c);
    if (err) return err;
    if (length == 0) return 0;
    ssize_t result;
    do result = write(c->fd, bytes, length); while (result < 0 && errno == EINTR);
    if (result > 0) return result;
    if (result < 0 && (errno == EAGAIN || errno == EWOULDBLOCK)) {
        c->blocked = 1;
        return NGHTTP2_ERR_WOULDBLOCK;
    }
    return NGHTTP2_ERR_CALLBACK_FAILURE;
}

static void destroy(struct connection *c)
{
    if (!c) return;
    if (c->session) nghttp2_session_del(c->session);
    while (c->streams) {
        struct stream *stream = c->streams;
        c->streams = stream->next;
        clear_chunk(stream);
        free(stream);
    }
    free(c->out_buf);
    free(c);
}

static value create(const value *args)
{
    struct connection *c = calloc(1, sizeof *c);
    nghttp2_session_callbacks *callbacks = NULL;
    nghttp2_option *options = NULL;
    value limits = args[4];
    nghttp2_settings_entry settings[] = {
        { NGHTTP2_SETTINGS_MAX_CONCURRENT_STREAMS, Int_val(Field(limits, 0)) },
        { NGHTTP2_SETTINGS_MAX_HEADER_LIST_SIZE, Int_val(args[2]) },
        { NGHTTP2_SETTINGS_MAX_FRAME_SIZE, Int_val(args[3]) },
        { NGHTTP2_SETTINGS_INITIAL_WINDOW_SIZE, Int_val(Field(limits, 1)) },
    };
    if (!c || nghttp2_session_callbacks_new(&callbacks) ||
        nghttp2_option_new(&options))
        goto fail;
    c->fd = Int_val(args[1]);
    c->max_headers = Int_val(args[2]);
    if (c->fd >= 0) {
        nghttp2_session_callbacks_set_send_callback(callbacks, write_socket);
        nghttp2_session_callbacks_set_send_data_callback(callbacks, send_data);
    }
    nghttp2_session_callbacks_set_on_begin_headers_callback(callbacks, on_begin);
    nghttp2_session_callbacks_set_on_header_callback(callbacks, on_header);
    nghttp2_session_callbacks_set_on_frame_recv_callback(callbacks, on_frame);
    nghttp2_session_callbacks_set_on_data_chunk_recv_callback(callbacks, on_data);
    nghttp2_session_callbacks_set_on_stream_close_callback(callbacks, on_close);
    nghttp2_option_set_no_auto_window_update(options, 1);
    if ((Bool_val(args[0]) ? nghttp2_session_client_new2 : nghttp2_session_server_new2)
            (&c->session, callbacks, c, options) ||
        nghttp2_submit_settings(c->session, NGHTTP2_FLAG_NONE, settings,
                                sizeof settings / sizeof *settings) ||
        nghttp2_session_set_local_window_size(c->session, NGHTTP2_FLAG_NONE, 0,
                                              Int_val(Field(limits, 2))))
        goto fail;
    nghttp2_session_callbacks_del(callbacks);
    nghttp2_option_del(options);
    return caml_copy_nativeint((intptr_t)c);

fail:
    nghttp2_session_callbacks_del(callbacks);
    nghttp2_option_del(options);
    destroy(c);
    return caml_copy_nativeint(0);
}

static struct connection *connection(value handle)
{
    return (struct connection *)(intptr_t)Nativeint_val(handle);
}

value arc_h2_create(value client, value fd, value max_headers, value frame, value limits)
{
    value args[] = {client, fd, max_headers, frame, limits};
    return ocamlcc_caml_call(create, args);
}

value arc_h2_destroy(value handle)
{
    destroy(connection(handle));
    return Val_unit;
}

static value step(const value *args)
{
    struct connection *c = connection(args[0]);
    value events = Val_int(0);
    c->events = &events;
    ssize_t result;
    const uint8_t *output = NULL;
    if (Is_block(args[1])) {
        result = nghttp2_session_mem_recv(c->session, Bytes_val(Field(args[1], 0)), Long_val(args[2]));
    } else if (c->fd < 0) {
        result = nghttp2_session_mem_send(c->session, &output);
    } else {
        c->blocked = 0;
        int err = flush_pending(c);
        if (err == NGHTTP2_ERR_WOULDBLOCK) {
            result = 1;
        } else if (err != 0) {
            result = err;
        } else {
            result = nghttp2_session_send(c->session);
            if (result >= 0) {
                if (c->out_off < c->out_len) c->blocked = 1;
                result = c->blocked;
            }
        }
    }
    c->events = NULL;
    value reply = caml_alloc_small(3, 0);
    Field(reply, 0) = Val_long(result);
    Field(reply, 1) = string(output, output && result > 0 ? result : 0);
    Field(reply, 2) = events;
    return reply;
}

value arc_h2_step(value handle, value buffer, value len)
{
    value args[] = { handle, buffer, len };
    return ocamlcc_caml_call(step, args);
}

value arc_h2_consume(value handle, value id, value len)
{
    return Val_int(nghttp2_session_consume_stream(connection(handle)->session,
                                                  Int_val(id), Long_val(len)));
}

static struct headers *make_headers(value list)
{
    size_t count = 0;
    for (value entry = list; Is_block(entry); entry = Field(entry, 1)) count++;
    struct headers *headers = malloc(sizeof *headers + count * sizeof(nghttp2_nv));
    if (!headers) return NULL;
    headers->count = count;
    for (size_t i = 0; i < count; i++, list = Field(list, 1)) {
        value pair = Field(list, 0);
        value name = Field(pair, 0);
        value val = Field(pair, 1);
        headers->fields[i] = (nghttp2_nv){
            .name = Bytes_val(name), .value = Bytes_val(val),
            .namelen = caml_string_length(name), .valuelen = caml_string_length(val)
        };
    }
    return headers;
}

value arc_h2_submit(value handle, value id, value fields, value body)
{
    struct connection *c = connection(handle);
    int32_t n = Int_val(id);
    if (n && *find(c, n)) return Val_int(NGHTTP2_ERR_INVALID_STATE);
    struct headers *headers = make_headers(fields);
    if (!headers) return Val_int(NGHTTP2_ERR_NOMEM);
    struct stream *stream = NULL;
    nghttp2_data_provider provider = { .read_callback = read_data };
    if (Bool_val(body)) {
        stream = calloc(1, sizeof *stream);
        if (!stream) { free(headers); return Val_int(NGHTTP2_ERR_NOMEM); }
        stream->owner = Val_unit;
        provider.source.ptr = stream;
    }
    int result = n ?
        nghttp2_submit_response(c->session, n, headers->fields, headers->count, stream ? &provider : NULL) :
        nghttp2_submit_request(c->session, NULL, headers->fields, headers->count, &provider, NULL);
    free(headers);
    if (result < 0) free(stream);
    else if (stream) {
        stream->id = n ? n : result;
        stream->next = c->streams;
        c->streams = stream;
    }
    return Val_int(result);
}

static int resume_data(nghttp2_session *session, int32_t id)
{
    int err = nghttp2_session_resume_data(session, id);
    /* DATA may already be queued, or blocked on the peer's window. */
    return err == NGHTTP2_ERR_INVALID_ARGUMENT ? 0 : err;
}

static value queue_chunk(value handle, value id, value owner, const uint8_t *bytes, value size)
{
    struct connection *c = connection(handle);
    struct stream *stream = *find(c, Int_val(id));
    if (!stream || stream->chunk || stream->finished) return Val_int(NGHTTP2_ERR_INVALID_STATE);
    arc_retain_val(owner);
    stream->owner = owner;
    stream->chunk = bytes;
    stream->len = Long_val(size);
    int err = resume_data(c->session, Int_val(id));
    if (err) clear_chunk(stream);
    return Val_int(err);
}

value arc_h2_chunk(value handle, value id, value bytes, value offset, value size)
{
    return queue_chunk(handle, id, bytes, Bytes_val(bytes) + Long_val(offset), size);
}

value arc_h2_borrow(value handle, value id, value address, value size)
{
    return queue_chunk(handle, id, Val_unit, (const uint8_t *)(uintptr_t)Nativeint_val(address), size);
}

value arc_h2_finish(value handle, value id)
{
    struct connection *c = connection(handle);
    struct stream *stream = *find(c, Int_val(id));
    if (!stream || stream->finished) return Val_int(NGHTTP2_ERR_INVALID_STATE);
    stream->finished = 1;
    return Val_int(resume_data(c->session, Int_val(id)));
}

value arc_h2_trailers(value handle, value id, value fields)
{
    struct connection *c = connection(handle);
    struct stream *stream = *find(c, Int_val(id));
    if (!stream || stream->chunk || stream->finished) return Val_int(NGHTTP2_ERR_INVALID_STATE);
    struct headers *headers = make_headers(fields);
    if (!headers) return Val_int(NGHTTP2_ERR_NOMEM);
    int err = nghttp2_submit_trailer(c->session, Int_val(id), headers->fields, headers->count);
    free(headers);
    if (err) return Val_int(err);
    stream->finished = 2;
    return Val_int(resume_data(c->session, Int_val(id)));
}

value arc_h2_reset(value handle, value id, value internal)
{
    return Val_int(nghttp2_submit_rst_stream(connection(handle)->session, 0, Int_val(id),
                    Bool_val(internal) ? NGHTTP2_INTERNAL_ERROR : NGHTTP2_CANCEL));
}

value arc_h2_goaway(value handle)
{
    nghttp2_session *s = connection(handle)->session;
    return Val_int(nghttp2_submit_goaway(s, 0, nghttp2_session_get_last_proc_stream_id(s),
                                         NGHTTP2_NO_ERROR, NULL, 0));
}
