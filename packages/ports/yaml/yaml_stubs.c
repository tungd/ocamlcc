/*
 * Native ARC port of yaml.3.2.0's FFI layer (upstream drives the vendored
 * libyaml through ctypes views allocated on the OCaml side).  This port
 * keeps the libyaml structs opaque in C wrappers and exposes small
 * accessor/constructor stubs; the Stream layer calls these instead of
 * ctypes.
 *
 * Wrappers:
 *   parser  = { yaml_parser_t parser; yaml_event_t event; char *input; }
 *   emitter = { yaml_emitter_t emitter; yaml_event_t event; char *buf;
 *               size_t cap; }
 * both boxed as ARC_CUSTOM_FOREIGN single-word blocks.
 *
 * Events live inside the wrapper; the parse stub deletes the previous
 * event before parsing the next (upstream leaked them), and the emitter
 * stubs write the constructed event into the wrapper's slot. */
#include "arc.h"

#include <stdlib.h>
#include <string.h>

#include "yaml.h"

typedef int64_t value;
typedef uint64_t uintnat;
typedef int64_t intnat;

extern const void *ocamlcc_global_Failure;

static value integer(int64_t n) { return (value)(((uint64_t)n << 1) | 1); }
static int number(value v) { return (int)(v >> 1); }
#define Val_int(v) integer(v)
#define Val_none integer(0)
#define Val_unit integer(0)

static value caml_copy_string(const char *s, size_t len)
{
    char *p = (char *)(uintptr_t)arc_alloc_bytes(len);
    if (len) memcpy(p, s, len);
    return (value)(uintptr_t)p;
}

static value some_string(const char *s)
{
    if (s == NULL)
        return Val_none;
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 1u, 8u);
    blk[0] = caml_copy_string(s, strlen(s));
    return (value)(uintptr_t)blk;
}

static value some_int(int v)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 1u, 8u);
    blk[0] = Val_int(v);
    return (value)(uintptr_t)blk;
}

static value field(value v, intnat i)
{
    return ((const value *)(uintptr_t)v)[i];
}

static size_t ocaml_string_len(value v)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
    return (size_t)hdr->reserved;
}

static const char *opt_string(value v)
{
    return number(v) == 0 ? NULL : (const char *)(uintptr_t)field(v, 0);
}

static void stub_failwith(const char *msg)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 2u, 16u);
    blk[0] = (int64_t)(uintptr_t)ocamlcc_global_Failure;
    blk[1] = (int64_t)(uintptr_t)caml_copy_string(msg, strlen(msg));
    ocamlcc_set_exn((int64_t)(uintptr_t)blk);
}

typedef struct {
    yaml_parser_t parser;
    yaml_event_t event;
    char *input;
    int event_valid;
} yaml_parser_wrap;

typedef struct {
    yaml_emitter_t emitter;
    yaml_event_t event;
    char *buf;
    size_t cap;
    size_t written;
    int event_valid;
} yaml_emitter_wrap;

static value box(void *p)
{
    return (value)(uintptr_t)ocamlcc_alloc_custom(ARC_CUSTOM_FOREIGN,
                                                  (uint64_t)(uintptr_t)p);
}

static yaml_parser_wrap *parser_unbox(value v)
{
    return (yaml_parser_wrap *)(uintptr_t)field(v, 0);
}

static yaml_emitter_wrap *emitter_unbox(value v)
{
    return (yaml_emitter_wrap *)(uintptr_t)field(v, 0);
}

/* ---- parser ---- */

value oyaml_parser_make(value unit)
{
    (void)unit;
    yaml_parser_wrap *w = calloc(1, sizeof *w);
    if (w == NULL)
        stub_failwith("Yaml: out of memory");
    return box(w);
}

value oyaml_parser_init(value v_parser)
{
    yaml_parser_wrap *w = parser_unbox(v_parser);
    return Val_int(yaml_parser_initialize(&w->parser));
}

value oyaml_parser_set_input(value v_parser, value v_input)
{
    yaml_parser_wrap *w = parser_unbox(v_parser);
    const char *input = (const char *)(uintptr_t)v_input;
    size_t len = ocaml_string_len(v_input);
    free(w->input);
    w->input = malloc(len);
    if (w->input == NULL)
        stub_failwith("Yaml: out of memory");
    memcpy(w->input, input, len);
    yaml_parser_set_input_string(&w->parser, (const unsigned char *)w->input,
                                 len);
    return Val_unit;
}

value oyaml_parser_parse(value v_parser)
{
    yaml_parser_wrap *w = parser_unbox(v_parser);
    int ok = yaml_parser_parse(&w->parser, &w->event);
    w->event_valid = 1;
    return Val_int(ok);
}

value oyaml_parser_free(value v_parser)
{
    yaml_parser_wrap *w = parser_unbox(v_parser);
    if (w->event_valid)
        yaml_event_delete(&w->event);
    yaml_parser_delete(&w->parser);
    free(w->input);
    free(w);
    return Val_unit;
}

/* problem accessors (error path) */

value oyaml_parser_problem(value v_parser)
{
    yaml_parser_wrap *w = parser_unbox(v_parser);
    return some_string(w->parser.problem);
}

value oyaml_parser_problem_value(value v_parser)
{
    yaml_parser_wrap *w = parser_unbox(v_parser);
    return Val_int(w->parser.problem_value);
}

value oyaml_parser_problem_offset(value v_parser)
{
    yaml_parser_wrap *w = parser_unbox(v_parser);
    return Val_int((int)w->parser.problem_offset);
}

/* ---- event accessors (reader path) ---- */

value oyaml_event_type(value v_parser)
{
    yaml_parser_wrap *w = parser_unbox(v_parser);
    return Val_int((int)w->event.type);
}

/* [start_index; start_line; start_column; end_index; end_line; end_column] */
value oyaml_event_marks(value v_parser)
{
    yaml_parser_wrap *w = parser_unbox(v_parser);
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 6u, 48u);
    blk[0] = Val_int((int)w->event.start_mark.index);
    blk[1] = Val_int((int)w->event.start_mark.line);
    blk[2] = Val_int((int)w->event.start_mark.column);
    blk[3] = Val_int((int)w->event.end_mark.index);
    blk[4] = Val_int((int)w->event.end_mark.line);
    blk[5] = Val_int((int)w->event.end_mark.column);
    return (value)(uintptr_t)blk;
}

value oyaml_event_encoding(value v_parser)
{
    yaml_parser_wrap *w = parser_unbox(v_parser);
    return Val_int((int)w->event.data.stream_start.encoding);
}

value oyaml_event_version(value v_parser)
{
    yaml_parser_wrap *w = parser_unbox(v_parser);
    yaml_version_directive_t *ver = w->event.data.document_start.version_directive;
    if (ver == NULL)
        return Val_none;
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 2u, 16u);
    blk[0] = Val_int((int)ver->major);
    blk[1] = Val_int((int)ver->minor);
    return (value)(uintptr_t)blk;
}

static yaml_event_t *ev(value v_parser) { return &parser_unbox(v_parser)->event; }

value oyaml_event_scalar_anchor(value v_parser)
{
    return some_string((const char *)ev(v_parser)->data.scalar.anchor);
}

value oyaml_event_scalar_tag(value v_parser)
{
    return some_string((const char *)ev(v_parser)->data.scalar.tag);
}

value oyaml_event_scalar_value(value v_parser)
{
    return caml_copy_string((const char *)ev(v_parser)->data.scalar.value,
                            (size_t)ev(v_parser)->data.scalar.length);
}

value oyaml_event_scalar_plain_implicit(value v_parser)
{
    return Val_int(ev(v_parser)->data.scalar.plain_implicit);
}

value oyaml_event_scalar_quoted_implicit(value v_parser)
{
    return Val_int(ev(v_parser)->data.scalar.quoted_implicit);
}

value oyaml_event_scalar_style(value v_parser)
{
    return Val_int((int)ev(v_parser)->data.scalar.style);
}

value oyaml_event_mapping_anchor(value v_parser)
{
    return some_string((const char *)ev(v_parser)->data.mapping_start.anchor);
}

value oyaml_event_mapping_tag(value v_parser)
{
    return some_string((const char *)ev(v_parser)->data.mapping_start.tag);
}

value oyaml_event_mapping_implicit(value v_parser)
{
    return Val_int(ev(v_parser)->data.mapping_start.implicit);
}

value oyaml_event_mapping_style(value v_parser)
{
    return Val_int((int)ev(v_parser)->data.mapping_start.style);
}

value oyaml_event_sequence_anchor(value v_parser)
{
    return some_string((const char *)ev(v_parser)->data.sequence_start.anchor);
}

value oyaml_event_sequence_tag(value v_parser)
{
    return some_string((const char *)ev(v_parser)->data.sequence_start.tag);
}

value oyaml_event_sequence_implicit(value v_parser)
{
    return Val_int(ev(v_parser)->data.sequence_start.implicit);
}

value oyaml_event_sequence_style(value v_parser)
{
    return Val_int((int)ev(v_parser)->data.sequence_start.style);
}

value oyaml_event_document_implicit(value v_parser)
{
    return Val_int(ev(v_parser)->data.document_end.implicit);
}

value oyaml_event_alias_anchor(value v_parser)
{
    return some_string((const char *)ev(v_parser)->data.alias.anchor);
}

/* ---- emitter ---- */

value oyaml_emitter_make(value unit)
{
    (void)unit;
    yaml_emitter_wrap *w = calloc(1, sizeof *w);
    if (w == NULL)
        stub_failwith("Yaml: out of memory");
    w->cap = 65535u * 4u;
    w->buf = malloc(w->cap);
    if (w->buf == NULL) {
        free(w);
        stub_failwith("Yaml: out of memory");
    }
    if (!yaml_emitter_initialize(&w->emitter)) {
        free(w->buf);
        free(w);
        stub_failwith("Yaml: emitter initialisation failed");
    }
    /* void: the fixed-size buffer never fails */
    yaml_emitter_set_output_string(&w->emitter, (unsigned char *)w->buf,
                                   w->cap, &w->written);
    return box(w);
}

value oyaml_emitter_free(value v_emitter)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    if (w->event_valid)
        yaml_event_delete(&w->event);
    yaml_emitter_delete(&w->emitter);
    free(w->buf);
    free(w);
    return Val_unit;
}

value oyaml_emitter_emit(value v_emitter)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    /* The event's strings must stay alive: the emitter's state machine
       references them across emit calls.  The next constructor (or free)
       deletes the previous event. */
    return Val_int(yaml_emitter_emit(&w->emitter, &w->event));
}

value oyaml_emitter_flush(value v_emitter)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    return Val_int(yaml_emitter_flush(&w->emitter));
}

value oyaml_emitter_written(value v_emitter)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    return Val_int((int)w->written);
}

value oyaml_emitter_output(value v_emitter)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    return caml_copy_string(w->buf, w->written);
}

/* ---- event constructors (writer path) ---- */

static void opt_anchor(value v, const yaml_char_t **out)
{
    *out = (const yaml_char_t *)opt_string(v);
}

value oyaml_event_stream_start_init(value v_emitter, value v_encoding)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    int ok = yaml_stream_start_event_initialize(
        &w->event, (yaml_encoding_t)number(v_encoding));
    w->event_valid = 1;
    return Val_int(ok);
}

value oyaml_event_stream_end_init(value v_emitter)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    int ok = yaml_stream_end_event_initialize(&w->event);
    w->event_valid = 1;
    return Val_int(ok);
}

value oyaml_event_document_start_init(value v_emitter, value v_version,
                                      value v_implicit)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    yaml_version_directive_t ver, *verp = NULL;
    if (number(v_version) != 0) {
        ver.major = (int)number(field(v_version, 0));
        ver.minor = (int)number(field(v_version, 1));
        verp = &ver;
    }
    int ok = yaml_document_start_event_initialize(
        &w->event, verp, NULL, NULL, number(v_implicit) != 0);
    w->event_valid = 1;
    return Val_int(ok);
}

value oyaml_event_document_end_init(value v_emitter, value v_implicit)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    int ok = yaml_document_end_event_initialize(&w->event,
                                                number(v_implicit) != 0);
    w->event_valid = 1;
    return Val_int(ok);
}

value oyaml_event_scalar_init(value v_emitter, value v_anchor, value v_tag,
                              value v_value, value v_plain, value v_quoted,
                              value v_style)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    const yaml_char_t *anchor = NULL, *tag = NULL;
    opt_anchor(v_anchor, &anchor);
    opt_anchor(v_tag, &tag);
    const char *value = (const char *)(uintptr_t)v_value;
    size_t len = ocaml_string_len(v_value);
    int ok = yaml_scalar_event_initialize(
        &w->event, anchor, tag, (const yaml_char_t *)value, (int)len,
        number(v_plain) != 0, number(v_quoted) != 0,
        (yaml_scalar_style_t)number(v_style));
    w->event_valid = 1;
    return Val_int(ok);
}

value oyaml_event_sequence_start_init(value v_emitter, value v_anchor,
                                      value v_tag, value v_implicit,
                                      value v_style)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    const yaml_char_t *anchor = NULL, *tag = NULL;
    opt_anchor(v_anchor, &anchor);
    opt_anchor(v_tag, &tag);
    int ok = yaml_sequence_start_event_initialize(
        &w->event, anchor, tag, number(v_implicit) != 0,
        (yaml_sequence_style_t)number(v_style));
    w->event_valid = 1;
    return Val_int(ok);
}

value oyaml_event_sequence_end_init(value v_emitter)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    int ok = yaml_sequence_end_event_initialize(&w->event);
    w->event_valid = 1;
    return Val_int(ok);
}

value oyaml_event_mapping_start_init(value v_emitter, value v_anchor,
                                     value v_tag, value v_implicit,
                                     value v_style)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    const yaml_char_t *anchor = NULL, *tag = NULL;
    opt_anchor(v_anchor, &anchor);
    opt_anchor(v_tag, &tag);
    int ok = yaml_mapping_start_event_initialize(
        &w->event, anchor, tag, number(v_implicit) != 0,
        (yaml_mapping_style_t)number(v_style));
    w->event_valid = 1;
    return Val_int(ok);
}

value oyaml_event_mapping_end_init(value v_emitter)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    int ok = yaml_mapping_end_event_initialize(&w->event);
    w->event_valid = 1;
    return Val_int(ok);
}

value oyaml_event_alias_init(value v_emitter, value v_anchor)
{
    yaml_emitter_wrap *w = emitter_unbox(v_emitter);
    const yaml_char_t *anchor = NULL;
    opt_anchor(v_anchor, &anchor);
    int ok = yaml_alias_event_initialize(&w->event, anchor);
    w->event_valid = 1;
    return Val_int(ok);
}
