/* Native ARC port of tree-sitter's tree_sitter_stubs.c.  Same scheme as
 * the sqlite3/curl/yaml ports: handles are ARC_CUSTOM_FOREIGN boxed
 * pointers to malloc'd handle structs, CAML macros are stripped
 * (retain-on-return), and failures raise Failure/Out_of_memory through
 * the runtime's predef-exception construction.  The upstream GC
 * finalizers on parser/tree/query handles are registered from the OCaml
 * side (Gc.finalise in tree_sitter.ml); the cursor keeps its explicit
 * delete. */
#include "arc.h"

#include <stdlib.h>
#include <string.h>
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>

#include "alloc.h"
#include "api.h"

typedef int64_t value;
typedef uint64_t uintnat;
typedef int64_t intnat;

extern const void *ocamlcc_global_Failure;
extern const void *ocamlcc_global_Out_of_memory;

static value integer(int64_t n) { return (value)(((uint64_t)n << 1) | 1); }
static int number(value v) { return (int)(v >> 1); }

static value field(value v, intnat i)
{
    return ((const value *)(uintptr_t)v)[i];
}

static uintnat wosize(value v)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
    return (uintnat)(hdr->byte_size / 8);
}

static intnat caml_string_length(value v)
{
    const ArcHeader *hdr = (const ArcHeader *)(uintptr_t)v - 1;
    return (intnat)hdr->reserved;
}

static value caml_copy_string(const char *s)
{
    size_t len = s ? strlen(s) : 0;
    char *p = (char *)(uintptr_t)arc_alloc_bytes(len);
    if (len) memcpy(p, s, len);
    return (value)(uintptr_t)p;
}

static value caml_alloc_initialized_string(intnat len, const char *s)
{
    char *p = (char *)(uintptr_t)arc_alloc_bytes(len);
    if (len) memcpy(p, s, len);
    return (value)(uintptr_t)p;
}

static value caml_alloc_some(value v)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 1u, 8u);
    arc_retain_val(v);
    blk[0] = v;
    return (value)(uintptr_t)blk;
}

static value caml_alloc_tuple_tagged(intnat n, uint16_t tag)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(tag, (uint16_t)n,
                                                  (uint32_t)(n * 8));
    for (intnat i = 0; i < n; i++)
        blk[i] = integer(0);
    return (value)(uintptr_t)blk;
}

static value caml_alloc(intnat n, uint16_t tag)
{
    return caml_alloc_tuple_tagged(n, tag);
}

static value caml_alloc_tuple(intnat n)
{
    return caml_alloc_tuple_tagged(n, 0);
}

static void stub_raise(value tag, const char *msg)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 2u, 16u);
    blk[0] = (int64_t)(uintptr_t)tag;
    blk[1] = (int64_t)(uintptr_t)caml_copy_string(msg);
    ocamlcc_set_exn((int64_t)(uintptr_t)blk);
}

static void caml_raise_out_of_memory_stub(void)
{
    int64_t *blk = (int64_t *)(uintptr_t)arc_alloc(0u, 2u, 16u);
    blk[0] = (int64_t)(uintptr_t)ocamlcc_global_Out_of_memory;
    blk[1] = integer(0);
    ocamlcc_set_exn((int64_t)(uintptr_t)blk);
}

#define caml_failwith(msg)                                                    \
    stub_raise((value)(uintptr_t)ocamlcc_global_Failure, msg)
#define caml_invalid_argument(msg)                                            \
    stub_raise((value)(uintptr_t)ocamlcc_global_Invalid_argument, msg)
#define caml_raise_out_of_memory() caml_raise_out_of_memory_stub()

/* ---- value macros ---- */

#define Val_int(v) integer(v)
#define Val_long(v) integer(v)
#define Val_unit integer(0)
#define Val_true integer(1)
#define Val_false integer(0)
#define Val_bool(b) ((b) ? Val_true : Val_false)
#define Bool_val(v) (number(v) != 0)
#define Int_val(v) ((int)number(v))
#define Int64_val(v) ((int64_t)number(v))
#define Nativeint_val(v) ((intnat)(*(int64_t *)(uintptr_t)(v)))
#define Unsigned_long_val(v) ((unsigned long)number(v))
#define Field(v, i) ((value *)(uintptr_t)(v))[i]
#define Store_field(b, i, v)                                                  \
    do { arc_retain_val(v); ((int64_t *)(uintptr_t)(b))[i] = (v); } while (0)
#define String_val(v) ((const char *)(uintptr_t)(v))
#define Is_block(v) (((uintnat)(v) & 1) == 0)
#define Wosize_val(v) wosize(v)
#define Data_custom_val(v) ((void *)(uintptr_t)(v))

/* ---- handle accessors ---- */

#define Language_val(v) (*(struct ts_language_handle**)(uintptr_t)(v))
#define Parser_val(v) (*(struct ts_parser_handle**)(uintptr_t)(v))
#define Tree_val(v) (*(struct ts_tree_handle**)(uintptr_t)(v))
#define Node_val(v) (*(struct ts_node_handle**)(uintptr_t)(v))
#define Query_val(v) (*(struct ts_query_handle**)(uintptr_t)(v))
#define QueryCursor_val(v) (*(struct ts_query_cursor_handle**)(uintptr_t)(v))


/* Explicit cleanup, registered from the OCaml side via Gc.finalise. */

/* Handle types */

struct ts_language_handle {
  const TSLanguage* language;
};

struct ts_parser_handle {
  TSParser* parser;
};

struct ts_tree_handle {
  TSTree* tree;
};

struct ts_node_handle {
  TSNode node;
};

struct ts_query_handle {
  TSQuery* query;
};

struct ts_query_cursor_handle {
  TSQueryCursor* cursor;
};

#define Language_val(v) ((struct ts_language_handle*)Data_custom_val(v))
#define Parser_val(v) ((struct ts_parser_handle*)Data_custom_val(v))
#define Tree_val(v) ((struct ts_tree_handle*)Data_custom_val(v))
#define Node_val(v) ((struct ts_node_handle*)Data_custom_val(v))
#define Query_val(v) ((struct ts_query_handle*)Data_custom_val(v))
#define QueryCursor_val(v) ((struct ts_query_cursor_handle*)Data_custom_val(v))

/* Finalizers */






/* Custom operations */







/* Allocators */

static value alloc_language(const TSLanguage* language) {
  struct ts_language_handle* handle = malloc(sizeof *handle);
  if (handle == NULL) caml_raise_out_of_memory();
  handle->language = language;
  value v_ = (value)(uintptr_t)ocamlcc_alloc_custom(
      ARC_CUSTOM_FOREIGN, (uint64_t)(uintptr_t)handle);
  return v_;
}

static value alloc_parser(TSParser* parser) {
  struct ts_parser_handle* handle = malloc(sizeof *handle);
  if (handle == NULL) caml_raise_out_of_memory();
  handle->parser = parser;
  return (value)(uintptr_t)ocamlcc_alloc_custom(ARC_CUSTOM_FOREIGN,
                                                (uint64_t)(uintptr_t)handle);
}

static value alloc_tree(TSTree* tree) {
  struct ts_tree_handle* handle = malloc(sizeof *handle);
  if (handle == NULL) caml_raise_out_of_memory();
  handle->tree = tree;
  return (value)(uintptr_t)ocamlcc_alloc_custom(ARC_CUSTOM_FOREIGN,
                                                (uint64_t)(uintptr_t)handle);
}

static value alloc_node(TSNode node) {
  struct ts_node_handle* handle = malloc(sizeof *handle);
  if (handle == NULL) caml_raise_out_of_memory();
  handle->node = node;
  return (value)(uintptr_t)ocamlcc_alloc_custom(ARC_CUSTOM_FOREIGN,
                                                (uint64_t)(uintptr_t)handle);
}

static value alloc_query(TSQuery* query) {
  struct ts_query_handle* handle = malloc(sizeof *handle);
  if (handle == NULL) caml_raise_out_of_memory();
  handle->query = query;
  return (value)(uintptr_t)ocamlcc_alloc_custom(ARC_CUSTOM_FOREIGN,
                                                (uint64_t)(uintptr_t)handle);
}

static value alloc_query_cursor(TSQueryCursor* cursor) {
  struct ts_query_cursor_handle* handle = malloc(sizeof *handle);
  if (handle == NULL) caml_raise_out_of_memory();
  handle->cursor = cursor;
  return (value)(uintptr_t)ocamlcc_alloc_custom(ARC_CUSTOM_FOREIGN,
                                                (uint64_t)(uintptr_t)handle);
}

/* Helpers */

static value ocaml_ts_optional_node(TSNode node) {
  value result = 0, node_value = 0;
  if (ts_node_is_null(node)) {
    { value v_ = Val_int(0); arc_retain_val(v_); return v_; }
  }
  node_value = alloc_node(node);
  result = caml_alloc(1, 0);
  Store_field(result, 0, node_value);
  { arc_retain_val(result); return result; }
}

static value ocaml_ts_copy_point(TSPoint point) {
  value res = 0;
  res = caml_alloc_tuple(2);
  Store_field(res, 0, Val_int(point.row));
  Store_field(res, 1, Val_int(point.column));
  { arc_retain_val(res); return res; }
}

static TSPoint ocaml_ts_point_of_value(value v) {
  TSPoint point = {0, 0};
  if (Is_block(v) && Wosize_val(v) == 2) {
    point.row = (uint32_t)Int_val(Field(v, 0));
    point.column = (uint32_t)Int_val(Field(v, 1));
  }
  return point;
}

static value ocaml_ts_range_to_value(const TSRange* range) {
  value record = 0;
  record = caml_alloc(4, 0);
  Store_field(record, 0, Val_int(range->start_byte));
  Store_field(record, 1, Val_int(range->end_byte));
  Store_field(record, 2, ocaml_ts_copy_point(range->start_point));
  Store_field(record, 3, ocaml_ts_copy_point(range->end_point));
  { arc_retain_val(record); return record; }
}

/* Language */

value ocaml_ts_language_of_address(value addr) {
  const TSLanguage* language =
      (const TSLanguage*)(uintptr_t)Nativeint_val(addr);
  if (language == NULL) {
    caml_failwith("Tree_sitter.Language.of_address: null pointer");
  }
  { value v_ = alloc_language(language); arc_retain_val(v_); return v_; }
}

value ocaml_ts_language_version(value language_v) {
  const TSLanguage* language = Language_val(language_v)->language;
  { value v_ = Val_int(ts_language_version(language)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_language_name(value language_v) {
  const TSLanguage* language = Language_val(language_v)->language;
  const char* name = ts_language_name(language);
  { value v_ = caml_copy_string(name == NULL ? "" : name); arc_retain_val(v_); return v_; }
}

value ocaml_ts_language_symbol_count(value language_v) {
  const TSLanguage* language = Language_val(language_v)->language;
  { value v_ = Val_int(ts_language_symbol_count(language)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_language_symbol_name(value language_v, value symbol_v) {
  const TSLanguage* language = Language_val(language_v)->language;
  TSSymbol symbol = (TSSymbol)Int_val(symbol_v);
  const char* name = ts_language_symbol_name(language, symbol);
  { value v_ = caml_copy_string(name == NULL ? "" : name); arc_retain_val(v_); return v_; }
}

value ocaml_ts_language_field_count(value language_v) {
  const TSLanguage* language = Language_val(language_v)->language;
  { value v_ = Val_int(ts_language_field_count(language)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_language_field_name_for_id(value language_v,
                                                  value id_v) {
  value result = 0, some = 0;
  const TSLanguage* language = Language_val(language_v)->language;
  TSFieldId field_id = (TSFieldId)Int_val(id_v);
  const char* name = ts_language_field_name_for_id(language, field_id);
  value ret;
  if (name == NULL) {
    ret = Val_int(0);
  } else {
    result = caml_copy_string(name);
    some = caml_alloc(1, 0);
    Store_field(some, 0, result);
    ret = some;
  }
  { arc_retain_val(ret); return ret; }
}

value ocaml_ts_language_field_id_for_name(value language_v,
                                                  value name_v) {
  value some = 0;
  const TSLanguage* language = Language_val(language_v)->language;
  const char* name = String_val(name_v);
  uint32_t length = (uint32_t)caml_string_length(name_v);
  TSFieldId field_id = ts_language_field_id_for_name(language, name, length);
  value ret;
  if (field_id == 0) {
    ret = Val_int(0);
  } else {
    some = caml_alloc(1, 0);
    Store_field(some, 0, Val_int(field_id));
    ret = some;
  }
  { arc_retain_val(ret); return ret; }
}

value ocaml_ts_language_symbol_for_name(value language_v, value name_v,
                                                value is_named_v) {
  value some = 0;
  const TSLanguage* language = Language_val(language_v)->language;
  const char* name = String_val(name_v);
  uint32_t length = (uint32_t)caml_string_length(name_v);
  bool is_named = Bool_val(is_named_v);
  TSSymbol symbol =
      ts_language_symbol_for_name(language, name, length, is_named);
  if (symbol == 0) {
    { value v_ = Val_int(0); arc_retain_val(v_); return v_; }
  }
  some = caml_alloc(1, 0);
  Store_field(some, 0, Val_int(symbol));
  { arc_retain_val(some); return some; }
}

value ocaml_ts_language_symbol_type(value language_v, value symbol_v) {
  const TSLanguage* language = Language_val(language_v)->language;
  TSSymbol symbol = (TSSymbol)Int_val(symbol_v);
  TSSymbolType type = ts_language_symbol_type(language, symbol);
  { value v_ = Val_int((int)type); arc_retain_val(v_); return v_; }
}

/* Parser */

value ocaml_ts_parser_create_with_language(value language_v) {
  const TSLanguage* language = Language_val(language_v)->language;
  if (language == NULL) {
    caml_failwith("Tree_sitter.Parser.create: null language");
  }
  TSParser* parser = ts_parser_new();
  if (parser == NULL) {
    caml_failwith("Tree_sitter.Parser.create: ts_parser_new returned NULL");
  }
  if (!ts_parser_set_language(parser, language)) {
    ts_parser_delete(parser);
    caml_failwith("Tree_sitter.Parser.create: incompatible language version");
  }
  { value v_ = alloc_parser(parser); arc_retain_val(v_); return v_; }
}

value ocaml_ts_parser_language(value parser_v) {
  struct ts_parser_handle* parser = Parser_val(parser_v);
  if (parser->parser == NULL) {
    caml_failwith("Tree_sitter.Parser.language: parser is closed");
  }
  const TSLanguage* language = ts_parser_language(parser->parser);
  if (language == NULL) {
    caml_failwith("Tree_sitter.Parser.language: no language set");
  }
  { value v_ = alloc_language(language); arc_retain_val(v_); return v_; }
}

value ocaml_ts_parser_set_language(value parser_v, value language_v) {
  struct ts_parser_handle* parser = Parser_val(parser_v);
  const TSLanguage* language = Language_val(language_v)->language;
  if (parser->parser == NULL || language == NULL) {
    caml_failwith(
        "Tree_sitter.Parser.set_language: invalid parser or language");
  }
  if (!ts_parser_set_language(parser->parser, language)) {
    caml_failwith("Tree_sitter.Parser.set_language: incompatible version");
  }
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_ts_parser_parse_string(value parser_v, value source_v) {
  struct ts_parser_handle* parser = Parser_val(parser_v);
  if (parser->parser == NULL) {
    caml_failwith("Tree_sitter.Parser.parse_string: parser is closed");
  }
  const char* source = String_val(source_v);
  size_t length = caml_string_length(source_v);
  TSTree* tree =
      ts_parser_parse_string(parser->parser, NULL, source, (uint32_t)length);
  if (tree == NULL) {
    caml_failwith("Tree_sitter.Parser.parse_string: parse returned NULL");
  }
  { value v_ = alloc_tree(tree); arc_retain_val(v_); return v_; }
}

value ocaml_ts_parser_parse_string_old(value parser_v,
                                               value old_tree_opt,
                                               value source_v) {
  struct ts_parser_handle* parser = Parser_val(parser_v);
  if (parser->parser == NULL) {
    caml_failwith("Tree_sitter.Parser.parse_string: parser is closed");
  }
  const TSTree* old_tree = NULL;
  if (old_tree_opt != Val_int(0)) {
    struct ts_tree_handle* old_handle = Tree_val(Field(old_tree_opt, 0));
    old_tree = old_handle->tree;
  }
  const char* source = String_val(source_v);
  size_t length = caml_string_length(source_v);
  TSTree* tree = ts_parser_parse_string(parser->parser, old_tree, source,
                                        (uint32_t)length);
  if (tree == NULL) {
    caml_failwith("Tree_sitter.Parser.parse_string: parse returned NULL");
  }
  { value v_ = alloc_tree(tree); arc_retain_val(v_); return v_; }
}

value ocaml_ts_parser_reset(value parser_v) {
  struct ts_parser_handle* parser = Parser_val(parser_v);
  if (parser->parser == NULL) {
    caml_failwith("Tree_sitter.Parser.reset: parser is closed");
  }
  ts_parser_reset(parser->parser);
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_ts_parser_set_included_ranges(value parser_v,
                                                  value ranges_v) {
  struct ts_parser_handle* parser = Parser_val(parser_v);
  if (parser->parser == NULL) {
    caml_failwith("Tree_sitter.Parser.set_included_ranges: parser is closed");
  }
  size_t count = Wosize_val(ranges_v);
  if (count == 0) {
    ts_parser_set_included_ranges(parser->parser, NULL, 0);
    { arc_retain_val(Val_unit); return Val_unit; }
  }
  TSRange* ranges = (TSRange*)malloc(count * sizeof(TSRange));
  if (ranges == NULL) caml_raise_out_of_memory();
  for (size_t i = 0; i < count; ++i) {
    value r = Field(ranges_v, i);
    ranges[i].start_byte = (uint32_t)Int_val(Field(r, 0));
    ranges[i].end_byte = (uint32_t)Int_val(Field(r, 1));
    ranges[i].start_point = ocaml_ts_point_of_value(Field(r, 2));
    ranges[i].end_point = ocaml_ts_point_of_value(Field(r, 3));
  }
  bool ok =
      ts_parser_set_included_ranges(parser->parser, ranges, (uint32_t)count);
  free(ranges);
  if (!ok) {
    caml_failwith("Tree_sitter.Parser.set_included_ranges: invalid ranges");
  }
  { arc_retain_val(Val_unit); return Val_unit; }
}

/* Node */

value ocaml_ts_node_type(value node_v) {
  TSNode node = Node_val(node_v)->node;
  const char* type = ts_node_type(node);
  { value v_ = caml_copy_string(type == NULL ? "" : type); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_symbol(value node_v) {
  TSNode node = Node_val(node_v)->node;
  { value v_ = Val_int(ts_node_symbol(node)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_start_byte(value node_v) {
  TSNode node = Node_val(node_v)->node;
  { value v_ = Val_int(ts_node_start_byte(node)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_end_byte(value node_v) {
  TSNode node = Node_val(node_v)->node;
  { value v_ = Val_int(ts_node_end_byte(node)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_start_point(value node_v) {
  TSNode node = Node_val(node_v)->node;
  TSPoint point = ts_node_start_point(node);
  { value v_ = ocaml_ts_copy_point(point); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_end_point(value node_v) {
  TSNode node = Node_val(node_v)->node;
  TSPoint point = ts_node_end_point(node);
  { value v_ = ocaml_ts_copy_point(point); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_child_count(value node_v) {
  TSNode node = Node_val(node_v)->node;
  { value v_ = Val_int(ts_node_child_count(node)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_named_child_count(value node_v) {
  TSNode node = Node_val(node_v)->node;
  { value v_ = Val_int(ts_node_named_child_count(node)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_child(value node_v, value index_v) {
  TSNode node = Node_val(node_v)->node;
  uint32_t index = (uint32_t)Unsigned_long_val(index_v);
  TSNode child = ts_node_child(node, index);
  { value v_ = ocaml_ts_optional_node(child); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_named_child(value node_v, value index_v) {
  TSNode node = Node_val(node_v)->node;
  uint32_t index = (uint32_t)Unsigned_long_val(index_v);
  TSNode child = ts_node_named_child(node, index);
  { value v_ = ocaml_ts_optional_node(child); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_child_by_field_name(value node_v, value name_v) {
  TSNode node = Node_val(node_v)->node;
  const char* name = String_val(name_v);
  uint32_t length = (uint32_t)caml_string_length(name_v);
  TSNode child = ts_node_child_by_field_name(node, name, length);
  { value v_ = ocaml_ts_optional_node(child); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_parent(value node_v) {
  TSNode node = Node_val(node_v)->node;
  TSNode parent = ts_node_parent(node);
  { value v_ = ocaml_ts_optional_node(parent); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_next_sibling(value node_v) {
  TSNode node = Node_val(node_v)->node;
  TSNode sibling = ts_node_next_sibling(node);
  { value v_ = ocaml_ts_optional_node(sibling); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_prev_sibling(value node_v) {
  TSNode node = Node_val(node_v)->node;
  TSNode sibling = ts_node_prev_sibling(node);
  { value v_ = ocaml_ts_optional_node(sibling); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_next_named_sibling(value node_v) {
  TSNode node = Node_val(node_v)->node;
  TSNode sibling = ts_node_next_named_sibling(node);
  { value v_ = ocaml_ts_optional_node(sibling); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_prev_named_sibling(value node_v) {
  TSNode node = Node_val(node_v)->node;
  TSNode sibling = ts_node_prev_named_sibling(node);
  { value v_ = ocaml_ts_optional_node(sibling); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_descendant_for_byte_range(value node_v,
                                                      value start_v,
                                                      value end_v) {
  TSNode node = Node_val(node_v)->node;
  uint32_t start_byte = (uint32_t)Unsigned_long_val(start_v);
  uint32_t end_byte = (uint32_t)Unsigned_long_val(end_v);
  TSNode descendant =
      ts_node_descendant_for_byte_range(node, start_byte, end_byte);
  { value v_ = ocaml_ts_optional_node(descendant); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_descendant_for_point_range(value node_v,
                                                       value start_point_v,
                                                       value end_point_v) {
  TSNode node = Node_val(node_v)->node;
  TSPoint start_point = ocaml_ts_point_of_value(start_point_v);
  TSPoint end_point = ocaml_ts_point_of_value(end_point_v);
  TSNode descendant =
      ts_node_descendant_for_point_range(node, start_point, end_point);
  { value v_ = ocaml_ts_optional_node(descendant); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_named_descendant_for_byte_range(value node_v,
                                                            value start_v,
                                                            value end_v) {
  TSNode node = Node_val(node_v)->node;
  uint32_t start_byte = (uint32_t)Unsigned_long_val(start_v);
  uint32_t end_byte = (uint32_t)Unsigned_long_val(end_v);
  TSNode descendant =
      ts_node_named_descendant_for_byte_range(node, start_byte, end_byte);
  { value v_ = ocaml_ts_optional_node(descendant); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_named_descendant_for_point_range(
    value node_v, value start_point_v, value end_point_v) {
  TSNode node = Node_val(node_v)->node;
  TSPoint start_point = ocaml_ts_point_of_value(start_point_v);
  TSPoint end_point = ocaml_ts_point_of_value(end_point_v);
  TSNode descendant =
      ts_node_named_descendant_for_point_range(node, start_point, end_point);
  { value v_ = ocaml_ts_optional_node(descendant); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_is_named(value node_v) {
  TSNode node = Node_val(node_v)->node;
  { value v_ = Val_bool(ts_node_is_named(node)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_is_missing(value node_v) {
  TSNode node = Node_val(node_v)->node;
  { value v_ = Val_bool(ts_node_is_missing(node)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_is_extra(value node_v) {
  TSNode node = Node_val(node_v)->node;
  { value v_ = Val_bool(ts_node_is_extra(node)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_is_error(value node_v) {
  TSNode node = Node_val(node_v)->node;
  { value v_ = Val_bool(ts_node_is_error(node)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_has_error(value node_v) {
  TSNode node = Node_val(node_v)->node;
  { value v_ = Val_bool(ts_node_has_error(node)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_has_changes(value node_v) {
  TSNode node = Node_val(node_v)->node;
  { value v_ = Val_bool(ts_node_has_changes(node)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_node_to_sexp(value node_v) {
  value result = 0;
  TSNode node = Node_val(node_v)->node;
  char* sexp = ts_node_string(node);
  if (sexp == NULL) {
    caml_failwith("Tree_sitter.Node.to_sexp: ts_node_string returned NULL");
  }
  result = caml_copy_string(sexp);
  free(sexp);
  { arc_retain_val(result); return result; }
}

value ocaml_ts_node_eq(value lhs_v, value rhs_v) {
  TSNode lhs = Node_val(lhs_v)->node;
  TSNode rhs = Node_val(rhs_v)->node;
  { value v_ = Val_bool(ts_node_eq(lhs, rhs)); arc_retain_val(v_); return v_; }
}

/* Tree */

value ocaml_ts_tree_root_node(value tree_v) {
  struct ts_tree_handle* tree = Tree_val(tree_v);
  if (tree->tree == NULL) {
    caml_failwith("Tree_sitter.Tree.root_node: tree is closed");
  }
  TSNode root = ts_tree_root_node(tree->tree);
  { value v_ = alloc_node(root); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_root_sexp(value tree_v) {
  value result = 0;
  struct ts_tree_handle* tree = Tree_val(tree_v);
  if (tree->tree == NULL) {
    caml_failwith("Tree_sitter.Tree.root_sexp: tree is closed");
  }
  TSNode root = ts_tree_root_node(tree->tree);
  char* sexp = ts_node_string(root);
  if (sexp == NULL) {
    caml_failwith("Tree_sitter.Tree.root_sexp: ts_node_string returned NULL");
  }
  result = caml_copy_string(sexp);
  free(sexp);
  { arc_retain_val(result); return result; }
}

value ocaml_ts_tree_copy(value tree_v) {
  struct ts_tree_handle* tree = Tree_val(tree_v);
  if (tree->tree == NULL) {
    caml_failwith("Tree_sitter.Tree.copy: tree is closed");
  }
  TSTree* copy = ts_tree_copy(tree->tree);
  if (copy == NULL) {
    caml_failwith("Tree_sitter.Tree.copy: ts_tree_copy returned NULL");
  }
  { value v_ = alloc_tree(copy); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_language(value tree_v) {
  struct ts_tree_handle* tree = Tree_val(tree_v);
  if (tree->tree == NULL) {
    caml_failwith("Tree_sitter.Tree.language: tree is closed");
  }
  const TSLanguage* language = ts_tree_language(tree->tree);
  if (language == NULL) {
    caml_failwith("Tree_sitter.Tree.language: returned NULL");
  }
  { value v_ = alloc_language(language); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_edit_native(value tree_v, value start_byte_v,
                                        value old_end_byte_v,
                                        value new_end_byte_v,
                                        value start_point_v,
                                        value old_end_point_v,
                                        value new_end_point_v) {
  struct ts_tree_handle* tree = Tree_val(tree_v);
  if (tree->tree == NULL) {
    caml_failwith("Tree_sitter.Tree.edit: tree is closed");
  }
  TSInputEdit edit = {
      .start_byte = Unsigned_long_val(start_byte_v),
      .old_end_byte = Unsigned_long_val(old_end_byte_v),
      .new_end_byte = Unsigned_long_val(new_end_byte_v),
      .start_point = ocaml_ts_point_of_value(start_point_v),
      .old_end_point = ocaml_ts_point_of_value(old_end_point_v),
      .new_end_point = ocaml_ts_point_of_value(new_end_point_v),
  };
  ts_tree_edit(tree->tree, &edit);
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_ts_tree_edit_bytecode(value* argv, int argn) {
  (void)argn;
  return ocaml_ts_tree_edit_native(argv[0], argv[1], argv[2], argv[3], argv[4],
                                  argv[5], argv[6]);
}

value ocaml_ts_tree_get_changed_ranges(value old_tree_v,
                                               value new_tree_v) {
  value array = 0;
  struct ts_tree_handle* old_tree = Tree_val(old_tree_v);
  struct ts_tree_handle* new_tree = Tree_val(new_tree_v);
  if (old_tree->tree == NULL || new_tree->tree == NULL) {
    caml_failwith("Tree_sitter.Tree.changed_ranges: tree is closed");
  }
  uint32_t length = 0;
  TSRange* ranges =
      ts_tree_get_changed_ranges(old_tree->tree, new_tree->tree, &length);
  if (ranges == NULL) {
    array = caml_alloc(0, 0);
    { arc_retain_val(array); return array; }
  }
  array = caml_alloc(length, 0);
  for (uint32_t i = 0; i < length; ++i) {
    Store_field(array, i, ocaml_ts_range_to_value(&ranges[i]));
  }
  ts_free(ranges);
  { arc_retain_val(array); return array; }
}

value ocaml_ts_tree_included_ranges(value tree_v) {
  value array = 0;
  struct ts_tree_handle* tree = Tree_val(tree_v);
  if (tree->tree == NULL) {
    caml_failwith("Tree_sitter.Tree.included_ranges: tree is closed");
  }
  uint32_t length = 0;
  TSRange* ranges = ts_tree_included_ranges(tree->tree, &length);
  if (ranges == NULL) {
    array = caml_alloc(0, 0);
    { arc_retain_val(array); return array; }
  }
  array = caml_alloc(length, 0);
  for (uint32_t i = 0; i < length; ++i) {
    Store_field(array, i, ocaml_ts_range_to_value(&ranges[i]));
  }
  ts_free(ranges);
  { arc_retain_val(array); return array; }
}

/* Query */

static const char* ts_query_error_to_string(TSQueryError error_type) {
  switch (error_type) {
    case TSQueryErrorNone:
      return "none";
    case TSQueryErrorSyntax:
      return "syntax";
    case TSQueryErrorNodeType:
      return "node_type";
    case TSQueryErrorField:
      return "field";
    case TSQueryErrorCapture:
      return "capture";
    case TSQueryErrorStructure:
      return "structure";
    case TSQueryErrorLanguage:
      return "language";
    default:
      return "unknown";
  }
}

value ocaml_ts_query_new(value language_v, value source_v) {
  const TSLanguage* language = Language_val(language_v)->language;
  const char* source = String_val(source_v);
  uint32_t length = (uint32_t)caml_string_length(source_v);
  uint32_t error_offset = 0;
  TSQueryError error_type = TSQueryErrorNone;
  TSQuery* query =
      ts_query_new(language, source, length, &error_offset, &error_type);
  if (query == NULL) {
    char buffer[128];
    snprintf(buffer, sizeof(buffer),
             "Tree_sitter.Query.create: %s error at offset %u",
             ts_query_error_to_string(error_type), error_offset);
    caml_failwith(buffer);
  }
  { value v_ = alloc_query(query); arc_retain_val(v_); return v_; }
}

value ocaml_ts_query_capture_count(value query_v) {
  struct ts_query_handle* handle = Query_val(query_v);
  if (handle->query == NULL) {
    caml_failwith("Tree_sitter.Query.capture_count: query disposed");
  }
  { value v_ = Val_int(ts_query_capture_count(handle->query)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_query_pattern_count(value query_v) {
  struct ts_query_handle* handle = Query_val(query_v);
  if (handle->query == NULL) {
    caml_failwith("Tree_sitter.Query.pattern_count: query disposed");
  }
  { value v_ = Val_int(ts_query_pattern_count(handle->query)); arc_retain_val(v_); return v_; }
}

value ocaml_ts_query_capture_name_for_id(value query_v, value id_v) {
  value result = 0, some = 0;
  struct ts_query_handle* handle = Query_val(query_v);
  if (handle->query == NULL) {
    caml_failwith("Tree_sitter.Query.capture_name_for_id: query disposed");
  }
  uint32_t length = 0;
  uint32_t id = (uint32_t)Int_val(id_v);
  const char* name = ts_query_capture_name_for_id(handle->query, id, &length);
  if (name == NULL) {
    { value v_ = Val_int(0); arc_retain_val(v_); return v_; }
  }
  result = caml_alloc_initialized_string(length, name);
  some = caml_alloc(1, 0);
  Store_field(some, 0, result);
  { arc_retain_val(some); return some; }
}

value ocaml_ts_query_capture_index_for_name(value query_v,
                                                    value name_v) {
  value some = 0;
  struct ts_query_handle* handle = Query_val(query_v);
  if (handle->query == NULL) {
    caml_failwith("Tree_sitter.Query.capture_index_for_name: query disposed");
  }
  size_t length = caml_string_length(name_v);
  const char* name = String_val(name_v);
  uint32_t capture_count = ts_query_capture_count(handle->query);
  for (uint32_t i = 0; i < capture_count; ++i) {
    uint32_t len = 0;
    const char* current = ts_query_capture_name_for_id(handle->query, i, &len);
    if (current != NULL && len == length &&
        strncmp(current, name, length) == 0) {
      some = caml_alloc(1, 0);
      Store_field(some, 0, Val_int(i));
      { arc_retain_val(some); return some; }
    }
  }
  { value v_ = Val_int(0); arc_retain_val(v_); return v_; }
}

value ocaml_ts_query_disable_capture(value query_v, value name_v) {
  struct ts_query_handle* handle = Query_val(query_v);
  if (handle->query == NULL) {
    caml_failwith("Tree_sitter.Query.disable_capture: query disposed");
  }
  const char* name = String_val(name_v);
  uint32_t length = (uint32_t)caml_string_length(name_v);
  ts_query_disable_capture(handle->query, name, length);
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_ts_query_disable_pattern(value query_v, value pattern_v) {
  struct ts_query_handle* handle = Query_val(query_v);
  if (handle->query == NULL) {
    caml_failwith("Tree_sitter.Query.disable_pattern: query disposed");
  }
  uint32_t pattern_index = (uint32_t)Int_val(pattern_v);
  ts_query_disable_pattern(handle->query, pattern_index);
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_ts_query_string_value_for_id(value query_v, value id_v) {
  value result = 0, some = 0;
  struct ts_query_handle* handle = Query_val(query_v);
  if (handle->query == NULL) {
    caml_failwith("Tree_sitter.Query.string_value_for_id: query disposed");
  }
  uint32_t length = 0;
  uint32_t id = (uint32_t)Int_val(id_v);
  const char* str = ts_query_string_value_for_id(handle->query, id, &length);
  if (str == NULL) {
    { value v_ = Val_int(0); arc_retain_val(v_); return v_; }
  }
  result = caml_alloc_initialized_string(length, str);
  some = caml_alloc(1, 0);
  Store_field(some, 0, result);
  { arc_retain_val(some); return some; }
}

value ocaml_ts_query_predicates_for_pattern(value query_v,
                                                    value pattern_v) {
  value array = 0, step = 0;
  struct ts_query_handle* handle = Query_val(query_v);
  if (handle->query == NULL) {
    caml_failwith("Tree_sitter.Query.predicates_for_pattern: query disposed");
  }
  uint32_t pattern_index = (uint32_t)Int_val(pattern_v);
  uint32_t step_count = 0;
  const TSQueryPredicateStep* steps = ts_query_predicates_for_pattern(
      handle->query, pattern_index, &step_count);
  array = caml_alloc(step_count, 0);
  for (uint32_t i = 0; i < step_count; ++i) {
    /* Each step is (type : int, value_id : int) encoded as a tuple */
    step = caml_alloc_tuple(2);
    Store_field(step, 0, Val_int((int)steps[i].type));
    Store_field(step, 1, Val_int(steps[i].value_id));
    Store_field(array, i, step);
  }
  { arc_retain_val(array); return array; }
}

/* Query_cursor */

value ocaml_ts_query_cursor_new(value unit) {
  TSQueryCursor* cursor = ts_query_cursor_new();
  if (cursor == NULL) {
    caml_failwith("Tree_sitter.Query_cursor.create: returned NULL");
  }
  { value v_ = alloc_query_cursor(cursor); arc_retain_val(v_); return v_; }
}

value ocaml_ts_query_cursor_exec(value cursor_v, value query_v,
                                         value node_v) {
  struct ts_query_cursor_handle* cursor = QueryCursor_val(cursor_v);
  struct ts_query_handle* query = Query_val(query_v);
  TSNode node = Node_val(node_v)->node;
  if (cursor->cursor == NULL || query->query == NULL) {
    caml_failwith("Tree_sitter.Query_cursor.exec: disposed cursor or query");
  }
  ts_query_cursor_exec(cursor->cursor, query->query, node);
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_ts_query_cursor_set_byte_range(value cursor_v,
                                                   value start_v, value end_v) {
  struct ts_query_cursor_handle* cursor = QueryCursor_val(cursor_v);
  if (cursor->cursor == NULL) {
    caml_failwith("Tree_sitter.Query_cursor.set_byte_range: cursor disposed");
  }
  uint32_t start_byte = (uint32_t)Unsigned_long_val(start_v);
  uint32_t end_byte = (uint32_t)Unsigned_long_val(end_v);
  ts_query_cursor_set_byte_range(cursor->cursor, start_byte, end_byte);
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_ts_query_cursor_set_point_range(value cursor_v,
                                                    value start_point_v,
                                                    value end_point_v) {
  struct ts_query_cursor_handle* cursor = QueryCursor_val(cursor_v);
  if (cursor->cursor == NULL) {
    caml_failwith("Tree_sitter.Query_cursor.set_point_range: cursor disposed");
  }
  TSPoint start_point = ocaml_ts_point_of_value(start_point_v);
  TSPoint end_point = ocaml_ts_point_of_value(end_point_v);
  ts_query_cursor_set_point_range(cursor->cursor, start_point, end_point);
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_ts_query_cursor_next_match(value cursor_v) {
  value result = 0, ocaml_match = 0, captures = 0, capture_tuple = 0;
  struct ts_query_cursor_handle* cursor = QueryCursor_val(cursor_v);
  if (cursor->cursor == NULL) {
    caml_failwith("Tree_sitter.Query_cursor.next_match: cursor disposed");
  }
  TSQueryMatch match;
  if (!ts_query_cursor_next_match(cursor->cursor, &match)) {
    { value v_ = Val_int(0); arc_retain_val(v_); return v_; }
  }
  captures = caml_alloc(match.capture_count, 0);
  for (uint32_t i = 0; i < match.capture_count; ++i) {
    capture_tuple = caml_alloc_tuple(2);
    Store_field(capture_tuple, 0, Val_int(match.captures[i].index));
    Store_field(capture_tuple, 1, alloc_node(match.captures[i].node));
    Store_field(captures, i, capture_tuple);
  }
  ocaml_match = caml_alloc_tuple(2);
  Store_field(ocaml_match, 0, Val_int(match.pattern_index));
  Store_field(ocaml_match, 1, captures);
  result = caml_alloc(1, 0);
  Store_field(result, 0, ocaml_match);
  { arc_retain_val(result); return result; }
}

value ocaml_ts_query_cursor_next_capture(value cursor_v,
                                                 value query_v) {
  value result = 0, tup = 0, node_value = 0;
  struct ts_query_cursor_handle* cursor = QueryCursor_val(cursor_v);
  struct ts_query_handle* query = Query_val(query_v);
  if (cursor->cursor == NULL || query->query == NULL) {
    caml_failwith(
        "Tree_sitter.Query_cursor.next_capture: disposed cursor or query");
  }
  TSQueryMatch match;
  uint32_t capture_index = 0;
  if (!ts_query_cursor_next_capture(cursor->cursor, &match, &capture_index)) {
    { value v_ = Val_int(0); arc_retain_val(v_); return v_; }
  }
  if (capture_index >= match.capture_count) {
    { value v_ = Val_int(0); arc_retain_val(v_); return v_; }
  }
  TSQueryCapture capture = match.captures[capture_index];
  node_value = alloc_node(capture.node);
  tup = caml_alloc_tuple(3);
  Store_field(tup, 0, Val_int(capture.index));
  Store_field(tup, 1, Val_int(match.pattern_index));
  Store_field(tup, 2, node_value);
  result = caml_alloc(1, 0);
  Store_field(result, 0, tup);
  { arc_retain_val(result); return result; }
}

/* Tree_cursor */

struct ts_tree_cursor_handle {
  TSTreeCursor cursor;
  bool valid;
};

#define TreeCursor_val(v) (*(struct ts_tree_cursor_handle**)(uintptr_t)(v))



static value alloc_tree_cursor(TSTreeCursor cursor) {
  struct ts_tree_cursor_handle* handle = malloc(sizeof *handle);
  if (handle == NULL) caml_raise_out_of_memory();
  handle->cursor = cursor;
  handle->valid = true;
  return (value)(uintptr_t)ocamlcc_alloc_custom(ARC_CUSTOM_FOREIGN,
                                                (uint64_t)(uintptr_t)handle);
}


value ocaml_ts_parser_delete(value v) {
  ts_parser_delete(Parser_val(v)->parser);
  return Val_unit;
}

value ocaml_ts_tree_delete(value v) {
  ts_tree_delete(Tree_val(v)->tree);
  return Val_unit;
}

value ocaml_ts_query_delete(value v) {
  ts_query_delete(Query_val(v)->query);
  return Val_unit;
}

value ocaml_ts_query_cursor_delete(value v) {
  ts_query_cursor_delete(QueryCursor_val(v)->cursor);
  return Val_unit;
}


value ocaml_ts_tree_cursor_new(value node_v) {
  TSNode node = Node_val(node_v)->node;
  TSTreeCursor cursor = ts_tree_cursor_new(node);
  { value v_ = alloc_tree_cursor(cursor); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_cursor_delete(value cursor_v) {
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (handle->valid) {
    ts_tree_cursor_delete(&handle->cursor);
    handle->valid = false;
  }
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_ts_tree_cursor_reset(value cursor_v, value node_v) {
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (!handle->valid) {
    caml_failwith("Tree_sitter.Tree_cursor.reset: cursor is closed");
  }
  TSNode node = Node_val(node_v)->node;
  ts_tree_cursor_reset(&handle->cursor, node);
  { arc_retain_val(Val_unit); return Val_unit; }
}

value ocaml_ts_tree_cursor_current_node(value cursor_v) {
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (!handle->valid) {
    caml_failwith("Tree_sitter.Tree_cursor.current_node: cursor is closed");
  }
  TSNode node = ts_tree_cursor_current_node(&handle->cursor);
  { value v_ = alloc_node(node); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_cursor_current_field_name(value cursor_v) {
  value result = 0, some = 0;
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (!handle->valid) {
    caml_failwith(
        "Tree_sitter.Tree_cursor.current_field_name: cursor is closed");
  }
  const char* name = ts_tree_cursor_current_field_name(&handle->cursor);
  if (name == NULL) {
    { value v_ = Val_int(0); arc_retain_val(v_); return v_; }
  }
  result = caml_copy_string(name);
  some = caml_alloc(1, 0);
  Store_field(some, 0, result);
  { arc_retain_val(some); return some; }
}

value ocaml_ts_tree_cursor_current_field_id(value cursor_v) {
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (!handle->valid) {
    caml_failwith("Tree_sitter.Tree_cursor.current_field_id: cursor is closed");
  }
  TSFieldId id = ts_tree_cursor_current_field_id(&handle->cursor);
  { value v_ = Val_int(id); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_cursor_current_depth(value cursor_v) {
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (!handle->valid) {
    caml_failwith("Tree_sitter.Tree_cursor.current_depth: cursor is closed");
  }
  uint32_t depth = ts_tree_cursor_current_depth(&handle->cursor);
  { value v_ = Val_int(depth); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_cursor_goto_parent(value cursor_v) {
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (!handle->valid) {
    caml_failwith("Tree_sitter.Tree_cursor.goto_parent: cursor is closed");
  }
  bool ok = ts_tree_cursor_goto_parent(&handle->cursor);
  { value v_ = Val_bool(ok); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_cursor_goto_first_child(value cursor_v) {
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (!handle->valid) {
    caml_failwith("Tree_sitter.Tree_cursor.goto_first_child: cursor is closed");
  }
  bool ok = ts_tree_cursor_goto_first_child(&handle->cursor);
  { value v_ = Val_bool(ok); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_cursor_goto_last_child(value cursor_v) {
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (!handle->valid) {
    caml_failwith("Tree_sitter.Tree_cursor.goto_last_child: cursor is closed");
  }
  bool ok = ts_tree_cursor_goto_last_child(&handle->cursor);
  { value v_ = Val_bool(ok); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_cursor_goto_next_sibling(value cursor_v) {
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (!handle->valid) {
    caml_failwith(
        "Tree_sitter.Tree_cursor.goto_next_sibling: cursor is closed");
  }
  bool ok = ts_tree_cursor_goto_next_sibling(&handle->cursor);
  { value v_ = Val_bool(ok); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_cursor_goto_previous_sibling(value cursor_v) {
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (!handle->valid) {
    caml_failwith(
        "Tree_sitter.Tree_cursor.goto_previous_sibling: cursor is closed");
  }
  bool ok = ts_tree_cursor_goto_previous_sibling(&handle->cursor);
  { value v_ = Val_bool(ok); arc_retain_val(v_); return v_; }
}

value ocaml_ts_tree_cursor_goto_first_child_for_byte(value cursor_v,
                                                             value byte_v) {
  struct ts_tree_cursor_handle* handle = TreeCursor_val(cursor_v);
  if (!handle->valid) {
    caml_failwith(
        "Tree_sitter.Tree_cursor.goto_first_child_for_byte: cursor is closed");
  }
  uint32_t byte = (uint32_t)Int_val(byte_v);
  int64_t index =
      ts_tree_cursor_goto_first_child_for_byte(&handle->cursor, byte);
  { value v_ = Val_int((int)index); arc_retain_val(v_); return v_; }
}
