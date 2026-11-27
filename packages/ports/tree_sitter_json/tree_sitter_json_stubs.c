/* Native ARC port of tree-sitter-json's stub: the language address as a
 * nativeint for Tree_sitter.Language.of_address. */
#include "arc.h"

#include "api.h"

extern const void *tree_sitter_json(void);

typedef int64_t value;

static value integer(int64_t n) { return (value)(((uint64_t)n << 1) | 1); }

value ocaml_tree_sitter_json_language(value unit)
{
    (void)unit;
    return (value)(uintptr_t)ocamlcc_alloc_custom(
        ARC_CUSTOM_NATIVEINT, (uint64_t)(uintptr_t)tree_sitter_json());
}
