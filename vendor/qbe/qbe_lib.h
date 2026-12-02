#ifndef OCAMLCC_QBE_LIB_H
#define OCAMLCC_QBE_LIB_H

#include <stddef.h>

#ifdef __cplusplus
extern "C" {
#endif

/* Compile a QBE SSA file into target assembly in-process.
 * Returns 0 on success; on failure returns non-zero and writes a message to err_buf. */
int ocamlcc_qbe_compile(
    const char *target,
    const char *ssa_path,
    const char *asm_path,
    char *err_buf,
    size_t err_cap);

#ifdef __cplusplus
}
#endif

#endif
