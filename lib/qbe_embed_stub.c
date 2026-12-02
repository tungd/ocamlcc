#include <pthread.h>
#include <stddef.h>
#include <string.h>

#include <caml/alloc.h>
#include <caml/memory.h>
#ifdef OCAMLCC_CAML_ALLOC
#define CAMLparam0() ((void)0)
#define Store_field(block, index, field) (Field(block, index) = (field))
#endif

#include "qbe_lib.h"

static pthread_mutex_t qbe_embed_mutex = PTHREAD_MUTEX_INITIALIZER;

static value make_ok_unit(void)
{
    CAMLparam0();
    CAMLlocal1(res);
    res = caml_alloc_small(1, 0);
    Store_field(res, 0, Val_long(0));
    CAMLreturn(res);
}

static value make_error(const char *message)
{
    CAMLparam0();
    CAMLlocal2(text, res);
    text = caml_copy_string(message);
    res = caml_alloc_small(1, 1);
    Store_field(res, 0, text);
    CAMLreturn(res);
}

static value qbe_compile_impl(value target_v, value ssa_v, value asm_v)
{
    CAMLparam3(target_v, ssa_v, asm_v);
    const char *target = String_val(target_v);
    const char *ssa_path = String_val(ssa_v);
    const char *asm_path = String_val(asm_v);
    if (memchr(target, '\0', caml_string_length(target_v)) != NULL ||
        memchr(ssa_path, '\0', caml_string_length(ssa_v)) != NULL ||
        memchr(asm_path, '\0', caml_string_length(asm_v)) != NULL) {
        CAMLreturn(make_error("qbe path or target contains NUL"));
    }
    char err_buf[512];
    err_buf[0] = '\0';
    pthread_mutex_lock(&qbe_embed_mutex);
    int rc = ocamlcc_qbe_compile(target, ssa_path, asm_path, err_buf, sizeof(err_buf));
    pthread_mutex_unlock(&qbe_embed_mutex);
    if (rc == 0)
        CAMLreturn(make_ok_unit());
    CAMLreturn(make_error(err_buf[0] != '\0' ? err_buf : "embedded qbe failed"));
}

#ifdef OCAMLCC_CAML_ALLOC
static value arc_qbe_compile(const value *args)
{
    return qbe_compile_impl(args[0], args[1], args[2]);
}
#endif

CAMLprim value ocamlcc_qbe_compile_ml(value target_v, value ssa_v, value asm_v)
{
#ifdef OCAMLCC_CAML_ALLOC
    return ocamlcc_caml_call(arc_qbe_compile, (const value[]){target_v, ssa_v, asm_v});
#else
    return qbe_compile_impl(target_v, ssa_v, asm_v);
#endif
}
