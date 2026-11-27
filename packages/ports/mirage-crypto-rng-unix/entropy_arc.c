#include <caml/mlvalues.h>
#include <caml/unixsupport.h>

#define mc_getrandom mirage_getrandom_body
#include "mc_getrandom_body.h"
#undef mc_getrandom

CAMLprim value mc_getrandom(value buffer, value offset, value length)
{
    return arc_unix_call_leaf3(mirage_getrandom_body, buffer, offset, length);
}
