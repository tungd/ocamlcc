# curl port

Vendored from ocurl 0.10.0 (MIT): curl.ml/mli, errors.ml, and the
libcurl binding layer (curl-helper.c, 5226 lines after adaptation)
ported to the ARC runtime.

ARC adaptations (same scheme as the sqlite3 port):
- Connection and multi handles are ARC_CUSTOM_FOREIGN boxed pointers
  with Data_custom_val addressing the boxed word; the upstream
  custom_operations finalizers are dropped — cleanup goes through the
  explicit easy/multi cleanup calls.
- OCaml closures held long-term (write/read/header/progress/xferinfo
  callbacks, user lists) are retained manually with arc_retain_val
  instead of global roots.
- C→OCaml callbacks run through ocamlcc_apply1 on the retained
  closure; raised exceptions are captured from the runtime's exn slot
  and encoded as upstream-style exception tokens (a tagged pointer to a
  thread-local slot) so the upstream caml_callback*_exn /
  Is_exception_result / Extract_exception call shapes stay unchanged.
- The write-callback buffer is a fresh uint8 Bigarray copied from the
  libcurl chunk per invocation (the runtime's ocamlcc_ba_uint8_copy;
  upstream re-pointed one EXTERNAL view, which the ARC bigarray release
  path cannot represent for foreign data).
- The upstream runtime-system lock is a no-op; curl's own threaded
  resolver handles the socket waits.
- Externals bind through non-caml_ symbol names on the generic
  unregistered-external path.

Links the system libcurl (ldflag -lcurl; headers come from the SDK).
