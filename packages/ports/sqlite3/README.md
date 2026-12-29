# sqlite3 port

Vendored from sqlite3 5.4.2 (MIT/CC0): sqlite3.ml/mli with the C binding
layer (sqlite3_stubs.c) ported to the ARC runtime.

ARC adaptations in the stub:
- Database and statement wrappers use unscanned ARC blocks. Each statement
  owns its SQL and keeps its database wrapper alive so `prepare_tail` and
  `recompile` still work after `finalize`. Explicitly finalize statements
  and close databases to release the SQLite resources.
- Column getters copy borrowed SQLite buffers and transfer the resulting
  value to the caller once. The copy survives stepping or finalizing.
- A backup owns one ARC reference to each database wrapper. Keep both
  connections open through `Backup.finish`, including when copying fails.
  Finishing releases the SQLite backup and invalidates the handle.
- OCaml closures held long-term (user SQL functions, collations,
  aggregate accumulators) are retained manually with arc_retain_val
  instead of global roots.
- User-function callbacks run through ocamlcc_apply1 on the retained
  closure; raised exceptions are captured from the runtime's exn slot
  and propagated through sqlite3's own error channel (the upstream
  caml_callback*_exn / Is_exception_result dance).
- The upstream runtime-system lock (caml_acquire/release_runtime_system)
  is a no-op: ARC per-object refcounting needs no global lock.
- Exception constructors arrive through the runtime's named-value
  registry (Callback.register_exception from sqlite3.ml).
- Unboxed-int externals in upstream sqlite3.ml are boxed here: the
  externals bind to the _bc entry points, which take and return tagged
  values.

Row callbacks receive the row and headers as separate OCaml arguments.
`ninja ocpkg_sqlite3_callbacks` checks callbacks, reads and repeated backups.
`ninja test_sqlite3_ownership` checks the ARC return convention for selected
C stubs. The separate `sqlite3.Backup.mlc` contracts describe caller cleanup.

Links the system SQLite3 library (ldflag -lsqlite3).
