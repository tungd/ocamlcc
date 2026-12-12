---
type: Concept
title: Exception backtraces
description: Native source frames and the Printexc interface.
tags: [runtime, diagnostics]
status: stable
generated:
  by: codex/1
  at: 2026-12-12T17:12:00Z
sources:
  - id: lowering
    resource: lib/anf.ml
  - id: descriptors
    resource: lib/codegen_ctx.ml
  - id: unwind
    resource: lib/codegen_expr.ml
  - id: capture
    resource: runtime/fiber.c
  - id: uncaught
    resource: runtime/primitives.c
  - id: regression
    resource: tests/exception_backtrace.sh
---

# Exception backtraces

Build with `occ build --debug` or `occ build -g`. Set `OCAMLRUNPARAM=b` when
starting the executable or call `Printexc.record_backtrace true` before the
operation of interest. In the handler, save `Printexc.get_raw_backtrace ()`
before another exception can replace it. Use `Printexc.raw_backtrace_to_string`
or `Printexc.backtrace_slots` to inspect the snapshot.

The compiler keeps scoped source locations through ANF and emits immutable
`Printexc.Known_location` blocks at instrumented raise and call sites. The
runtime collects these sites during unwinding in each fiber and copies the
entries when the program requests a snapshot. A raw entry identifies an
immortal descriptor in the current process. Conversion checks membership
before dereferencing an entry.

A new exception starts a trace. A re-raise appends its site, and
`Printexc.raise_with_backtrace` restores a saved snapshot. A child fiber
returning an exception passes its captured frames to the resuming fiber.
`Printexc.get_callstack n` snapshots at most `n` live instrumented calls on
the current fiber, independent of whether exception recording is enabled.

An uncaught exception in a hosted initializer invokes the registered
`Printexc` handler and exits with status 2. A program linked without that
module prints the exception and captured sites directly. Freestanding
programs retain the host PAL abort path.

Frames from uninstrumented units, foreign C code and eliminated tail calls
can be absent. The native regression in `tests/exception_backtrace.sh` checks
file names, function names, lines and character ranges across compilation units.
