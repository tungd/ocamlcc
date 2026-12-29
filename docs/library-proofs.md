# Z3 checks for the standard library, runtimes and owned packages

```sh
ninja -j1 test_library_proofs
```

This target also runs under `test_proofs`. It uses Z3 and Clang, including
Clang's freestanding ARM headers. Set `OCC_Z3` or `CLANG` to choose an
executable. It has no Lean dependency. Ordinary builds can run without a
solver. [Automatic diagnostics](verification.md#compiler-diagnostics)
report an unknown result when a solver is unavailable.

Run `ninja -j1 test_package_proofs` for the focused package checks.
`ninja -j1 test_owned_proofs` runs the library checks plus the optional
LSQUIC source check. The latter uses the same pinned Git checkout as the
HTTP/3 build and fetches it on first use. It needs neither a TLS build nor
an HTTP server. The regular `test_proofs` target keeps that fetch optional.

## Which code is checked?

| Target | Input | What Z3 checks |
| --- | --- | --- |
| `ocpkg_stdlib_proofs` | Typed [CamlinternalSlice](../stdlib/camlinternalSlice.ml) and its [interface](../stdlib/camlinternalSlice.mli) | Exact slice bounds, nonempty HTTP/2 chunks, the smaller of the request and available data, and doubling capacity up to a limit. |
| `ocpkg_package_proofs` | Typed [Pkg_bounds](../lib/pkg_bounds.ml) and its [interface](../lib/pkg_bounds.mli) | Worker and archive cursors, tar alignment, octal accumulation and PAX record ends. |
| `test_runtime_words` | Selected C functions and allocation guards from the native and embedded runtimes and `arc-unix` | Integer tags, slice bounds, allocation sizes, shadow stack growth, tracing decisions, Unix byte counts, file offsets, error codes and embedded arithmetic. |
| `test_sqlite3_ownership` | [SQLite C bindings](../packages/ports/sqlite3/sqlite3_stubs.c) | ARC ownership of column values, parameter names and backup handles and results. |
| `test_transport_words` | [HTTP/2](../packages/ports/nghttp2/h2_bounds.h) and [HTTP/3](../packages/ports/webs-http3/h3_bounds.h) callback helpers | Header budgets, DATA ranges, write tails, timers and WebTransport heartbeat decoding. |
| `test_lsquic_proofs` | [Pinned LSQUIC](../packages/ports/webs-http3/build_native.sh) and the connector decoder | Packet numbers, varint widths, tag placement and stream ID recovery from the encoded word. |
| `test_transfer_proofs` | [Handwritten loop and ownership rules](../tests/library_proofs.smt2) | Preservation of the stated bounds, progress and ownership invariants for an arbitrary step. |
| `test_worker_proofs` | [Handwritten worker rules](../tests/worker_proofs.smt2) | Domain index allocation, thread-local reference accounting, fiber deadlines, worker slot conservation and unsigned frame lengths. |

### Typed OCaml

The [test](../tests/ocpkg/stdlib_proofs.py) copies the shipped implementation
and interface into an isolated workspace and runs `ocpkg prove` at 63 and
31 bits. It checks each postcondition and rejects any unproved obligation.
It also tries three changes in the temporary copy. Adding the offset to
the length before checking the range can wrap. Selecting the larger copy
length can exceed a buffer. Doubling a capacity before comparing it to the
limit can wrap. Each change must yield a counterexample on each target.
The HTTP/2 write path uses `valid_nonempty`, which calls `valid`. Breaking
the latter also blocks the caller proof on both targets. The
`stage_stdlib_proofs` target repeats the test using the self-hosted
Stage 2 package tool.

Bulk operations, buffered channels, Marshal, domain-local storage,
`Unix.check_transfer`, the `Lwt_io` read functions and the HTTP ports
use these helpers. Their callers must still supply
valid capacities and ordered cursors. Checking an embedded integer width
does not require the embedded backend to implement file I/O or Marshal.

[The package test](../tests/ocpkg/pkg_proofs.py) runs the same two targets
on the four functions used by [the tar reader](../lib/pkg_archive.ml) and
[worker IPC](../lib/pkg_parallel.ml). A successful advance is exact and
in range. An incomplete frame leaves the buffer untouched. A successful
write must also advance its offset. Mutations exercise a wrapping length,
an extra padding block, an octal digit omitted from the overflow check and
a rejected record ending exactly at the buffer boundary. The self-hosted
target is `stage_package_proofs`.

[The caller test](../tests/ocpkg/package_callers.py) checks the actual
worker and archive sources at both widths. Eight preconditions cover
partial writes, incoming frames, the archive byte count, alignment, octal
digits and PAX record ends. In the worker, a byte-string length or a guard
on the number of bytes available supplies the bound. The archive reader
checks the digit range, accumulated value and header indices before the
corresponding arithmetic. Weakening a guard in a temporary copy removes
the proof even with a warm cache. Run `ocpkg_package_callers` or
`stage_package_callers` through Ninja. System calls, Marshal payloads and
archive parsing have separate integration tests.

### Integer operations in C

[The adapter](../tests/c_words.py) translates Clang's typed expressions,
including promotions, casts and short-circuit evaluation, into bit vectors.
It accepts initialized locals, guarded returns, fixed searches over constant
tables, bounded byte loops and a conditional division trap. Unsupported
syntax in a selected expression fails the test. The
[specification](../tests/runtime_words.smt2) checks both the returned word
and arithmetic definedness, including shift counts, signed overflow and
division by zero. It assumes the supported LP64 and ARM ILP32 layouts,
two's complement, low-bit narrowing and arithmetic signed right shift.

- [Native ARC](../runtime/arc_internal.h) checks integer tags and compares
  the slice predicate against an addition widened to 65 bits. It checks
  the pointer bit test, which tags skip tracing and when a raw array
  needs a scan. The [scan count](../runtime/arc.h) drops the weak-target bit
  only when the block cannot hold 32,768 fields. Pointer provenance remains
  an assumption.
- [Allocation](../runtime/primitives.c) checks the first rejection
  condition in `arc_alloc_bytes` and `arc_alloc_array`. A 68-bit reference
  calculation covers all 64-bit lengths, including the 16-byte header
  pinned by [the ABI](../runtime/arc.h) and a string's zero terminator.
  For every 32-bit total size, the slab check reads both class tables,
  unrolls the fixed search, checks each index, and proves first fit or
  the large-object marker. Large allocations round up to the smallest
  fitting multiple of 16 KiB. The checks stop before memory allocation.
- The [reachable-word calculation](../runtime/primitives.c) counts one
  16-byte ARC header plus the payload rounded up to whole words. Its
  intermediate addition is wide enough for every 32-bit byte size.
  Traversal, cycle detection and the final sum are outside this check.
- [Fiber shadow stacks](../runtime/fiber.c) check the required slot count
  against a 68-bit byte size. Starting with a valid stack, an oversized
  push is rejected. Growth starts at 16 KiB. Every step below the requested
  capacity increases the number of slots and keeps the allocation size
  representable. These checks assume valid stack pointers.
- [Unix stubs](../packages/ports/arc-unix/unix_stubs.c) check signed C
  descriptor round trips, the range of file offsets, full-width byte
  counts and the negative errno convention. The assumed OS results are
  a nonnegative descriptor for open, a count up to the request for read
  or write, or `-1` with a positive `errno` on failure. The check leaves
  `errno` unconstrained on success and includes descriptor zero.
- [Embedded helpers](../runtime/embedded/ocamlcc_embedded.h) check the
  31-bit payload representation, arithmetic, bit operations, masked shifts,
  comparisons and exact division traps. The signed C result of dividing
  the smallest OCaml integer by `-1` fits in 32 bits before retagging.

To inspect the actual SMT input, run
`python3 tests/runtime_words.py --export build/runtime-words.smt2`.
The checks trust Clang, the translation and Z3. They cover the selected
expressions. Memory validity, compiler code generation and OS behavior
remain assumptions.

### SQLite ownership

Run `ninja test_sqlite3_ownership` with Clang, SQLite development headers
and Z3. [The checker](../tests/sqlite3_ownership.py) starts at the C entry
points for `column`, `column_text`, `column_blob`, `column_name`,
`column_decltype`, `bind_parameter_name` and the five backup operations.
It follows the getter wrappers, `Val_string_option` and `Val_rc` through
Clang's syntax trees. It explores both outcomes of guards and every switch
arm, including combinations that scalar conditions might rule out.

For any heap block, the number of references acquired by allocation and
retain must equal the number transferred to the caller and to owning
fields reachable from the result. Each allocation has a fresh identity.
Borrowed arguments may alias. A copied string already owns one reference,
whereas storing a borrowed database in the backup requires a retain.
Immediates cost no references. The test reparses a temporary C copy with
an extra retain at each entry point and requires a counterexample for each.
To inspect the queries, use
`python3 tests/sqlite3_ownership.py --export build/sqlite3-ownership.smt2`.

This checks acyclic result construction under the allocator, boxing,
buffer and native helper assumptions listed in the checker. Unsupported
operations in the selected bodies fail the check. The proof assumes
valid memory and successful allocation. SQLite's own resources, callback
lifetimes and exception payloads are outside its scope.

The [backup contract](../packages/contracts/sqlite3/5.4.2/sqlite3.Backup.mlc)
separately checks callers. `init` borrows the databases and opens a backup.
`step`, `remaining` and `pagecount` borrow it. `finish` consumes it.
Keep both databases open through cleanup. The contract language currently
checks the individual calls and cannot enforce that cross-handle lifetime.
Compiler diagnostics retain the native assumptions even when the ARC
check succeeds. `ninja ocpkg_sqlite3_callbacks` exercises the actual SQLite
library and checks live ARC blocks after repeated reads and copies.

### HTTP connectors and LSQUIC

[The transport checks](../tests/transport_words.smt2) compare decoded
header lengths with 66-bit sums. The nghttp2 adapter charges 32 bytes
per field and limits each DATA payload to 24 bits. For every short write
of an unpadded frame, including a partial nine-byte header, an arbitrary
position in the queued suffix maps back to the correct input byte.
See [RFC 9113 §4.1](https://www.rfc-editor.org/rfc/rfc9113.html#section-4.1)
and [§6.5.2](https://www.rfc-editor.org/rfc/rfc9113.html#section-6.5.2).

The LSQUIC connector accepts at most 96 fields and 32 KiB of decoded
headers. Its timer rounds positive microseconds up to milliseconds and
caps the delay at 200 ms. A heartbeat has a 1, 2, 4 or 8 byte prefix
and four payload bytes. The check of `h3_ping_id` takes an arbitrary
length and arbitrary first eight bytes. The translator unrolls the C loop
and checks that it stops within that window. Each executed load must also
be within the supplied length. An independent specification extracts the
payload bits for each width, including non-minimal encodings. The result is
four times the Quarter Stream ID for a valid heartbeat. An invalid length
or a value above 60 bits returns `UINT64_MAX` before session lookup.
See [RFC 9000 §16](https://www.rfc-editor.org/rfc/rfc9000.html#section-16)
and [RFC 9297 §2.1](https://www.rfc-editor.org/rfc/rfc9297.html#section-2.1).

The optional [upstream check](../tests/lsquic_words.smt2) lowers
`is_valid_packno`, `vint_val2bits`, `vint_size` and `vint_bits2shift` from
the actual pinned headers. It also extracts the word initialized by
`vint_write` and passes its mathematical network-order bytes to the
translated heartbeat decoder. [A compiled fixture](../tests/lsquic_varint.c)
exercises the actual byte swap, copy and LSQUIC reader, including truncated
prefixes. The Z3 checks assume valid backing storage and a correct
network-order copy. They exclude socket operations, session selection,
protocol error handling, TLS and the rest of the upstream library.

To inspect the generated transport queries, run
`python3 tests/transport_words.py --export build/transport-words.smt2`.

### Loop and ownership models

Each rule has a counterexample query that must be unsatisfiable and a
deliberate mutation that must be satisfiable. The runner checks both word
widths. The rules model the array concatenation length and seed, buffered
copy and refill policy, bounded Marshal buffer growth, and the shrinking
remainder of an exact transfer. Zero progress ends that transfer. The
model makes no claim that a blocked syscall will return.

For an overlapping array copy, the induction step preserves an arbitrary
destination cell against a snapshot of the source. A second rule accounts
for one mortal child when replacing a borrowed field. The embedded worklist
rule accounts for one pending decrement and any outgoing edges of a newly
retired block. The models assume valid input state, serialized operations,
and adequate storage for counts. The C and OCaml loops themselves are
outside this translation. See also the [ARC rules](ownership-proofs.md).

The domain models assume a valid free list, a serialized index allocation
and an independent root per OS thread. They check that an assigned index
cannot collide with another live index, that replacing a root retains a
possibly aliased value before releasing its predecessor, and that growth
can accommodate a key created in a different domain. The output model
counts buffered and committed bytes under the channel lock. The worker
model distinguishes borrowing a caller's slot from consuming a pipe token,
including rollback when the worker cannot start. A separate rule checks
that masking a signed 32-bit frame header before narrowing gives the exact
unsigned length and preserves the suffix of a complete frame.

The fiber model checks saturating deadline arithmetic on nonnegative native
timestamps and a poll delay rounded up to milliseconds. The scheduler uses
the standard library's minimum priority queue to wake expired sleepers
in deadline order. `test_fiber_wait` holds off polling until three timers
are overdue and checks their actual wake order. These individual rules
leave the heap implementation, scheduler liveness and data races outside
the proof.

## Integration checks

```sh
ninja -j1 test_raw_write asan_raw_write ocpkg_arc_unix ocpkg_arc_lwt_unix
ninja -j1 test_host_pkg_parallel_test test_host_pkg_vendor_test
ninja -j1 test_fiber_wait test_fiber_test asan_fiber_test
ninja -j1 test_transport_bounds asan_transport_bounds ocpkg_nghttp2 ocpkg_webs_http2
python3 tools/stdlib_regressions.py bulk_ops channels domain_local marshal_graph marshal_hardening
```

The raw-write fixture replaces only the platform write call. It checks the
remaining slice after a partial write and distinguishes zero progress
(`Sys_error` with `EIO`) from an OS error. The package tests use real pipes
and files to exercise invalid slices, empty reads, partial reads, EOF and
refill boundaries.

The worker test forces descriptor exhaustion in an isolated subprocess
and reuses the pool after pipe creation fails. The domain test exercises
initializers, exit hooks, concurrent indices and output through a shared
channel. The HTTP/2 smoke tests use libnghttp2. On Apple Silicon macOS,
`ninja -j1 ocpkg_webs_http3` also builds the [native listener](../packages/ports/webs-http3/README.md)
and checks TLS setup, cancellation and listener lifetime.

With Python `aioquic` installed, `ninja -j1 ocpkg_webs_http3_loopback`
uses the listener's ephemeral localhost certificate to verify a real
connection. It sends a request exactly at the body limit and another one
byte over, then checks WebTransport heartbeat echoes using each of the
four prefix widths. This optional test talks only to the loopback listener.

### Handle contracts

`test_library_proofs` also runs `ocpkg_library_contracts` and
`test_host_resource_analysis_test`. These use static analysis independently
of Z3. The former checks [unix.mli](../packages/ports/arc-unix/unix.mli)
against the implementation as a root package and exercises importing callers,
including use after close. The latter checks the typed guard on the result of
`arc_unix_openfile`. A descriptor enters the ownership state only on the
nonnegative branch. A different variable, an unchecked result or a test that
rejects zero cannot establish the same ownership guarantee. Every returning
path of an opener must transfer ownership. Returning an integer or a borrowed
handle on a fallback path fails that check. Choosing one of two live
descriptors to close cannot satisfy a promise to close both. A final
argument bound by `function` has the same obligations as a named parameter.
A loop can borrow a handle on each iteration. Its back edge must keep
the live handles available for the next iteration.

The same sign rule applies to `Unix.socket`. Operations such as `bind`,
`connect`, `listen`, file positioning and socket configuration borrow the
descriptor. [The HTTP/2 test](../tests/ocpkg/http2_contracts.py) checks the
non-null pointer test in `Nghttp2.create`, the wrapper's handle field and
its release by `destroy`. Mutating the constructor, borrow or destructor
also changes the verdict for a protected caller. The analysis trusts
the native resource roles in [Ccalls](../lib/ccalls.ml).

[The handle tests](../tests/ocpkg/handle_contracts.py) load sparse third-party
contracts offline. A Curl easy handle and a multi handle have independent
owners. A transfer loop can borrow a captured multi handle while preserving
ownership on the recursive call. A partial borrow consumed by
`Option.iter` has a bounded lifetime. Returning the same partial
application can leak the handle. `Sqlite3.prepare` borrows a database
and creates an owned statement. `finalize` releases the statement.
`db_close` can report a busy database, so the pack makes no unconditional
close claim for it. The report lists the native operations assumed for
these packages. The checks cover these ownership rules, leaving protocol
ordering and the behavior of the foreign libraries outside the model.
