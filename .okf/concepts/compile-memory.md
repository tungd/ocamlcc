---
type: Concept
title: Compile-time memory benchmarks
description: Frozen compile inputs and process RSS measurements for the host and Stage 2 toolchains.
tags: [compiler, performance, memory, bootstrap]
status: draft
generated:
  by: codex/1
  at: 2026-12-10T09:08:30Z
sources:
  - id: runner
    resource: ../tools/compile-memory.py
    title: Sequential compile-memory benchmark runner
  - id: checkpoints
    resource: ../lib/compile_profile_stub.c
    title: Compiler memory and monotonic time checkpoints
---

# Workloads

| Case | Work compiled in the measured process |
|---|---|
| `single-occ` | Generated OCaml 5.5 compiler-libs parser compiled to QBE SSA. |
| `multi-occ` | Frozen ocamlcc compiler library sources built as a static archive in one `occ` process with embedded QBE and the unit cache disabled. |
| `multi-ocpkg` | A cold `ocpkg build -j1` of 24 dependent library units and one executable entry point. Each library unit exports 96 functions. The runner checks the program's output outside the timed build. |

Each workload runs with both host OCaml and Stage 2 ARC binaries. The fixture
captures source files, compiler-libs interfaces, and common link inputs once.
Each run directory contains the exact executable copies and fingerprints, the
fixture manifest fingerprint, commands, logs, and individual measurements.[^runner]

`--workload multi-occ-ppx` runs the compiler-library workload through an
identity PPX to measure prepared AST retention. `--host-bin`, `--stage2-bin`,
and `--qbe` select saved executable copies for repeat comparisons.[^runner]

# Reproduce a comparison

Build and measure each candidate sequentially on the same machine. Keep the
prepared fixture for all candidates and use a new output directory per run.

```sh
ninja -j1 toolchain bootstrap_ocpkg
python3 tools/compile-memory.py prepare build/compile-memory/fixture
python3 tools/compile-memory.py run build/compile-memory/fixture build/compile-memory/before
# Build the next compiler with the same Ninja command, then run:
python3 tools/compile-memory.py run build/compile-memory/fixture build/compile-memory/after
```

`summary.json` reports median wall seconds and peak RSS in bytes from three
cold runs by default. `result.json` holds individual data. The peak comes
from `/usr/bin/time -l` on macOS and `/usr/bin/time -v` on Linux. Use the same
profiling setting on both sides of a comparison.[^runner]

`OCC_MEMORY_PROFILE=1` adds checkpoints to standard error with current RSS,
process `ru_maxrss`, and monotonic time at parse, typing, Lambda, ANF, ARC,
code generation, and SSA emission. The `occ build` driver also records
planning, assembly, and collection. The Stage 2 rows include live ARC
header and payload bytes, active slabs, calling-thread magazine slots,
and cycle-collector roots. ARC counters are `-1` under host OCaml. A
checkpoint's peak RSS is a process high-water mark and carries earlier peaks
forward. RSS can also include allocator pages, QBE memory, and other memory
outside live ARC objects.[^checkpoints]

# Baseline build observations

The instrumented bootstrap compared 480 Stage 2 and Stage 3 SSA and assembly
files on macOS ARM64 with zero differences. During the cold Stage 2 package
tool build, a one-second sample found 71 of 78 main-thread samples under
`Sha256.file` while `Build_units` fingerprinted dependency sidecars and their
objects. This sample measures where CPU time was spent during the observation.
The RSS runs measure the compile processes separately.

# Instrumented baseline

One cold run per toolchain and workload on macOS ARM64. The frozen parser's
SHA-256 was `966597fd1254ae6ee8067b5a5079f46e9a15d3216103507ba9d764a08ff6f13c`.
Raw logs and phase checkpoints are in `build/compile-memory/before/`.

| Toolchain | Workload | Peak RSS (bytes) | Wall time (s) |
|---|---|---:|---:|
| Host | `single-occ` | 298,418,176 | 2.636416 |
| Host | `multi-occ` | 356,909,056 | 39.470178 |
| Host | `multi-ocpkg` | 68,304,896 | 6.028218 |
| Host | `multi-occ-ppx` | 390,037,504 | 43.067331 |
| Stage 2 | `single-occ` | 323,321,856 | 14.116014 |
| Stage 2 | `multi-occ` | 362,528,768 | 47.000606 |
| Stage 2 | `multi-ocpkg` | 69,304,320 | 92.913745 |
| Stage 2 | `multi-occ-ppx` | 460,554,240 | 58.840618 |

Host parser RSS rose from 211,959,808 bytes at code generation to
298,336,256 after formatting SSA. The Stage 2 parser hit its process peak
during code generation. That checkpoint recorded 202,392,730 live ARC
bytes, 3,567 slabs, 139 local magazine slots, and 4,014,201 cycle roots.

For `Embedded_c` in `multi-occ`, RSS increased by 139,935,744 bytes on
host and 143,343,616 bytes on Stage 2 between the SSA and embedded QBE
assembly checkpoints. Stage 2's active slab count stayed constant
through that interval.

# Streaming SSA emission

The production pipeline writes QBE data and function text directly to its
output channel. Sealed summaries compute the implementation digest through
a temporary file so both the digest input and final SSA can be streamed.
`build/compile-memory/stream-final/` records the paired runs on the same
fixture, with one cold run per row. The Stage 2 tools were rebuilt with
the same Stage 1 compiler and the baseline's stdlib and compiler-libs.

| Toolchain | Workload | Before RSS (bytes) | After RSS (bytes) | RSS change (bytes) | Before (s) | After (s) |
|---|---|---:|---:|---:|---:|---:|
| Host | `single-occ` | 298,418,176 | 212,418,560 | −85,999,616 | 2.636416 | 2.583112 |
| Host | `multi-occ` | 356,909,056 | 330,006,528 | −26,902,528 | 39.470178 | 38.703954 |
| Host | `multi-ocpkg` | 68,304,896 | 68,567,040 | +262,144 | 6.028218 | 5.874464 |
| Host | `multi-occ-ppx` | 390,037,504 | 364,150,784 | −25,886,720 | 43.067331 | 42.384274 |
| Stage 2 | `single-occ` | 323,321,856 | 323,387,392 | +65,536 | 14.116014 | 15.028996 |
| Stage 2 | `multi-occ` | 362,528,768 | 356,515,840 | −6,012,928 | 47.000606 | 54.728010 |
| Stage 2 | `multi-ocpkg` | 69,304,320 | 68,632,576 | −671,744 | 92.913745 | 89.571412 |
| Stage 2 | `multi-occ-ppx` | 460,554,240 | 456,572,928 | −3,981,312 | 58.840618 | 68.386583 |

The parser SSA matched byte for byte on both toolchains. The four
compiler-library comparisons each matched all 110 SSA and assembly files.
Both package executables printed the fixture's expected result. All 25
export summaries per toolchain matched in symbol stamps and export facts,
and each summary's CMI digest matched its own interface file.

Stage 2 parser RSS at the SSA checkpoint fell from 255,950,848 to
237,469,696 bytes, with the process high-water mark occurring earlier in
code generation. The focused host tests also passed for sealed output and
errors before emission.

[^runner]: The runner freezes inputs, captures tool identities, and saves cold build receipts.
[^checkpoints]: The compiler stub reads monotonic time and OS and runtime counters without collecting.
