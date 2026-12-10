---
type: Concept
title: Compile-time memory benchmarks
description: Frozen compile inputs and process RSS measurements for the host and Stage 2 toolchains.
tags: [compiler, performance, memory, bootstrap]
status: draft
generated:
  by: codex/1
  at: 2026-12-10T08:22:00Z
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

[^runner]: The runner freezes inputs, captures tool identities, and saves cold build receipts.
[^checkpoints]: The compiler stub reads monotonic time and OS and runtime counters without collecting.
