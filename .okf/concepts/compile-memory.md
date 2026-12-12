---
type: Concept
title: Compile-time memory benchmarks
description: Frozen compile inputs and process RSS measurements for the host and Stage 2 toolchains.
tags: [compiler, performance, memory, bootstrap]
status: draft
generated:
  by: codex/1
  at: 2026-12-10T09:15:00Z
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
| `multi-ocpkg` | A cold `ocpkg build` of 24 dependent library units and one executable entry point. Each library unit exports 96 functions. The runner checks the program's output outside the timed build. |

Each workload runs with both host OCaml and Stage 2 ARC binaries. The fixture
captures source files, compiler-libs interfaces, and common link inputs once.
Each run directory contains the exact executable copies and fingerprints, the
fixture manifest fingerprint, commands, logs, and individual measurements.[^runner]
The benchmark checks the full fixture inventory and its file hashes before
building. It selects the staged runtime, stdlib, and QBE and gives each
package run a fresh cache.[^runner]

`--workload multi-occ-ppx` runs the compiler-library workload through an
identity PPX to measure prepared AST retention. `--host-bin`, `--stage2-bin`,
and `--qbe` select saved executable copies for repeat comparisons.[^runner]

`prepare --package-units N --package-functions M FIXTURE` freezes a package
with a different number of units or exports. Use one fixture for the entire
comparison so the input bytes stay fixed.[^runner]

# Reproduce a comparison

The historical package measurements below used `-j1`. The runner now uses
the normal package job count and records any `OCPKG_JOBS` override in
`run.json`. Peak RSS for a process does not sum concurrent worker memory.
Compare runs with the same job settings.

Build and measure each candidate sequentially on the same machine. Keep the
prepared fixture for all candidates and use a new output directory per run.

```sh
ninja toolchain bootstrap_ocpkg
python3 tools/compile-memory.py prepare build/compile-memory/fixture
python3 tools/compile-memory.py run build/compile-memory/fixture build/compile-memory/before
# Build the next compiler with the same Ninja command, then run:
python3 tools/compile-memory.py run build/compile-memory/fixture build/compile-memory/after
```

`summary.json` reports median wall seconds and peak RSS in bytes from three
cold runs by default. `result.json` holds individual data. The peak comes
from `/usr/bin/time -l` on macOS and `/usr/bin/time -v` on Linux. Use the same
profiling setting on both sides of a comparison.[^runner]

`checkpoint_peak_rss_bytes` is the largest `ru_maxrss` from the compiler's
own checkpoints. It can differ from the timed command's RSS when a build
runs QBE, an assembler, or a linker in a child process.[^runner]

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

# QBE function arenas

The standalone `qbe_lib` probe compiled `Embedded_c`, `Anf`, `Embedded_c`
again, then the parser in the same process. Peak RSS fell from 263,405,568
to 195,100,672 bytes. After the final call, resident memory fell from
256,999,424 to 195,100,672 bytes and malloc bytes in use fell from 584,208
to 29,136. The parser assembly matched byte for byte. The probe receipts
are in `build/compile-memory/{stream-final-build,qbe-arena-build}/qbe-probe.log`.

The paired compiler runs compare streaming SSA alone with streaming SSA
plus the QBE arena and reset changes. The after-run records are in
`build/compile-memory/qbe-arena/`.

| Toolchain | Workload | Before RSS (bytes) | After RSS (bytes) | RSS change (bytes) | Before (s) | After (s) |
|---|---|---:|---:|---:|---:|---:|
| Host | `single-occ` | 212,418,560 | 212,271,104 | −147,456 | 2.583112 | 2.449398 |
| Host | `multi-occ` | 330,006,528 | 204,242,944 | −125,763,584 | 38.703954 | 36.764804 |
| Host | `multi-ocpkg` | 68,567,040 | 69,173,248 | +606,208 | 5.874464 | 5.372153 |
| Host | `multi-occ-ppx` | 364,150,784 | 219,496,448 | −144,654,336 | 42.384274 | 39.409160 |
| Stage 2 | `single-occ` | 323,387,392 | 323,518,464 | +131,072 | 15.028996 | 11.757263 |
| Stage 2 | `multi-occ` | 356,515,840 | 220,987,392 | −135,528,448 | 54.728010 | 43.595864 |
| Stage 2 | `multi-ocpkg` | 68,632,576 | 69,320,704 | +688,128 | 89.571412 | 79.884883 |
| Stage 2 | `multi-occ-ppx` | 456,572,928 | 359,972,864 | −96,600,064 | 68.386583 | 51.839478 |

The paired parser SSA and compiler-library SSA and assembly matched on
both toolchains, including the PPX case. Both package executables returned
the expected result and the 25 export summaries per toolchain matched
after checking each CMI digest against its own interface. The embedded
QBE recovery test reproduced a crash after a malformed function before
the reset change and passed after it. Targeted long-branch, cold-layout,
and signed-division tests passed.

## Returning arena pages to the OS

The malloc-backed function arenas left resident pages in the allocator
after each function. The page-backed arenas release used chunks with
`munmap` on macOS and Linux. Within one assembly input they reuse one
zeroed 64 KiB chunk, including its header. The embedded reset releases
that chunk too. Systems without anonymous mapping use the heap allocator.

The same standalone four-input probe measured these differences. Total
times come from the process receipts and include startup and output.

| Arena backing | Peak RSS (bytes) | RSS after the final call (bytes) | Malloc bytes in use after the final call | Wall time (s) |
|---|---:|---:|---:|---:|
| Heap | 195,100,672 | 195,100,672 | 29,136 | 1.914214 |
| Anonymous mappings | 139,657,216 | 3,735,552 | 29,136 | 1.966301 |

The 12,739,469-byte parser assembly matched byte for byte. The probe logs
are `build/compile-memory/qbe-arena-build/qbe-probe.log` and
`build/compile-memory/qbe-page-pilot/probe.log`.

# Frontend and IR lifetimes

The frontend extracts the typed metadata inside the translation scope.
The pipeline prepares export facts before ARC transformation, and the
code generator takes only the ANF fields it consumes. The paired records
are in `build/compile-memory/lifetime/`, against the QBE-arena run above.

| Toolchain | Workload | Before RSS (bytes) | After RSS (bytes) | RSS change (bytes) | Before (s) | After (s) |
|---|---|---:|---:|---:|---:|---:|
| Host | `single-occ` | 212,271,104 | 209,043,456 | −3,227,648 | 2.449398 | 2.447982 |
| Host | `multi-occ` | 204,242,944 | 205,111,296 | +868,352 | 36.764804 | 39.397656 |
| Host | `multi-ocpkg` | 69,173,248 | 68,747,264 | −425,984 | 5.372153 | 5.909147 |
| Host | `multi-occ-ppx` | 219,496,448 | 243,843,072 | +24,346,624 | 39.409160 | 42.199323 |
| Stage 2 | `single-occ` | 323,518,464 | 283,951,104 | −39,567,360 | 11.757263 | 14.756836 |
| Stage 2 | `multi-occ` | 220,987,392 | 253,427,712 | +32,440,320 | 43.595864 | 54.241023 |
| Stage 2 | `multi-ocpkg` | 69,320,704 | 67,616,768 | −1,703,936 | 79.884883 | 103.888097 |
| Stage 2 | `multi-occ-ppx` | 359,972,864 | 385,564,672 | +25,591,808 | 51.839478 | 59.162556 |

The Stage 2 parser ARC checkpoint held 151,317,353 live ARC bytes versus
158,715,084 before. Its code generation checkpoint held 3,455 active
slabs versus 3,567 before. Paired parser SSA and the multi-unit SSA and
assembly matched, as did the package export facts and executable output.

# Prepared PPX snapshots

The driver now keeps artifact paths and lazy fingerprints. Dependency
scanning, typechecking, and header generation each decode the prepared
snapshot when needed. The paired records are in `build/compile-memory/ppx/`,
against the lifetime run above.

| Toolchain | Workload | Before RSS (bytes) | After RSS (bytes) | RSS change (bytes) | Before (s) | After (s) |
|---|---|---:|---:|---:|---:|---:|
| Host | `single-occ` | 209,043,456 | 208,683,008 | −360,448 | 2.447982 | 5.501312 |
| Host | `multi-occ` | 205,111,296 | 220,364,800 | +15,253,504 | 39.397656 | 47.384008 |
| Host | `multi-ocpkg` | 68,747,264 | 68,993,024 | +245,760 | 5.909147 | 6.586419 |
| Host | `multi-occ-ppx` | 243,843,072 | 229,539,840 | −14,303,232 | 42.199323 | 40.431108 |
| Stage 2 | `single-occ` | 283,951,104 | 283,934,720 | −16,384 | 14.756836 | 11.933017 |
| Stage 2 | `multi-occ` | 253,427,712 | 220,020,736 | −33,406,976 | 54.241023 | 41.720139 |
| Stage 2 | `multi-ocpkg` | 67,616,768 | 69,091,328 | +1,474,560 | 103.888097 | 64.840822 |
| Stage 2 | `multi-occ-ppx` | 385,564,672 | 305,889,280 | −79,675,392 | 59.162556 | 42.306026 |

Stage 2 live ARC bytes at the identity-PPX planning checkpoint fell from
30,902,747 to 408,292. The host lifetime test confirms a decoded tree can
be collected and the same snapshot reopened. Compiler-library SSA and
assembly matched in all four comparisons. The native PPX and package PPX
tests passed.

# Unit-scoped export facts

Builds retain paths to completed unit summaries, and lowering decodes
and memoizes only the exports it needs for the current unit. Archives
retain encoded rows by unit. Frontend cleanup clears delayed checks,
type abbreviation expansions, translation state and persistent interfaces.
The records in `build/compile-memory/imports/` pair with the PPX snapshot run.

| Toolchain | Workload | Before RSS (bytes) | After RSS (bytes) | RSS change (bytes) | Before (s) | After (s) |
|---|---|---:|---:|---:|---:|---:|
| Host | `single-occ` | 208,683,008 | 208,748,544 | +65,536 | 5.501312 | 2.207740 |
| Host | `multi-occ` | 220,364,800 | 188,121,088 | −32,243,712 | 47.384008 | 35.437465 |
| Host | `multi-ocpkg` | 68,993,024 | 68,435,968 | −557,056 | 6.586419 | 5.515069 |
| Host | `multi-occ-ppx` | 229,539,840 | 197,935,104 | −31,604,736 | 40.431108 | 35.678226 |
| Stage 2 | `single-occ` | 283,934,720 | 283,983,872 | +49,152 | 11.933017 | 11.072081 |
| Stage 2 | `multi-occ` | 220,020,736 | 256,557,056 | +36,536,320 | 41.720139 | 42.366328 |
| Stage 2 | `multi-ocpkg` | 69,091,328 | 68,386,816 | −704,512 | 64.840822 | 67.895506 |
| Stage 2 | `multi-occ-ppx` | 305,889,280 | 245,727,232 | −60,162,048 | 42.306026 | 50.096806 |

In Stage 2 `multi-occ`, the maximum live ARC bytes sampled after collection
fell from 3,804,846 to 3,307,088. The parser SSA matched on both toolchains.
The multi-unit SSA changes only reordered consecutive ARC retains, with the
same operands and heap checks in each group. Package summaries and executable
output matched. The host tests passed for reusable archive summaries, inline
facts, separate providers, a source-built stdlib, and incremental packages.

# ARC collection at unit boundaries

Explicit collection drains the calling thread's slab magazines. The
collector releases oversized root-vector mappings, and serial `ocpkg`
collects after each freshly compiled unit. The paired default-fixture
records are in `build/compile-memory/arc-drain/`.

| Toolchain | Workload | Before RSS (bytes) | After RSS (bytes) | RSS change (bytes) | Before (s) | After (s) |
|---|---|---:|---:|---:|---:|---:|
| Host | `single-occ` | 208,748,544 | 208,502,784 | −245,760 | 2.207740 | 2.082678 |
| Host | `multi-occ` | 188,121,088 | 191,873,024 | +3,751,936 | 35.437465 | 35.218426 |
| Host | `multi-ocpkg` | 68,435,968 | 68,812,800 | +376,832 | 5.515069 | 5.706062 |
| Host | `multi-occ-ppx` | 197,935,104 | 252,116,992 | +54,181,888 | 35.678226 | 36.220774 |
| Stage 2 | `single-occ` | 283,983,872 | 284,016,640 | +32,768 | 11.072081 | 10.984971 |
| Stage 2 | `multi-occ` | 256,557,056 | 305,070,080 | +48,513,024 | 42.366328 | 42.135921 |
| Stage 2 | `multi-ocpkg` | 68,386,816 | 68,878,336 | +491,520 | 67.895506 | 65.599716 |
| Stage 2 | `multi-occ-ppx` | 245,727,232 | 283,115,520 | +37,388,288 | 50.096806 | 42.883744 |

In Stage 2 `multi-occ`, the maximum magazine occupancy at collection
checkpoints fell from 165 slots to zero. The RSS crest occurred at
`Codegen_expr` assembly both times. Those assembly checkpoints had 267
and 269 active ARC slabs, respectively. In the package workload the
compiler's own checkpoint peak dropped from 58,621,952 to 36,470,784 bytes.
The last Stage 2 package checkpoint recorded 93 slabs and 43 cycle roots.
The preceding run's last checkpoint had 435 slabs and 566,285 roots.
Emitted `occ` SSA and assembly matched. Both package executables passed the
fixture output check.

At the end of Stage 2 `multi-occ`, the 263 active slabs accounted for
17,235,968 bytes of slab capacity, with 3,022,032 live ARC bytes in the
process. Compiler-libs retains type environments and abbreviation graphs,
and compiled export metadata can outlive a unit. Bulk release of a unit
arena would require tracking and promoting these escapes while preserving
addresses used by ARC and C callers. The implemented lifetime boundaries
use prepared snapshots, decoded summaries scoped to one unit, and explicit
collection, which preserve those addresses.

The 57-unit package fixture has 56 dependent units with 160 functions each,
plus an executable entry point. It makes the compiler's own memory growth
visible alongside the timed command, which also invokes native tools. This
comparison includes all changes through the ARC slice.

| Toolchain | Baseline command peak (bytes) | ARC slice command peak (bytes) | Baseline process peak (bytes) | ARC slice process peak (bytes) | Baseline (s) | ARC slice (s) |
|---|---:|---:|---:|---:|---:|---:|
| Host | 91,914,240 | 92,487,680 | 43,925,504 | 38,289,408 | 18.709798 | 18.524054 |
| Stage 2 | 152,240,128 | 92,061,696 | 152,240,128 | 48,529,408 | 101.679118 | 96.238466 |

The last Stage 2 checkpoint recorded 4,144,556 live ARC bytes, 172 slabs,
and 43 cycle roots. The baseline's last checkpoint had 91,985,347 live
bytes, 1,568 slabs, and 2,200,245 roots. Both package executables produced
the expected output. All 57 summaries per toolchain matched after checking
each summary's CMI digest against its own interface. The records are in
`build/compile-memory/before-large-package/` and `build/compile-memory/arc-large-package/`.

# Final measurements

One cold run per case on macOS ARM64. The final run used the host binaries
from the test build and the verified Stage 2 binaries from Ninja. The ARC
slice is included to show the change from the final QBE page-backed arenas
in the full compiler. All columns use the same fixture and profiling setting.

| Toolchain | Workload | Baseline RSS (bytes) | ARC slice RSS (bytes) | Final RSS (bytes) | Baseline (s) | ARC slice (s) | Final (s) |
|---|---|---:|---:|---:|---:|---:|---:|
| Host | `single-occ` | 298,418,176 | 208,502,784 | 208,388,096 | 2.636416 | 2.082678 | 2.433014 |
| Host | `multi-occ` | 356,909,056 | 191,873,024 | 173,195,264 | 39.470178 | 35.218426 | 37.838867 |
| Host | `multi-ocpkg` | 68,304,896 | 68,812,800 | 67,846,144 | 6.028218 | 5.706062 | 6.014181 |
| Host | `multi-occ-ppx` | 390,037,504 | 252,116,992 | 186,302,464 | 43.067331 | 36.220774 | 36.187104 |
| Stage 2 | `single-occ` | 323,321,856 | 284,016,640 | 283,967,488 | 14.116014 | 10.984971 | 11.295168 |
| Stage 2 | `multi-occ` | 362,528,768 | 305,070,080 | 184,565,760 | 47.000606 | 42.135921 | 43.845603 |
| Stage 2 | `multi-ocpkg` | 69,304,320 | 68,878,336 | 68,845,568 | 92.913745 | 65.599716 | 65.521359 |
| Stage 2 | `multi-occ-ppx` | 460,554,240 | 283,115,520 | 184,565,760 | 58.840618 | 42.883744 | 43.148443 |

The final Stage 2 compiler-library runs peaked during embedded QBE assembly
of `Embedded_c`. Their collection checkpoints recorded zero local magazine
slots. The last Stage 2 small-package checkpoint recorded 1,703,732 live ARC
bytes, 93 active slabs, and 43 cycle roots. The small-package process peaks
fell from 34,291,712 to 28,147,712 bytes on host and from 60,178,432 to
36,175,872 bytes on Stage 2. The timed commands, which also run native
tools, measured the peaks listed in the table.

## Final 57-unit package measurements

| Toolchain | Baseline command peak (bytes) | Final command peak (bytes) | Baseline process peak (bytes) | Final process peak (bytes) | Baseline (s) | Final (s) |
|---|---:|---:|---:|---:|---:|---:|
| Host | 91,914,240 | 92,487,680 | 43,925,504 | 38,305,792 | 18.709798 | 17.868228 |
| Stage 2 | 152,240,128 | 92,864,512 | 152,240,128 | 47,415,296 | 101.679118 | 96.629491 |

The final Stage 2 package's last checkpoint recorded 4,144,560 live ARC
bytes, 172 active slabs, 132 locally cached slots, and 43 cycle roots.
The full command measurement includes native assembly and linking.
The raw results and fixture and executable identities are in
`build/compile-memory/{before,final,before-large-package,final-large-package}/`.

# Verification

`ninja -j1 test_host test asan_test` exited 0 in 504.440532 seconds.
The Linux-only freestanding check skipped on macOS.

`ninja -j1 bootstrap` exited 0 in 523.902199 seconds. Stage 2 and Stage 3
matched across all 480 SSA and assembly files. The Stage 2 examples,
bindgen, and ASan/UBSan checks passed. The packaged Mach-O executables
differed only in the UUID, ad hoc code signature, and four debug-map
object paths and their timestamps.

`ninja -j1 bootstrap_ocpkg test_ppx_bootstrap` exited 0 in 558.016585 seconds.
The rebuilt package tool passed merged PPX argument and source invalidation,
Jsont deriving, warm-cache reuse, and source diagnostics. Command logs and
exit receipts are in `build/compile-memory/final-checks/`.

The four compiler-library runs produced byte-identical SSA and assembly
between the ARC slice and the final run. Against the original baseline,
parser SSA still matched byte for byte, and the compiler-library SSA
changes consisted of adjacent ARC retains moving within their group. The
same values and heap guards appeared in each group. Both final package
fixtures returned the baseline output and matched the baseline export
facts after checking each summary's CMI digest against its own interface.

# Package ecosystem regression check

On 2026-12-11, the 24-library-unit `multi-ocpkg` fixture ran three cold
builds per toolchain on macOS ARM64. The baseline used saved binaries from
`7891f3f`, and the package ecosystem run used `f8ba2be`. Both runs used
the same fixture, stdlib, runtime, and QBE. Every built program returned
the expected output.

| Toolchain | Baseline median peak RSS (bytes) | Updated median peak RSS (bytes) | Change (bytes) | Baseline median (s) | Updated median (s) |
|---|---:|---:|---:|---:|---:|
| Host | 69,091,328 | 68,747,264 | −344,064 | 4.894955 | 5.339269 |
| Stage 2 | 68,632,576 | 69,009,408 | +376,832 | 64.754742 | 64.462329 |

The fixture, executable hashes, individual results, and summaries are
under `build/ocpkg-ecosystem/{memory-fixture,memory-before,memory-after}/`.

[^runner]: The runner freezes inputs, captures tool identities, and saves cold build receipts.
[^checkpoints]: The compiler stub reads monotonic time and OS and runtime counters without collecting.
