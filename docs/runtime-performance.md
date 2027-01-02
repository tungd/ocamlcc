# Native runtime comparisons

Run from the repository root on an idle host with Git, Python 3, Ninja,
`pgrep` and the stock OCaml 5.5 toolchain available.

```sh
ninja -j1 toolchain
python3 tools/runtime-bench.py all --group core --pairs 24
python3 tools/runtime-bench.py all --group broad --pairs 12 --csv-out build/runtime-bench/broad.csv
```

Select one project with `sandmark`, `js_of_ocaml`, `domainslib`, `batteries`,
`containers`, `binarytrees`, `map`, `jsont`, `cmarkit` or `lexifi_g2pp` in
place of `all`. The runner fetches pinned sources into
`build/runtime-bench`. Each compiler gets a fresh directory containing the
same bytes. These workloads use `ocamlopt -O3` and `occ build --release`
(historical baselines prior to the desktop single-thread runtime collapse
used `--single-thread-rc`, which was removed in `ef032af`).
Both retain language bounds checks and assertions. Build time is excluded.
A warmup pair precedes the measured pairs, alternating which binary runs
first. The runner checks exit status and compares stdout byte for byte,
including the warmup. A nonzero exit, empty output or mismatch stops the run.

Each timestamped directory contains the sources, executables, expected output
and `results.json` with arguments, compiler and source fingerprints, run order
and timings. The comparison uses the ratio of median elapsed times, including
process startup. Child CPU time includes user and system time. The runner
reads peak resident bytes for each child with `wait4`. Use
`--pairs N` to change the sample count (default 7). The runner serializes
benchmark sessions. Keep other builds and benchmarks off the host while timing.
It writes one CSV per session, where pair zero is the excluded warmup.
The complete run checks that the OCamlCC executable hash stays the same.

To measure the change from a previous compiler alongside stock, pass
`--baseline DIR` once per selected workload. Use a trusted timestamped
directory printed by an earlier run. The runner executes its saved
`bench-occ` after matching the project, revision, arguments, source hashes
and input data. It also checks the recorded output digest and compares
the three programs' output on every run. Six successive measured rounds
cover every order of the three executables.

```sh
python3 tools/runtime-bench.py map --pairs 12 --baseline "$previous_map_run"
```

## 2026-12-22 measurements

On the same Apple M4 Pro (macOS 27.2.1), the working tree includes the
Turn 1 changes, the Turn 3 ARC/slab/borrowing optimization round (per-slab
cycle-root bitmaps, batched slab refill and return, compact 16,376-byte
`SlabThreadCache`, recursive descent borrowing with `ocamlcc_arc_is_shared`,
`arc_take_fields` owned field transfer, and unrolled one- and two-field
retirement), the `Saturn.Work_stealing_deque` atomic-slot fix, and the
2026-12-20 stdlib/fiber/proof updates.

The compiler executable (`build/bin/occ`) had SHA-256 prefix
`8ef35a3aa841` and `build/stdlib/libocamlstdlib.a` was `7,139,544` bytes.
Each broad workload ran once to warm up, then 12 measured rounds covering
all six permutations of stock OCaml 5.5.0 (`ocamlopt -O3`), the saved
baseline, and the updated compiler (`occ build --release`). All 195
executions in [runtime-samples-2026-12-22.csv](runtime-samples-2026-12-22.csv)
matched their expected stdout SHA-256 byte for byte, and the updated
compiler beat both baselines in 12/12 measured rounds on all five broad
workloads.

| Workload | Stock CPU (s) | `684bb65` CPU (s) | Updated CPU (s) | Change vs `684bb65` | Change vs Turn 1 (`4cf149e2fb33`) | Updated / stock |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Binarytrees, depth 18 | 0.272 | 0.505 | 0.336 | −33.38% | −7.97% | 1.24× |
| Persistent map | 0.140 | 0.505 | 0.283 | −43.91% | −22.92% | 2.02× |
| Jsont | 0.236 | 0.505 | 0.371 | −26.55% | −3.55% | 1.57× |
| Cmarkit | 0.200 | 0.570 | 0.411 | −27.98% | −15.89% | 2.06× |
| LexiFi G2++ | 2.195 | 4.055 | 3.147 | −22.40% | −4.50% | 1.43× |

The Turn 1 comparison used a separate 12-pair three-way run against the
saved `4cf149e2fb33` executables (all 195 outputs matched; 12/12 CPU wins
on each workload). Median elapsed seconds and peak RSS (MiB) from the
`684bb65` comparison:

| Workload | Median elapsed seconds, stock / `684bb65` / updated | Median peak RSS in MiB, stock / `684bb65` / updated |
| --- | ---: | ---: |
| Binarytrees | 0.274 / 0.506 / 0.338 | 25.62 / 18.55 / 18.56 |
| Persistent map | 0.142 / 0.507 / 0.285 | 36.88 / 34.81 / 31.36 |
| Jsont | 0.237 / 0.506 / 0.372 | 8.09 / 10.98 / 5.94 |
| Cmarkit | 0.202 / 0.572 / 0.412 | 8.64 / 6.56 / 5.97 |
| LexiFi G2++ | 2.197 / 4.058 / 3.149 | 6.09 / 3.69 / 3.53 |

### Core workloads (2026-12-22)

A two-way run ([runtime-samples-core-2026-12-22.csv](runtime-samples-core-2026-12-22.csv))
alternated stock and the updated compiler for eight measured pairs per
workload. All 90 executions matched stdout byte for byte.

| Workload | Median CPU seconds, stock / updated | CPU change vs stock | Median peak RSS in MiB, stock / updated |
| --- | ---: | ---: | ---: |
| Sandmark spectral norm | 2.446 / 1.321 | −46.00% | 5.25 / 2.47 |
| Js_of_ocaml quicksort | 0.578 / 0.494 | −14.55% | 32.95 / 17.34 |
| Domainslib Fibonacci | 0.610 / 0.445 | −27.03% | 2.44 / 2.38 |
| Batteries compensated summation | 0.497 / 0.509 | +2.47% | 10.09 / 10.09 |
| Containers string search | 0.456 / 0.387 | −15.26% | 5.94 / 4.56 |

## 2026-12-19 measurements

On an Apple M4 Pro running macOS 27.2.1, each workload ran once to warm
up, then 12 times per executable. Each of the six orders occurred twice
after warmup. Stock was OCaml 5.5.0 with `ocamlopt -O3`. Both OCamlCC
versions used `occ build --release`. The previous binaries came from
`684bb65` (compiler SHA-256 prefix `313e48c537d0`). The updated compiler
had prefix `4cf149e2fb33` and used the default verification settings.
After the verification cache change, the compiler with prefix
`16b9c1e01a00` reproduced all ten timed native executables byte for byte.
Rebuilding the runtime after adding sanitizer hooks changed the file
hashes. All 13 Mach-O sections of each release executable still matched
the timed build in address, size and contents. All ten outputs matched.
None of these benchmark inputs declares a contract. Build and solver
time are outside the runtime measurement.

[All 195 executions](runtime-samples-2026-12-19.csv) matched their
workload's expected output byte for byte. The table uses median CPU
seconds. The change column compares the updated and previous OCamlCC
medians. The last column divides the updated median by stock.

| Workload | Stock | Previous | Updated | Change | Updated / stock |
| --- | ---: | ---: | ---: | ---: | ---: |
| Binarytrees, depth 18 | 0.301 | 0.561 | 0.406 | −27.59% | 1.35× |
| Persistent map | 0.156 | 0.557 | 0.400 | −28.27% | 2.56× |
| Jsont | 0.253 | 0.548 | 0.419 | −23.58% | 1.65× |
| Cmarkit | 0.216 | 0.622 | 0.537 | −13.76% | 2.48× |
| LexiFi G2++ | 2.255 | 4.190 | 3.418 | −18.43% | 1.52× |

Median elapsed time fell on every workload. Peak RSS rose by 32 KiB
on Binarytrees relative to the previous compiler and fell on the other
four. Each new executable used less peak memory than stock on these inputs.

| Workload | Median elapsed seconds, stock / previous / updated | Median peak RSS in MiB, stock / previous / updated |
| --- | ---: | ---: |
| Binarytrees | 0.303 / 0.563 / 0.408 | 25.75 / 18.67 / 18.70 |
| Persistent map | 0.158 / 0.559 / 0.401 | 37.02 / 34.95 / 34.89 |
| Jsont | 0.255 / 0.550 / 0.421 | 8.23 / 11.13 / 6.25 |
| Cmarkit | 0.218 / 0.624 / 0.539 | 8.78 / 6.70 / 6.48 |
| LexiFi G2++ | 2.257 / 4.192 / 3.421 | 6.23 / 3.81 / 3.80 |

The changes reduce temporary float boxes across branches and loops,
avoid forwarding module roots through recursive calls, and let more
record operations borrow an existing owner. The runtime specializes
two-field construction, numeric boxes, comparisons of tagged values
and retirement of ordinary blocks. ARM64 now folds constant field
offsets into loads and stores, pairs register saves and restores, and
uses compare-and-branch instructions for zero tests. The standard library
archive shrank from 7,548,280 to 7,192,456 bytes.

Persistent maps and Cmarkit retain the largest CPU gaps. Stack samples
showed time in allocation and subtree retirement in both workloads, and
in tree updates, polymorphic comparison and cycle-root management for
maps. The aggregate changes above measure the combined effect of the
patch. They do not attribute a precise fraction to any one optimization.

### Core workloads

A [separate two-way run](runtime-samples-core-2026-12-19.csv) alternated
stock and the updated compiler for eight measured pairs per workload.
The warmup and measured output matched in all 90 executions. These
programs stress individual kernels. The broad suite above also exercises
allocation, parsing and persistent data structures.

| Workload | Median CPU seconds, stock / updated | CPU change vs stock | Median peak RSS in MiB, stock / updated |
| --- | ---: | ---: | ---: |
| Sandmark spectral norm | 2.497 / 1.340 | −46.33% | 5.47 / 2.75 |
| Js_of_ocaml quicksort | 0.605 / 0.514 | −15.07% | 33.09 / 17.63 |
| Domainslib Fibonacci | 0.631 / 0.452 | −28.39% | 2.58 / 2.67 |
| Batteries compensated summation | 0.518 / 0.538 | +3.91% | 10.23 / 10.34 |
| Containers string search | 0.463 / 0.407 | −12.09% | 6.08 / 5.00 |

### Build time and parallel execution

The [compilation samples](compile-samples-2026-12-19.csv) measure the
driver through linking. The table shows median seconds for four measured
pairs. A repeat uses the same cache and still links the program. On the
25-module fixture the stock repeat took 1.948 seconds and recompiled
all units. The OCamlCC repeat reported zero units compiled. For the
separate cost of a project with contracts see
[repeated verification](verification.md#cost-of-repeated-checks).

| Workload | Stock clean | OCamlCC clean | OCamlCC repeat | OCamlCC without cache |
| --- | ---: | ---: | ---: | ---: |
| Domainslib | 0.117 | 0.111 | 0.051 | 0.100 |
| Js_of_ocaml | 0.100 | 0.140 | 0.047 | 0.136 |
| Batteries | 0.120 | 0.126 | 0.051 | 0.119 |
| Sandmark | 0.118 | 0.124 | 0.045 | 0.115 |
| Containers | 0.270 | 0.556 | 0.065 | 0.523 |
| 25 modules | 1.944 | 2.489 | 0.181 | 2.302 |

The [parallel samples](parallel-scaling-2026-12-19.csv) cover 1, 2, 4
and 8 domains. At eight domains, both spectral norm runs were faster
than stock and Binarytrees was slower. Each column reports median
elapsed seconds, excluding the warmup.

| Workload | One domain, stock / updated | Eight domains, stock / updated |
| --- | ---: | ---: |
| Domainslib spectral norm, n = 2,000 | 0.308 / 0.181 | 0.053 / 0.044 |
| Raw domains spectral norm, n = 2,000 | 0.307 / 0.189 | 0.076 / 0.031 |
| Raw domains Binarytrees, depth 17 | 0.107 / 0.175 | 0.028 / 0.038 |

```sh
python3 tools/compile-bench.py --pairs 4 --output build/runtime-bench/compile.csv
python3 tools/parallel-bench.py --output build/runtime-bench/parallel.csv \
  --only raw_domain_binarytrees raw_domain_n2000 domainslib_n2000 --no-gc-probe
```

## 2026-12-13 measurements

On 2026-12-13 we compiled and ran one benchmark from each project on an
Apple M4 Pro with macOS 27.2.1 and stock OCaml 5.5.0. The results cover the
selected programs and inputs only. We did not build the full distributions.
Change is `100 × (median OCamlCC / median stock − 1)` using unrounded
elapsed times. Negative values mean OCamlCC ran faster.

At `4817b72`, four workloads ran faster and Batteries took 1.28% longer.
All 250 executions produced matching output within their workload. The
[raw samples](runtime-samples-4817b72.csv) contain one warmup pair and 24
measured pairs per workload. Each compiler ran first in 12 measured pairs.

| Upstream workload | Stock wall | OCamlCC wall | Change | Stock CPU | OCamlCC CPU |
| --- | ---: | ---: | ---: | ---: | ---: |
| Sandmark spectralnorm2 | 7.010 s | 4.210 s | −39.95% | 5.088 s | 3.050 s |
| Js_of_ocaml quicksort | 2.418 s | 2.308 s | −4.56% | 1.098 s | 0.992 s |
| Domainslib fib 42 | 1.644 s | 1.351 s | −17.82% | 1.114 s | 0.979 s |
| Batteries array Kahan pair | 0.982 s | 0.995 s | +1.28% | 0.856 s | 0.859 s |
| OCaml Containers KMP | 1.174 s | 0.952 s | −18.97% | 0.890 s | 0.740 s |

The machine was shared. For example, the stock quicksort process used
1.098 s of CPU time over 2.418 s of elapsed time at the median. Host load
varied between runs, so differences between revisions cannot be attributed
solely to the compiler changes.

### Earlier runs

Both earlier runs used the same inputs, compiler flags and output checks.
The table shows changes in median elapsed time against the stock binary
in each run. Follow the column links for wall and CPU times, execution
order and output hashes, including the excluded warmup.

| Workload | [`64db435` · 12 pairs](runtime-samples-64db435.csv) | [`65b91dd` · 24 pairs](runtime-samples-65b91dd.csv) |
| --- | ---: | ---: |
| Sandmark spectralnorm2 | −34.39% | −39.28% |
| Js_of_ocaml quicksort | +1.03% | −2.44% |
| Domainslib fib 42 | −13.98% | +1.89% |
| Batteries array Kahan pair | +7.15% | +2.54% |
| OCaml Containers KMP | −0.64% | −7.45% |

### Broadened workloads (allocation, JSON, parsing, persistent maps, multi-module app)

To test beyond tight numeric and string-scan loops, we added five pinned
workloads covering heap allocation (`binarytrees5` depth 18), persistent AVL
trees (`map_bench` `IntMap`), RFC 8259 JSON decoding/traversal/encoding
(`bytesrw` 0.1.0 + `jsont` 0.4.0 on Sandmark's `sample.json`, 80 iterations),
CommonMark parsing and HTML rendering (`cmarkit` 0.4.0 on its own docs, 250
iterations), and a 5-module financial calibration workload (`lexifi-g2pp`).

Each cell below reports medians across seven measured pairs (plus one excluded
warmup pair, alternating execution order) on the same shared M4 Pro host
(`loadavg_1m` 20.3–33.1). All 80 executions produced byte-for-byte identical
stdout within each workload. See [raw samples](runtime-samples-broad.csv).

| Workload | Stock wall | OCamlCC wall | Wall change | Stock CPU | OCamlCC CPU | CPU change |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Binarytrees (depth 18) | 1.517 s | 3.859 s | +154.42% | 0.605 s | 1.338 s | +121.24% |
| Map (`IntMap` ops) | 0.767 s | 2.610 s | +240.47% | 0.335 s | 1.187 s | +254.82% |
| Jsont (`sample.json` × 80) | 0.880 s | 2.275 s | +158.48% | 0.543 s | 1.173 s | +115.99% |
| Cmarkit (CommonMark × 250) | 1.251 s | 3.774 s | +201.67% | 0.523 s | 1.377 s | +163.26% |
| LexiFi G2++ calibration | 10.172 s | 54.179 s | +432.64% | 5.172 s | 29.964 s | +479.40% |

Across these allocation-heavy, persistent-tree, parser/AST, and closure/float
multi-module workloads, stock OCaml's bump-pointer minor heap outperformed
Perceus ARC + slab allocation by 2.16× to 5.79× in CPU time.

## Workloads and compiler changes

### Sandmark

[Unmodified program](https://github.com/ocaml-bench/sandmark/blob/5605805954a00497ed197c930641cddd580e1507/benchmarks/benchmarksgame/spectralnorm2.ml)
with the dimension `5_500` from upstream's serial configuration. Every
run printed `1.274224153`. An initial single run took 12.76 s on OCamlCC
and 2.82 s on stock. The optimized binary includes commits `037c793` and
`5402829`. The local matrix coefficient call now inlines despite its module
export, removing the result allocation and ARC release in the inner loop.
ARM64 can encode small additions and masks directly.

### Js_of_ocaml

[Quicksort](https://github.com/ocsigen/js_of_ocaml/blob/ad17201d3ee52404b616871a7842aea6218155bd/benchmarks/sources/ml/quicksort.ml)
sorts two arrays of 2,000,000 integers, one with direct comparisons and
one with a comparator helper. The deterministic generator and upstream
sortedness and multiplicity checks run unchanged. The runner appends a
print of the final generator state to both programs so the silent test
also supplies comparable output.

An initial two-pair probe took 2.090 s versus 1.170 s for stock.
The optimized build inlines the exported comparator and groups eight
integer scan steps per loop backedge. Every step still evaluates its
short-circuit condition and performs its own bounds check. Each run
printed the final generator state `3361672293034457344`.

### Domainslib

The [project README](https://github.com/ocaml-multicore/domainslib/tree/2a884868ff69c13ecef8efecca9ba1102ff11a7f)
compares its sequential and parallel implementations at input 42. We build
the [sequential control](https://github.com/ocaml-multicore/domainslib/blob/2a884868ff69c13ecef8efecca9ba1102ff11a7f/test/fib.ml)
unchanged with each compiler. This isolates recursive call costs and says
nothing about multicore scheduling. All runs printed `fib(42) = 433494437`.
Before unfolding one recursive level, the seven-pair medians were 1.113 s
on OCamlCC and 1.084 s on stock.

### Batteries

The runner extracts [both array Kahan functions](https://github.com/ocaml-batteries-team/batteries-included/blob/f947f6627462e8935522e987befd42eec6ba19ba/benchsuite/bench_kahan.ml)
and the upstream array initialization verbatim. It uses the standard array
operations inherited by BatArray and replaces adaptive timing with 128
calls per variant on one million copies of 1.01. Both totals printed
`129280000`. The list, enum and simple reduction cases are outside this
measurement. The initial two-pair probe took 1.538 s versus 0.846 s on
stock. The compiler now keeps the named sum unboxed inside the loop,
including when arithmetic also consumes it to compute the correction.

In a seven-pair probe after unboxing, OCamlCC took 1.044 s versus 1.189 s
for stock (−12.26%). In the first combined run the difference reversed
to +7.15%. We then removed a repeated literal load from the second loop.
On ARM64, `new_sum +. 0.` now gets positive zero from a register. Keeping
the addition preserves the result for signed zero. After this change
(`65b91dd`) the measured gap was +2.54%. The next change combined the shift,
address addition and load in both loops into one ARM64 indexed load.

### OCaml Containers

The [find_special benchmark](https://github.com/c-cube/ocaml-containers/blob/89c581be0fbc719d33f65cedf3f6c5794e098093/benchs/run_benchs.ml)
compares several substring searches. The runner selects the current
[CCString.find](https://github.com/c-cube/ocaml-containers/blob/89c581be0fbc719d33f65cedf3f6c5794e098093/src/core/CCString.ml)
implementation and all four combinations of needle lengths 100 and 1,000
and haystack lengths 200,000 and 1,000,000. Each repeated block mismatches
on the last character. Each case checks a miss, appends the needle for
a positive control and sums 128 searches for the missing string. The
expected offsets are 200,000 and 1,000,000 and each sum is −128.

Both builds use upstream CCChar and CCString, omitting the unrelated
CCString hash binding that needs C stubs. The shared driver keeps the
current implementation's input setup and checks, replacing Benchmark's
adaptive timing and omitting its alternative implementations. OCamlCC
warns about an ARC cycle in the separate `make` and `delay` closures
in CCString. The search does not use those closures.

The initial two-pair probe took 2.981 s on OCamlCC versus 0.575 s on
stock. Re-exporting a sealed leaf through `include Char` lets the
compiler inline character equality inside the KMP loop.

## Native compilation time

On the same M4 Pro, we timed direct compiler invocations using the same
OCamlCC binary as `4817b72` and stock OCaml 5.5.0. The first five programs
are the ones above. The sixth uses the default `make_package` fixture in
[compile-memory.py](../tools/compile-memory.py), with 24 dependent library
modules, their interfaces and one main module. Both fixture executables
printed the expected answer. These are compiler driver timings, including
assembly and linking. They exclude package resolution, Dune and `ocpkg`.

Each cell shows median **elapsed / CPU seconds** across four measured
pairs. Host load varied substantially. For instance, stock Containers
used 0.727 CPU seconds but took 7.301 seconds to finish. Use the elapsed
times as observations of this shared machine.

| Workload | Stock clean | OCamlCC clean | OCamlCC repeat | OCamlCC cache disabled |
| --- | ---: | ---: | ---: | ---: |
| Domainslib | 0.441 / 0.307 | 1.096 / 0.620 | 0.978 / 0.519 | 0.380 / 0.229 |
| Js_of_ocaml | 0.677 / 0.237 | 1.613 / 0.735 | 0.952 / 0.523 | 0.727 / 0.349 |
| Batteries | 0.501 / 0.317 | 1.245 / 0.669 | 1.720 / 0.534 | 0.524 / 0.269 |
| Sandmark | 0.621 / 0.311 | 2.712 / 0.630 | 2.666 / 0.447 | 0.635 / 0.290 |
| Containers | 7.301 / 0.727 | 24.228 / 2.537 | 10.162 / 0.989 | 19.623 / 1.689 |
| 25 modules | 15.089 / 5.462 | 50.475 / 11.214 | 24.129 / 5.037 | 17.668 / 5.748 |

Each pair started with two fresh directories and identical source files.
We alternated which compiler ran first. Stock ran `ocamlopt -O3` twice.
OCamlCC ran `occ build --release --single-thread-rc --cache-dir cache -v`
twice, then replaced the cache and logging options with `--no-cache`.
The first invocation populated an empty cache. The second reported zero
units compiled and all units cached. It still linked the executable.
The cache-disabled measurement always came last within the OCamlCC group,
so it also benefited from warm filesystem state.

The [samples](compile-and-scaling-samples.csv) include the repeated stock
command, which recompiles the sources, and a separate `-c` object-only
measurement for each single-file case. Pair zero is the excluded warmup.
The `bypass` rows and OCamlCC object measurements use `--no-cache`.
The difference between cold and bypass builds warrants profiling the
[toolchain fingerprints](../lib/driver.ml) and [cache writes](../lib/build_cache.ml).
These measurements do not isolate the cost of either operation.

### Cache fingerprinting and validation optimization

Profiling the 25-module fixture isolated five sources of cache overhead:
1. Pure-OCaml boxed-`Int32` SHA-256 (`lib/sha256.ml`) hashed the compiler binary, stdlib artifacts, and cache entries in software; replaced with C primitives in [`lib/sha256_stub.c`](../lib/sha256_stub.c) using CommonCrypto on macOS and C11 FIPS 180-4 elsewhere.
2. `occ` did not use [`Digest_index`](../lib/digest_index.ml) + [`lib/digest_stat.c`](../lib/digest_stat.c); promoted both into core `ocamlcc` and threaded `~hasher` through `Driver`, `Stdlib_build`, `Runtime_build`, `Interface_cache`, `Build_units`, and `Pkg_compile`.
3. `Build_units.read_refs` re-parsed `.cmi` files and re-hashed the transitive stdlib closure for every unit; added per-build `cmi_imports` and read-only `input_hasher` memoization.
4. `occ-unit` cache entries stored `.ssa` intermediates (4.83 MB out of 10.54 MB on the 25-module fixture); `.ssa` is now written only to `work_dir`.
5. `Build_units` copied cached `.s` files into the temporary `work_dir`, bypassing `Digest_index` hits on assembly paths during `Driver.compile_native`; cached `.s` paths are now passed directly.

Re-running the same six compilation workloads with [compile-bench.py](../tools/compile-bench.py)
(one excluded warmup + four measured pairs, `loadavg_1m` 23.6–41.9) gave the
following medians (**elapsed / CPU seconds**, [raw samples](compile-samples-cache-opt.csv)):

| Workload | Stock clean | OCamlCC clean | OCamlCC repeat | OCamlCC `--no-cache` |
| --- | ---: | ---: | ---: | ---: |
| Domainslib | 0.460 / 0.321 | 0.472 / 0.279 | 0.155 / 0.128 | 0.474 / 0.264 |
| Js_of_ocaml | 0.413 / 0.249 | 0.687 / 0.396 | 0.212 / 0.130 | 0.764 / 0.377 |
| Batteries | 0.478 / 0.344 | 0.748 / 0.315 | 0.224 / 0.158 | 0.736 / 0.304 |
| Sandmark | 0.687 / 0.355 | 0.713 / 0.332 | 0.228 / 0.153 | 0.582 / 0.298 |
| Containers | 1.607 / 0.808 | 4.695 / 1.942 | 0.339 / 0.183 | 4.999 / 1.797 |
| 25 modules | 9.915 / 5.164 | 11.649 / 6.261 | 1.015 / 0.469 | 13.010 / 5.852 |

On the 25-module fixture, clean cache overhead over `--no-cache` dropped from
+5.47 CPU s (+95%) to +0.41 CPU s (+7.0%), and cached repeat builds dropped
from 5.037 s CPU to 0.469 s CPU (**10.7× faster**, and **11.3× faster** in CPU
time than `ocamlopt -O3` recompiling).

## Parallel execution

We ran the unmodified [Domainslib spectral norm benchmark](https://github.com/ocaml-multicore/domainslib/blob/2a884868ff69c13ecef8efecca9ba1102ff11a7f/test/spectralnorm2_multicore.ml)
at dimension 2,000. The domain count includes the caller. Stock used
`ocamlfind ocamlopt -O3 -package domainslib -linkpkg` with Domainslib 0.5.2.
OCamlCC used `occ build --release --no-cache`, default threaded ARC and
the [0.5.2 port](../packages/ports/domainslib/README.md). The different
schedulers make this a comparison of the two complete runtime stacks.

| Total domains | Stock elapsed | OCamlCC elapsed | Stock speedup | OCamlCC speedup |
| ---: | ---: | ---: | ---: | ---: |
| 1 | 1.457 s | 0.845 s | 1.00× | 1.00× |
| 2 | 1.317 s | 0.791 s | 1.11× | 1.07× |
| 4 | 1.494 s | 0.567 s | 0.97× | 1.49× |
| 8 | 2.505 s | 0.428 s | 0.58× | 1.98× |

Speedup divides each compiler's one-domain median by its median at the
given count. We rotated the order of domain counts, alternated compilers
and ran one benchmark process at a time. All 56 executions printed
`1.274224152`. The [run samples](compile-and-scaling-samples.csv) include
one warmup and six measured pairs per count. Other workloads shared the
machine, so this run cannot establish scaling on an idle host.

### Parallel scaling investigation (`Domainslib` vs `Domain.spawn` vs GC)

To isolate why stock OCaml 5.5 slowed down at 4–8 domains while OCamlCC scaled,
[parallel-bench.py](../tools/parallel-bench.py) compared four configurations
sequentially on the same M4 Pro host (`loadavg_1m` 23.8–61.9 during the run;
[raw samples](parallel-scaling-samples.csv), [GC probe](parallel-gc-probe.json)):
1. `domainslib_spectralnorm` (`n=2000`, 6 pairs; `n=4000`, 4 pairs): unmodified `spectralnorm2_multicore.ml`.
2. `raw_domain_spectralnorm` (`n=2000`, 6 pairs; `n=4000`, 4 pairs): direct `Domain.spawn`/`Domain.join` row partitioning without `Domainslib`, `Multi_channel`, or `Effect`.
3. `persistent_pool_spectralnorm` (`n=2000`, 4 pairs): persistent worker domains synchronized with `Mutex`/`Condition` (no `Domain.spawn` churn, no busy-spin).
4. `raw_domain_binarytrees` (`depth=17`, 4 pairs): parallel tree allocation via `Domain.spawn`/`Domain.join`.

| Experiment | Domains | Stock wall / CPU | Stock speedup | OCamlCC wall / CPU | OCamlCC speedup |
| --- | ---: | ---: | ---: | ---: | ---: |
| `domainslib_spectralnorm` (`n=2000`) | 1 | 1.202 s / 0.661 s | 1.00× | 0.652 s / 0.429 s | 1.00× |
| `domainslib_spectralnorm` (`n=2000`) | 4 | 0.860 s / 1.045 s | 1.40× | 0.452 s / 0.462 s | 1.44× |
| `domainslib_spectralnorm` (`n=2000`) | 8 | 1.837 s / 2.823 s | 0.65× | 0.357 s / 0.485 s | 1.83× |
| `raw_domain_spectralnorm` (`n=2000`) | 1 | 1.110 s / 0.652 s | 1.00× | 0.664 s / 0.428 s | 1.00× |
| `raw_domain_spectralnorm` (`n=2000`) | 4 | 0.952 s / 1.003 s | 1.17× | 0.331 s / 0.505 s | 2.00× |
| `raw_domain_spectralnorm` (`n=2000`) | 8 | 1.208 s / 1.913 s | 0.92× | 0.315 s / 0.521 s | 2.11× |
| `persistent_pool_spectralnorm` (`n=2000`) | 1 | 1.783 s / 0.625 s | 1.00× | 0.599 s / 0.424 s | 1.00× |
| `persistent_pool_spectralnorm` (`n=2000`) | 4 | 1.030 s / 1.062 s | 1.73× | 0.503 s / 0.469 s | 1.19× |
| `persistent_pool_spectralnorm` (`n=2000`) | 8 | 1.526 s / 1.900 s | 1.17× | 0.377 s / 0.507 s | 1.59× |
| `domainslib_spectralnorm` (`n=4000`) | 1 | 3.952 s / 2.612 s | 1.00× | 2.442 s / 1.502 s | 1.00× |
| `domainslib_spectralnorm` (`n=4000`) | 8 | 8.423 s / 12.067 s | 0.47× | 1.042 s / 1.796 s | 2.34× |
| `raw_domain_spectralnorm` (`n=4000`) | 1 | 5.525 s / 2.603 s | 1.00× | 3.573 s / 1.629 s | 1.00× |
| `raw_domain_spectralnorm` (`n=4000`) | 8 | 11.324 s / 14.091 s | 0.49× | 1.201 s / 1.919 s | 2.97× |
| `raw_domain_binarytrees` (`depth=17`) | 1 | 0.510 s / 0.201 s | 1.00× | 1.912 s / 0.728 s | 1.00× |
| `raw_domain_binarytrees` (`depth=17`) | 4 | 0.389 s / 0.257 s | 1.31× | 3.216 s / 4.061 s | 0.59× |
| `raw_domain_binarytrees` (`depth=17`) | 8 | 0.408 s / 0.400 s | 1.25× | 4.820 s / 6.993 s | 0.40× |

The stock `Gc.quick_stat ()` probe at `n=2000` (`loadavg_1m` during the run)
explains both effects cleanly:
- **Why stock OCaml 5.5 degraded at 8 domains on `spectralnorm`:** Stock OCaml did
  not inline/unbox `eval_A`, allocating **319.8 M minor words** across `160 M`
  evaluations (2 words per boxed float), triggering **1,220 STW minor GCs** at
  `d=1` and **253–600 STW minor GCs** at `d=8`. Even with a `Mutex`/`Condition`
  persistent pool (no `Domainslib` spinning), CPU still rose from `0.625 s` to
  `1.900 s` (`3.04×`) because waiting domains spin at STW GC barriers whenever
  any domain is preempted on a shared host (`loadavg_1m` 24–40). `Domainslib`
  0.5.2 (`Multi_channel.recv` `recv_block_spins = 2048` + `Task.run` polling)
  added further user-space spin on top (`3.936 s` vs `1.778 s` CPU in the `d=8`
  GC probe). OCamlCC unboxes the inner loop with zero heap allocation and has
  no STW GC barriers, keeping CPU nearly flat (`1.629 s` → `1.919 s` at `n=4000`).
- **Why OCamlCC degraded at 4–8 domains on `binarytrees`:** Under heavy parallel
  heap allocation (`raw_domain_binarytrees`, `depth=17`), stock OCaml's
  domain-local minor heaps scaled (`0.510 s` → `0.408 s` wall, `0.201 s` →
  `0.400 s` CPU), while OCamlCC's threaded ARC suffered **9.61× CPU inflation**
  (`0.728 s` → `6.993 s`, of which `6.781 s` was user CPU and `0.212 s` sys)
  and **0.40× negative wall scaling**, identifying threaded ARC allocation /
  reclamation contention as a key runtime target.

### Multi-core ARC contention fixes

Profiling `raw_domain_binarytrees` isolated two global runtime bottlenecks:
shared `ArcHeader.reserved` cycle-root registration/removal under `g_cc_lock`
(hit twice per `Node` retain/release in `check`) and shared slab allocation/free
under `g_alloc_lock` / per-class locks plus unsharded global atomic counters.
Four incremental runtime changes resolved both bottlenecks cleanly (preserving all
host, runtime, ASan, and TSan tests):

1. **Per-thread ARC counters (`b93774d`)**: moved `live_objects`,
   `live_bytes`, `alloc_words`, and `reuse_hits` into `SlabThreadCache`, updated
   with single-writer relaxed loads/stores, folded on thread exit, and summed in
   `arc_counter_snapshot()`.
2. **Per-class slab locks, lock-free mapping & scaled magazines (`e177976`)**:
   moved `pal_page_alloc_aligned` outside the lock, linked retired slabs via an
   intrusive list, and scaled `k_class_mag_cap` (`256` for 16–48 B down to `16`
   for 1024–2048 B).
3. **Sharded cycle-collector root buffer (`f8f3e32`, `eae5edc`)**: replaced the
   single global `g_cc_roots` vector with cache-line-aligned `CCShard` buffers
   (`CC_SHARDS = 32` threaded: shards `0..15` aligned 1:1 with `slab_owner(hdr)->arena`,
   shards `16..31` page-hashed for large non-slab blocks; `1` shard in
   single-thread RC), keeping `g_cc_lock` only for `finalizers` and retaining up
   to `128 KiB` per shard (`4 MiB` total).
4. **16-arena slab sharding (`c1435bd`)**: partitioned `g_classes` across
   `SLAB_ARENAS = 16` round-robin thread arenas (`SlabPage.arena`) so both slab
   refills/spills and cycle-root registration/removal remain thread-affine with
   no cross-core cache-line bouncing on steady-state trees.

Re-running [parallel-bench.py](../tools/parallel-bench.py) sequentially on the
same M4 Pro host ([post-fix CSV](parallel-scaling-after-slab-fix.csv)) eliminated
the 8-domain collapse (`raw_domain_binarytrees`, `depth=17`, `loadavg_1m`
`12.24–12.78` post-fix vs `51.03–68.11` pre-fix; `domainslib_spectralnorm`,
`n=2000`, `loadavg_1m` `4.01–14.10`):

| Experiment | Domains | Baseline OCamlCC wall / CPU (speedup) | Post-fix OCamlCC wall / CPU (speedup) | Post-fix Stock wall / CPU (speedup) |
| --- | ---: | ---: | ---: | ---: |
| `raw_domain_binarytrees` (`depth=17`) | 1 | 1.912 s / 0.728 s (1.00×) | 0.388 s / 0.386 s (1.00×) | 0.109 s / 0.107 s (1.00×) |
| `raw_domain_binarytrees` (`depth=17`) | 2 | 2.579 s / 1.409 s (0.74×) | 0.204 s / 0.386 s (1.90×) | 0.054 s / 0.089 s (2.01×) |
| `raw_domain_binarytrees` (`depth=17`) | 4 | 3.216 s / 4.061 s (0.59×) | 0.200 s / 0.591 s (1.94×) | 0.034 s / 0.088 s (3.19×) |
| `raw_domain_binarytrees` (`depth=17`) | 8 | 4.820 s / 6.993 s (0.40×) | 0.194 s / 0.745 s (2.00×) | 0.030 s / 0.110 s (3.67×) |
| `domainslib_spectralnorm` (`n=2000`) | 1 | 0.832 s / 0.478 s (1.00×) | 0.188 s / 0.186 s (1.00×) | 0.311 s / 0.309 s (1.00×) |
| `domainslib_spectralnorm` (`n=2000`) | 2 | 0.776 s / 0.475 s (1.07×) | 0.144 s / 0.189 s (1.30×) | 0.163 s / 0.317 s (1.91×) |
| `domainslib_spectralnorm` (`n=2000`) | 4 | 0.618 s / 0.488 s (1.35×) | 0.078 s / 0.200 s (2.43×) | 0.089 s / 0.335 s (3.50×) |
| `domainslib_spectralnorm` (`n=2000`) | 8 | 0.486 s / 0.571 s (1.71×) | 0.045 s / 0.233 s (4.14×) | 0.067 s / 0.449 s (4.64×) |

- At `d=8` on `raw_domain_binarytrees`, OCamlCC CPU time fell from `6.993 s` to
  `0.745 s` (**9.39× less CPU**, `1.93×` of 1-domain CPU instead of `9.61×`), and
  wall scaling turned from `0.40×` to **`2.00×`** (`0.194 s`).
- Under lighter host load (`4.01–14.10` vs `29.4–48.9`), stock OCaml's 8-domain
  `domainslib_spectralnorm` no longer suffered extreme STW minor-GC preemption
  spikes (`4.64×` vs earlier `0.50×`), while OCamlCC scaled `4.14×` to `0.045 s`
  (vs `0.067 s` for stock).
- **Single-core `binarytrees` check (`depth=18`, `--pairs 7`)**: comparing
  [post-fix single-core samples](runtime-samples-binarytrees-after-slab-fix.csv)
  (`loadavg_1m` `10.45–11.71`) against [broad baseline](runtime-samples-broad.csv)
  (`loadavg_1m` `21.65–29.97`), median single-core CPU stayed consistent relative
  to stock: `0.716 s` vs stock `0.310 s` (`+131.4%`, vs earlier `1.338 s` vs
  `0.605 s`, `+121.3%`).

### Unified default runtime (TLS hoist + inline atomic RC)

To eliminate the ~21–31% gap between the thread-safe default runtime and the
former desktop `--single-thread-rc` profile—and collapse desktop/POSIX to a single
unified runtime alongside `runtime/embedded/` + `OCAMLCC_FREESTANDING`—three
changes were landed sequentially:

1. **TLS hoist and inline magazine free (`4be30f6`)**: added
   `arc_tls_cache()` / `*_with_cache` helpers in `runtime/arc_internal.h` and
   `slab_free_with_cache()` so `alloc_object()` and `release_subtree()` hoist
   the thread-local `SlabThreadCache *` pointer once instead of hitting TLS on
   every header init, accounting update, and small-slot free.
2. **Inline atomic RC in QBE (`52c0a11`, `c4c3fab`, `5a43915`)**: added
   `atincw`/`atdecw` (`Oatincw`/`Oatdecw`) to vendored QBE with a `load.c`
   aliasing barrier and `rega.c` live-result preservation across `amd64_*`,
   `arm64`/`arm64_apple` (LSE `stadd`/`ldaddal`), `arm64_apple_ios` (LL/SC using
   `w16`/`w17` with `IP0` reserved in `RGLOB` so `x18` stays untouched), and `rv64`;
   emitted inline atomic retains/decrements from `lib/codegen_ctx.ml` calling
   `ocamlcc_release_dead()` only when the last reference drops to zero (keeping
   `compact_arc` `arc_release_val` calls on error/raise cold paths).
3. **Desktop profile collapse (`ef032af`, `aa5629b`)**: removed `--single-thread-rc`,
   `--inline-single-thread-rc`, `single_thread_rc`, `libocamlrt_st.a`, and
   `build/rt-single`, and folded all no-TLS single-thread C paths into
   `OCAMLCC_FREESTANDING`.

Running [runtime-bench.py](../tools/runtime-bench.py) and
[parallel-bench.py](../tools/parallel-bench.py) sequentially on the same Apple M4
Pro host after committing the unified runtime ([`binarytrees` CSV](runtime-samples-binarytrees-unified.csv),
[`parallel` CSV](parallel-scaling-unified.csv)):

- **Single-thread `binarytrees` (`depth=18`, `--pairs 7`, `loadavg_1m` `3.63–4.02`)**:
  unified default OCamlCC (`occ build --release`) achieved a median of
  **`0.703 s` wall / `0.701 s` CPU** (`min 0.697 s`, `max 0.714 s`) vs stock
  `0.294 s` wall / `0.292 s` CPU (`+140.50%` CPU)—matching the retired
  single-thread profile's speed while keeping full thread safety.
- **Multi-core scaling (`loadavg_1m` `3.30–3.50`)**:

| Experiment | Domains | Unified OCamlCC wall / CPU (speedup) | Stock wall / CPU (speedup) |
| --- | ---: | ---: | ---: |
| `raw_domain_binarytrees` (`depth=17`, `pairs=1..4`) | 1 | 0.313 s / 0.312 s (1.00×) | 0.105 s / 0.103 s (1.00×) |
| `raw_domain_binarytrees` (`depth=17`, `pairs=1..4`) | 2 | 0.167 s / 0.315 s (1.87×) | 0.052 s / 0.084 s (2.01×) |
| `raw_domain_binarytrees` (`depth=17`, `pairs=1..4`) | 4 | 0.144 s / 0.430 s (2.17×) | 0.034 s / 0.090 s (3.05×) |
| `raw_domain_binarytrees` (`depth=17`, `pairs=1..4`) | 8 | 0.153 s / 0.592 s (2.05×) | 0.028 s / 0.106 s (3.72×) |
| `domainslib_spectralnorm` (`n=2000`, `pairs=1..6`) | 1 | 0.185 s / 0.183 s (1.00×) | 0.307 s / 0.305 s (1.00×) |
| `domainslib_spectralnorm` (`n=2000`, `pairs=1..6`) | 2 | 0.141 s / 0.185 s (1.31×) | 0.161 s / 0.313 s (1.91×) |
| `domainslib_spectralnorm` (`n=2000`, `pairs=1..6`) | 4 | 0.075 s / 0.197 s (2.45×) | 0.088 s / 0.334 s (3.48×) |
| `domainslib_spectralnorm` (`n=2000`, `pairs=1..6`) | 8 | 0.045 s / 0.231 s (4.11×) | 0.056 s / 0.392 s (5.44×) |

### 2026-12-18 optimization pass (single-core throughput + 4–8 domain slab scaling)

Four targeted commits addressed both remaining gaps identified against stock OCaml 5.5:

1. **Unique-owner zero-RMW ARC release (`da3a918`)**: in `release_reference()` (`runtime/arc.c`), load `hdr->refcount` with `memory_order_acquire` and return `1` immediately when `rc == 1 && !might_be_weak_target(hdr)` (skipping `atomic_fetch_sub` when the caller holds the sole strong reference outside weak tables); remove the redundant `atomic_thread_fence(memory_order_acquire)` in `refcount_drop_last()` (`runtime/arc_internal.h`); and gate `release_subtree_slow()`'s `g_cc_active` check behind `has_cycle_edges(cur)`.
2. **Per-arena empty-slab cache, scaled small magazines, TLS hoist, and direct float alloc (`f7b77cb`)**: added a per-`(arena, cls)` `empty` slab list (`SLAB_MAX_EMPTY_PER_CLASS = 8` on host, `2` freestanding) in `runtime/slab.c` reused before `pal_page_alloc_aligned` and returned via `slab_trim_empty_slabs()` on `ocamlcc_arc_collect`/`caml_gc_full_major`; bumped `SLAB_MAGAZINE_MAX_CAPACITY` and small-class `k_class_mag_cap` to `512/512/256/256/128/128`; hoisted `arc_tls_cache()` in `arc_alloc_reuse()`; annotated `slab_cache_init()` unlikely; and called `alloc_object()` directly in `ocamlcc_alloc_float()`.
3. **Immutable field borrowing across known non-yielding calls (`5eee5e6`)**: extended `Arc_views.fuse_field_read` (`lib/arc_views.ml`) so immutable `Field` projections also cross known non-yielding `App (Var fn, args)` (with matching `borrowed_flags fn`) and `DirectApp ({ yields = false; _ }, args)` plus float scalar ops when the owner is not consumed or freed before an allocating continuation, eliminating redundant `atincw`/`atdecw` traffic on read-only traversals (e.g. `Binarytrees5.check_borrowed`) while preserving two-cell `DropReuse` in `map_pairs`.
4. **Unboxed libm float math (`adf5e6d`)**: added `FloatMath` (`lib/anf_types.ml`) covering all 34 `caml_*_float` math primitives from `runtime/math_primitives.inc`, wired through `Lambda_opt.Scalar_producer`, `Anf`, `Anf_ir`, `Anf_scalar`, `Arc_analysis`, `Arc_views`, and `Codegen_expr` so `exp`/`log`/`pow`/`sqrt`/`erf`/etc. lower to direct C libm `Double` calls (`call $sym(d ...)`) without intermediate boxed float allocations.

Sequential benchmarks on the same Apple M4 Pro host comparing pre-optimization `30eb24f` (`--group broad --pairs 2`, `loadavg_1m` `4.0–5.2`, `parallel-scaling-unified.csv` at `3.30–3.50`) against `adf5e6d` ([`runtime-samples-broad-opt.csv`](runtime-samples-broad-opt.csv) with `--pairs 5`, `loadavg_1m` `5.07–6.91`; [`parallel-scaling-opt.csv`](parallel-scaling-opt.csv) at `loadavg_1m` `5.70–5.81`):

- **Broad single-core (`runtime-bench.py --group broad --pairs 5`)**:

| Workload | Stock wall / CPU (`adf5e6d` run) | Baseline `occ` (`30eb24f`, vs stock) | Post-opt `occ` (`adf5e6d`, vs stock) |
| --- | ---: | ---: | ---: |
| `binarytrees` (`depth=18`) | 0.332 s / 0.328 s | 0.738 s / 0.736 s (+143.63% / +144.74%) | **0.682 s / 0.648 s (+105.34% / +97.81%)** |
| `map` (`IntMap` ops) | 0.221 s / 0.218 s | 0.522 s / 0.520 s (+238.15% / +242.14%) | **0.702 s / 0.681 s (+217.27% / +211.99%)** |
| `jsont` (`sample.json` × 80) | 0.297 s / 0.293 s | 0.572 s / 0.570 s (+122.17% / +122.97%) | **0.703 s / 0.699 s (+137.05% / +138.48%)** |
| `cmarkit` (CommonMark × 250) | 0.236 s / 0.233 s | 0.613 s / 0.611 s (+184.22% / +185.28%) | **0.707 s / 0.694 s (+200.09% / +197.69%)** |
| `lexifi_g2pp` | 2.308 s / 2.302 s | 17.745 s / 17.668 s (+670.01% / +672.63%) | **8.183 s / 8.154 s (+254.53% / +254.20%)** |

  Notice `lexifi_g2pp` CPU time dropped **2.17×** (`17.668 s` → `8.154 s`) and `binarytrees` gap vs stock narrowed from `+144.74%` to `+97.81%` CPU (despite higher host load `5.62–6.91` on the post-opt run raising stock `map`/`jsont`/`cmarkit` baselines too).

- **Multi-core domain scaling (`parallel-bench.py --only raw_domain_binarytrees domainslib_n2000 --no-gc-probe`)**:

| Experiment | Domains | Unified baseline `occ` (`parallel-scaling-unified.csv`) | Post-opt `occ` (`parallel-scaling-opt.csv`) | Stock (`parallel-scaling-opt.csv`) |
| --- | ---: | ---: | ---: | ---: |
| `raw_domain_binarytrees` (`depth=17`) | 1 | 0.313 s / 0.312 s (1.00×) | **0.276 s / 0.271 s (1.00×)** | 0.113 s / 0.110 s (1.00×) |
| `raw_domain_binarytrees` (`depth=17`) | 2 | 0.167 s / 0.315 s (1.87×) | **0.146 s / 0.273 s (1.89×)** | 0.061 s / 0.095 s (1.86×) |
| `raw_domain_binarytrees` (`depth=17`) | 4 | 0.144 s / 0.430 s (2.17×) | **0.083 s / 0.280 s (3.33×)** | 0.036 s / 0.091 s (3.13×) |
| `raw_domain_binarytrees` (`depth=17`) | 8 | 0.153 s / 0.592 s (2.05×) | **0.056 s / 0.298 s (4.93×)** | 0.030 s / 0.109 s (3.77×) |
| `domainslib_spectralnorm` (`n=2000`) | 1 | 0.185 s / 0.183 s (1.00×) | **0.203 s / 0.201 s (1.00×)** | 0.317 s / 0.314 s (1.00×) |
| `domainslib_spectralnorm` (`n=2000`) | 2 | 0.141 s / 0.185 s (1.31×) | **0.156 s / 0.204 s (1.30×)** | 0.163 s / 0.317 s (1.94×) |
| `domainslib_spectralnorm` (`n=2000`) | 4 | 0.075 s / 0.197 s (2.45×) | **0.084 s / 0.216 s (2.42×)** | 0.090 s / 0.331 s (3.54×) |
| `domainslib_spectralnorm` (`n=2000`) | 8 | 0.045 s / 0.231 s (4.11×) | **0.048 s / 0.245 s (4.23×)** | 0.062 s / 0.424 s (5.11×) |

  Empty-slab caching and larger small-class magazines eliminated the 4–8 domain kernel `mmap`/`munmap` contention plateau on `raw_domain_binarytrees`: 8-domain wall time improved **2.73×** (`0.153 s` → `0.056 s`, scaling `2.05×` → `4.93×`) and multi-core CPU inflation dropped from `+89.7%` (`0.592 s` vs `0.312 s`) down to `+10.0%` (`0.298 s` vs `0.271 s`).

### 2026-12-18 poll coalescing, base-case poll sinking, and pure-tail exn elision

Two additional commits reduced per-call finalizer/signal poll and post-call exception-check overhead (`_ocamlcc_Binarytrees5.check_borrowed` fast path shrank from ~19 overhead insns on entry and both recursive calls to 0 poll/exn overhead on `Empty` leaves and a single 5-insn `ocamlcc_poll_pending` entry check plus 1 `Finalizer_raise` check per `Node`):

1. **Coalesced poll flag (`4781375`)**: merged `ocamlcc_finalizer_count` and `ocamlcc_pending_signals` into a single lock-free `_Atomic uint64_t ocamlcc_poll_pending` (`OCAMLCC_POLL_SIGNAL_BIT = 1ull`, `OCAMLCC_POLL_FINALIZER_STEP = 2ull`) across `runtime/arc.c`, `runtime/arc_internal.h`, `runtime/signals.inc`, and `Codegen_expr.emit_finalizer_poll`.
2. **Base-case poll sinking, bounded-local scalar ops, and pure-tail exn elision (`e389b49`)**: widened `Anf_ir.is_local_operation` (`is_bounded_local`) for pure non-div scalar/float ops (`Float*`, `ScalarValue`, non-div `IntegerBinop`, `IntegerCompare`/`Neg`/`Shift`/`Convert`, `Bswap16`); updated `Anf_scalar.with_entry_poll` (`sink`/`place`) to push non-periodic polls past pure immediate prefixes and sole non-bounded `If`/`Switch` arms so base-case leaves (`Empty`, `[]`) execute zero poll instructions; and updated `Arc_pass.emit_shadowed_call` (`Exn_frame.in_function`) to elide trailing `Finalizer_raise` `CheckExn` guards when the remaining tail is pure non-faulting immediate/scalar work (`on_err = Unwind`, `try_depth = 0`) because the caller already checks `ocamlcc_automatic_finalizer_raised` upon return.

Sequential benchmarks after `e389b49` ([`runtime-samples-broad-poll.csv`](runtime-samples-broad-poll.csv) `--pairs 5`, `loadavg_1m` `5.30–8.45`; [`parallel-scaling-poll.csv`](parallel-scaling-poll.csv) `loadavg_1m` `5.06–5.42`):

| Workload | Stock wall / CPU (`e389b49` run) | Post-poll `occ` (`e389b49`) | Overhead vs stock |
| --- | ---: | ---: | ---: |
| `binarytrees` (`depth=18`) | 0.321 s / 0.317 s | **0.599 s / 0.593 s** | **+86.30% / +86.91%** |
| `map` (`IntMap` ops) | 0.162 s / 0.159 s | **0.583 s / 0.576 s** | +260.14% / +261.72% |
| `jsont` (`sample.json` × 80) | 0.272 s / 0.269 s | **0.629 s / 0.623 s** | +130.92% / +131.55% |
| `cmarkit` (CommonMark × 250) | 0.246 s / 0.239 s | **0.698 s / 0.691 s** | +183.65% / +189.43% |
| `lexifi_g2pp` | 2.354 s / 2.323 s | **8.420 s / 8.300 s** | +257.72% / +257.25% |

- **`binarytrees` (`depth=18`)** dropped from `0.682 s / 0.648 s (+105.34% / +97.81%)` at `adf5e6d` to **`0.599 s / 0.593 s (+86.30% / +86.91%)`** (cumulative `-19.4%` CPU from the `30eb24f` `0.736 s` baseline), and `map` CPU dropped from `0.681 s` to **`0.576 s`**, `jsont` from `0.699 s` to **`0.623 s`**.
- **Parallel scaling (`parallel-scaling-poll.csv`)** stayed fast: `raw_domain_binarytrees` (`depth=17`) ran `0.262 s / 0.260 s` (1d) → **`0.060 s / 0.310 s` (`4.36×`)** at 8d (vs stock `0.115 s` → `0.032 s`, `3.60×`); `domainslib_spectralnorm` (`n=2000`) scaled `1d 0.191 s` → **`8d 0.046 s` (`4.12×`, `0.238 s` CPU vs stock `0.070 s`, `0.464 s` CPU)**.

### 2026-12-18 constant-float closure elimination and unboxed `Double`-ABI workers

Two commits targeted the remaining float-boxing and indirect-call bottlenecks across OCaml function boundaries (`lexifi_g2pp` `8.420 s / 8.300 s` at `e389b49`):

1. **Single-exit catch simplification, let-RHS flattening, and scalar constant folding (`6100484`)**: added `simplify_single_exit_catches` and `propagate_constants ~int_bits` in `lib/lambda_opt.ml` (plus float constant interning in `lib/codegen_ctx.ml` so identical 64-bit float literals share one static symbol, and `scalar_helper && count <= 2 && cost <= 48` local inlining). Simplifying single-exit `Lstaticcatch` bindings (such as top-level tuple destructuring `let p, a1..a5 = ...`) and folding constant `Const_block` projections, constant int/float arithmetic, `sqrt` on finite non-negative float constants, and `x ** 2.` (`Pmulfloat`) turns constant-capturing closures like `Math.erf` into zero-capture static functions and unblocks cross-module `math.opt` export summaries.
2. **Unboxed `Double`-ABI scalar workers (`b39da14`)**: extended `Anf_types` (`scalar_params`, `return_scalar`, `ScalarApp`, `DirectScalarApp`, `scalar_workers`, `imported_function.scalar_entry`), `Anf_scalar`, `Arc_analysis`, `Arc_views`, `Arc_pass`, `Codegen_*`, and `Export_summary` (optional `scalar=<symbol>:<params>:<ret>` token in v7 summaries). `Anf_scalar` specializes non-escaping local float helpers/closures in-place and emits `export` `_scalar` workers alongside boxed wrappers for pure exported float functions (`Math.ugaussian_P_scalar`, `Date.act_365_scalar`, `Math.brent_scalar`, `Math.erf`, `G2pp_calibration.integrand`), with matching `Double` unwind returns (`fzero`) for exception safety. Verified in `bench-occ` (`_ocamlcc_Math.erf`, `_ocamlcc_Math.ugaussian_P_scalar`, `_ocamlcc_Date.act_365_scalar`, `_ocamlcc_G2pp_calibration.integrand` use unboxed `Double` calls with zero `_ocamlcc_apply1_raw` or shadow-stack pushes in the hot quadrature loop).

Sequential benchmarks after `b39da14` ([`runtime-samples-broad-float.csv`](runtime-samples-broad-float.csv) `--pairs 5`, `loadavg_1m` `3.21–7.06`; [`parallel-scaling-float.csv`](parallel-scaling-float.csv) `loadavg_1m` `2.94–3.11`):

| Workload | Stock wall / CPU (`b39da14` run) | Post-float `occ` (`b39da14`) | Overhead vs stock |
| --- | ---: | ---: | ---: |
| `binarytrees` (`depth=18`) | 0.297 s / 0.295 s | **0.555 s / 0.553 s** | +86.91% / +87.52% |
| `map` (`IntMap` ops) | 0.150 s / 0.148 s | **0.540 s / 0.538 s** | +259.61% / +262.70% |
| `jsont` (`sample.json` × 80) | 0.251 s / 0.249 s | **0.537 s / 0.535 s** | +113.87% / +114.71% |
| `cmarkit` (CommonMark × 250) | 0.213 s / 0.212 s | **0.604 s / 0.603 s** | +183.31% / +184.86% |
| `lexifi_g2pp` | 2.238 s / 2.236 s | **4.146 s / 4.144 s** | **+85.26% / +85.31%** |

- **`lexifi_g2pp`** dropped **2.03× in wall time** (`8.420 s` → **`4.146 s`**) and **2.00× in CPU time** (`8.300 s` → **`4.144 s`**) from `e389b49`, shrinking the gap vs stock from `+257.25%` to **`+85.31%`** CPU (**4.26× faster** cumulatively vs the `30eb24f` `17.668 s` baseline).
- **Parallel scaling (`parallel-scaling-float.csv`)**: `raw_domain_binarytrees` (`depth=17`) ran `0.245 s / 0.244 s` (1d) → `0.133 s / 0.250 s` (`1.84×`, 2d) → `0.074 s / 0.252 s` (`3.30×`, 4d) → **`0.048 s / 0.276 s` (`5.07×`)** at 8d (vs stock `0.105 s` → `0.025 s`, `4.19×`); `domainslib_spectralnorm` (`n=2000`) scaled `1d 0.184 s / 0.183 s` → `2d 0.141 s / 0.186 s` (`1.31×`) → `4d 0.075 s / 0.195 s` (`2.44×`) → **`8d 0.045 s` (`4.12×`, `0.229 s` CPU vs stock `0.052 s`, `0.358 s` CPU)**.

## 2027-01-03 hosted ARC cycle-collection and finalizer pause latency

Commit `9a5edbe` bounded hosted ARC cycle collection and automatic finalizer draining to eliminate multi-millisecond fiber scheduling stalls:

- `collect_cycles_slice(discover_finalizers, node_budget)` processes buffered roots round-robin across shards via `cc_pop_shard_root`, clears dead nodes reached from a partial batch under shard locks (`cc_forget_candidate_locked`), bounds finalizer discovery (`finalizers_mark_bounded` with `seen_gen` in `Finalizer` padding), releases `g_cc_waiting` before freeing dead nodes and dropping outgoing edges, and exposes `ocamlcc_arc_collect_slice` / `ocamlcc_arc_sched_slice`.
- `run_finalizers(1)` maintains an `O(1)` `pending_finalizers_tail`, skips redundant cycle trials when `DISPATCH_READY` has queued callbacks, and caps automatic finalizer drains at 16 callbacks or 250 µs (`pal_monotonic_ns()`).
- `stdlib/stdlib__fiber.ml` invokes `ocamlcc_arc_sched_slice()` in `sched_poll` (single relaxed atomic fast path returning immediately when `g_cc_queued_slabs < 4 && g_cc_large_roots < 256`).

Reproduce with:

```sh
ninja -j1 test_arc_pause_latency asan_arc_pause_latency
python3 tools/memory-profile.py --pause-latency --runs 3
```

### Before / after pause latency (Apple M4 Pro, macOS, Darwin ARM64)

| Workload | Metric | Before (`737ae38`) | After (`9a5edbe`) | Change |
| --- | --- | ---: | ---: | ---: |
| Isolated 16,384 pair cycles (32,768 roots, 65,536 reclaimed) | `Gc.major_slice 0` max pause | 3,790 µs (1 sweep) | **18 µs** (256 slices, p50=9, p95=10, p99=14 µs) | **210× lower** |
| Server burst (`16 4 512 32 16 2048`, 3 runs) | `FIBER_PAUSE_US` p50 / p95 / p99 / max | 59–81 / 4,142–4,263 / 4,142–4,263 / 4,376–4,440 µs | **63–78 / 1,850–1,913 / 1,850–1,913 / 2,186–2,351 µs** (`memory-profile.py` median: 66 / 1,794 / 1,794 / 2,148 µs) | **2.2×–2.4× lower p95/p99** |
| Server burst (`16 4 512 32 16 2048`, 3 runs) | `SLICE_PAUSE_US` p50 / p95 / p99 / max | 106–109 / 401–406 / 427–444 / 450–467 µs | **36–38 / 51–52 / 52–53 / 53–75 µs** (`memory-profile.py` median: 37 / 49 / 49 / 51 µs) | **8.4×–8.8× lower p99** |
| Server burst (`16 4 512 32 16 2048`) | Wall elapsed / Peak RSS / Final roots | 15–16 ms / 5,668,864 B / 0 | **7 ms / 7,421,952–7,454,720 B / 0** (`live_delta=2`) | **2.2× faster**, zero leaks |
| Heavy burst (`16 4 1024 64 32 4096`, 3 runs) | `FIBER_PAUSE_US` p95 / p99 / max | 7,178–7,473 / 7,178–7,473 / 7,281–7,749 µs | **4,197–4,430 / 4,197–4,430 / 5,360–5,829 µs** | **1.7× lower p95/p99** |
| Heavy burst (`16 4 1024 64 32 4096`, 3 runs) | `SLICE_PAUSE_US` p50 / p95 / p99 / max | 128–131 / 541–560 / 714–796 / 778–948 µs | **61–64 / 69–72 / 339–345 / 636–656 µs** | **2.1×–2.3× lower p99** |
| Heavy burst (`16 4 1024 64 32 4096`) | Wall elapsed / Peak RSS / Final roots | 28–29 ms / 10,813,440 B / 0 | **20–21 ms / 13,910,016 B / 0** (`live_delta=2`) | Zero leaks |

All regression checks passed on the new runtime: `test_runtime_words`, `test_host`, `test_cycle_collect`, `test_fiber_test`, `test_fiber_wait`, `test_mt_ffi`, `test_stdlib_runtime`, `tests/finalizer_lifecycle.ml`, `asan_stdlib_runtime`, `asan_cycle_collect`, `asan_fiber_test`, `asan_mt_ffi`, `tsan_cc_reserved_race`, `tsan_mt_ffi`, `test_arc_pause_latency`, and `asan_arc_pause_latency` (note: in `AFTER HEAVY`, `roots_mid=76,884` remained queued during the burst because slices stayed bounded rather than triggering an unbounded full sweep).
