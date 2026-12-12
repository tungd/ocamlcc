# Native runtime comparisons

Run from the repository root on an idle host with Git, Python 3, Ninja,
`pgrep` and the stock OCaml 5.5 toolchain available.

```sh
ninja toolchain
python3 tools/runtime-bench.py all --pairs 24
```

Select one project with `sandmark`, `js_of_ocaml`, `domainslib`, `batteries`
or `containers` in place of `all`. The runner fetches pinned sources into
`build/runtime-bench`. Each compiler gets a fresh directory containing the
same bytes. These single-threaded workloads use `ocamlopt -O3` and
`occ build --release --single-thread-rc`.
Both retain language bounds checks and assertions. Build time is excluded.
A warmup pair precedes the measured pairs, alternating which binary runs
first. The runner checks exit status and compares stdout byte for byte,
including the warmup. A nonzero exit, empty output or mismatch stops the run.

Each timestamped directory contains the sources, executables, expected output
and `results.json` with arguments, compiler and source fingerprints, run order
and timings. The comparison uses the ratio of median elapsed times, including
process startup. Child CPU time includes user and system time. Use
`--pairs N` to change the sample count (default 7). The runner serializes
benchmark sessions. Unrelated builds can run concurrently and affect timings.
It writes one CSV per session, where pair zero is the excluded warmup.
The complete run checks that the OCamlCC executable hash stays the same.

## Measurements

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
