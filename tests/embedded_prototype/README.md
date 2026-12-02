# Cortex-M library prototype

Can the compiler's existing ARC pass produce a small OCaml library that an SDK
firmware can call and clean up with fixed RAM? This fixture keeps the C emitter
and single-threaded pair allocator here while that design is being explored.
The emitter consumes the compiler's post-ARC ANF and rejects operations outside
the fixture. The firmware owns startup and UART output.

```sh
sh tests/embedded_prototype/run.sh
```

The host command generates `build/embedded_prototype/score.c` and runs a C caller.
The caller checks 514 results, including 31-bit integer wraparound, and requires
the arena's live count to return to zero after every call.

## Firmware and simulation

Run these from the repository root with the generated `score.c`. The Pico app
uses Pico SDK 2.3.1 and the nRF app uses a Zephyr 4.2.0 workspace for
`nrf52840dk/nrf52840`.

```sh
source_dir="$PWD/tests/embedded_prototype"
probe_dir="$PWD/build/embedded_prototype"

# With PICO_SDK_PATH and the Arm cross toolchain set.
cmake -G Ninja -S "$source_dir/pico" -B "$probe_dir/pico" \
  -DPICO_BOARD=pico -DCMAKE_BUILD_TYPE=MinSizeRel \
  -DSCORE_SOURCE="$probe_dir/score.c"
cmake --build "$probe_dir/pico" --parallel 1

# With a Zephyr workspace and its Arm toolchain active.
(cd /path/to/zephyr-workspace &&
  west build -b nrf52840dk/nrf52840 -d "$probe_dir/nrf" \
    "$source_dir/nrf" -o=-j1 -- -DSCORE_SOURCE="$probe_dir/score.c")
```

The RP2040 simulator uses Node 24, `rp2040js` 1.4.3, and that release's
`demo/bootrom.ts`. The nRF52840 simulation uses Renode 1.17.1.

```sh
# NODE_PATH points to the directory containing rp2040js.
node tests/embedded_prototype/pico/simulate.cjs \
  build/embedded_prototype/pico/embedded_probe.bin /path/to/demo/bootrom.ts

probe_dir="$PWD/build/embedded_prototype"
renode --disable-xwt --plain --console \
  -e "\$firmware=@$probe_dir/nrf/zephyr/zephyr.elf; \$uart_log=@$probe_dir/nrf-uart.log; include @$PWD/tests/embedded_prototype/nrf/simulate.resc"
cat "$probe_dir/nrf-uart.log"
```

Both firmwares report the result over UART. The pass line includes the total
allocations and retains, peak and final live pair counts, and arena size.
The [roadmap](../../.okf/concepts/roadmap.md#cortex-m-prototype) records both
simulator runs and the measured firmware sizes.
