# Cortex-M library fixtures

The score and sensor fixtures exercise `occ compile-embedded`. The compiler
emits C and a header from its post-ARC IR. The board SDK links the generated
sources and `runtime/embedded` into a static archive, and the firmware owns
startup and UART output.

```sh
ninja -j1 test_embedded_library
```

This generates the C sources and headers under `build/embedded_prototype/stateful/`
and runs the host harness. The arithmetic fixture checks 514 results, including
31-bit wraparound, with zero live objects after each call. The sensor fixture
replays 448 samples through a hysteresis filter and checks independent handles,
threshold crossings, invalid inputs, capacity handling, and teardown.

The compiler can also emit one unit directly.

```sh
build/bin/occ compile-embedded tests/embedded_prototype/filter.ml \
  -o build/filter_generated.c --emit-header build/filter_generated.h
```

The generated header uses the embedded tagged-value ABI. Calls consume owned
arguments and return owned results. The fixture's `filter.h` provides a typed
`create`, `step`, and `destroy` API above that ABI. The runtime is single-threaded
and uses fixed slots for acyclic blocks with up to three fields. The compiler
rejects unsupported source constructs.

## Firmware and simulation

Run these from the repository root after generating the C sources. The Pico app
uses Pico SDK 2.3.1 and the nRF app uses a Zephyr 4.2.0 workspace for
`nrf52840dk/nrf52840`.

```sh
source_dir="$PWD/tests/embedded_prototype"
probe_dir="$PWD/build/embedded_prototype/stateful"

# With PICO_SDK_PATH and the Arm cross toolchain set.
cmake -G Ninja -S "$source_dir/pico" -B "$probe_dir/pico" \
  -DPICO_BOARD=pico -DCMAKE_BUILD_TYPE=MinSizeRel \
  -DGENERATED_DIR="$probe_dir"
cmake --build "$probe_dir/pico" --parallel 1

# With a Zephyr workspace and its Arm toolchain active.
(cd /path/to/zephyr-workspace &&
  west build -b nrf52840dk/nrf52840 -d "$probe_dir/nrf" \
    "$source_dir/nrf" -o=-j1 -- -DGENERATED_DIR="$probe_dir")
```

The RP2040 simulator uses Node 24, `rp2040js` 1.4.3, and that release's
`demo/bootrom.ts`. The nRF52840 simulation uses Renode 1.17.1.

```sh
# NODE_PATH points to the directory containing rp2040js.
node tests/embedded_prototype/pico/simulate.cjs \
  build/embedded_prototype/stateful/pico/embedded_probe.bin /path/to/demo/bootrom.ts

probe_dir="$PWD/build/embedded_prototype/stateful"
renode --disable-xwt --plain --console \
  -e "\$firmware=@$probe_dir/nrf/zephyr/zephyr.elf; \$uart_log=@$probe_dir/nrf-uart.log; include @$PWD/tests/embedded_prototype/nrf/simulate.resc"
cat "$probe_dir/nrf-uart.log"
```

Both firmwares report the replay and capacity results over UART. The peak byte
count measures occupied slots. The arena byte count measures the full reserved
pool. The [roadmap](../../.okf/concepts/roadmap.md#stateful-embedded-library)
records the simulator runs and firmware sizes.
