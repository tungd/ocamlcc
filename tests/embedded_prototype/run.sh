#!/bin/sh
set -eu

cd "$(CDPATH= cd -- "$(dirname -- "$0")/../.." && pwd)"
source=tests/embedded_prototype
runtime=${2:-runtime/embedded}
out=build/embedded_prototype/stateful
mkdir -p "$out"

if [ "$#" -eq 0 ]; then
    ninja -j1 build/bin/occ
    set -- build/bin/occ
fi
compiler=$1
"$compiler" compile-mli --nostdlib --nopervasives "$source/filter.mli" -o "$out/filter.cmi"
for unit in score filter projection features; do
    "$compiler" compile-embedded -I "$out" "$source/$unit.ml" -o "$out/${unit}_generated.c" \
        --emit-header "$out/${unit}_generated.h"
done

"${CC:-cc}" -std=c11 -O2 -Wall -Wextra -Werror -I"$source" -I"$runtime" -I"$out" \
    -fsanitize=address,undefined -fno-sanitize-recover=all \
    "$source/probe.c" "$source/filter.c" "$runtime/ocamlcc_embedded.c" \
    "$out/score_generated.c" "$out/filter_generated.c" -o "$out/probe"
"$out/probe"

"${CC:-cc}" -std=c11 -O2 -Wall -Wextra -Werror -I"$runtime" -I"$out" \
    -fsanitize=address,undefined -fno-sanitize-recover=all \
    "$source/projection_probe.c" "$runtime/ocamlcc_embedded.c" \
    "$out/projection_generated.c" -o "$out/projection_probe"
"$out/projection_probe"
python3 - "$out/projection_probe" <<'PY'
import signal
import subprocess
import sys

for case in ('0', 'outside', 'interior', 'misaligned'):
    result = subprocess.run([sys.argv[1], case], capture_output=True, timeout=5)
    if result.returncode not in (-signal.SIGILL, -signal.SIGTRAP) or result.stderr:
        sys.exit(f'arena pointer {case}: expected a trap, got {result.returncode}\n'
                 + result.stderr.decode(errors='replace'))
PY

"${CC:-cc}" -std=c11 -O2 -Wall -Wextra -Werror -I"$runtime" -I"$out" \
    -DOCAMLCC_EMBEDDED_ARENA_SLOTS=256 \
    -fsanitize=address,undefined -fno-sanitize-recover=all \
    "$source/features_probe.c" "$runtime/ocamlcc_embedded.c" \
    "$out/features_generated.c" -o "$out/features_probe"
"$out/features_probe"

"$compiler" bindgen --embedded --generated-header filter_generated.h \
    "$source/filter.mli" -o "$out/filter_typed.h" --shim "$out/filter_typed.c"
"${CC:-cc}" -std=c11 -O2 -Wall -Wextra -Werror -I"$runtime" -I"$out" \
    -fsanitize=address,undefined -fno-sanitize-recover=all \
    "$source/bindgen_probe.c" "$out/filter_typed.c" "$runtime/ocamlcc_embedded.c" \
    "$out/filter_generated.c" -o "$out/bindgen_probe"
"$out/bindgen_probe"

"$compiler" compile-embedded --emit-cmi --cmi-prefix "$out/keycode" \
    "$source/keycode.ml" -o "$out/keycode_generated.c" --emit-header "$out/keycode_generated.h"
"$compiler" compile-embedded -I "$out" \
    "$source/keymap.ml" -o "$out/keymap_generated.c" --emit-header "$out/keymap_generated.h"
"${CC:-cc}" -std=c11 -O2 -Wall -Wextra -Werror -I"$runtime" -I"$out" \
    -fsanitize=address,undefined -fno-sanitize-recover=all \
    "$source/multimod_probe.c" "$runtime/ocamlcc_embedded.c" \
    "$out/keycode_generated.c" "$out/keymap_generated.c" -o "$out/multimod_probe"
"$out/multimod_probe"

"$compiler" compile-mli --nostdlib --nopervasives "$source/hid.mli" -o "$out/hid.cmi"
"$compiler" compile-embedded -I "$out" "$source/hid.ml" -o "$out/hid_generated.c" \
    --emit-header "$out/hid_generated.h"
"$compiler" bindgen --embedded --generated-header hid_generated.h \
    "$source/hid.mli" -o "$out/hid_typed.h" --shim "$out/hid_typed.c"
"${CC:-cc}" -std=c11 -O2 -Wall -Wextra -Werror -I"$runtime" -I"$out" \
    -fsanitize=address,undefined -fno-sanitize-recover=all \
    "$source/hid_probe.c" "$out/hid_typed.c" "$runtime/ocamlcc_embedded.c" \
    "$out/hid_generated.c" -o "$out/hid_probe"
"$out/hid_probe"

unsupported=$(mktemp -d "$out/unsupported.XXXXXX")
trap 'rm -rf "$unsupported"' EXIT
printf 'let run () = 1.5\n' > "$unsupported/rejected.ml"
if "$compiler" compile-embedded "$unsupported/rejected.ml" -o "$unsupported/rejected.c" \
    --emit-header "$unsupported/rejected.h" 2> "$unsupported/stderr"; then
    echo 'embedded compiler unexpectedly accepted a float' >&2
    exit 1
fi
grep -Fq 'embedded C does not support' "$unsupported/stderr"
test ! -e "$unsupported/rejected.c" && test ! -e "$unsupported/rejected.h"
