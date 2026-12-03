#!/bin/sh
set -eu

qbe=$1
source=$(dirname "$0")/qbe_call_sinks.ssa
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
"$qbe" -d G "$source" >"$work/gcm.log" 2>&1
sed -n '/^> After GCM:/,$p' "$work/gcm.log" | awk '
    /call \$arc_release_val/ { released = 1 }
    /sar %x, 1/ { shifted = released }
    END { if (!shifted) exit 1 }
'
echo 'QBE call-aware sinking: PASS'
