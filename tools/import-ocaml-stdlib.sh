#!/usr/bin/env bash
set -euo pipefail
exec python3 "$(dirname "$0")/import_ocaml_stdlib.py" "$@"
