#!/usr/bin/env bash
# Step 3: validate data.nt against shapes.nt with pyshacl (run steps 1 and 2 first).
# Pass --invalid to validate a deliberately broken copy of the data instead (expect: does not conform).
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/common.sh"
DATA="$OUT_DIR/data.nt"
if [ "${EXTRA_ARGS[0]:-}" = "--invalid" ]; then
  "$PY" "$DEMO_DIR/src/break_data.py" "$DATA" "$OUT_DIR/invalid.nt"
  DATA="$OUT_DIR/invalid.nt"
fi
set +e
"$VENV/bin/pyshacl" --max-depth "${SHACL_MAX_DEPTH:-60}" --shacl "$OUT_DIR/shapes.nt" --shacl-file-format nt --data-file-format nt "$DATA" \
  > "$OUT_DIR/validation.txt"
STATUS=$?
set -e
head -n 40 "$OUT_DIR/validation.txt"
echo "(full report: $OUT_DIR/validation.txt)"
exit $STATUS
