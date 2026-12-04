#!/usr/bin/env bash
# Regression test for #841: Python writes __pycache__ bytecode into dist/python whenever it imports from there
# (tests, the Python host). bin/digest.sh must not record those files as generated output, and must not report an
# output tree stale when they appear, change or vanish. Synthetic tree in a temp dir; needs only bash, jq, sha256sum.

set -euo pipefail

HYDRA_ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
TMP="$(mktemp -d -t test-841-pyc-XXXXXX)"
trap 'rm -rf "$TMP"' EXIT
fail() { echo "FAIL: $*" >&2; exit 1; }

JSON_ROOT="$TMP/dist/json"
OUT="$TMP/dist/python/hydra-test841/src/main/python"
IN_DIGEST="$JSON_ROOT/hydra-test841/build/main/digest.json"
OUT_DIGEST="$TMP/dist/python/hydra-test841/build/main/digest.json"
mkdir -p "$JSON_ROOT/hydra-test841/src/main/json" "$OUT/hydra/lib/__pycache__" "$(dirname "$OUT_DIGEST")"
echo '{"mainModules":[]}' > "$JSON_ROOT/hydra-test841/src/main/json/manifest.json"
echo 'x = 1' > "$OUT/hydra/lib/lists.py"
echo 'bytecode v1' > "$OUT/hydra/lib/__pycache__/lists.cpython-312.pyc"
"$HYDRA_ROOT_DIR/bin/digest.sh" refresh-input --package hydra-test841 --dist-json-root "$JSON_ROOT" >/dev/null

export HYDRA_GENERATOR_STAMP=test841 HYDRA_GENERATION_MODE=published HYDRA_GENERATION_HOST=python
"$HYDRA_ROOT_DIR/bin/digest.sh" refresh --inputs "$IN_DIGEST" --output-dir "$OUT" --output-digest "$OUT_DIGEST" >/dev/null
fresh() {
    "$HYDRA_ROOT_DIR/bin/digest.sh" fresh --check-only --inputs "$IN_DIGEST" --output-dir "$OUT" \
        --output-digest "$OUT_DIGEST" >/dev/null 2>&1
}

jq -e '.outputs[] | select(.key | contains("__pycache__"))' "$OUT_DIGEST" >/dev/null \
    && fail "bytecode cache recorded as generated output"
jq -e '.outputs[] | select(.key == "hydra/lib/lists.py")' "$OUT_DIGEST" >/dev/null \
    || fail "generated file not recorded"
fresh || fail "freshly stamped tree should be fresh"
echo 'bytecode v2' > "$OUT/hydra/lib/__pycache__/lists.cpython-312.pyc"
echo 'new' > "$OUT/hydra/lib/__pycache__/chars.cpython-312.pyc"
fresh || fail "a changed or new bytecode cache file made the tree stale"
rm -rf "$OUT/hydra/lib/__pycache__"
fresh || fail "a removed bytecode cache made the tree stale"
echo 'x = 2' > "$OUT/hydra/lib/lists.py"
fresh && fail "an edited generated file should still be stale"

echo "PASS: #841 digest.sh ignores __pycache__ in output trees"
