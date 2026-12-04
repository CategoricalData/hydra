#!/usr/bin/env bash
# Regression test for #841: an output written under a non-default generator host (GENERATOR_HOST=haskell) records
# that host's generator stamp, so the default-host probe misses on the stamp although the output is valid.
# assemble_fresh_under_other_generator must find the host whose stamp matches, and must still report a real miss.
# Synthetic package in a temp dir; reads the repo's hydra.json and generator sources, writes only the temp dir.

set -euo pipefail

HYDRA_ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
export HYDRA_ROOT_DIR
source "$HYDRA_ROOT_DIR/bin/lib/assemble-common.sh"

TMP="$(mktemp -d -t test-841-gen-XXXXXX)"
trap 'rm -rf "$TMP"' EXIT

PKG=hydra-test841
JSON_ROOT="$TMP/dist/json"
SRC="$JSON_ROOT/$PKG/src/main/json"
OUT="$TMP/dist/haskell/$PKG/src/main/haskell"
IN_DIGEST="$JSON_ROOT/$PKG/build/main/digest.json"
OUT_DIGEST="$TMP/dist/haskell/$PKG/build/main/digest.json"

mkdir -p "$SRC" "$OUT" "$(dirname "$OUT_DIGEST")"
echo '{"mainModules":["test841.mod"]}' > "$SRC/manifest.json"
echo '{"v":1}' > "$SRC/mod.json"
echo 'generated' > "$OUT/Mod.hs"
"$HYDRA_ROOT_DIR/bin/digest.sh" refresh-input --package "$PKG" --dist-json-root "$JSON_ROOT" >/dev/null

fail() { echo "FAIL: $*" >&2; exit 1; }

# Generate under the haskell generator host.
( export GENERATOR_HOST=haskell
  export_generation_env haskell
  "$HYDRA_ROOT_DIR/bin/digest.sh" refresh --inputs "$IN_DIGEST" --output-dir "$OUT" \
      --output-digest "$OUT_DIGEST" >/dev/null )

# Probe under the default generator host, as check-dist-fresh does.
unset GENERATOR_HOST
export_generation_env haskell
[ "$(generator_config '.default')" != haskell ] || fail "test assumes the default generator host is not haskell"
if report="$(assemble_check_fresh_readonly "$IN_DIGEST" "$OUT" "$OUT_DIGEST" 2>&1)"; then
    fail "default-host probe should miss on the generator stamp"
fi
[[ "$report" == *"generator stamp mismatch"* ]] || fail "expected a stamp mismatch, got: $report"
before="$HYDRA_GENERATOR_STAMP"

gen="$(assemble_fresh_under_other_generator haskell "$IN_DIGEST" "$OUT" "$OUT_DIGEST")" \
    || fail "output generated under GENERATOR_HOST=haskell not recognized"
[ "$gen" = haskell ] || fail "matched the wrong generator host: $gen"
[ "$HYDRA_GENERATOR_STAMP" = "$before" ] && [ -z "${GENERATOR_HOST:-}" ] \
    || fail "the retry changed the caller's generation environment"

# A real change is still a miss under every host.
echo 'edited' > "$OUT/Mod.hs"
if assemble_fresh_under_other_generator haskell "$IN_DIGEST" "$OUT" "$OUT_DIGEST" >/dev/null; then
    fail "a modified output was reported fresh"
fi

echo "PASS: #841 outputs from another generator host count as fresh, real misses still fail"
