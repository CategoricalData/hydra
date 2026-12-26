#!/usr/bin/env bash
# Test for bin/check-no-test-modules-in-main-json.py (#1068): hermetic, builds a scratch dist/json tree.
# The check must pass on a clean tree and fail once a declared test module is written under src/main/json.

set -euo pipefail

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
CHECK="$SCRIPT_DIR/check-no-test-modules-in-main-json.py"

TMP="$(mktemp -d "${TMPDIR:-/tmp}/hydra-check-test-modules.XXXXXX")"
trap 'rm -rf "$TMP"' EXIT

PKG="$TMP/hydra-x"
mkdir -p "$PKG/src/main/json/hydra/x" "$PKG/src/test/json/hydra/x/test"
echo '{"mainModules": ["hydra.x.a"], "testModules": ["hydra.x.test.t"]}' > "$PKG/src/main/json/manifest.json"
echo '{}' > "$PKG/src/main/json/hydra/x/a.json"
echo '{}' > "$PKG/src/test/json/hydra/x/test/t.json"

python3 "$CHECK" --dist-json-root "$TMP" >/dev/null \
    || { echo "FAIL: the check rejected a clean tree" >&2; exit 1; }

mkdir -p "$PKG/src/main/json/hydra/x/test"
echo '{}' > "$PKG/src/main/json/hydra/x/test/t.json"
if python3 "$CHECK" --dist-json-root "$TMP" >/dev/null 2>&1; then
    echo "FAIL: the check accepted a test module under src/main/json" >&2
    exit 1
fi
echo "PASS"
