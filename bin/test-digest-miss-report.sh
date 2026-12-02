#!/usr/bin/env bash
# Regression test for #841: a `bin/digest.sh fresh` cache miss names its cause.
#
# A land chain's bootstrap prep re-ran a full sync on a just-synced tree, and the log said only
# "output files missing or modified; cache miss", so the culprit could not be found. Each miss now reports
# which entry differs: the input or dependency keys (changed / added / removed), the generator stamp's
# recorded revision plus the components the current stamp covers, or the output file's path.
#
# Hermetic: builds its own input/output digest pair over a temp dir with a fixed generator stamp; no coder run,
# no stack, no real dist tree needed.
#
# Usage:
#   bin/test-digest-miss-report.sh

set -euo pipefail

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
DIGEST_SH="$SCRIPT_DIR/digest.sh"

export HYDRA_GENERATOR_STAMP="miss-report-stamp-0001"
export HYDRA_GENERATION_MODE="published"
export HYDRA_GENERATION_HOST="java"
export HYDRA_GENERATION_HYDRA_VERSION="0.0.0-test"
export HYDRA_GENERATION_REVISION="deadbeef-test"
export HYDRA_GENERATION_TIMESTAMP="2020-01-01T00:00:00Z"
unset HYDRA_GENERATOR_STAMP_INPUTS

TMP="$(mktemp -d -t hydra-digest-miss-report.XXXXXX)"
trap 'rm -rf "$TMP"' EXIT

fail=0
pass() { echo "  PASS: $*"; }
report_fail() { echo "  FAIL: $*" >&2; fail=1; }

# A fresh fixture: two output files and an input digest with two modules and one dependency, refreshed so that
# `fresh` starts as a hit.
make_fixture() {
    local root="$TMP/$1"
    mkdir -p "$root/out/pkg" "$root/build"
    echo "alpha content" > "$root/out/pkg/Alpha.txt"
    echo "beta content" > "$root/out/pkg/Beta.txt"
    cat > "$root/input.json" <<'EOF'
{
  "digestFormatVersion": 2,
  "moduleFormatVersion": 1,
  "selfHash": "selfhash-abc123",
  "dependencyHashes": [
    {"key": "hydra-kernel", "value": "dephash-kernel-999"}
  ],
  "moduleHashes": [
    {"key": "hydra.pkg.alpha", "value": "modhash-alpha-111"},
    {"key": "hydra.pkg.beta",  "value": "modhash-beta-222"}
  ]
}
EOF
    bash "$DIGEST_SH" refresh --inputs "$root/input.json" --output-dir "$root/out" \
        --output-digest "$root/build/digest.json" >/dev/null
    bash "$DIGEST_SH" fresh --inputs "$root/input.json" --output-dir "$root/out" \
        --output-digest "$root/build/digest.json" >/dev/null || report_fail "$1: fixture is not fresh after refresh"
    FIX="$root"
}

# Run `fresh` on the fixture, require a miss, and return its report in MISS.
expect_miss() {
    if MISS="$(bash "$DIGEST_SH" fresh --inputs "$FIX/input.json" --output-dir "$FIX/out" \
            --output-digest "$FIX/build/digest.json" 2>&1)"; then
        report_fail "$1: expected a cache miss, got a hit"
        MISS=""
    fi
}

expect_line() {
    if printf '%s\n' "$MISS" | grep -qF -- "$2"; then
        pass "$1"
    else
        report_fail "$1: no line containing '$2' in:"
        printf '%s\n' "$MISS" | sed 's/^/      /' >&2
    fi
}

echo "=== test-digest-miss-report.sh (#841) ==="

make_fixture changed-input
jq '.moduleHashes[1].value = "modhash-beta-333"' "$FIX/input.json" > "$FIX/input.new" && mv "$FIX/input.new" "$FIX/input.json"
expect_miss "changed input"
expect_line "a changed input names its module" "changed: hydra.pkg.beta"

make_fixture added-input
jq '.moduleHashes += [{"key": "hydra.pkg.gamma", "value": "modhash-gamma-444"}]' "$FIX/input.json" > "$FIX/input.new" \
    && mv "$FIX/input.new" "$FIX/input.json"
expect_miss "added input"
expect_line "an added input names its module" "added: hydra.pkg.gamma"

make_fixture removed-input
jq 'del(.moduleHashes[0])' "$FIX/input.json" > "$FIX/input.new" && mv "$FIX/input.new" "$FIX/input.json"
expect_miss "removed input"
expect_line "a removed input names its module" "removed: hydra.pkg.alpha"

make_fixture changed-dep
jq '.dependencyHashes[0].value = "dephash-kernel-000"' "$FIX/input.json" > "$FIX/input.new" \
    && mv "$FIX/input.new" "$FIX/input.json"
expect_miss "changed dependency"
expect_line "a changed dependency names its package" "changed: hydra-kernel"

make_fixture changed-stamp
MISS="$(HYDRA_GENERATOR_STAMP="miss-report-stamp-0002" \
        HYDRA_GENERATOR_STAMP_INPUTS=$'kernel:host:hydra-kernel:0.0.0-test\ncoder:abc' \
        bash "$DIGEST_SH" fresh --inputs "$FIX/input.json" --output-dir "$FIX/out" \
            --output-digest "$FIX/build/digest.json" 2>&1)" && report_fail "changed stamp: expected a cache miss"
expect_line "a stamp miss shows the recorded revision" "recorded at revision deadbeef-test, 2020-01-01T00:00:00Z"
expect_line "a stamp miss lists the current stamp's components" "coder:abc"

make_fixture missing-output
rm "$FIX/out/pkg/Beta.txt"
expect_miss "missing output"
expect_line "a missing output names its path" "output file missing ($FIX/out/pkg/Beta.txt)"

make_fixture modified-output
echo "edited" >> "$FIX/out/pkg/Alpha.txt"
expect_miss "modified output"
expect_line "a modified output names its path" "output file modified since generation ($FIX/out/pkg/Alpha.txt)"

if [ "$fail" -ne 0 ]; then
    echo "test-digest-miss-report: FAILED" >&2
    exit 1
fi
echo "test-digest-miss-report: OK"
