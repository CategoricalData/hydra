#!/usr/bin/env bash
# Hermetic test for sync.sh's generator_kernel_trees_present (#1076): the Phase 1.5 skip ("coder JSON fresh") must not
# be taken when the generator host's hydra-kernel tree is absent or empty, because the generator coder copies that
# follow then fail on it (main CI run 53250772410: stamps restored from the stack-work cache, dist/java not cached).
# The function is extracted from bin/sync.sh and run against a scratch root with a stubbed generator_config.
#
# Usage:
#   bin/test-generator-kernel-trees.sh

set -euo pipefail

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
SYNC="$SCRIPT_DIR/sync.sh"
PASS=0
FAIL=0
fail() { echo "  FAIL: $*"; FAIL=$((FAIL + 1)); }
pass() { echo "  PASS: $*"; PASS=$((PASS + 1)); }

WORK="$(mktemp -d -t hydra-kernel-trees.XXXXXX)"
trap 'rm -rf "$WORK"' EXIT

# Extract the function body (from its header to the first column-0 closing brace).
awk '/^generator_kernel_trees_present\(\) \{/{p=1} p{print} p&&/^\}/{exit}' "$SYNC" > "$WORK/fn.sh"
[ -s "$WORK/fn.sh" ] || { echo "FAIL: generator_kernel_trees_present not found in sync.sh"; exit 1; }

# The Phase 1.5 stale branch must consult it (a regression that drops the wiring would otherwise pass).
grep -q '! "\$JP_FRESH_CHECK" "\$HYDRA_ROOT" || ! generator_kernel_trees_present' "$SYNC" \
    || { echo "FAIL: sync.sh's Phase 1.5 condition does not call generator_kernel_trees_present"; exit 1; }

export HYDRA_ROOT="$WORK/root"
mkdir -p "$HYDRA_ROOT/heads/java/bin" "$HYDRA_ROOT/heads/haskell/bin"
printf '#!/bin/sh\n' > "$HYDRA_ROOT/heads/java/bin/assemble-distribution.sh"
chmod +x "$HYDRA_ROOT/heads/java/bin/assemble-distribution.sh"
generator_config() { echo "${STUB_DEFAULT-java}"; }
# shellcheck disable=SC1091
source "$WORK/fn.sh"

run() { ( unset GENERATOR_HOST; "$@" ) >/dev/null 2>&1 && echo present || echo absent; }

echo "=== test-generator-kernel-trees.sh (#1076) ==="

echo "[case 1] java generator, no dist/java -> absent (heal must run)"
[ "$(run generator_kernel_trees_present)" = absent ] && pass "missing tree" || fail "missing tree judged present"

echo "[case 2] java generator, empty kernel tree -> absent"
mkdir -p "$HYDRA_ROOT/dist/java/hydra-kernel/src/main/java"
[ "$(run generator_kernel_trees_present)" = absent ] && pass "empty tree" || fail "empty tree judged present"

echo "[case 3] java generator, populated kernel tree -> present"
mkdir -p "$HYDRA_ROOT/dist/java/hydra-kernel/src/main/java/hydra/core"
echo "class X {}" > "$HYDRA_ROOT/dist/java/hydra-kernel/src/main/java/hydra/core/X.java"
[ "$(run generator_kernel_trees_present)" = present ] && pass "populated tree" || fail "populated tree judged absent"

echo "[case 4] haskell generator -> present (the step is a no-op there)"
[ "$(STUB_DEFAULT=haskell run generator_kernel_trees_present)" = present ] && pass "haskell" || fail "haskell judged absent"

echo "[case 5] generator host undeterminable -> absent (fail safe)"
[ "$(STUB_DEFAULT='' run generator_kernel_trees_present)" = absent ] && pass "empty generator" || fail "empty generator judged present"

echo "[case 6] generator host with no head of its own -> present"
[ "$(STUB_DEFAULT=java-published run generator_kernel_trees_present)" = present ] && pass "no head" || fail "no head judged absent"

echo ""
echo "=== test-generator-kernel-trees.sh: $PASS pass, $FAIL fail ==="
[ "$FAIL" -eq 0 ]
