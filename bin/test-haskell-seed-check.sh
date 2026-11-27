#!/usr/bin/env bash
# Hermetic regression test (#846, #825) for bin/lib/check-haskell-seed.py, the per-package check that
# bin/sync.sh uses to decide which dist/haskell packages to reseed through the Java-host seeder before the
# Haskell head is built. A miss here means a worktree wedges: the head build needs a generated file that
# only the head itself could regenerate (#846 S1: a deleted dist/haskell/<coder>/.../Coder.hs), or it fails
# with "Not in scope" after a rebase past a JSON change (#825).
#
# Uses a synthetic dist/ tree under a temp dir; touches nothing in the worktree except a read-only argument
# check of heads/java/bin/seed-dist-haskell.sh, which exits before any Java runs. Needs bash and python3.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
FAILS=0
CHECK=("python3" "$ROOT/bin/lib/check-haskell-seed.py")
expect() {  # expect <description> <expected stale output (grep -E pattern, or empty)>
    local desc="$1" want="$2" got
    got="$("${CHECK[@]}" stale "$TMP" hydra-x hydra-y)"
    if { [ -z "$want" ] && [ -z "$got" ]; } || { [ -n "$want" ] && printf '%s\n' "$got" | grep -Eq "$want"; }; then
        echo "  ok    $desc"
    else
        echo "  FAIL  $desc (got: ${got:-<nothing>}; want: ${want:-<nothing>})"
        FAILS=$((FAILS + 1))
    fi
}

J="$TMP/dist/json/hydra-x/src"
H="$TMP/dist/haskell/hydra-x/src"
mkdir -p "$J/main/json/hydra/x" "$J/test/json/hydra/x" "$TMP/dist/json/hydra-y/src/main/json"
echo '{"mainModules": ["hydra.x.coder", "hydra.x.syntax"], "testModules": ["hydra.x.testSuite"]}' \
    > "$J/main/json/manifest.json"
echo '{"module": "hydra.x.coder"}' > "$J/main/json/hydra/x/coder.json"
echo '{"module": "hydra.x.syntax"}' > "$J/main/json/hydra/x/syntax.json"
echo '{"module": "hydra.x.testSuite"}' > "$J/test/json/hydra/x/testSuite.json"
echo '{}' > "$TMP/dist/json/hydra-y/src/main/json/other.json"  # no manifest: never checked

echo "=== check-haskell-seed.py ==="
expect "absent dist/haskell/<pkg> is stale" '^hydra-x	missing dist/haskell/hydra-x$'
mkdir -p "$H/main/haskell/Hydra/X" "$H/test/haskell/Hydra/X"
echo "module Hydra.X.Coder where" > "$H/main/haskell/Hydra/X/Coder.hs"
echo "module Hydra.X.Syntax where" > "$H/main/haskell/Hydra/X/Syntax.hs"
echo "module Hydra.X.TestSuite where" > "$H/test/haskell/Hydra/X/TestSuite.hs"
expect "complete tree without a seed stamp is stale" '^hydra-x	no seed stamp'
"${CHECK[@]}" record "$TMP" hydra-x hydra-y
expect "recorded tree is fresh; a package without a manifest is skipped" ''
if [ -e "$TMP/dist/haskell/hydra-y" ]; then
    echo "  FAIL  record created dist/haskell/hydra-y for a package without a manifest"; FAILS=$((FAILS + 1))
fi
mv "$H/main/haskell/Hydra/X/Coder.hs" "$TMP/Coder.hs"
expect "#846 S1: deleted Coder.hs is stale" '^hydra-x	missing dist/haskell/hydra-x/src/main/haskell/Hydra/X/Coder.hs$'
mv "$H/main/haskell/Hydra/X/Syntax.hs" "$TMP/Syntax.hs"
expect "several deleted modules are counted" 'Coder.hs \(and 1 more\)$'
mv "$TMP/Coder.hs" "$TMP/Syntax.hs" "$H/main/haskell/Hydra/X/"
mv "$H/test/haskell/Hydra/X/TestSuite.hs" "$TMP/TestSuite.hs"
expect "deleted test module is stale" 'src/test/haskell/Hydra/X/TestSuite.hs$'
mv "$TMP/TestSuite.hs" "$H/test/haskell/Hydra/X/"
expect "restored tree is fresh again" ''
echo '{"module": "hydra.x.coder", "changed": true}' > "$J/main/json/hydra/x/coder.json"
expect "#825: JSON changed after the stamp is stale" '^hydra-x	dist/haskell/hydra-x differs from dist/json/hydra-x$'
echo '{"module": "hydra.x.extra"}' > "$J/test/json/hydra/x/extra.json"
"${CHECK[@]}" record "$TMP" hydra-x
expect "re-recorded after regeneration is fresh" ''

want="$(cd "$TMP/dist/json/hydra-x" && find src -type f -name '*.json' -print0 \
    | LC_ALL=C sort -z | xargs -0 sha256sum | sha256sum | cut -d' ' -f1)"
if [ "$(cat "$TMP/dist/haskell/hydra-x/build/seed-input.sha256")" = "$want" ]; then
    echo "  ok    stamp equals the original sync.sh kernel hash (existing stamps stay valid)"
else
    echo "  FAIL  stamp differs from the original sync.sh kernel hash"; FAILS=$((FAILS + 1))
fi

echo "=== seed-dist-haskell.sh --packages ==="
rc=0
"$ROOT/heads/java/bin/seed-dist-haskell.sh" --repo-root "$ROOT" --packages hydra-kernel,hydra-bogus \
    >/dev/null 2>&1 || rc=$?
if [ "$rc" = 2 ]; then echo "  ok    unknown package rejected before seeding"
else echo "  FAIL  unknown package: rc=$rc, want 2"; FAILS=$((FAILS + 1)); fi

if [ "$FAILS" -gt 0 ]; then
    echo "FAILED: $FAILS check(s)"
    exit 1
fi
echo "All checks passed."
