#!/usr/bin/env bash
# Hermetic regression test (#846 S2) for bin/lib/restore-committed-coders.sh, which bin/sync.sh runs when a native
# coder step fails: an installed buggy coder can emit dist/<lang>/ trees its own corrected source cannot compile
# against, so sync.sh restores the committed coder JSON and re-runs once. A miss here means the worktree stays wedged
# behind the broken coder, or a restore clobbers a coder tree that was not dirty.
#
# Uses a throwaway git repo under a temp dir; touches nothing in the worktree. Needs bash and git.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
FAILS=0
RESTORE="$ROOT/bin/lib/restore-committed-coders.sh"
check() {  # check <description> <command...>
    local desc="$1"; shift
    if "$@"; then echo "  ok    $desc"; else echo "  FAIL  $desc"; FAILS=$((FAILS + 1)); fi
}

R="$TMP/repo"
mkdir -p "$R"
git -C "$R" init -q
for pkg in hydra-java hydra-python; do
    mkdir -p "$R/dist/json/$pkg/src/main/json/hydra/${pkg#hydra-}"
    echo '{"coder": "good"}' > "$R/dist/json/$pkg/src/main/json/hydra/${pkg#hydra-}/coder.json"
done
git -C "$R" add -A
git -C "$R" -c user.name=t -c user.email=t@t commit -qm init

JAVA_CODER="$R/dist/json/hydra-java/src/main/json/hydra/java/coder.json"
JP_CACHE="$R/heads/haskell/.stack-work/java-python-json-cache.txt"
mkdir -p "$(dirname "$JP_CACHE")" "$R/dist/json/hydra-java/build" "$R/dist/json/hydra-python/build"
touch "$JP_CACHE" "$R/dist/json/hydra-java/build/phase5-input-cache.txt" \
    "$R/dist/json/hydra-python/build/phase5-input-cache.txt"

echo "=== restore-committed-coders.sh ==="
check "clean coder trees: nothing restored" test -z "$("$RESTORE" "$R")"
check "clean coder trees: freshness records kept" test -f "$JP_CACHE"

echo '{"coder": "buggy"}' > "$JAVA_CODER"
echo '{"new": true}' > "$R/dist/json/hydra-java/src/main/json/hydra/java/extra.json"
mkdir -p "$R/dist/json/hydra-scala/src/main/json"
echo '{}' > "$R/dist/json/hydra-scala/src/main/json/coder.json"  # a coder tree absent from HEAD
out="$("$RESTORE" "$R")"
check "dirty coder trees are reported" test "$out" = "$(printf 'hydra-java\nhydra-scala')"
check "modified coder JSON is restored from HEAD" grep -q '"good"' "$JAVA_CODER"
check "untracked coder JSON is removed" test ! -e "$R/dist/json/hydra-java/src/main/json/hydra/java/extra.json"
check "a coder tree absent from HEAD is removed" test ! -e "$R/dist/json/hydra-scala/src/main/json/coder.json"
check "restored package's Phase 5 record is dropped" test ! -e "$R/dist/json/hydra-java/build/phase5-input-cache.txt"
check "clean package's Phase 5 record is kept" test -f "$R/dist/json/hydra-python/build/phase5-input-cache.txt"
check "Phase 1.5 record is dropped" test ! -e "$JP_CACHE"
check "restored worktree matches HEAD" test -z "$(git -C "$R" status --porcelain -- dist/json/hydra-java/src dist/json/hydra-scala/src)"

echo '{"coder": "staged-buggy"}' > "$JAVA_CODER"
git -C "$R" add "$JAVA_CODER"
check "a staged coder change is restored too" test "$("$RESTORE" "$R")" = hydra-java
check "staged change: worktree file matches HEAD" grep -q '"good"' "$JAVA_CODER"

if [ "$FAILS" -gt 0 ]; then
    echo "FAILED: $FAILS check(s)"
    exit 1
fi
echo "All checks passed."
