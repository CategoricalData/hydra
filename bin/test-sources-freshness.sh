#!/usr/bin/env bash
# Hermetic regression test (#672) for two invariants that keep ordinary syncs off the Haskell build:
#
#   F1  bin/lib/check-sources-fresh.py (the #773 fast-path gate in bin/sync.sh) reports a module-source
#       edit as stale, both on a cold tree (no stamp: compared against the merge-base with origin/main)
#       and on a warm tree (compared against the stamp recorded after Phase 1). A miss here means a
#       source edit followed by a non-Haskell sync silently leaves dist/json stale. After a pull or
#       rebase (stale stamp, tree as on origin/main) it reports fresh, so the next sync stays Haskell-free.
#   K10/K11  bin/test.sh and demos/bootstrapping/bin/bootstrap-all.sh take the shared-~/.stack build
#       slot only when haskell is in scope, and forward the original argv when they do.
#
# Uses a synthetic git repository and a fake with-stack-slot.sh under a temp dir; touches nothing in
# the worktree. Needs only bash, git and python3.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT
FAILS=0
check() {  # check <description> <expected-rc> <command...>
    local desc="$1" want="$2"; shift 2
    local rc=0
    "$@" >/dev/null 2>&1 || rc=$?
    if [ "$rc" = "$want" ]; then echo "  ok    $desc"; else echo "  FAIL  $desc (rc=$rc, want $want)"; FAILS=$((FAILS + 1)); fi
}

echo "=== F1: check-sources-fresh.py ==="
REPO="$TMP/repo"
mkdir -p "$REPO/bin/lib" "$REPO/packages/hydra-kernel/src/main/hydra/hydra/core" \
         "$REPO/packages/hydra-pg/src/main/haskell/Hydra/Sources/Pg" "$REPO/packages/hydra-pg/src/main/haskell/Other"
cp "$ROOT/bin/lib/check-sources-fresh.py" "$REPO/bin/lib/"
FRESH=("python3" "$REPO/bin/lib/check-sources-fresh.py" "$REPO")
echo "module hydra.core.a" > "$REPO/packages/hydra-kernel/src/main/hydra/hydra/core/a.hydra"
echo '{"name": "hydra-kernel"}' > "$REPO/packages/hydra-kernel/package.json"
echo "module Hydra.Sources.Pg.Model where" > "$REPO/packages/hydra-pg/src/main/haskell/Hydra/Sources/Pg/Model.hs"
echo "module Other.Helper where" > "$REPO/packages/hydra-pg/src/main/haskell/Other/Helper.hs"
echo "dist/json/build/" > "$REPO/.gitignore"  # as in the real repo: the stamps are not tracked
git -C "$REPO" init -q -b main
git -C "$REPO" -c user.email=t@t -c user.name=t add -A
git -C "$REPO" -c user.email=t@t -c user.name=t commit -q -m init
git -C "$REPO" update-ref refs/remotes/origin/main HEAD

check "cold: unmodified sources are fresh" 0 "${FRESH[@]}"
echo "-- edit" >> "$REPO/packages/hydra-kernel/src/main/hydra/hydra/core/a.hydra"
check "cold: modified .hydra is stale" 1 "${FRESH[@]}"
git -C "$REPO" checkout -q -- packages
echo "module hydra.core.b" > "$REPO/packages/hydra-kernel/src/main/hydra/hydra/core/b.hydra"
check "cold: untracked .hydra is stale" 1 "${FRESH[@]}"
rm "$REPO/packages/hydra-kernel/src/main/hydra/hydra/core/b.hydra"
rm "$REPO/packages/hydra-pg/src/main/haskell/Hydra/Sources/Pg/Model.hs"
check "cold: deleted Haskell DSL source is stale" 1 "${FRESH[@]}"
git -C "$REPO" checkout -q -- packages
echo "-- edit" >> "$REPO/packages/hydra-pg/src/main/haskell/Other/Helper.hs"
check "cold: non-source Haskell file does not count" 0 "${FRESH[@]}"
git -C "$REPO" checkout -q -- packages
echo "-- edit" >> "$REPO/packages/hydra-kernel/src/main/hydra/hydra/core/a.hydra"
git -C "$REPO" -c user.email=t@t -c user.name=t commit -qam "branch edit"
check "cold: source edit committed on the branch is stale" 1 "${FRESH[@]}"
"${FRESH[@]}" --record
check "warm: stamp recorded after Phase 1 is fresh" 0 "${FRESH[@]}"
echo '{"name": "hydra-kernel", "textualSources": "all"}' > "$REPO/packages/hydra-kernel/package.json"
check "warm: package.json edit after the stamp is stale" 1 "${FRESH[@]}"
git -C "$REPO" checkout -q -- packages
# A pull or rebase moves the sources and the committed dist/json together: the stamp goes stale, but the tree
# matches origin/main, so it is still fresh. A local change to either on top of that is stale.
mkdir -p "$REPO/dist/json/hydra-kernel"
echo '{"a": 2}' > "$REPO/dist/json/hydra-kernel/a.json"
echo "-- upstream" >> "$REPO/packages/hydra-kernel/src/main/hydra/hydra/core/a.hydra"
git -C "$REPO" -c user.email=t@t -c user.name=t add -A
git -C "$REPO" -c user.email=t@t -c user.name=t commit -q -m "upstream source + dist/json"
git -C "$REPO" update-ref refs/remotes/origin/main HEAD
check "stale stamp: sources and dist/json as on origin/main are fresh" 0 "${FRESH[@]}"
echo '{"a": 3}' > "$REPO/dist/json/hydra-kernel/a.json"
check "stale stamp: locally changed dist/json is stale" 1 "${FRESH[@]}"
git -C "$REPO" checkout -q -- dist
echo '{}' > "$REPO/dist/json/hydra-kernel/new.json"
check "stale stamp: untracked dist/json file is stale" 1 "${FRESH[@]}"
rm "$REPO/dist/json/hydra-kernel/new.json"
echo "-- local" >> "$REPO/packages/hydra-kernel/src/main/hydra/hydra/core/a.hydra"
check "stale stamp: locally changed source is stale" 1 "${FRESH[@]}"
git -C "$REPO" checkout -q -- packages

echo "=== Step B: check-sources-fresh.py --stale-packages ==="
stale_is() {  # stale_is <description> <expected packages, space-separated>
    local got
    got="$("${FRESH[@]}" --stale-packages 2>/dev/null | tr '\n' ' ' | sed 's/ $//')" || got="<rc $?>"
    if [ "$got" = "$2" ]; then echo "  ok    $1"; else echo "  FAIL  $1 (got '$got', want '$2')"; FAILS=$((FAILS + 1)); fi
}
"${FRESH[@]}" --record
stale_is "nothing stale after a record" ""
echo "-- edit" >> "$REPO/packages/hydra-kernel/src/main/hydra/hydra/core/a.hydra"
stale_is "warm: a .hydra edit names its package only" "hydra-kernel"
echo "-- edit" >> "$REPO/packages/hydra-pg/src/main/haskell/Hydra/Sources/Pg/Model.hs"
stale_is "warm: edits in two packages name both" "hydra-kernel hydra-pg"
"${FRESH[@]}" --record
stale_is "warm: recording again clears both" ""
git -C "$REPO" checkout -q -- packages
stale_is "stale stamp, tree as on origin/main: nothing stale" ""
rm "$REPO/dist/json/build/sources-stamp-packages.json"
echo "-- edit" >> "$REPO/packages/hydra-pg/src/main/haskell/Hydra/Sources/Pg/Model.hs"
stale_is "cold: a Haskell DSL edit names its package" "hydra-pg"
git -C "$REPO" checkout -q -- packages
# A rebase onto commits ahead of origin/main (a batch): sources and dist/json arrive together, committed, so the
# stamp's package is not stale; a source change without its dist/json, or not committed, still is.
PG_JSON="$REPO/dist/json/hydra-pg/src/main/json/m.json"
PG_DSL="$REPO/packages/hydra-pg/src/main/haskell/Hydra/Sources/Pg/Model.hs"
commit() { git -C "$REPO" -c user.email=t@t -c user.name=t add -A; git -C "$REPO" -c user.email=t@t -c user.name=t commit -qm "$1"; }
mkdir -p "$(dirname "$PG_JSON")"
echo '{"m": 1}' > "$PG_JSON"
commit "pg dist/json"
git -C "$REPO" update-ref refs/remotes/origin/main HEAD
"${FRESH[@]}" --record
echo "-- batch" >> "$PG_DSL"; echo '{"m": 2}' > "$PG_JSON"
commit "batch: pg source + dist/json"
stale_is "rebase: a committed source + dist/json pair is not stale" ""
check "rebase: a committed source + dist/json pair is fresh" 0 "${FRESH[@]}"
echo "-- source only" >> "$PG_DSL"
commit "pg source without dist/json"
stale_is "rebase: a committed source edit without its dist/json is stale" "hydra-pg"
echo '{"m": 4}' > "$PG_JSON"
commit "regenerate pg dist/json"
stale_is "rebase: a source commit followed by its regenerated dist/json is not stale" ""
git -C "$REPO" reset -q --hard HEAD~2
echo "-- local" >> "$PG_DSL"; echo '{"m": 3}' > "$PG_JSON"
stale_is "an uncommitted source + dist/json pair is stale" "hydra-pg"
"${FRESH[@]}" --record
git -C "$REPO" checkout -q -- packages
stale_is "reverting the source after a sync is stale (dist/json still from the edit)" "hydra-pg"
git -C "$REPO" checkout -q -- dist
# A pull of a source edit with no dist/json effect: the merge-base pair vouches for that package, even though the
# branch has its own dist/json change in another package.
"${FRESH[@]}" --record
echo "-- no JSON effect" >> "$PG_DSL"
commit "upstream: pg source only"
git -C "$REPO" update-ref refs/remotes/origin/main HEAD
mkdir -p "$REPO/dist/json/hydra-kernel/src/main/json"
echo '{"k": 1}' > "$REPO/dist/json/hydra-kernel/src/main/json/k.json"
commit "branch: kernel dist/json"
stale_is "pull: a package matching the merge-base is not stale beside another package's dist/json change" ""

echo "=== K10/K11: build-slot guards ==="
T="$TMP/slot"
mkdir -p "$T/bin" "$T/demos/bootstrapping/bin" "$T/dist/json/hydra-build/src/main/json"
cp "$ROOT/bin/test.sh" "$T/bin/"
cp "$ROOT/demos/bootstrapping/bin/bootstrap-all.sh" "$T/demos/bootstrapping/bin/"
echo '{"testMatrix": ["haskell", "java", "python"], "lisp": []}' > "$T/dist/json/hydra-build/src/main/json/languages.json"
# The fake slot wrapper records its argv and stops; the fake sync.sh stops the real work.
printf '#!/bin/bash\necho "$@" > "%s/slot.log"\nexit 0\n' "$T" > "$T/bin/with-stack-slot.sh"
printf '#!/bin/bash\nexit 0\n' > "$T/bin/sync.sh"
chmod +x "$T/bin/"*.sh "$T/demos/bootstrapping/bin/"*.sh
slot_taken() {  # slot_taken <expected yes|no> <command...>; also checks argv is forwarded
    local want="$1"; shift
    rm -f "$T/slot.log"
    (cd "$T" && env -u HYDRA_STACK_SLOT_HELD timeout 20 "$@" >/dev/null 2>&1) || true
    local got=no
    if [ -f "$T/slot.log" ]; then
        got=yes
        local fwd="${*:2}"
        if [[ "$(cat "$T/slot.log")" != *"-- $1 $fwd" ]]; then
            echo "  FAIL  $* : slot taken but argv not forwarded ($(cat "$T/slot.log"))"; FAILS=$((FAILS + 1)); return
        fi
    fi
    if [ "$got" = "$want" ]; then echo "  ok    slot=$want: $*"; else echo "  FAIL  slot=$got (want $want): $*"; FAILS=$((FAILS + 1)); fi
}
slot_taken no  bin/test.sh --no-sync java,python
slot_taken yes bin/test.sh --no-sync haskell,java
slot_taken yes bin/test.sh --no-sync all
slot_taken no  demos/bootstrapping/bin/bootstrap-all.sh --hosts java --targets python
slot_taken yes demos/bootstrapping/bin/bootstrap-all.sh --hosts java --targets haskell,python --tag x
slot_taken yes demos/bootstrapping/bin/bootstrap-all.sh --hosts all
slot_taken no  demos/bootstrapping/bin/bootstrap-all.sh test --paths java-to-python
slot_taken yes demos/bootstrapping/bin/bootstrap-all.sh test
slot_taken no  demos/bootstrapping/bin/bootstrap-all.sh display

echo ""
if [ "$FAILS" -gt 0 ]; then echo "test-sources-freshness: $FAILS failure(s)"; exit 1; fi
echo "test-sources-freshness: all checks passed"
