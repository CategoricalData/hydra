#!/usr/bin/env bash
# Restore the committed coder JSON of each host-native coder package whose dist/json tree differs from HEAD (#846).
#
# The native coder drivers (bin/generate-hydra-{java,python,scala}-from-*.sh) compile the coder's native source
# against dist/<lang>/ trees that the INSTALLED coder generated: dist/json/hydra-<coder> is transcribed into
# dist/haskell/hydra-<coder> and compiled into the Haskell head, which emits those trees. If the installed coder is
# an intermediate, buggy version, the trees it emits can fail to compile, and the driver that would export the
# corrected coder never runs: the broken coder blocks its own replacement. bin/sync.sh calls this script when a
# native coder step fails, then re-runs once. The committed coder JSON is the last known-good coder:
#   - bin/lib/check-haskell-seed.py sees dist/haskell/hydra-<coder> differ from the restored JSON, and sync.sh
#     reseeds it through the Java-host seeder, which runs the published host's coders, not the installed one;
#   - the generator stamp's coder-copy component (bin/lib/assemble-common.sh) then invalidates every target tree
#     the buggy coder emitted;
#   - the native driver re-exports the coder from its current source, overwriting the restored JSON.
# The freshness records of Phase 1.5 and Phase 5 hash inputs only, so they are dropped to force that re-export.
#
# Usage: restore-committed-coders.sh <hydra-root>
# Prints each restored package, one per line; prints nothing when every coder tree matches HEAD.
set -euo pipefail

ROOT="${1:?usage: restore-committed-coders.sh <hydra-root>}"
CODER_PACKAGES="hydra-jvm hydra-java hydra-python hydra-scala"

restored=0
for pkg in $CODER_PACKAGES; do
    src="dist/json/$pkg/src"
    [ -d "$ROOT/$src" ] || continue
    [ -n "$(git -C "$ROOT" status --porcelain -- "$src")" ] || continue
    if git -C "$ROOT" cat-file -e "HEAD:$src" 2>/dev/null; then
        git -C "$ROOT" restore --source=HEAD --worktree -- "$src"
    fi
    git -C "$ROOT" clean -fdq -- "$src"
    rm -f "$ROOT/dist/json/$pkg/build/phase5-input-cache.txt"
    echo "$pkg"
    restored=1
done
if [ "$restored" = 1 ]; then
    rm -f "$ROOT/heads/haskell/.stack-work/java-python-json-cache.txt"
fi
