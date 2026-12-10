#!/usr/bin/env bash
# Layer 2 assembler: produce a complete Haskell distribution for one package.
#
# Usage:
#   assemble-distribution.sh <pkg> [--dist-root <dir>] [--json-root <dir>]
#
# Produces <dist-root>/<pkg>/ (default: ../../dist/haskell/<pkg>/) by:
#   1. Calling Layer 1 run_layer1_transform haskell (assemble-common.sh) for main modules
#   2. Calling Layer 1 run_layer1_transform haskell for test modules (if the
#      package has any)
#   (No package-specific post-processing today; the TestGraph patch was
#    retired in #307 — the DSL emits TestEnv refs directly.)
#
# Assemblers do NOT run tests. Testing is Layer 2.5's job
# (test-distribution.sh), invoked separately. See
# feature_290_packaging-plan.md, "Sync system redesign / Layer 2".
#
# Note: the Haskell head has no per-package build file to generate — the
# monolithic packages/hydra-haskell/hydra.cabal references every dist subdir
# via its source-dirs list. Future work: per-package .cabal files.

set -euo pipefail

if [ $# -lt 1 ]; then
    echo "Usage: $0 <package> [--dist-root <dir>] [--json-root <dir>]" >&2
    echo "" >&2
    echo "Packages: hydra-kernel, hydra-haskell, hydra-java, hydra-python," >&2
    echo "          hydra-scala, hydra-lisp, hydra-pg, hydra-rdf," >&2
    echo "          hydra-rocq, hydra-typescript, hydra-ext" >&2
    exit 1
fi

PACKAGE="$1"
shift

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
HYDRA_HASKELL_DIR="$( cd "$SCRIPT_DIR/.." && pwd )"
HYDRA_ROOT_DIR="$( cd "$HYDRA_HASKELL_DIR/../.." && pwd )"

DIST_ROOT="$HYDRA_ROOT_DIR/dist/haskell"

while [ $# -gt 0 ]; do
    case "$1" in
        --dist-root) DIST_ROOT="$2"; shift 2 ;;
        --json-root) shift 2 ;;  # forwarded to Layer 1 via --dist-json-root
        *) shift ;;
    esac
done

OUT_DIR="$DIST_ROOT/$PACKAGE"
OUT_MAIN="$OUT_DIR/src/main/haskell"
OUT_TEST="$OUT_DIR/src/test/haskell"
DIST_JSON_ROOT="$HYDRA_ROOT_DIR/dist/json"
INPUT_DIGEST_MAIN="$DIST_JSON_ROOT/$PACKAGE/build/main/digest.json"
INPUT_DIGEST_TEST="$DIST_JSON_ROOT/$PACKAGE/build/test/digest.json"
OUTPUT_DIGEST_MAIN="$OUT_DIR/build/main/digest.json"
OUTPUT_DIGEST_TEST="$OUT_DIR/build/test/digest.json"
TEST_JSON_DIR="$DIST_JSON_ROOT/$PACKAGE/src/test/json"

echo "=== Assembling Haskell distribution: $PACKAGE ==="
echo "  Output: $OUT_DIR"
echo ""

# Per-source-set freshness check via digest-check. See
# heads/java/bin/assemble-distribution.sh for the pattern; same shape
# across every target language.
source "$HYDRA_ROOT_DIR/bin/lib/assemble-common.sh"

# Per-target generator stamp: invalidates output digests when the
# Haskell-emit transform's sources change without the per-package JSON
# inputs themselves changing. See assemble-common.sh and #347.
export_generation_env haskell

# Keep-paths manifest for the hand-written Haskell overlay files that
# overlay-kernel-runtime.sh merged into dist/haskell/<pkg>/. Without it,
# --prune-stale below deletes them: the prune keeps only what the generator
# just wrote, and overlay files are copied, never generated — the "copy" half
# of `dist/<lang>/<pkg>/ = transform(packages/) + copy(overlay/)`.
#
# Concretely (caught by a full sync): the Haskell-target assemble of
# hydra-typescript pruned Hydra/Overlay/Haskell/Dsl/TypeScript/Helpers.hs, which
# package.yaml's source-dirs glob legitimately expects, breaking the head build
# with "can't find source for Hydra/Overlay/Haskell/Dsl/TypeScript/Helpers".
#
# Python/Scheme/Go already do this; Haskell was the gap. Its overlay copy is a
# single global step (overlay-kernel-runtime.sh in sync-haskell.sh), not a
# per-package Step 0, so there was no copy step here to emit the manifest —
# hence deriving it from the overlay tree directly. Format is the one both prune
# paths key on: "<SOURCE_SET_DIR>\t<relPath>" (see python/bin/copy-overlay.sh and
# readKeepPathsFiles). The overlay layout is src/<config>/haskell/<rel>, so the
# source-set dir is the first two components.
KEEP_MANIFEST="$(mktemp -t hydra-keep-paths-haskell.XXXXXX)"
trap 'rm -f "$KEEP_MANIFEST"' EXIT
OVERLAY_SRC="$HYDRA_ROOT_DIR/overlay/haskell/$PACKAGE/src"
if [ -d "$OVERLAY_SRC" ]; then
    ( cd "$OVERLAY_SRC" && find . -type f -print \
        | sed 's|^\./||' \
        | awk -v base="$OUT_DIR/src" -F/ '{
              ss = $1 "/" $2;                         # e.g. main/haskell
              rel = substr($0, length(ss) + 2);       # path after "main/haskell/"
              printf "%s/%s\t%s\n", base, ss, rel;
          }' \
        >> "$KEEP_MANIFEST" )
fi

# Step 1: Main modules.
if assemble_check_fresh "$INPUT_DIGEST_MAIN" "$OUT_MAIN" "$OUTPUT_DIGEST_MAIN" "$KEEP_MANIFEST"; then
    echo "Step 1: Main modules unchanged; skipping main regeneration."
else
    rm -f "$OUTPUT_DIGEST_MAIN"
    echo "Step 1: Generating main Haskell modules..."
    run_layer1_transform haskell "$PACKAGE" main \
        --output "$DIST_ROOT" --include-dsls \
        --prune-stale --keep-paths-from "$KEEP_MANIFEST"
    assemble_refresh_digest "$INPUT_DIGEST_MAIN" "$OUT_MAIN" "$OUTPUT_DIGEST_MAIN"
fi

# Step 2: Test modules. Any package can have a test source set (just
# `dist/json/<pkg>/src/test/json/`); the per-source-set digest mechanism
# is uniform — adding a test dir for any package automatically wires it
# into the build.
echo ""
if [ ! -d "$TEST_JSON_DIR" ]; then
    echo "Step 2: No test sources for $PACKAGE; skipping."
else
    if assemble_check_fresh "$INPUT_DIGEST_TEST" "$OUT_TEST" "$OUTPUT_DIGEST_TEST"; then
        echo "Step 2: Test modules unchanged; skipping test regeneration."
    else
        rm -f "$OUTPUT_DIGEST_TEST"
        echo "Step 2: Generating test Haskell modules..."
        run_layer1_transform haskell "$PACKAGE" test \
            --output "$DIST_ROOT" \
            --prune-stale --keep-paths-from "$KEEP_MANIFEST"
        assemble_refresh_digest "$INPUT_DIGEST_TEST" "$OUT_TEST" "$OUTPUT_DIGEST_TEST"
    fi
fi

# Step 3: Package-specific post-processing. None today — the generator emits
# Hydra.Core.Test.TestEnv references directly; see sync-haskell.sh step 5 and
# docs/recipes/maintenance.md "Known accepted patches".

# #846: dist/haskell/$PACKAGE now reflects dist/json/$PACKAGE; record the seed stamp so bin/sync.sh's
# per-package seed check does not reseed it. Only for the worktree's own dist/haskell.
if [ "$DIST_ROOT" = "$HYDRA_ROOT_DIR/dist/haskell" ]; then
    python3 "$HYDRA_ROOT_DIR/bin/lib/check-haskell-seed.py" record "$HYDRA_ROOT_DIR" "$PACKAGE"
fi

echo "=== Done. $PACKAGE assembled under $OUT_DIR ==="
