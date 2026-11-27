#!/usr/bin/env bash
# Layer 2 batch assembler: produce haskell distributions for every
# package in a single bootstrap-from-json invocation. Much faster than
# calling assemble-distribution.sh once per package because the JSON
# universe is loaded only once.
# --- #814 build-slot guard: this script runs `stack build`/`exec`/`test` directly, so serialize it under the
# shared-~/.stack slot unless already held (reentrant: sync.sh and the other guarded drivers call it). Placed
# before any argument parsing so the ORIGINAL argv is forwarded; help-only invocations skip the slot. ---
if [ -z "${HYDRA_STACK_SLOT_HELD:-}" ] && [ "${1:-}" != "--help" ] && [ "${1:-}" != "-h" ]; then
  exec "$( cd "$( dirname "${BASH_SOURCE[0]}" )/../../.." && pwd )/bin/with-stack-slot.sh" --label "assemble-all.sh" -- "$0" "$@"
fi

set -euo pipefail

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
HEAD_DIR="$( cd "$SCRIPT_DIR/.." && pwd )"
HYDRA_ROOT_DIR="$( cd "$HEAD_DIR/../.." && pwd )"

DIST_ROOT="$HYDRA_ROOT_DIR/dist/haskell"

while [ $# -gt 0 ]; do
    case "$1" in
        --dist-root) DIST_ROOT="$2"; shift 2 ;;
        *) shift ;;
    esac
done

echo "=== Assembling haskell distributions (batch mode, all packages) ==="
echo "  Output root: $DIST_ROOT"
echo ""

# Warm-cache short-circuit: skip BEFORE any stack invocation.
source "$HYDRA_ROOT_DIR/bin/lib/assemble-common.sh"
source "$HYDRA_ROOT_DIR/bin/lib/batch-cache.sh"
export_generation_env haskell
if batch_cache_fresh "$DIST_ROOT" "$HYDRA_ROOT_DIR/dist/json"; then
    echo "  Cache hit: every per-package digest fresh; skipping batch."
    echo "=== Done (cache hit). ==="
    exit 0
fi

BATCH_PACKAGES=$(batch_emit_packages)

# Keep-paths manifest for hand-written Haskell overlay files (#418), same
# derivation heads/haskell/bin/assemble-distribution.sh uses per-package.
# Without this, --prune-stale below deletes every overlaid module (e.g.
# hydra-kernel's Hydra.Core.Overlay.Haskell.Lib.*, the umbrella Hydra.hs) on
# every batch run, since the generator only knows about what it just wrote.
# Scan every package with an overlay tree, not just hydra-kernel — hydra,
# hydra-pg, and hydra-typescript also have hand-written Haskell overlay
# source (see heads/haskell/bin/overlay-kernel-runtime.sh).
KEEP_MANIFEST="$(mktemp -t hydra-keep-paths-haskell.XXXXXX)"
trap 'rm -f "$KEEP_MANIFEST"' EXIT
for pkg_overlay_dir in "$HYDRA_ROOT_DIR"/overlay/haskell/*/; do
    pkg="$(basename "$pkg_overlay_dir")"
    OVERLAY_SRC="$pkg_overlay_dir/src"
    if [ -d "$OVERLAY_SRC" ]; then
        ( cd "$OVERLAY_SRC" && find . -type f -print \
            | sed 's|^\./||' \
            | awk -v base="$DIST_ROOT/$pkg/src" -F/ '{
                  ss = $1 "/" $2;                         # e.g. main/haskell
                  rel = substr($0, length(ss) + 2);       # path after "main/haskell/"
                  printf "%s/%s\t%s\n", base, ss, rel;
              }' \
            >> "$KEEP_MANIFEST" )
    fi
done

# Stale-file pruning is handled by bootstrap-from-json --prune-stale (#357).
cd "$HYDRA_ROOT_DIR/heads/haskell"
# #416: digest-check no longer needed here (refresh promoted to bin/digest.sh); only bootstrap-from-json is built.
stack build hydra:exe:bootstrap-from-json >/dev/null 2>&1

# Invalidate per-target digests so Stage 7 can't trust stale records.
# Scoped to $BATCH_PACKAGES — packages outside the batch emit set
# (e.g. hydra-pg, hydra-ext) keep their digests untouched; those are
# managed by per-package assemble-distribution.sh runs.
for pkg in $BATCH_PACKAGES; do
    rm -f "$DIST_ROOT/$pkg/build/main/digest.json" "$DIST_ROOT/$pkg/build/test/digest.json"
done

echo "Step 1: Generating main haskell modules for every package..."
# --include-ext is omitted: hydra-ext's targetLanguages does not include
# haskell, so it's outside the batch matrix. Per-package regen via
# heads/haskell/bin/assemble-distribution.sh hydra-ext is supported.
stack exec bootstrap-from-json -- \
    --target haskell \
    --all-packages \
    --include-coders --include-dsls \
    --prune-stale --keep-paths-from "$KEEP_MANIFEST" \
    --output "$DIST_ROOT"

echo ""
echo "Step 2: Generating test haskell modules..."
stack exec bootstrap-from-json -- \
    --target haskell \
    --all-packages \
    --include-coders --include-dsls --include-tests \
    --prune-stale --keep-paths-from "$KEEP_MANIFEST" \
    --output "$DIST_ROOT"

# No per-package post-processing today — the generator emits
# Hydra.Core.Test.TestEnv references directly. See docs/recipes/maintenance.md
# "Known accepted patches" for the history.

cd "$HYDRA_ROOT_DIR"

# Refresh per-source-set digests for fresh-check cache. Driven by
# $BATCH_PACKAGES, not by walking dist: every package the batch
# generator emitted must have a main source set on disk, so a missing
# dist/haskell/<pkg>/src/main/haskell/ is an error (signal of a broken
# bootstrap-from-json pass) rather than something to silently skip.
# The test source set is optional — gated on whether the input test
# digest at dist/json/<pkg>/build/test/digest.json exists.
for pkg in $BATCH_PACKAGES; do
    pkg_dir="$DIST_ROOT/$pkg"
    # Main set: required.
    input_digest="$HYDRA_ROOT_DIR/dist/json/$pkg/build/main/digest.json"
    out_set_dir="$pkg_dir/src/main/haskell"
    out_digest="$pkg_dir/build/main/digest.json"
    if [ ! -f "$input_digest" ]; then
        echo "ERROR: missing input digest for $pkg main: $input_digest" >&2
        exit 1
    fi
    if [ ! -d "$out_set_dir" ]; then
        echo "ERROR: missing generated output for $pkg main: $out_set_dir" >&2
        exit 1
    fi
    # #416: promoted pure-bash digest executor (was `stack exec digest-check -- refresh`).
    "$HYDRA_ROOT_DIR/bin/digest.sh" refresh \
        --inputs "$input_digest" \
        --output-dir "$out_set_dir" \
        --output-digest "$out_digest"
    # Test set: optional, gated on input test digest presence.
    test_input_digest="$HYDRA_ROOT_DIR/dist/json/$pkg/build/test/digest.json"
    if [ -f "$test_input_digest" ]; then
        test_out_set_dir="$pkg_dir/src/test/haskell"
        test_out_digest="$pkg_dir/build/test/digest.json"
        if [ ! -d "$test_out_set_dir" ]; then
            echo "ERROR: missing generated test output for $pkg: $test_out_set_dir" >&2
            exit 1
        fi
        # #416: promoted pure-bash digest executor (was `stack exec digest-check -- refresh`).
        "$HYDRA_ROOT_DIR/bin/digest.sh" refresh \
            --inputs "$test_input_digest" \
            --output-dir "$test_out_set_dir" \
            --output-digest "$test_out_digest"
    fi
    # #846: record the seed stamp checked by bin/sync.sh (worktree's own dist/haskell only).
    if [ "$DIST_ROOT" = "$HYDRA_ROOT_DIR/dist/haskell" ]; then
        python3 "$HYDRA_ROOT_DIR/bin/lib/check-haskell-seed.py" record "$HYDRA_ROOT_DIR" "$pkg"
    fi
done

echo ""
echo "=== Done. Batch haskell assembly complete under $DIST_ROOT ==="
