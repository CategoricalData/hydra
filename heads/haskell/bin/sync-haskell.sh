#!/usr/bin/env bash
# Regenerate all Haskell artifacts for hydra-kernel and hydra-haskell from
# Hydra sources, via the two-stage DSL → JSON → Haskell pipeline.
#
# Stage 1 — DSL → JSON:
#   Runs the kernel DSL through the Haskell head and exports the universe
#   of Hydra modules (kernel + haskell coder + java/python/scala/lisp coders
#   + pg + rdf) to dist/json/<pkg>/src/main/json/ via the per-package
#   routing table in Hydra.PackageRouting. Test modules go to
#   dist/json/hydra-kernel/src/test/json/.
#
# Stage 2 — JSON → Haskell:
#   Runs bootstrap-from-json; each loaded module is routed to
#   dist/haskell/<package>/ based on its namespace prefix (via PackageRouting).
#   Decoder/encoder modules (hydra.{decode,encode}.*) are synthesized
#   in-memory at runtime by update-json-main (#448); no --synthesize-sources needed.
#
# This replaces the older multi-pass approach (update-haskell-kernel →
# update-kernel-tests → update-haskell-default-lib → update-haskell-sources →
# update-haskell-kernel again) with a single JSON-reading generator call.
#
# Steps performed:
#   1. Build required executables
#   2. Export kernel + test modules to JSON (DSL → JSON)
#   3. Verify JSON kernel (reconcile drift via update-json-kernel) + write manifest,
#      then check kernel-authoring source for unregistered definitions (#554)
#   4. Generate Haskell from JSON (JSON → Haskell)
#   5. Post-process generated files (no-op since #307)
#   6. Run tests (unless --no-tests)
#
# The lexicon (docs/hydra-lexicon.txt) is no longer regenerated here;
# refresh it on demand with bin/regenerate-lexicon.sh (or /lexicon()).
#
# Prerequisites:
#   - Stack is installed and configured
#
# Host mode (#370/#500):
#   --published-host  (DEFAULT)  Kernel always compiled from co-generated
#                                dist/haskell/hydra-kernel (#500: consuming it
#                                from Hackage would link generated coders against
#                                a stale kernel). Secondary coders (hydra-rocq,
#                                etc.) consumed from Hackage once published.
#                                Today equivalent to --local-host since no
#                                secondary coders are yet on Hackage.
#   --local-host                 Explicitly build the whole host from local
#                                source; no Hackage consumption of any coder.
#                                The foolproof escape — use for cutting a
#                                kernel/coder release. Per-package:
#                                set hydra.json hostOverrides[pkg]="local".
#
# Usage:
#   heads/haskell/bin/sync-haskell.sh             # Full sync (published host, all steps incl tests)
#   heads/haskell/bin/sync-haskell.sh --local-host  # Build host from local source
#   heads/haskell/bin/sync-haskell.sh --no-tests  # Skip tests (for faster iteration)
#   heads/haskell/bin/sync-haskell.sh --json-current  # dist/json is already current with the sources
#                                                 # (bin/sync.sh regenerated it with the Java driver, #672):
#                                                 # skip steps 2-3 (DSL -> JSON, kernel verify, manifest)
#   heads/haskell/bin/sync-haskell.sh --help      # Show this help

set -euo pipefail

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
HYDRA_HASKELL_DIR="$( cd "$SCRIPT_DIR/.." && pwd )"
HYDRA_ROOT_DIR="$( cd "$HYDRA_HASKELL_DIR/../.." && pwd )"

# --- #730 build-slot guard: serialize shared-~/.stack GHC builds fleet-wide. ---
# Runs `stack build`/`stack test` directly. Re-exec under bin/with-stack-slot.sh
# unless we already hold the slot (reentrant — sync.sh calls this) or this is
# help-only.
if [ -z "${HYDRA_STACK_SLOT_HELD:-}" ] && [ "${1:-}" != "--help" ] && [ "${1:-}" != "-h" ]; then
  exec "$HYDRA_ROOT_DIR/bin/with-stack-slot.sh" --label "sync-haskell.sh $*" -- "$0" "$@"
fi

source "$HYDRA_ROOT_DIR/bin/lib/common.sh"

raise_open_file_limit 4096

NO_TESTS=false
HOST_MODE=published
JSON_CURRENT=false

while [ $# -gt 0 ]; do
    case "$1" in
        --no-tests)
            NO_TESTS=true
            ;;
        --published-host)
            HOST_MODE=published
            ;;
        --local-host)
            HOST_MODE=local
            ;;
        --json-current)
            JSON_CURRENT=true
            ;;
        --help|-h)
            sed -n '2,/^$/p' "$0" | sed 's/^# \{0,1\}//'
            exit 0
            ;;
        *)
            die "Unknown argument: $1 (try --help)"
            ;;
    esac
    shift
done

cd "$HYDRA_HASKELL_DIR"

TOTAL_STEPS=6

banner2 "Synchronizing Hydra-Haskell (via DSL → JSON → Haskell)"
echo ""

# #370: emit heads/haskell/{package.yaml,stack.yaml} for the chosen host mode.
# published → kernel + Haskell coder come from published Hackage deps (extra-deps,
# version-pinned from hydra.json); local → the committed (hand-maintained) form,
# whole host built from source. Mirrors the Java json-driver / Python venv
# published-host wiring.
#
# package.yaml + stack.yaml are TRACKED files whose committed form is the
# hand-maintained LOCAL-mode source of truth (like hpack's input). Published mode
# transiently rewrites them for the build, so we restore the committed form on
# exit (success or failure) — the published-mode forms are build artifacts, never
# committed. `stack build` consumes them across all of Steps 1-6, so the restore
# must run only at the very end, hence the EXIT trap.
echo "  Host mode: $HOST_MODE"
if [ "$HOST_MODE" = "published" ]; then
    _restore_head_build_files() {
        git -C "$HYDRA_ROOT_DIR" checkout -q -- \
            heads/haskell/package.yaml heads/haskell/stack.yaml 2>/dev/null || true
    }
    trap _restore_head_build_files EXIT
fi
python3 "$HYDRA_ROOT_DIR/bin/lib/generate-head-haskell-build.py" --mode "$HOST_MODE"
echo ""

# Overlay hand-written distribution-package source onto the dist tree (#418) so
# each dist/haskell/<pkg>/ is a COMPLETE distribution package before stack build.
# MUST run before step 1: hydra-ext (a transitive dep of bootstrap-from-json)
# imports Hydra.Core.Overlay.Haskell.Lib.{Pairs,Strings,...} which live ONLY in
# overlay/haskell/hydra-kernel/.../Hydra/Overlay/Haskell/Lib/. On a cold worktree where
# the overlay has not yet been applied, step 1's stack build fails with
# "Could not find module 'Hydra.Overlay.Haskell.Lib.Pairs'". bin/sync.sh's Phase 0
# follows the same overlay→build sequence; this aligns the standalone wrapper
# with it.
echo ""
HYDRA_HASKELL_HOST_MODE="$HOST_MODE" "$SCRIPT_DIR/overlay-kernel-runtime.sh"
echo ""

# #760: snapshot the generated decoder/encoder-generator source BEFORE Step 1
# builds the exec binaries. Hydra.Generation (the synthesizer update-json-main /
# update-json-kernel link against) imports the GENERATED Hydra.Core.Decoding /
# Hydra.Core.Encoding under dist/haskell/hydra-kernel/.../Hydra/Core/ — not the DSL
# source a contributor actually edits (packages/hydra-kernel/.../Sources/Kernel/
# Terms/{Decoding,Encoding}.hs). So if dist/haskell/ is present-but-stale (a DSL
# edit to those Terms/*.hs files hasn't propagated into the generated
# Hydra/Core/{Decoding,Encoding}.hs yet), Steps 1-3 below build and run the execs
# against the STALE synthesizer: the direct kernel-JSON delta comes out
# correctly, but any hydra.*.decode.*/hydra.*.encode.* JSON the synthesizer
# derives does not reflect the edit. Step 4 then regenerates dist/haskell
# (including a corrected Hydra/Core/{Decoding,Encoding}.hs) from the JSON Steps 1-3
# just wrote — too late for this pass. Comparing these two files' hashes
# before Step 1 and after Step 4 tells us whether this run hit that gap.
DECODING_HS="$HYDRA_ROOT_DIR/dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Decoding.hs"
ENCODING_HS="$HYDRA_ROOT_DIR/dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Encoding.hs"
_hash_decoder_generator() {
    { [ -f "$DECODING_HS" ] && shasum -a 256 "$DECODING_HS"
      [ -f "$ENCODING_HS" ] && shasum -a 256 "$ENCODING_HS"
      true
    } 2>/dev/null | shasum -a 256 | awk '{print $1}'
}
# On a cold worktree (dist/haskell/ not seeded yet), BOTH files are absent
# before Step 1. Step 4 then creates them for the first time, which is not a
# fixpoint violation — there is no "previous" synthesizer state they could
# have drifted from. Only run the after-Step-4 comparison when at least one
# of the files already existed before Step 1.
DECODER_GENERATOR_PRE_EXISTED=false
if [ -f "$DECODING_HS" ] || [ -f "$ENCODING_HS" ]; then
    DECODER_GENERATOR_PRE_EXISTED=true
fi
DECODER_GENERATOR_HASH_BEFORE=$(_hash_decoder_generator)

step 1 $TOTAL_STEPS "Building required executables"
echo ""
stack build \
    hydra:exe:update-json-main \
    hydra:exe:update-json-package \
    hydra:exe:update-json-test \
    hydra:exe:update-json-manifest \
    hydra:exe:update-json-kernel \
    hydra:exe:verify-json-kernel \
    hydra:exe:bootstrap-from-json \
    hydra:exe:digest-check

if [ "$JSON_CURRENT" = true ]; then
step 2 $TOTAL_STEPS "Exporting kernel + test modules to JSON (skipped: dist/json is current, #672)"
echo ""
step 3 $TOTAL_STEPS "Verifying JSON kernel and writing manifest (skipped: dist/json is current, #672)"
echo ""
else
step 2 $TOTAL_STEPS "Exporting kernel + test modules to JSON"
echo ""
# #344: by default, the legacy Haskell DSL skips hydra.java.* / hydra.python.*
# JSON (the native generators own those paths). On a cold tree where their
# JSON is missing, set HYDRA_INCLUDE_JAVA_PYTHON=1 (sync.sh does this
# automatically) to seed the bootstrap with one Haskell-DSL pass.
JP_FLAG=""
if [ "${HYDRA_INCLUDE_JAVA_PYTHON:-0}" = "1" ]; then
    JP_FLAG="--include-java-python"
    echo "  (cold-start bootstrap: --include-java-python set; legacy Haskell DSL"
    echo "   will write hydra.java.*/hydra.python.* JSON this once; see #344)"
fi
if [ -n "$JP_FLAG" ]; then
    stack exec update-json-main -- $JP_FLAG $RTS_FLAGS
    stack exec update-json-test -- $RTS_FLAGS
else
    # #672 C0d: the .hydra-sourced packages (every package but the host-native coders) regenerate through the
    # host-neutral hydra.build.updatejson.updatePackage, from packages/ and dist/json only, as on the Java and Python
    # hosts.
    # update-json.sh also refreshes each package's input digests.
    "$HYDRA_ROOT_DIR/bin/update-json.sh" --host haskell
fi

if [ -z "$JP_FLAG" ]; then
step 3 $TOTAL_STEPS "Verifying JSON kernel and writing manifest (skipped: update-json-package wrote both, #672)"
echo ""
# The .hydra sources are the source of truth, so the DSL comparison and its DSL -> JSON reconcile no longer apply,
# and hydra.build.updatejson.updatePackage wrote each package's manifest.json and data files.
else
step 3 $TOTAL_STEPS "Verifying JSON kernel and writing manifest"
echo ""

# Warm-cache short-circuit for verify-json-kernel: skip when no .json
# under dist/json/hydra-kernel/ has changed since the last green verify.
# verify-json-kernel is pure (parses each kernel JSON module and compares
# against the in-memory kernel), so the verdict only depends on the JSON
# inputs and the verifier binary. Per-module caching is the proper fix
# (see follow-up task) — this is the coarse interim.
VERIFY_CACHE="$HYDRA_HASKELL_DIR/.stack-work/verify-json-kernel-cache.txt"
VERIFY_HASH=$(
    {
        find "$HYDRA_ROOT_DIR/dist/json/hydra-kernel" -type f -name '*.json' 2>/dev/null
        # Include the exec source so a verifier change re-triggers verification.
        find "$HYDRA_ROOT_DIR/heads/haskell/src/exec/verify-json-kernel" -type f 2>/dev/null
    } | LC_ALL=C sort | xargs shasum -a 256 2>/dev/null | shasum -a 256 | awk '{print $1}'
)

if step_cache_hit "$VERIFY_CACHE" "$VERIFY_HASH"; then
    echo "  JSON kernel inputs unchanged since last green verify; skipping."
else
    # Verify-with-reconcile (#392). verify-json-kernel decodes each committed
    # dist/json/hydra-kernel/.../<module>.json and compares it against what the
    # source DSL (kernelModules) produces. On drift it exits 1 with e.g.
    # "element count differs: N vs M". The recovery is purely mechanical: run
    # update-json-kernel — the authoritative DSL→JSON writer for exactly this
    # tree (kernelModules → dist/json/hydra-kernel/.../) —
    # then re-verify. So do that automatically instead of forcing the human to.
    #
    # This is NOT a post-generation patch: it runs the generator to make
    # dist/json match the source DSL, then re-verifies and still fails hard if
    # drift persists (which would mean a real, non-deterministic generator bug).
    # It mirrors the freshness-gate reconciliation pattern of #387 / f368f8220a.
    if stack exec verify-json-kernel -- $RTS_FLAGS; then
        step_cache_record "$VERIFY_CACHE" "$VERIFY_HASH"
    else
        echo ""
        echo "  Verify reported JSON kernel drift; reconciling via update-json-kernel..."
        echo ""
        # The full-kernel reconcile needs more heap than common.sh's -M6G default; on a cold worktree it
        # overflows (update-json-kernel.sh defaults to -M10G for the same reason).
        stack exec update-json-kernel -- ${KERNEL_RTS_FLAGS:-+RTS -K256M -A32M -M10G -RTS}
        echo ""
        echo "  Regenerated kernel JSON (drift reconciled). Changed files:"
        git -C "$HYDRA_ROOT_DIR" diff --stat -- dist/json/hydra-kernel || true
        echo ""
        echo "  Re-verifying..."
        echo ""
        if stack exec verify-json-kernel -- $RTS_FLAGS; then
            # Re-verify passed: recompute the cache hash over the now-regenerated
            # JSON so the green verdict is recorded against the current inputs.
            VERIFY_HASH=$(
                {
                    find "$HYDRA_ROOT_DIR/dist/json/hydra-kernel" -type f -name '*.json' 2>/dev/null
                    find "$HYDRA_ROOT_DIR/heads/haskell/src/exec/verify-json-kernel" -type f 2>/dev/null
                } | LC_ALL=C sort | xargs shasum -a 256 2>/dev/null | shasum -a 256 | awk '{print $1}'
            )
            step_cache_record "$VERIFY_CACHE" "$VERIFY_HASH"
            echo "  Reconciled. The regenerated dist/json is left in your working"
            echo "  tree for review/commit."
        else
            die "verify-json-kernel still reports drift after update-json-kernel regenerated the JSON. This is a real generator bug (non-deterministic DSL→JSON output), not reconcilable drift — investigate the kernel JSON generator before re-running."
        fi
    fi
fi
stack exec update-json-manifest
fi  # JP_FLAG
fi  # JSON_CURRENT

# Registration-completeness check (#554): a kernel-authoring def can be written
# as a top-level binding but never added to its module's `definitions = [...]`
# assembly list, silently vanishing from generated output with no error. Unlike
# the Java/Python ports of this check (which use runtime reflection), Haskell
# has none, so this is a source-text scanner — pure and fast, no stack/GHC
# invocation needed, so it runs unconditionally rather than being cache-gated.
if ! python3 "$HYDRA_ROOT_DIR/bin/lib/check-haskell-def-completeness.py" "$HYDRA_ROOT_DIR"; then
    die "Haskell kernel-authoring source has unregistered definition(s); see above."
fi

step 4 $TOTAL_STEPS "Generating Haskell from JSON"
echo ""

# Warm-cache short-circuit for bootstrap-from-json: skip when the JSON
# inputs under dist/json/ AND every hand-written source bootstrap-from-json
# can transitively use to produce its output are unchanged since the last
# successful run. Step 4 is pure given those inputs (parses JSON modules,
# routes per package, writes Haskell sources), so a cache hit guarantees
# the on-disk output is identical to what would be regenerated.
#
# Sources hashed:
#   * dist/json/**/*.json — the module inputs
#   * heads/haskell/src/exec/bootstrap-from-json/** — the driver
#   * heads/haskell/src/main/haskell/**.hs — hand-written runtime,
#     including Hydra.Generation, Hydra.Haskell.Generation,
#     Hydra.PackageRouting, etc. Editing any of these can change what
#     the binary emits without changing JSON inputs or the driver source;
#     omitting them left dist/haskell/ stale until a forced rebuild.
#     Matches the scope of bin/lib/check-phase1-fresh.py for consistency.
#     The right end-state is a per-transform Merkle hash of the exec's
#     transitive import closure — see #347.
BFJ_CACHE="$HYDRA_HASKELL_DIR/.stack-work/bootstrap-from-json-cache.txt"
BFJ_HASH=$(
    {
        find "$HYDRA_ROOT_DIR/dist/json" -type f -name '*.json' 2>/dev/null
        find "$HYDRA_ROOT_DIR/heads/haskell/src/exec/bootstrap-from-json" -type f 2>/dev/null
        find "$HYDRA_ROOT_DIR/heads/haskell/src/main/haskell" -type f -name '*.hs' 2>/dev/null
    } | LC_ALL=C sort | xargs shasum -a 256 2>/dev/null | shasum -a 256 | awk '{print $1}'
)

if step_cache_hit "$BFJ_CACHE" "$BFJ_HASH"; then
    echo "  JSON inputs + bootstrap-from-json unchanged since last run; skipping."
else
    stack exec bootstrap-from-json -- \
        --target haskell \
        --all-packages \
        --output "../../dist/haskell" \
        --include-dsls \
        --include-tests \
        --prune-stale \
        $RTS_FLAGS
    step_cache_record "$BFJ_CACHE" "$BFJ_HASH"
fi

# #760: decoder/encoder-generator stale-synthesizer guard. If Step 4 just
# rewrote Hydra/{Decoding,Encoding}.hs differently from what Steps 1-3 built
# and ran against, the kernel-JSON delta Step 2 wrote (and Step 3 reconciled)
# reflects the OLD synthesizer, not the one dist/haskell/ now contains — any
# hydra.*.decode.*/hydra.*.encode.* JSON that depends on the new behavior is
# missing from this pass. Re-running sync picks it up (Steps 1-3 then build
# and run against the now-current Decoding.hs/Encoding.hs), so fail loudly
# with that one-line instruction rather than silently shipping a partial
# N-of-M decode/encode delta that only surfaces later as a CI consistency-
# check failure (the #740 class; see docs/recipes/code-generation.md
# "Editing the synthesizer itself").
# Step 4 must have produced both files. If either is missing here, the paths
# above no longer match where Hydra.Generation's imports are generated (e.g.
# after a module rename), and the guard would silently never fire.
if [ ! -f "$DECODING_HS" ] || [ ! -f "$ENCODING_HS" ]; then
    die "#760 guard: expected generated $DECODING_HS and $ENCODING_HS after Step 4, but at least one is missing. Update DECODING_HS/ENCODING_HS in sync-haskell.sh to match Hydra.Generation's Decoding/Encoding imports."
fi
if [ "$DECODER_GENERATOR_PRE_EXISTED" = true ]; then
    DECODER_GENERATOR_HASH_AFTER=$(_hash_decoder_generator)
    if [ "$DECODER_GENERATOR_HASH_BEFORE" != "$DECODER_GENERATOR_HASH_AFTER" ]; then
        echo ""
        die "Decoder/encoder generator changed (Hydra/Core/Decoding.hs or Hydra/Core/Encoding.hs regenerated with new content); re-run sync to reach the fixpoint. The exec binaries this run built and used in Steps 1-3 were compiled against the PREVIOUS generator, so any hydra.*.decode.*/hydra.*.encode.* JSON derived from the new behavior was not yet written. A second run will build against the now-current generator and pick it up. See docs/recipes/code-generation.md § Editing the synthesizer itself."
    fi
fi

step 5 $TOTAL_STEPS "Post-processing generated files"
echo ""

# All post-generation patches have been eliminated as of #307. The DSL
# at packages/hydra-kernel/src/main/haskell/Hydra/Sources/Test/TestGraph.hs
# emits `TestEnv.testGraph testTypes testTerms` and `TestEnv.testContext`
# directly via the FQN stubs in Hydra.Sources.Test.TestEnv; the Scala
# line-wrap is now applied during emission via
# generateSourcesWithTransform; the EL/CL/Clojure/Scheme test_graph
# files reference test_env.* directly with no rewriting needed.
echo "  (No post-processing needed — all patches eliminated, see #307.)"

# Re-apply the overlay: step 4's `bootstrap-from-json --prune-stale` deletes
# files in each per-package output dir that are not part of its generated set,
# which includes the hand-written Hydra.Core.Overlay.Haskell.Lib.* runtime modules overlaid
# before step 1. Without this re-overlay, the rebuild below (and dependent
# packages like hydra-ext, which import Hydra.Core.Overlay.Haskell.Lib.{Pairs,Strings,...})
# fail with "Could not find module 'Hydra.Overlay.Haskell.Lib.Pairs'". The overlay
# script is idempotent. (#418)
echo ""
"$SCRIPT_DIR/overlay-kernel-runtime.sh"

# Assemble every downstream package's MAIN tree that the head compiles but step 4 does not
# emit (#823). `bootstrap-from-json --all-packages` regenerates only the baseline, DSL, and
# test trees; ext packages are normally assembled per-package. Two failure shapes otherwise:
#   * a package gains a new main module that its (regenerated) test spec imports
#     (hydra-pg: Hydra.Pg.SubtermGraph -> "Could not find module"), and
#   * a package's JSON changes but its main tree is left stale, so stack test runs OLD code
#     (hydra-rdf: ShaclRdf.hs after the #751 SHACL fix).
# assemble-distribution.sh is digest-gated (input JSON digest vs recorded output digest), so
# packages with unchanged JSON are skipped cheaply. Must run AFTER the overlay re-apply above:
# the assembler's stack build needs the kernel runtime overlay that step 4's --prune-stale deleted.
DOWNSTREAM_MAIN_PKGS="hydra-pg hydra-rdf hydra-ext hydra-rocq hydra-typescript hydra-wasm"
echo ""
for pkg in $DOWNSTREAM_MAIN_PKGS; do
    if [ ! -d "$HYDRA_ROOT_DIR/dist/json/$pkg" ]; then continue; fi
    echo "  Assembling $pkg main tree (#823)..."
    GENERATOR_HOST=haskell "$SCRIPT_DIR/assemble-distribution.sh" "$pkg"
done

# Regression guard (#823): fail fast, with a clear message, if any Hydra.Pg.* module imported by
# the hydra-pg test tree has no file in the main tree, instead of dying later inside stack test.
PG_DIST="$HYDRA_ROOT_DIR/dist/haskell/hydra-pg/src"
PG_MISSING=0
for mod in $(grep -rhoE '^import +(qualified +)?Hydra\.Pg\.[A-Za-z0-9_.]+' "$PG_DIST/test/haskell" 2>/dev/null \
        | awk '{print $NF}' | sort -u); do
    rel="$(echo "$mod" | tr . /).hs"
    if [ ! -f "$PG_DIST/main/haskell/$rel" ] && [ ! -f "$PG_DIST/test/haskell/$rel" ]; then
        echo "ERROR: hydra-pg test tree imports $mod but $rel is missing from dist/haskell/hydra-pg main (#823)" >&2
        PG_MISSING=1
    fi
done
[ "$PG_MISSING" = 0 ] || exit 1

# Rebuild so subsequent steps (test, lexicon) pick up step 4's regenerated
# Haskell dist plus the freshly-re-overlaid runtime.
echo ""
echo "  Rebuilding..."
stack build

if [ "$NO_TESTS" = false ]; then
    step 6 $TOTAL_STEPS "Running tests"
    echo ""

    # Warm-cache short-circuit: skip stack test when the input set is
    # byte-identical to the last successful run. Inputs that affect the
    # kernel test suite outcome:
    #   - dist/haskell/hydra-kernel/src/{main,test}/haskell/**.hs (generated)
    #   - heads/haskell/src/main/haskell/**.hs (hand-written runtime)
    #   - heads/haskell/src/test/haskell/**.hs (hand-written test infra)
    #   - heads/haskell/{package.yaml,stack.yaml} (build config)
    #
    # $SCRIPT_DIR is absolute (captured before any cd); using
    # ${BASH_SOURCE[0]} relative would fail to resolve after the
    # script has cd'd into $HYDRA_HASKELL_DIR. Diagnosed by
    # feature_343_json on 2026-04-26.
    HASKELL_TEST_CACHE="$HYDRA_HASKELL_DIR/.stack-work/haskell-test-cache.txt"
    HASKELL_TEST_HASH=$(
        {
            # Every generated package under dist/haskell feeds the test suite (e.g. the hydra-pg tests), so
            # all of them count: hashing only hydra-kernel let a hydra-pg change skip `stack test`.
            find "$HYDRA_ROOT_DIR"/dist/haskell/*/src/main/haskell \
                 "$HYDRA_ROOT_DIR"/dist/haskell/*/src/test/haskell \
                 "$HYDRA_HASKELL_DIR/src/main/haskell" \
                 "$HYDRA_HASKELL_DIR/src/test/haskell" \
                 -type f -name '*.hs' 2>/dev/null
            echo "$HYDRA_HASKELL_DIR/package.yaml"
            echo "$HYDRA_HASKELL_DIR/stack.yaml"
            echo "$SCRIPT_DIR/sync-haskell.sh"
        } | LC_ALL=C sort | xargs shasum -a 256 2>/dev/null | shasum -a 256 | awk '{print $1}'
    )

    if step_cache_hit "$HASKELL_TEST_CACHE" "$HASKELL_TEST_HASH"; then
        echo "  Test inputs unchanged since last green run; skipping stack test."
    else
        TEST_LOG="$HYDRA_HASKELL_DIR/test-output.log"
        stack test 2>&1 | tee "$TEST_LOG"
        TEST_RESULT=${PIPESTATUS[0]}

        if [ $TEST_RESULT -eq 0 ]; then
            echo ""
            echo "All tests passed!"
            step_cache_record "$HASKELL_TEST_CACHE" "$HASKELL_TEST_HASH"
        else
            echo ""
            echo "ERROR: stack test exited $TEST_RESULT. See $TEST_LOG" >&2
            exit $TEST_RESULT
        fi
    fi
else
    step 6 $TOTAL_STEPS "Skipped (--no-tests)"
fi

echo ""
# Stamp the phase1 input cache so bin/sync.sh can short-circuit Phase 1
# entirely on the next run when no inputs have changed. The tested record is
# stamped only when we actually ran (and passed) tests — stamping it after
# --no-tests would record a state that hasn't been validated. A --no-tests run
# stamps only the generated record, which bin/sync.sh --no-tests and
# check-dist-fresh.sh accept (#841).
PHASE1_FRESH_CHECK="$HYDRA_ROOT_DIR/bin/lib/check-phase1-fresh.py"
if [ -x "$PHASE1_FRESH_CHECK" ]; then
    if [ "$NO_TESTS" = false ]; then
        "$PHASE1_FRESH_CHECK" "$HYDRA_ROOT_DIR" --record \
            && echo "  Phase 1 input cache stamped." || true
    else
        "$PHASE1_FRESH_CHECK" "$HYDRA_ROOT_DIR" --record-generated \
            && echo "  Phase 1 input cache stamped (generated, untested)." || true
    fi
fi

echo ""
echo "Checking for new files..."
echo ""

# #376: dist/haskell/ is gitignored — new files there never show up as `??`
# in `git status`, so only dist/json/ (still tracked) is worth checking here.
NEW_FILES=$(git status --porcelain ../../dist/json/hydra-kernel/src/main/json 2>/dev/null | grep "^??" | awk '{print $2}' || true)

if [ -n "$NEW_FILES" ]; then
    echo "New files were created. You may want to run:"
    echo ""
    echo "  cd $HYDRA_HASKELL_DIR"
    echo "  git add ../../dist/json/hydra-kernel/src/main/json"
    echo ""
    echo "New files:"
    echo "$NEW_FILES" | head -20
    NEW_COUNT=$(echo "$NEW_FILES" | wc -l | tr -d ' ')
    if [ "$NEW_COUNT" -gt 20 ]; then
        echo "  ... and $((NEW_COUNT - 20)) more"
    fi
else
    echo "No new files created."
fi

banner2_done "Hydra-Haskell sync complete!"
