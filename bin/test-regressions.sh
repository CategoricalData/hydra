#!/usr/bin/env bash
# Run the standalone regression harnesses that guard specific prune/reconcile
# bugs. Each script was written to pin down a bug that had already bitten
# once; unrun, they rot silently and the invariants they guard can regress
# unnoticed. This script gives them a single entry point for local use
# (bin/test.sh --regressions) and CI.
#
# Resolves #535.
#
# Scripts run, in order:
#   bin/test-orphan-reconcile.sh              (guards #393, hermetic)
#   bin/test-json-orphan-reconcile.sh         (guards #405, needs synced dist/json; SKIPs cleanly otherwise)
#   bin/test-json-content-invalidates-render.sh (guards #469, needs synced dist/json; SKIPs cleanly otherwise)
#   bin/test-stale-output-prune.sh            (guards #357, hermetic)
#   bin/test-test-digest-freshness.sh         (guards #551, needs synced dist/json; SKIPs cleanly otherwise)
#   bin/test-haskell-bootstrap-demo-deps-sync.sh (guards #670, hermetic)
#   bin/test-check-oil-and-water.sh           (guards #608, hermetic — synthetic fixtures + python3)
#   bin/test-header-idempotency.sh            (guards #540, hermetic — restores heads/haskell/*.yaml on exit)
#   bin/test-assembly-plan-conformance.sh     (guards #416, hermetic — apply-assembly-plan.sh ≡ plan oracle)
#   bin/test-digest-conformance.sh            (guards #416, hermetic — bin/digest.sh ≡ digest-check oracle;
#                                              oracle opt-in via HYDRA_DIGEST_ORACLE=1 + stack slot)
#   bin/test-digest-miss-report.sh            (guards #841, hermetic — a digest.sh cache miss names its cause)
#   bin/test-fresh-under-other-generator.sh   (guards #841, hermetic — an output from another generator host
#                                              counts as fresh in a read-only probe)
#   bin/test-phase1-gates.sh                  (guards #841, hermetic — the Phase 1 short-circuit gates read the
#                                              current digest shape; untested records stay apart from tested)
#   bin/test-digest-skips-pycache.sh          (guards #841, hermetic — Python bytecode caches in an output tree
#                                              are neither recorded nor make it stale)
#   bin/test-local-java-host-gate.sh          (guards #672, hermetic — with the Java host local, the fast path
#                                              needs every dist/java host tree present and current)
#   bin/test-java-phase1.sh                   (guards #672 Step B, hermetic — a source edit stays Haskell-free only
#                                              when the Java driver can regenerate it without staling a dependent)
#   bin/test-build-host-independence.sh       (guards #416 Phase-A, hermetic — no production digest-check
#                                              invocation creeps back into the downstream build path)
#   bin/test-generator-config-conformance.sh  (guards #559 Phase-A, hermetic — generator/host set stays
#                                              external consumer config; no literal host branch in dispatch)
#   bin/test-decimal-scale-conformance.sh     (guards #719/#735, needs synced dist/json; SKIPs cleanly
#                                              otherwise or if the Java transform can't run)
#   bin/test-inference-cost-guard.sh          (guards #700, hermetic by default — baseline-file sanity
#                                              only; live measurement opt-in via
#                                              HYDRA_INFERENCE_COST_ORACLE=1 + stack slot)
#   bin/test-sources-freshness.sh             (guards #672, hermetic — fast-path source-freshness gate +
#                                              haskell-scoped build-slot guards in test.sh/bootstrap-all.sh)
#   bin/test-haskell-seed-check.sh            (guards #846/#825, hermetic — per-package dist/haskell
#                                              seed check: absent, incomplete or stale packages reseed)
#   bin/test-restore-committed-coders.sh      (guards #846, hermetic — a failed native coder step restores
#                                              the committed coder JSON so a buggy coder can't block its fix)
#
# The first five build their own Haskell executables from current source
# before exec'ing them, so this script does not require a pre-built stack
# project — only a Haskell toolchain. Run after a sync (so dist/json/ is
# populated) to exercise the #405, #469, and #551 cases; without a sync those
# three SKIP rather than fail. #670's script is pure Python and needs neither.
#
# Usage:
#   bin/test-regressions.sh

set -euo pipefail

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"

# --- #730 build-slot guard: orchestrates sub-harnesses that run `stack build`.
# Acquire the shared-~/.stack slot ONCE for the whole batch (the sub-harnesses'
# own guards then pass through reentrantly) unless already held. ---
if [ -z "${HYDRA_STACK_SLOT_HELD:-}" ]; then
  exec "$SCRIPT_DIR/with-stack-slot.sh" --label "test-regressions.sh" -- "$0" "$@"
fi

SCRIPTS=(
    "test-orphan-reconcile.sh"
    "test-json-orphan-reconcile.sh"
    "test-json-content-invalidates-render.sh"
    "test-stale-output-prune.sh"
    "test-test-digest-freshness.sh"
    "test-haskell-bootstrap-demo-deps-sync.sh"
    "test-check-oil-and-water.sh"
    "test-header-idempotency.sh"
    "test-assembly-plan-conformance.sh"
    "test-digest-conformance.sh"
    "test-digest-miss-report.sh"
    "test-fresh-under-other-generator.sh"
    "test-phase1-gates.sh"
    "test-digest-skips-pycache.sh"
    "test-local-java-host-gate.sh"
    "test-java-phase1.sh"
    "test-build-host-independence.sh"
    "test-generator-config-conformance.sh"
    "test-generator-stamp-coder-copy.sh"
    "test-decimal-scale-conformance.sh"
    "test-inference-cost-guard.sh"
    "test-sources-freshness.sh"
    "test-haskell-seed-check.sh"
    "test-restore-committed-coders.sh"
)

declare -a RESULTS=()
declare -a FAILED=()
OVERALL_RC=0

for s in "${SCRIPTS[@]}"; do
    echo "=== $s ==="
    if "$SCRIPT_DIR/$s"; then
        RESULTS+=("$s: PASS")
    else
        RESULTS+=("$s: FAIL")
        FAILED+=("$s")
        OVERALL_RC=1
    fi
    echo ""
done

echo "==========================================="
echo "  Regression harness summary"
echo "==========================================="
for r in "${RESULTS[@]}"; do
    echo "  $r"
done
echo ""

if [ "$OVERALL_RC" = "0" ]; then
    echo "All regression harnesses passed."
else
    echo "Failed: ${FAILED[*]}"
fi

exit "$OVERALL_RC"
