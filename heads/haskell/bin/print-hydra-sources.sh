#!/usr/bin/env bash
# Print textually-sourced kernel modules from their Haskell DSL to their .hydra path (#837/#842).
#
# This is the SUPPORTED tool for the dual-edit rule: whenever a kernel module's Haskell DSL
# source changes, run this to regenerate the matching .hydra file(s) in the same commit. It is
# the print-side counterpart of bin/verify-hydra-sources.sh (which checks the .hydra -> JSON
# direction); this one regenerates .hydra -> text from the DSL and round-trip-checks it before
# writing, so a printer/parser mismatch is reported, not silently written.
#
# Usage:
#   bin/print-hydra-sources.sh --from-hydra [--check]  -- print from the .hydra sources, not the DSL twins (a .hydra -> .hydra
#                                                        reformat with the current printer, #906); --check writes nothing and
#                                                        lists the files that are not a parse-then-print fixpoint. The
#                                                        definition guard below is skipped: there is no twin to lose code to.
#   bin/print-hydra-sources.sh                      -- every module declared textually sourced
#                                                        (every package.json's "textualSources"
#                                                        field, honoring "textualSourcesExclude"; since
#                                                        0.18.1 no kernel module is excluded)
#   bin/print-hydra-sources.sh <ns1> <ns2> ...      -- only the named modules, each of which must
#                                                        already be in the textual-sources scope
# Exits non-zero if any selected module fails to round-trip, or a named module is out of scope.
#
# Safety (bin/guard-hydra-print.py): new kernel code is authored in .hydra only, and this tool regenerates each
# .hydra from its DSL twin, so it would silently delete .hydra-only definitions. After the print, any module whose
# old .hydra defined (term|type|primitive) names the DSL lacks is restored and reported (non-zero exit), unless
# --force is given (keeps the printed file, warns). Modules listed in a package.json "hydraAuthored" array are
# skipped entirely (restored untouched). --force is consumed here and not passed to the executable.
#
# Does not yet respect the comment safe-write rule (#842 card 83): once hand-added '#' comments
# exist in a .hydra file, overwriting it here would silently drop them. That guard is planned but
# not yet implemented -- for now, do not run this against a file you know carries hand-added
# comments.

# --- #814 build-slot guard: this script runs `stack build`/`exec` directly, so serialize it under the
# shared-~/.stack slot unless already held (reentrant: sync.sh and the other guarded drivers call it). Placed
# before any argument parsing so the ORIGINAL argv is forwarded; help-only invocations skip the slot. ---
if [ -z "${HYDRA_STACK_SLOT_HELD:-}" ] && [ "${1:-}" != "--help" ] && [ "${1:-}" != "-h" ]; then
  exec "$( cd "$( dirname "${BASH_SOURCE[0]}" )/../../.." && pwd )/bin/with-stack-slot.sh" --label "print-hydra-sources.sh" -- "$0" "$@"
fi

set -e

cd "$(dirname "$0")/.."
ROOT="$(cd ../.. && pwd)"
GUARD="$ROOT/bin/guard-hydra-print.py"

FORCE=()
ARGS=()
for a in "$@"; do
  if [ "$a" = "--force" ]; then FORCE=(--force); else ARGS+=("$a"); fi
done

FROM_HYDRA=0
for a in "${ARGS[@]}"; do [ "$a" = "--from-hydra" ] && FROM_HYDRA=1; done
if [ "$FROM_HYDRA" = 1 ]; then
  # The .hydra files are the only source here, so there is no snapshot to restore from; the executable writes each
  # file through a temp file and a rename, so an interrupt leaves whole files only. Remove any leftover temp file.
  trap 'find "$ROOT/packages" -name "*.hydra.tmp" -delete' EXIT
  # Bash defers a TERM until the foreground stack exec ends, so a print that then succeeds still exits 143.
  trap 'exit 130' INT
  trap 'exit 143' TERM
  echo "Building print-hydra-sources executable..."
  stack build hydra:print-hydra-sources
  echo ""
  echo "Running print-hydra-sources (from the .hydra sources)..."
  stack exec print-hydra-sources -- "${ARGS[@]}"
  exit $?
fi

SNAP="$(mktemp -d "${TMPDIR:-/tmp}/print-hydra-snapshot.XXXXXX")"
GUARDED=0
# A print that is interrupted or crashes midway must never leave a .hydra-authored or definition-losing file
# truncated: unless the normal post-print check already ran, run it on the way out, WITHOUT --force (an aborted
# run is never a deliberate overwrite). INT/TERM are trapped explicitly so the EXIT trap also covers them.
cleanup() {
  local rc=$?
  trap - EXIT
  if [ "$GUARDED" = 0 ]; then
    echo "print-hydra-sources: aborted before the post-print check; restoring guarded files" >&2
    python3 "$GUARD" check "$ROOT/packages" "$SNAP" >&2 || true
  fi
  # A write that threw leaves its <file>.hydra.tmp behind (the from-.hydra branch above does the same).
  find "$ROOT/packages" -name "*.hydra.tmp" -delete
  rm -rf "$SNAP"
  exit $rc
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM
python3 "$GUARD" snapshot "$ROOT/packages" "$SNAP"

echo "Building print-hydra-sources executable..."
stack build hydra:print-hydra-sources

echo ""
echo "Running print-hydra-sources..."
RC=0
stack exec print-hydra-sources -- "${ARGS[@]}" || RC=$?

# Restore hydraAuthored modules and refuse (restore) modules that would lose .hydra-only definitions.
GUARDED=1
python3 "$GUARD" check "$ROOT/packages" "$SNAP" "${FORCE[@]}" || RC=$?
exit $RC
