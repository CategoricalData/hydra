#!/usr/bin/env bash
# Reprint every textually-sourced .hydra file with the current printer, then verify the result (#857 flag day).
#
# This is the one reproducible command for the textual-syntax migration's flag day: run it on the branch that
# carries the new printer, and again on any straggler branch after rebasing (re-running the printer replaces
# hand-merging .hydra files). The reprint is surface-only: the AST, and so dist/json, must not change.
#
# Steps, all under one build-slot hold:
#   1. heads/haskell/bin/print-hydra-sources.sh: print every in-scope module from its Haskell DSL, with the
#      printer's own print -> parse -> print fixpoint check.
#   2. bin/verify-hydra-sources.sh --package hydra-kernel --flip: the reprinted .hydra sources regenerate dist/json identically.
#   3. bin/verify-hydra-sources.sh --package hydra-kernel --dsl: the Haskell DSL twins still agree with dist/json.
#   4. editors/vscode/tests/refresh-corpus.sh: refresh the VS Code grammar corpus copies and snapshots.
#
# Usage: bin/reprint-hydra-sources.sh [--no-verify] [--no-corpus] [--force]
#   --force: let the print overwrite .hydra files that define things their DSL twin lacks (default: refuse; see
#   bin/guard-hydra-print.py). Modules in package.json "hydraAuthored" are always skipped.
# Prerequisites: a built host whose printer is the one to reprint with (run bin/sync.sh --hosts haskell
# --targets haskell first), dist/json current for the branch, and npx (for step 4).
# Afterwards, commit the .hydra and corpus changes as their own commit, separate from source changes.

# Serialize under the shared ~/.stack build slot unless already held; forwards the original argv.
if [ -z "${HYDRA_STACK_SLOT_HELD:-}" ] && [ "${1:-}" != "--help" ] && [ "${1:-}" != "-h" ]; then
  exec "$( cd "$( dirname "${BASH_SOURCE[0]}" )/.." && pwd )/bin/with-stack-slot.sh" --label "reprint-hydra-sources.sh" -- "$0" "$@"
fi

set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
VERIFY=1
CORPUS=1
FORCE=()
for arg in "$@"; do
  case "$arg" in
    --no-verify) VERIFY=0 ;;
    --no-corpus) CORPUS=0 ;;
    --force) FORCE=(--force) ;;
    -h|--help) sed -n '2,20p' "$0" | sed 's/^# \{0,1\}//'; exit 0 ;;
    *) echo "reprint-hydra-sources: unknown argument: $arg" >&2; exit 2 ;;
  esac
done

# Hand-written '#' comments (other than the printer's own '# hydra-syntax:' marker) would be dropped by a reprint.
HAND_COMMENTS="$(grep -rnE '^[[:space:]]*#($|[^#])' --include='*.hydra' "$ROOT/packages" | grep -vE ':[0-9]+:# hydra-syntax:' || true)"
if [ -n "$HAND_COMMENTS" ]; then
  echo "reprint-hydra-sources: some .hydra files carry hand-written '#' comments, which a reprint would drop:" >&2
  echo "$HAND_COMMENTS" >&2
  exit 1
fi

echo "=== 1/4: reprinting .hydra sources from the DSL ==="
"$ROOT/heads/haskell/bin/print-hydra-sources.sh" "${FORCE[@]}"

if [ "$VERIFY" = 1 ]; then
  echo "=== 2/4: verify-hydra-sources --flip (.hydra -> dist/json identity) ==="
  "$ROOT/bin/verify-hydra-sources.sh" --package hydra-kernel --flip
  echo "=== 3/4: verify-hydra-sources --dsl (DSL -> dist/json identity) ==="
  "$ROOT/bin/verify-hydra-sources.sh" --package hydra-kernel --dsl
fi

if [ "$CORPUS" = 1 ]; then
  echo "=== 4/4: refreshing the VS Code grammar corpus ==="
  "$ROOT/editors/vscode/tests/refresh-corpus.sh"
fi

echo ""
echo "reprint-hydra-sources: done. Changed files:"
git -C "$ROOT" status --short -- '*.hydra' 'editors/vscode/tests/corpus'
