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
# NOT a "regenerate" step. The .hydra files are the source and the Haskell DSL twins are mirrors of them, so this
# overwrites the source with a print of the mirror. Use it only for a deliberate printer-format flag day, and say so
# with --from-dsl. To check that a twin still matches its .hydra, run bin/verify-hydra-sources.sh --package <name> --dsl;
# to change a module, edit the .hydra and mirror the edit into its twin.
#
# With --from-hydra instead, the reprint is .hydra -> .hydra: every module is parsed from its .hydra (the source) and printed
# with the current printer, so the twins are not involved (#906). Use it when the printer's canonical form changes, to bring
# every package's .hydra files to it. Verification then covers every package that declares textualSources, with --flip and
# --dsl each; dist/json must stay byte-identical. 'heads/haskell/bin/print-hydra-sources.sh --from-hydra --check' reports the
# files that are not already a parse-then-print fixpoint without writing anything.
#
# Usage: bin/reprint-hydra-sources.sh (--from-dsl | --from-hydra) [--no-verify] [--no-corpus] [--force]
#   --force: let the print overwrite .hydra files that define things their DSL twin lacks (default: refuse; see
#   bin/guard-hydra-print.py). Modules in package.json "hydraAuthored" are always skipped with --from-dsl; --from-hydra
#   reprints them from their own .hydra (there is no twin to lose code to). --force has no effect with --from-hydra.
# Prerequisites: a built host whose printer is the one to reprint with (run bin/sync.sh --hosts haskell
# --targets haskell first), dist/json current for the branch, and npx (for step 4).
# Afterwards, commit the .hydra and corpus changes as their own commit, separate from source changes.

# Refuse before queueing for the build slot (see the header: this is not a "regenerate" step).
case " $* " in
  *" --from-dsl "*|*" --from-hydra "*|*" --help "*|*" -h "*) ;;
  *)
    echo "reprint-hydra-sources: refusing to run: this overwrites the .hydra sources with a print of their Haskell DSL twins," >&2
    echo "  but the .hydra files are the source. To check a twin against its .hydra, use" >&2
    echo "  bin/verify-hydra-sources.sh --package <name> --dsl; to change a module, edit the .hydra and mirror the edit into its twin." >&2
    echo "  For a deliberate printer-format flag day, pass --from-dsl; to bring every .hydra to the printer's canonical form, pass --from-hydra." >&2
    exit 2 ;;
esac

# Serialize under the shared ~/.stack build slot unless already held; forwards the original argv.
if [ -z "${HYDRA_STACK_SLOT_HELD:-}" ] && [ "${1:-}" != "--help" ] && [ "${1:-}" != "-h" ]; then
  exec "$( cd "$( dirname "${BASH_SOURCE[0]}" )/.." && pwd )/bin/with-stack-slot.sh" --label "reprint-hydra-sources.sh" -- "$0" "$@"
fi

set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
VERIFY=1
CORPUS=1
FROM_HYDRA=0
FORCE=()
for arg in "$@"; do
  case "$arg" in
    --from-dsl) ;;
    --from-hydra) FROM_HYDRA=1 ;;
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

if [ "$FROM_HYDRA" = 1 ]; then
  echo "=== 1/4: reprinting .hydra sources from the .hydra sources ==="
  "$ROOT/heads/haskell/bin/print-hydra-sources.sh" --from-hydra
  if [ "$VERIFY" = 1 ]; then
    PKGS=()
    for pkgjson in "$ROOT"/packages/*/package.json; do
      grep -q '"textualSources"' "$pkgjson" || continue
      PKGS+=("$(basename "$(dirname "$pkgjson")")")
    done
    echo "=== 2/4: verifying ${#PKGS[@]} packages (the .hydra files are already reprinted): ${PKGS[*]} ==="
    SUMMARY=()
    VFAIL=0
    for pkg in "${PKGS[@]}"; do
      # --flip sets "textualSources": "all" for the run; it changes nothing for a package already at "all"
      if grep -q '"textualSources": *"all"' "$ROOT/packages/$pkg/package.json"; then MODES=(--dsl); else MODES=(--flip --dsl); fi
      for mode in "${MODES[@]}"; do
        if "$ROOT/bin/verify-hydra-sources.sh" --package "$pkg" "$mode"; then SUMMARY+=("OK   $pkg $mode"); else SUMMARY+=("FAIL $pkg $mode"); VFAIL=1; fi
      done
    done
    echo "=== verify summary ==="; printf '  %s\n' "${SUMMARY[@]}"
    [ "$VFAIL" = 0 ] || { echo "reprint-hydra-sources: verification failed (the .hydra files are already reprinted)" >&2; exit 1; }
  fi
else
  echo "=== 1/4: reprinting .hydra sources from the DSL ==="
  "$ROOT/heads/haskell/bin/print-hydra-sources.sh" "${FORCE[@]}"

  if [ "$VERIFY" = 1 ]; then
    echo "=== 2/4: verify-hydra-sources --flip (.hydra -> dist/json identity) ==="
    "$ROOT/bin/verify-hydra-sources.sh" --package hydra-kernel --flip
    echo "=== 3/4: verify-hydra-sources --dsl (DSL -> dist/json identity) ==="
    "$ROOT/bin/verify-hydra-sources.sh" --package hydra-kernel --dsl
  fi
fi

if [ "$CORPUS" = 1 ]; then
  echo "=== 4/4: refreshing the VS Code grammar corpus ==="
  "$ROOT/editors/vscode/tests/refresh-corpus.sh"
fi

echo ""
echo "reprint-hydra-sources: done. Changed files:"
git -C "$ROOT" status --short -- '*.hydra' 'editors/vscode/tests/corpus'
