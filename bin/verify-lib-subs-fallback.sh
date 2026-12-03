#!/usr/bin/env bash
# Drift guard (#865): each host's hand-written hydra.lib.<sub> fallback list must equal the namespaces its overlay
# lib directory ships (the set the directory scan derives when the tree is reachable).
# Checks the TypeScript bootstrap-cli.ts, Java Bootstrap.java, and Python bootstrap.py / generation.py copies.
#
# Usage: bin/verify-lib-subs-fallback.sh
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
cd "$ROOT"

# Namespaces an overlay lib dir ships: entry basenames, minus the non-sub entries the host scans also skip.
dir_subs() {
  local dir="$1" e
  for e in "$dir"/*; do
    e="$(basename "$e")"; e="${e%.*}"
    case "$e" in
      # __pycache__ appears once Python tests have run; it is a cache, not a namespace.
      Libraries|libraries|numerics|__init__|__pycache__|PrimitiveType|OrderKeys) continue ;;
    esac
    echo "$e"
  done | sort -u
}

# Quoted lowercase words inside the brace/bracket/paren literal that follows the first line matching $2.
fallback_subs() {
  awk -v pat="$2" '
    !on && $0 ~ pat { on = 1 }
    on { print; if ($0 ~ /[\]);}]\s*$/) exit }
  ' "$1" | grep -o '"[a-z]*"' | tr -d '"' | sort -u
}

fail=0
check() {
  local label="$1" file="$2" pat="$3" dir="$4"
  local want got
  want="$(dir_subs "$dir")"
  got="$(fallback_subs "$file" "$pat")"
  if [ "$want" != "$got" ]; then
    echo "verify-lib-subs-fallback: DRIFT in $label ($file)" >&2
    diff <(echo "$want") <(echo "$got") | sed 's/^/  /' >&2 || true
    echo "  (< = shipped by overlay, > = in fallback)" >&2
    fail=1
  else
    echo "verify-lib-subs-fallback: ok $label ($(echo "$got" | wc -l) subs)"
  fi
}

ov() { echo "overlay/$1/hydra-kernel/src/main/$1/hydra/core/overlay/$1/lib"; }

check typescript overlay/typescript/hydra-kernel/src/main/typescript/hydra/core/bootstrap-cli.ts \
  'const LIB_SUBS_FALLBACK' "$(ov typescript)"
check java heads/java/src/main/java/hydra/Bootstrap.java 'LIB_SUBS_FALLBACK = ' "$(ov java)"
check python-bootstrap heads/python/src/main/python/hydra/bootstrap.py '^_LIB_SUBS_FALLBACK' "$(ov python)"
check python-generation heads/python/src/main/python/hydra/generation.py '^_LIB_SUBS_FALLBACK' "$(ov python)"

exit $fail
