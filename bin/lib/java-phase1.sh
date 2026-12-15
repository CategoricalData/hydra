#!/usr/bin/env bash
# Regenerate the dist/json of the packages whose module sources changed, with the Java driver on the published host
# instead of GHC's Phase 1 (#672 Step B). Exit 0 when that leaves dist/json current with packages/**, so the sync can
# stay Haskell-free; otherwise print one line saying why and exit 1, and the caller takes the Haskell path.
#
# A package qualifies when it is authored in .hydra (package.json "textualSources": "all"); packages switch over as
# #711 converts them. The driver reads a package's dependencies from their dist/json, so a stale dependency is
# regenerated first (it must qualify too). It regenerates only the package itself, so its dependents' dist/json stays
# current only when the edit left the package's interface unchanged (bin/lib/json-interface.py) or every dependent
# qualifies too, in which case they are regenerated after it.
#
# Usage: bin/lib/java-phase1.sh [--root <hydra root>] <pkg>...
set -euo pipefail

HYDRA_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
if [ "${1:-}" = "--root" ]; then
    [ -n "${2:-}" ] || { echo "java-phase1.sh: --root requires a directory" >&2; exit 2; }
    HYDRA_ROOT="$(cd "$2" && pwd)"
    shift 2
fi
[ $# -gt 0 ] || { echo "Usage: bin/lib/java-phase1.sh [--root <hydra root>] <pkg>..." >&2; exit 2; }
export HYDRA_ROOT_DIR="$HYDRA_ROOT"  # hydra-packages.py reads the registry there
PACKAGES_PY="$HYDRA_ROOT/bin/lib/hydra-packages.py"
UPDATE_JSON="${HYDRA_UPDATE_JSON:-$HYDRA_ROOT/bin/update-json.sh}"

qualifies() {
    local manifest="$HYDRA_ROOT/packages/$1/package.json"
    [ -f "$manifest" ] \
        && [ "$(jq -r '.textualSources // "none"' "$manifest")" = all ]
}

for pkg in "$@"; do
    if ! qualifies "$pkg"; then
        echo "$pkg's sources changed and it is not .hydra-sourced, so the Java driver cannot regenerate it"
        exit 1
    fi
done

# A queue in dependency order: a qualifying dependent of a package whose interface changed is regenerated after it.
queue=" $(python3 "$PACKAGES_PY" topo "$@" | tr '\n' ' ') "
regenerated=" "
while [ -n "${queue// /}" ]; do
    set -- $queue
    pkg="$1"; shift
    queue=" $* "
    regenerated="$regenerated$pkg "
    json="$HYDRA_ROOT/dist/json/$pkg/src/main/json"
    before=""
    [ -d "$json" ] && before="$(python3 "$HYDRA_ROOT/bin/lib/json-interface.py" "$json")"
    if ! "$UPDATE_JSON" --package "$pkg" >&2; then
        echo "the Java driver failed on $pkg"
        exit 1
    fi
    [ "$(python3 "$HYDRA_ROOT/bin/lib/json-interface.py" "$json")" = "$before" ] && continue
    for dep in $(python3 "$PACKAGES_PY" topo $(python3 "$PACKAGES_PY" reverse-closure "$pkg")); do
        [ "$dep" != "$pkg" ] || continue
        if ! qualifies "$dep"; then
            echo "$pkg's interface changed and its dependent $dep is not .hydra-sourced"
            exit 1
        fi
        case "$regenerated$queue" in *" $dep "*) ;; *) queue="$queue$dep " ;; esac
    done
done
