#!/usr/bin/env bash
# Regenerate the dist/json of the packages whose module sources changed, with the Java driver on the published host
# instead of GHC's Phase 1 (#672 Step B). Exit 0 when that leaves dist/json current with packages/**, so the sync can
# stay Haskell-free; otherwise print one line saying why and exit 1, and the caller takes the Haskell path.
#
# A package qualifies when it is authored in .hydra (package.json "textualSources": "all"), or when it lists the
# modules that are (textualSources {"only": [...]}, as #972's host-native packages do while their type modules wait for
# #977): the driver then regenerates the listed ones and keeps the rest, as read from its dist/json. Packages switch
# over as #711 converts them. The driver reads a package's dependencies from their dist/json, so a stale dependency is
# regenerated first (it must qualify too). It regenerates only the package itself, so its dependents' dist/json stays
# current only when the edit left the package's interface unchanged (bin/lib/json-interface.py) or every dependent
# qualifies too, in which case they are regenerated after it.
#
# The driver runs on the local host (update-json.sh --local-host), so it parses with this tree's kernel. When dist/java
# is missing or stale (a cold tree), bin/lib/seed-local-java-host.sh first seeds it from the committed dist/json with
# the published host, which parses no .hydra. Only if that fails does the driver run on the published host, whose
# parser may not read .hydra printed after its release (then the caller falls back to the Haskell path). Either way,
# the sync's generation host is unaffected.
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
LOCAL_HOST_GATE="${HYDRA_LOCAL_HOST_GATE:-$HYDRA_ROOT/bin/lib/check-local-java-host-fresh.sh}"
SEED_LOCAL_HOST="${HYDRA_SEED_LOCAL_HOST:-$HYDRA_ROOT/bin/lib/seed-local-java-host.sh}"

qualifies() {
    local manifest="$HYDRA_ROOT/packages/$1/package.json"
    [ -f "$manifest" ] \
        && [ "$(jq -r '.textualSources | if . == "all" or (type == "object" and keys == ["only"]) then "yes" else "no" end' \
                "$manifest")" = yes ]
}

for pkg in "$@"; do
    if ! qualifies "$pkg"; then
        echo "$pkg's sources changed and it is not .hydra-sourced, so the Java driver cannot regenerate it"
        exit 1
    fi
done

# Chosen before any package is regenerated, while dist/java can still be current with dist/json.
HOST_FLAG=()
local_host=false
if "$LOCAL_HOST_GATE" --root "$HYDRA_ROOT" >/dev/null 2>&1; then
    local_host=true
    echo "java-phase1: running the Java driver on the local host (dist/java is current)" >&2
elif seed_why="$("$SEED_LOCAL_HOST" --root "$HYDRA_ROOT")"; then
    local_host=true
    echo "java-phase1: running the Java driver on the local host (dist/java seeded by the published host)" >&2
else
    echo "java-phase1: running the Java driver on the published host ($seed_why)" >&2
fi
if [ "$local_host" = true ]; then
    HOST_FLAG=(--local-host)
    # A current dist/java has hydra.build.updatejson, so the host-neutral path must run, not the Java fallback.
    export HYDRA_UPDATE_JSON_DRIVER="${HYDRA_UPDATE_JSON_DRIVER:-kernel}"
fi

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
    if ! "$UPDATE_JSON" ${HOST_FLAG[@]+"${HOST_FLAG[@]}"} --package "$pkg" >&2; then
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
