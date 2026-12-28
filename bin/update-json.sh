#!/usr/bin/env bash
# Regenerate dist/json for textually-sourced packages from their .hydra sources on the PUBLISHED Java host (#672):
# no Haskell, no local host build, no build slot. Compiles only the hydra.UpdateJson driver against the published
# hydra-java/hydra-build artifacts (hydra.json "hostVersion", from Maven Central / ~/.m2), then runs it.
# --local-host instead runs it on the local rollup built from dist/java (docs/recipes/migration-shims.md, Mode B),
# for when the published host's parser cannot read .hydra printed by the current printer.
# The non-Haskell counterpart of heads/haskell/bin/update-json-main.sh + update-json-test.sh for packages whose
# package.json declares "textualSources": "all", and byte-identical to it.
#
# Usage:
#   bin/update-json.sh                        # every textually-sourced package, written in place under dist/json
#   bin/update-json.sh --package hydra-kernel # one package
#   bin/update-json.sh --compare              # write to a scratch root and diff against dist/json; writes nothing
#   bin/update-json.sh --heap 8g              # JVM max heap (default 8g)
#   bin/update-json.sh --host-version 0.18.2  # published host to run on (default: hydra.json hostVersion; required
#                                             # while hostOverrides pins hydra-java to the local host)
#   bin/update-json.sh --local-host           # bootstrap shim: run on the local rollup (needs dist/java, from any
#                                             # sync with java among the targets)
#   bin/update-json.sh --host python          # run hydra.build.updatejson on the Python host instead (#672 C0b):
#                                             # always local (needs dist/python/hydra-{kernel,build}, from any sync
#                                             # with python among the targets); --heap is ignored, --mem-cap applies
#   bin/update-json.sh --mem-cap 6g           # Python host only: cap the driver's virtual memory (ulimit -v)
#   bin/update-json.sh --host haskell         # run it on the Haskell host (#672 C0d: update-json-package, built from
#                                             # dist/haskell; needs stack, so run it under the build slot)
#
# After an in-place run, each package's input digest (dist/json/<pkg>/build/{main,test}/digest.json) is refreshed
# with bin/digest.sh, so the downstream assemble freshness gates see the new JSON.
set -euo pipefail

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
HYDRA_ROOT="$( cd "$SCRIPT_DIR/.." && pwd )"
source "$HYDRA_ROOT/bin/lib/common.sh"

# A size such as 6g, 512m or 4096k, in KiB (for ulimit -v).
to_kib() {
    if ! [[ "$1" =~ ^[0-9]+[gGmMkK]$ ]]; then
        echo "update-json.sh: --mem-cap: expected a size such as 6g, not $1" >&2
        exit 2
    fi
    case "$1" in
        *[gG]) echo $(( ${1%[gG]} * 1024 * 1024 )) ;;
        *[mM]) echo $(( ${1%[mM]} * 1024 )) ;;
        *) echo "${1%[kK]}" ;;
    esac
}

COMPARE=0
HEAP=8g
HOST=java
MEM_CAP=""
HOST_VERSION=""
LOCAL_HOST=0
PACKAGES=()
while [ $# -gt 0 ]; do
    case "$1" in
        --compare) COMPARE=1; shift ;;
        --package) PACKAGES+=("$2"); shift 2 ;;
        --heap) HEAP="$2"; shift 2 ;;
        --host-version) HOST_VERSION="$2"; shift 2 ;;
        --local-host) LOCAL_HOST=1; shift ;;
        --host) HOST="$2"; shift 2 ;;
        --mem-cap) MEM_CAP="$2"; shift 2 ;;
        --help|-h)
            awk 'NR > 1 && /^#/ { sub(/^# ?/, ""); print; next } NR > 1 { exit }' "$0"
            exit 0 ;;
        *) echo "update-json.sh: unknown argument: $1" >&2; exit 2 ;;
    esac
done

case "$HOST" in
    haskell|java|python) ;;
    *) echo "update-json.sh: --host must be haskell, java or python, not $HOST" >&2; exit 2 ;;
esac
if [ -n "$MEM_CAP" ] && [ "$HOST" != python ]; then
    echo "update-json.sh: --mem-cap applies to --host python only" >&2
    exit 2
fi
[ -z "$MEM_CAP" ] || to_kib "$MEM_CAP" > /dev/null

if [ "$HOST" = haskell ]; then
    [ "$LOCAL_HOST" = "0" ] && [ -z "$HOST_VERSION" ] \
        || { echo "update-json.sh: --host haskell always runs locally; drop --local-host/--host-version" >&2; exit 2; }
    if [ ! -f "$HYDRA_ROOT/dist/haskell/hydra-build/src/main/haskell/Hydra/Build/Updatejson.hs" ]; then
        echo "update-json.sh: --host haskell needs dist/haskell/hydra-build with hydra.build.updatejson;" \
            "run a sync with haskell among the targets first" >&2
        exit 1
    fi
    echo "=== Running update-json-package on the Haskell host (local dist/haskell) ==="
    (cd "$HYDRA_ROOT/heads/haskell" && stack build hydra:exe:update-json-package)
    run_driver() {
        # shellcheck disable=SC2086
        ( cd "$HYDRA_ROOT/heads/haskell" \
            && exec stack exec update-json-package -- "$@" ${HASKELL_RTS_FLAGS:-+RTS -K1g -A32M -M10G -RTS} )
    }
elif [ "$HOST" = python ]; then
    [ "$LOCAL_HOST" = "0" ] && [ -z "$HOST_VERSION" ] \
        || { echo "update-json.sh: --host python always runs locally; drop --local-host/--host-version" >&2; exit 2; }
    PY_KERNEL="$HYDRA_ROOT/dist/python/hydra-kernel/src/main/python"
    PY_BUILD="$HYDRA_ROOT/dist/python/hydra-build/src/main/python"
    if [ ! -f "$PY_KERNEL/hydra/core/codegen.py" ] || [ ! -f "$PY_BUILD/hydra/build/updatejson.py" ]; then
        echo "update-json.sh: --host python needs dist/python/hydra-{kernel,build} with hydra.build.updatejson;" \
            "run a sync with python among the targets first" >&2
        exit 1
    fi
    echo "=== Running hydra.update_json on the Python host (local dist/python) ==="
    export PYTHONPATH="$PY_KERNEL:$PY_BUILD:$HYDRA_ROOT/heads/python/src/main/python"
    run_driver() {
        ( if [ -n "$MEM_CAP" ]; then ulimit -v "$(to_kib "$MEM_CAP")"; fi
          exec python3 -m hydra.update_json "$@" )
    }
else
    if [ "$LOCAL_HOST" = "1" ]; then
        [ -z "$HOST_VERSION" ] || { echo "update-json.sh: --local-host and --host-version are exclusive" >&2; exit 2; }
        for p in hydra-kernel hydra-build; do
            if [ -z "$(find "$HYDRA_ROOT/dist/java/$p/src/main/java" -name '*.java' -print -quit 2>/dev/null)" ]; then
                echo "update-json.sh: --local-host needs dist/java/$p; run a sync with java among the targets first" >&2
                exit 1
            fi
        done
        cd "$HYDRA_ROOT/heads/java"
        echo "=== Compiling hydra.UpdateJson on the local host (local rollup from dist/java, bootstrap shim) ==="
        ./gradlew --quiet :hydra-java:compileHeadsExtrasJava
        JAVA_CP=$(./gradlew --quiet :hydra-java:printHeadsExtrasRuntimeClasspath | tail -1)
    else
        if [ -z "$HOST_VERSION" ] && ! HOST_VERSION="$(python3 "$HYDRA_ROOT/bin/lib/hydra-packages.py" host-version hydra-java)"; then
            echo "update-json.sh: hydra.json pins hydra-java to the local host (hostOverrides); pass --host-version or --local-host" >&2
            exit 2
        fi
        cd "$HYDRA_ROOT/heads/java"
        echo "=== Compiling hydra.UpdateJson against the published host (hydra-java $HOST_VERSION) ==="
        ./gradlew --quiet -p update-json-driver -PhostVersion="$HOST_VERSION" classes
        JAVA_CP=$(./gradlew --quiet -p update-json-driver -PhostVersion="$HOST_VERSION" printRuntimeClasspath | tail -1)
    fi

    run_driver() {
        java -Xss64m -Xmx"$HEAP" -cp "$JAVA_CP" hydra.UpdateJson "$@"
    }
fi

# The default package set, decided here once for every host: the textually-sourced packages except hydra-bench,
# which is opt-in (bin/sync-bench.sh, or --package hydra-bench) because its stress workloads take about 20 minutes to
# infer.
if [ ${#PACKAGES[@]} -eq 0 ]; then
    mapfile -t PACKAGES < <(cd "$HYDRA_ROOT/packages" && for d in */; do
        [ "${d%/}" = hydra-bench ] && continue
        python3 -c 'import json,sys; sys.exit(0 if json.load(open(sys.argv[1])).get("textualSources") == "all" else 1)' \
            "$d/package.json" 2>/dev/null && echo "${d%/}"; done)
fi
PKG_ARGS=()
for p in "${PACKAGES[@]+"${PACKAGES[@]}"}"; do
    PKG_ARGS+=(--package "$p")
done

if [ "$COMPARE" = "1" ]; then
    OUT_ROOT="$(mktemp -d "${TMPDIR:-/tmp}/hydra-update-json.XXXXXX")"
    # The scratch root is removed on every exit except a comparison that finds differences, which keeps it.
    KEEP_OUT_ROOT=0
    trap '[ "$KEEP_OUT_ROOT" = 1 ] || rm -rf "$OUT_ROOT"' EXIT
    # Seed the scratch root with the current JSON so that unchanged files compare equal and the orphan prune
    # reports exactly what an in-place run would delete.
    cp -r "$HYDRA_ROOT/dist/json/." "$OUT_ROOT/"
    run_driver --hydra-root "$HYDRA_ROOT" --dist-json-root "$OUT_ROOT" "${PKG_ARGS[@]+"${PKG_ARGS[@]}"}" \
        || { rc=$?; echo "update-json.sh --compare: the driver failed (exit $rc)" >&2; exit "$rc"; }
    echo "=== Comparing against dist/json ==="
    # Each package's src/ only: its build/ holds digests. (diff --exclude=build would also skip hydra/build/.)
    same=1
    for pkg_dir in "$HYDRA_ROOT"/dist/json/*/; do
        pkg_name="$(basename "$pkg_dir")"
        [ -d "$pkg_dir/src" ] || continue
        diff -rq "$pkg_dir/src" "$OUT_ROOT/$pkg_name/src" || same=0
    done
    if [ "$same" = 1 ]; then
        echo "update-json.sh --compare: byte-identical to dist/json"
    else
        KEEP_OUT_ROOT=1
        echo "update-json.sh --compare: DIFFERENCES (listed above); output kept at $OUT_ROOT" >&2
        exit 1
    fi
    exit 0
fi

run_driver --hydra-root "$HYDRA_ROOT" --dist-json-root "$HYDRA_ROOT/dist/json" "${PKG_ARGS[@]+"${PKG_ARGS[@]}"}"

for p in "${PACKAGES[@]}"; do
    for set in main test; do
        if [ -d "$HYDRA_ROOT/dist/json/$p/src/$set/json" ]; then
            "$HYDRA_ROOT/bin/digest.sh" refresh-input --package "$p" --dist-json-root "$HYDRA_ROOT/dist/json" --source-set "$set"
        fi
    done
done
echo "=== update-json.sh: done ==="
