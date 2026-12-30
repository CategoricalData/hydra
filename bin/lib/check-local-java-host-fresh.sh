#!/usr/bin/env bash
# Exit 0 when the local Java host's dist/java trees can build the current kernel; otherwise print one line naming
# the first tree that cannot and exit 1 (#672).
#
# When hydra.json pins the Java host to the local build (hostOverrides["java"] = "local"), that build compiles the
# dist/java kernel and coder trees themselves (packages/hydra-java/build.gradle, main source set). bin/sync.sh's #773
# Haskell-free fast path generates through that host, so each tree must exist AND be current with its dist/json:
# a tree generated before a kernel type change (e.g. #857's Parameter/Result fields) builds a host that emits the
# old constructors, and the run fails in compileJava after minutes of generation. Freshness is the existing
# read-only digest probe (assemble_check_fresh_readonly), accepting an output from any configured generator host
# (sync.sh Phase 1.5 assembles these trees with GENERATOR_HOST=haskell in local mode, #633).
#
# Usage: bin/lib/check-local-java-host-fresh.sh [--root <hydra root>] [--packages]
#   --packages: print the packages it checks, one per line, and exit (bin/lib/seed-local-java-host.sh seeds them).
set -euo pipefail

HYDRA_ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
if [ "${1:-}" = "--root" ]; then
    [ -n "${2:-}" ] || { echo "check-local-java-host-fresh.sh: --root requires a directory" >&2; exit 2; }
    HYDRA_ROOT_DIR="$(cd "$2" && pwd)"
    shift 2
fi
export HYDRA_ROOT_DIR
source "$(dirname "${BASH_SOURCE[0]}")/assemble-common.sh"

# The packages the local Java host's build compiles from dist/java (packages/hydra-java/build.gradle).
LOCAL_HOST_PACKAGES="hydra-kernel hydra-haskell hydra-jvm hydra-java hydra-python hydra-scala hydra-lisp
hydra-typescript hydra-build"
if [ "${1:-}" = "--packages" ]; then
    printf '%s\n' $LOCAL_HOST_PACKAGES
    exit 0
fi

export_generation_env java >/dev/null 2>&1
for pkg in $LOCAL_HOST_PACKAGES; do
    out="$HYDRA_ROOT_DIR/dist/java/$pkg/src/main/java"
    if [ -z "$(find "$out" -name '*.java' -print -quit 2>/dev/null)" ]; then
        echo "dist/java/$pkg is missing"
        exit 1
    fi
    in_digest="$HYDRA_ROOT_DIR/dist/json/$pkg/build/main/digest.json"
    out_digest="$HYDRA_ROOT_DIR/dist/java/$pkg/build/main/digest.json"
    # A tree the published Java host generated from the same dist/json (CI's stage-0 seed under the local-host
    # shim) is current too: its stamp names the published kernel, so check it with the overrides ignored.
    if ! assemble_check_fresh_readonly "$in_digest" "$out" "$out_digest" >/dev/null 2>&1 \
       && ! assemble_fresh_under_other_generator java "$in_digest" "$out" "$out_digest" >/dev/null \
       && ! ( export HYDRA_IGNORE_HOST_OVERRIDES=1
              export_generation_env java >/dev/null 2>&1 \
                && assemble_check_fresh_readonly "$in_digest" "$out" "$out_digest" >/dev/null 2>&1 ); then
        echo "dist/java/$pkg is stale against dist/json/$pkg"
        exit 1
    fi
done
