#!/usr/bin/env bash
# Assert that dist/ is already fresh for a hosts x targets scope, so that a bin/sync.sh run over that scope would
# regenerate nothing (#841). A caller that has just synced (the staging land chain, before its bootstrap) runs this
# instead of a second sync; anything stale fails loudly with its cause rather than being silently rebuilt.
#
# Checks, all read-only:
#   - dist/json is current with the module sources (bin/lib/check-sources-fresh.py);
#   - with haskell in scope, Phase 1's inputs are unchanged since its last successful run, tested or not
#     (bin/lib/check-phase1-fresh.py --generated),
#     which covers the Haskell kernel that dist/haskell/hydra-kernel holds (it has no output digest);
#   - for each language L in scope, dist/L/hydra-kernel exists, and every recorded output digest of hydra-kernel,
#     hydra-build, hydra-jvm and the coder package of each language in scope probes fresh
#     (assemble_check_fresh_readonly, whose bin/digest.sh report names the cause of a miss). A generator stamp
#     mismatch is retried under each other configured generator host before it counts as stale.
# TypeScript trees are assembled without output digests, so only their presence is checked.
#
# Every failure is reported, not just the first. Exit 0 if fresh, 1 otherwise.
#
# Usage: bin/lib/check-dist-fresh.sh --hosts H1,H2,... --targets T1,T2,...
set -uo pipefail

HYDRA_ROOT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )/../.." && pwd )"
export HYDRA_ROOT_DIR
source "$HYDRA_ROOT_DIR/bin/lib/assemble-common.sh"

HOSTS="" TARGETS=""
while [ $# -gt 0 ]; do
    case "$1" in
        --hosts) HOSTS="$2"; shift 2 ;;
        --hosts=*) HOSTS="${1#--hosts=}"; shift ;;
        --targets) TARGETS="$2"; shift 2 ;;
        --targets=*) TARGETS="${1#--targets=}"; shift ;;
        *) echo "check-dist-fresh.sh: unknown argument: $1" >&2; exit 2 ;;
    esac
done
if [ -z "$HOSTS" ] || [ -z "$TARGETS" ]; then
    echo "Usage: bin/lib/check-dist-fresh.sh --hosts H1,H2,... --targets T1,T2,..." >&2
    exit 2
fi

LANGS=$(printf '%s\n' ${HOSTS//,/ } ${TARGETS//,/ } | awk 'NF && !seen[$0]++')
stale=0
problem() { echo "  STALE: $*"; stale=1; }

if ! python3 "$HYDRA_ROOT_DIR/bin/lib/check-sources-fresh.py" "$HYDRA_ROOT_DIR" >/dev/null 2>&1; then
    problem "dist/json is not current with the module sources (bin/lib/check-sources-fresh.py)"
fi
if grep -qx haskell <<< "$(printf '%s\n' $LANGS)" \
   && ! python3 "$HYDRA_ROOT_DIR/bin/lib/check-phase1-fresh.py" "$HYDRA_ROOT_DIR" --generated >/dev/null 2>&1; then
    problem "Phase 1 inputs changed since its last run (bin/lib/check-phase1-fresh.py)"
fi

PKGS="hydra-kernel hydra-build hydra-jvm"
for L in $LANGS; do
    PKGS="$PKGS $(language_config "$L" coderPackage)"
done
PKGS=$(printf '%s\n' $PKGS | awk 'NF && !seen[$0]++')

probed=0
for L in $LANGS; do
    if [ -z "$(find "$HYDRA_ROOT_DIR/dist/$L/hydra-kernel/src/main" -type f -print -quit 2>/dev/null)" ]; then
        problem "dist/$L/hydra-kernel is missing"
    fi
    # The per-target generator stamp the assembler records and checks (#347).
    if ! export_generation_env "$L"; then
        problem "cannot compute the $L generator stamp"
        continue
    fi
    for pkg in $PKGS; do
        for set in main test; do
            out_digest="$HYDRA_ROOT_DIR/dist/$L/$pkg/build/$set/digest.json"
            [ -f "$out_digest" ] || continue
            in_digest="$HYDRA_ROOT_DIR/dist/json/$pkg/build/$set/digest.json"
            probed=$((probed + 1))
            out_dir="$HYDRA_ROOT_DIR/dist/$L/$pkg/src/$set/$L"
            if ! report="$(assemble_check_fresh_readonly "$in_digest" "$out_dir" "$out_digest" 2>&1)"; then
                if [[ "$report" == *"generator stamp mismatch"* ]] \
                   && gen="$(assemble_fresh_under_other_generator "$L" "$in_digest" "$out_dir" "$out_digest")"; then
                    echo "  fresh: dist/$L/$pkg ($set), generated with GENERATOR_HOST=$gen"
                    continue
                fi
                problem "dist/$L/$pkg ($set)"
                [ -f "$in_digest" ] || echo "    no input digest at $in_digest"
                printf '%s\n' "$report" | grep -v '^$' | sed 's/^/  /'
            fi
        done
    done
done

if [ "$stale" -ne 0 ]; then
    echo "check-dist-fresh: dist/ is NOT fresh for hosts=$HOSTS targets=$TARGETS; run bin/sync.sh over that scope."
    exit 1
fi
echo "check-dist-fresh: dist/ is fresh for hosts=$HOSTS targets=$TARGETS ($probed output digests probed)."
