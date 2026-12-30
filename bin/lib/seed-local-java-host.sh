#!/usr/bin/env bash
# Seed the dist/java trees the local Java host compiles, from the committed dist/json, with the published Java host
# (#672). Exit 0 when the local host can then build (check-local-java-host-fresh.sh passes); otherwise print one line
# saying why and exit 1.
#
# A local Java host (hostOverrides["java"] = "local", or --local-host) compiles dist/java's kernel and coder trees
# itself, so on a cold tree it cannot run until something else generates them. The published host can: it reads
# dist/json and writes Java, parsing no .hydra source, so its parser's age does not matter (docs/recipes/
# migration-shims.md, Mode B). This seeds only the trees the local host compiles (check-local-java-host-fresh.sh
# --packages), each skipped when already current, rather than every package. Callers: bin/lib/java-phase1.sh, before it
# parses .hydra on a cold tree, so it parses with this tree's own kernel rather than the published host's; and CI's
# generate job.
#
# Usage: bin/lib/seed-local-java-host.sh [--root <hydra root>]
set -euo pipefail

HYDRA_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
if [ "${1:-}" = "--root" ]; then
    [ -n "${2:-}" ] || { echo "seed-local-java-host.sh: --root requires a directory" >&2; exit 2; }
    HYDRA_ROOT="$(cd "$2" && pwd)"
fi
export HYDRA_ROOT_DIR="$HYDRA_ROOT"
GATE="$HYDRA_ROOT/bin/lib/check-local-java-host-fresh.sh"

if "$GATE" --root "$HYDRA_ROOT" >/dev/null 2>&1; then
    exit 0
fi
JSON="$HYDRA_ROOT/dist/json"
for pkg in $("$GATE" --root "$HYDRA_ROOT" --packages); do
    # A cold tree has no input digests (gitignored build caches), and the assembler needs them; fill only the gaps, as
    # sync.sh's seed_package_input_digests --missing-only does.
    for set in main test; do
        if [ -d "$JSON/$pkg/src/$set/json" ] && [ ! -f "$JSON/$pkg/build/$set/digest.json" ]; then
            if ! "$HYDRA_ROOT/bin/digest.sh" refresh-input --package "$pkg" --source-set "$set" \
                    --dist-json-root "$JSON" >&2; then
                echo "could not write the $set input digest of dist/json/$pkg"
                exit 1
            fi
        fi
    done
    echo "seed-local-java-host: assembling dist/java/$pkg with the published Java host" >&2
    if ! GENERATOR_HOST=java-published "$HYDRA_ROOT/heads/java/bin/assemble-distribution.sh" "$pkg" >&2; then
        echo "the published Java host failed to seed dist/java/$pkg"
        exit 1
    fi
done
if ! why="$("$GATE" --root "$HYDRA_ROOT")"; then
    echo "after seeding with the published host, $why"
    exit 1
fi
