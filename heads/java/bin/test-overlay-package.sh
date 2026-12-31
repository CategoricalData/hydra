#!/usr/bin/env bash
# Run the tests that an overlay contributes to a generated Java package (e.g. overlay/java/hydra-rdf/src/test), against the
# LOCAL dist/java trees of the package's dependencies.
#
# The generated dist/java/<pkg>/build.gradle resolves Hydra dependencies as published coordinates (mavenLocal + Maven Central),
# and the version under development is unpublished, so a plain `gradle test` in dist/java/<pkg> cannot compile. This script
# publishes the package's dependencies (leaves first, from packages/<pkg>/package.json "dependencies", transitively) to a
# THROWAWAY local Maven repository and runs the package's tests against that repository; ~/.m2 is never touched.
#
# Usage: heads/java/bin/test-overlay-package.sh <package>      e.g. hydra-rdf
set -euo pipefail

[ $# -eq 1 ] || { echo "Usage: $0 <package>" >&2; exit 2; }
PKG="$1"
SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
HYDRA_ROOT="$( cd "$SCRIPT_DIR/../../.." && pwd )"
GRADLE="$HYDRA_ROOT/heads/java/gradlew"

# Dependencies of $PKG in leaves-first order (depth-first, each package once).
DEPS="$(PKG="$PKG" HYDRA_ROOT="$HYDRA_ROOT" python3 - <<'PY'
import json, os
root, seen, order = os.environ["HYDRA_ROOT"], set(), []
def visit(p):
    if p in seen:
        return
    seen.add(p)
    with open(f"{root}/packages/{p}/package.json") as f:
        for d in json.load(f).get("dependencies", []):
            visit(d)
    order.append(p)
visit(os.environ["PKG"])
print(" ".join(order[:-1]))
PY
)"

for p in $DEPS $PKG; do
    [ -d "$HYDRA_ROOT/dist/java/$p" ] || { echo "ERROR: missing dist/java/$p; run a sync with java among the targets first" >&2; exit 1; }
done

REPO="$(mktemp -d -t hydra-overlay-test-m2-XXXXXX)"
trap 'rm -rf "$REPO"' EXIT

for p in $DEPS; do
    echo "--- publishing $p to the temporary repository ---"
    ( cd "$HYDRA_ROOT/dist/java/$p" && "$GRADLE" --quiet --no-daemon -Dmaven.repo.local="$REPO" publishToMavenLocal -x test )
done
echo "--- testing $PKG ---"
( cd "$HYDRA_ROOT/dist/java/$PKG" && "$GRADLE" --quiet --no-daemon -Dmaven.repo.local="$REPO" test )
