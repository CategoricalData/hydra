#!/usr/bin/env bash
# The hydra-build seed generator (#672; the #459 circular-seed guard's generators.bootstrapSeedHost).
#
# Runs heads/java/bin/transform-json-to-target.sh against the PUBLISHED Java host and the published
# net.fortytwo.hydra.java:hydra-build jar (heads/java/target-driver), at hydra.json's hostVersion, even when
# hostOverrides["java"] is "local". The local headsExtras build compiles dist/java/hydra-build itself, so it cannot
# generate that package without already having it; target-driver takes hydra.build.* from the published jar instead,
# so it can. No local fallback: if the published classpath does not resolve, this fails rather than running the
# circular local build. Same CLI contract as transform-json-to-target.sh.
#
# Replaces the Haskell seed for the Java and Python targets, so seeding hydra-build no longer builds the Haskell
# head. The output is the published coders' rendering of the current dist/json/hydra-build; at 0.18.1 it is
# byte-identical to the Haskell-seeded dist/{java,python}/hydra-build, main and test source sets.
set -euo pipefail

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
HYDRA_ROOT_DIR="$( cd "$SCRIPT_DIR/../../.." && pwd )"

HYDRA_HOST_VERSION="${HYDRA_HOST_VERSION:-$(jq -r '.hostVersion // empty' "$HYDRA_ROOT_DIR/hydra.json")}"
if [ -z "$HYDRA_HOST_VERSION" ]; then
    echo "transform-json-to-target-published.sh: no hostVersion in hydra.json" >&2
    exit 1
fi
export HYDRA_HOST_VERSION
export HYDRA_TRANSFORM_PUBLISHED_ONLY=1
exec "$SCRIPT_DIR/transform-json-to-target.sh" "$@"
