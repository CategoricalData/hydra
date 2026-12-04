#!/usr/bin/env bash
# Step 1: map the ontology (Hydra type modules) to SHACL shapes, written as N-Triples (shapes.nt).
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/common.sh"
hydra_graphs shacl "${SOURCE_ARGS[@]}" --out "$OUT_DIR/shapes.nt" "${EXTRA_ARGS[@]}"
