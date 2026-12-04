#!/usr/bin/env bash
# Step 4: map the data to a property graph (hydra.pg.subtermGraph) and write it as GraphSON 3.0 JSON Lines
# (graph.jsonl), ready to load into TinkerGraph / Gremlin Server and view in gdotv.
# Extra options: --raw-labels (keep full subterm paths as labels), --no-containment (reference edges only).
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/common.sh"
hydra_graphs graphson "${SOURCE_ARGS[@]}" --out "$OUT_DIR/graph.jsonl" "${EXTRA_ARGS[@]}"
