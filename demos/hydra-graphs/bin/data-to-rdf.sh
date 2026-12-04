#!/usr/bin/env bash
# Step 2: map the data (Hydra term modules; for --kernel, the kernel modules themselves) to RDF (data.nt).
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/common.sh"
hydra_graphs rdf "${SOURCE_ARGS[@]}" --out "$OUT_DIR/data.nt" "${EXTRA_ARGS[@]}"
