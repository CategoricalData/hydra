#!/usr/bin/env bash
# Bonus: derive a property graph schema from the ontology's types (pg-schema.txt, plus the hydra.pg.model.GraphSchema
# as a Hydra term in pg-schema.hydra-term.txt). Not part of run-all.sh.
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/common.sh"
hydra_graphs pg-schema "${SOURCE_ARGS[@]}" --out "$OUT_DIR/pg-schema.txt" "${EXTRA_ARGS[@]}"
