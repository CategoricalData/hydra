#!/usr/bin/env bash
# Run every step for one source: SHACL shapes, RDF data, pyshacl validation, GraphSON.
# Takes the same options as the step scripts (--domain DIR | --kernel, --modules, --out-dir).
set -euo pipefail
BIN="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
"$BIN/types-to-shacl.sh" "$@"
"$BIN/data-to-rdf.sh" "$@"
"$BIN/validate.sh" "$@"
"$BIN/data-to-graphson.sh" "$@"
