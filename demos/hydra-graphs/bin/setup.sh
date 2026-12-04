#!/usr/bin/env bash
# Create the demo's Python virtual environment with the published Hydra 0.18.1 packages.
#
# Usage: bin/setup.sh [--python PYTHON]   (default: python3; needs Python >= 3.12)
set -euo pipefail
DEMO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
VENV="${HYDRA_GRAPHS_VENV:-$DEMO_DIR/.venv}"
PYTHON=python3
[ "${1:-}" = "--python" ] && PYTHON="$2"

"$PYTHON" -c 'import sys; assert sys.version_info >= (3, 12), "Python >= 3.12 is required"'
"$PYTHON" -m venv "$VENV"
"$VENV/bin/pip" install --quiet --upgrade pip
"$VENV/bin/pip" install --quiet -r "$DEMO_DIR/requirements.txt"
"$VENV/bin/pip" list 2>/dev/null | grep -E '^(hydra|pyshacl|rdflib)'
echo "Ready: $VENV"
