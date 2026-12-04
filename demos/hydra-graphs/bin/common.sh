# Shared setup for the hydra-graphs demo scripts. Source this; do not run it.
#
# Source options (all step scripts accept these):
#   --domain DIR       a directory of .hydra files: type modules (the ontology) and term modules (the data)
#                      (default: domain/library, the placeholder domain)
#   --kernel           the Hydra kernel's own type modules, read from the published hydra-kernel package
#   --modules NS,...   only these modules (with --kernel, the default is hydra.core.model; "all" = every kernel
#                      type module)
#   --out-dir DIR      where to write output (default: output/<domain name>, or output/kernel)

DEMO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
VENV="${HYDRA_GRAPHS_VENV:-$DEMO_DIR/.venv}"
PY="$VENV/bin/python"
DRIVER="$DEMO_DIR/src/hydra_graphs.py"

if [ ! -x "$PY" ]; then
  echo "No virtual environment at $VENV; run bin/setup.sh first." >&2
  exit 1
fi

SOURCE_ARGS=()
NAME=""
OUT_DIR=""
EXTRA_ARGS=()
DOMAIN="$DEMO_DIR/domain/library"
while [ $# -gt 0 ]; do
  case "$1" in
    --domain) DOMAIN="$(cd "$2" && pwd)"; shift 2 ;;
    --kernel) NAME="kernel"; DOMAIN=""; shift ;;
    --modules) SOURCE_ARGS+=(--modules "$2"); shift 2 ;;
    --out-dir) OUT_DIR="$2"; shift 2 ;;
    --help|-h) sed -n '2,/^$/p' "$0" | sed 's/^# \{0,1\}//'; sed -n '3,9p' "$DEMO_DIR/bin/common.sh" | sed 's/^# \{0,1\}//'; exit 0 ;;
    *) EXTRA_ARGS+=("$1"); shift ;;
  esac
done
if [ -n "$DOMAIN" ]; then
  SOURCE_ARGS=(--domain "$DOMAIN" "${SOURCE_ARGS[@]}")
  NAME="$(basename "$DOMAIN")"
else
  SOURCE_ARGS=(--kernel "${SOURCE_ARGS[@]}")
fi
OUT_DIR="${OUT_DIR:-$DEMO_DIR/output/$NAME}"
mkdir -p "$OUT_DIR"

hydra_graphs() {
  "$PY" "$DRIVER" "$@"
}
