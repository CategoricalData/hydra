#!/usr/bin/env bash
# Serve GraphSON files from an in-memory TinkerGraph in Apache TinkerPop Gremlin Server, for gdotv to connect to.
#
# Usage: bin/gremlin-server.sh FILE.jsonl [FILE.jsonl ...]
#   e.g. bin/gremlin-server.sh output/library/graph.jsonl
#
# Downloads Gremlin Server (Java 11 or 17 required) into .gremlin/ on first use, then runs it in the foreground
# on ws://localhost:8182/gremlin (Ctrl-C to stop). Set GREMLIN_HOST=0.0.0.0 to listen on all interfaces.
set -euo pipefail
DEMO_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
VERSION="${GREMLIN_VERSION:-3.7.3}"
HOME_DIR="$DEMO_DIR/.gremlin/apache-tinkerpop-gremlin-server-$VERSION"
[ $# -ge 1 ] || { sed -n '2,9p' "$0" | sed 's/^# \{0,1\}//'; exit 1; }

if [ ! -d "$HOME_DIR" ]; then
  mkdir -p "$DEMO_DIR/.gremlin"
  echo "Downloading Gremlin Server $VERSION..."
  curl -sSfL -o "$DEMO_DIR/.gremlin/server.zip" \
    "https://archive.apache.org/dist/tinkerpop/$VERSION/apache-tinkerpop-gremlin-server-$VERSION-bin.zip"
  (cd "$DEMO_DIR/.gremlin" && unzip -q server.zip && rm server.zip)
fi

FILES=()
for f in "$@"; do
  [ -f "$f" ] || { echo "No such file: $f" >&2; exit 1; }
  FILES+=("$(cd "$(dirname "$f")" && pwd)/$(basename "$f")")
done
export HYDRA_GRAPHSON="$(IFS=,; echo "${FILES[*]}")"

mkdir -p "$HOME_DIR/hydra-graphs"
cp "$DEMO_DIR"/gremlin/*.properties "$DEMO_DIR"/gremlin/*.groovy "$HOME_DIR/hydra-graphs/"
sed "s/HOST_PLACEHOLDER/${GREMLIN_HOST:-localhost}/" "$DEMO_DIR/gremlin/gremlin-server.yaml" \
  > "$HOME_DIR/hydra-graphs/gremlin-server.yaml"
cd "$HOME_DIR"
exec bash bin/gremlin-server.sh hydra-graphs/gremlin-server.yaml
