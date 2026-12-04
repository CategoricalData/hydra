#!/usr/bin/env bash
# Regression test for #841: the two Phase 1 short-circuit gates.
#   - bin/lib/check-dsl-fresh.py (sync-packages.sh) reads the current moduleHashes digest shape, covers
#     Haskell DSL, native java/python and textual .hydra sources, and still misses on any edit;
#   - bin/lib/check-phase1-fresh.py keeps its tested record for sync.sh's default gate, and accepts the record of
#     an untested Phase 1 only with --generated (sync.sh --no-tests, check-dist-fresh.sh).
# Synthetic tree in a temp dir; needs only bash, python3, sha256sum.

set -euo pipefail

HYDRA_ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
TMP="$(mktemp -d -t test-841-gates-XXXXXX)"
trap 'rm -rf "$TMP"' EXIT
fail() { echo "FAIL: $*" >&2; exit 1; }

# --- check-dsl-fresh.py -------------------------------------------------------------------------------------------
R="$TMP/dsl"
HS="$R/packages/hydra-a/src/main/haskell/Hydra/Sources/A.hs"
HY="$R/packages/hydra-a/src/main/hydra/hydra/a.hydra"
JV="$R/packages/hydra-b/src/main/java/hydra/sources/B.java"
mkdir -p "$(dirname "$HS")" "$(dirname "$HY")" "$(dirname "$JV")" "$R/dist/json/build"
printf 'module Hydra.Sources.A where\nns = ModuleName "hydra.a"\n' > "$HS"
printf '## doc\nmodule hydra.a\n' > "$HY"
printf 'class B { static final ModuleName NS = new ModuleName("hydra.b"); }\n' > "$JV"
DIGEST="$R/dist/json/build/digest.json"
h() { sha256sum "$1" | cut -d' ' -f1; }
write_v2() {
    printf '{"digestFormatVersion":2,"moduleFormatVersion":1,"dependencyHashes":[],"moduleHashes":[%s]}\n' \
        "{\"key\":\"hydra.a\",\"value\":\"$(h "$HS")\"},{\"key\":\"hydraSource:hydra.a\",\"value\":\"$(h "$HY")\"},{\"key\":\"hydra.b\",\"value\":\"$(h "$JV")\"}" \
        > "$DIGEST"
}
gate() { python3 -I "$HYDRA_ROOT_DIR/bin/lib/check-dsl-fresh.py" "$R" "$DIGEST" 2>/dev/null; }

write_v2
gate || fail "v2 digest of unchanged sources should hit"
echo '-- edit' >> "$HS";  gate && fail "a Haskell DSL edit should miss";  write_v2
echo '## edit' >> "$HY";  gate && fail "a .hydra edit should miss";       write_v2
echo '// edit' >> "$JV";  gate && fail "a native Java source edit should miss"; write_v2
gate || fail "rewritten digest should hit again"
mv "$HY" "$HY.gone";      gate && fail "a removed .hydra source should miss"; mv "$HY.gone" "$HY"
printf '{"hashes":{"hydra.a":"%s","hydraSource:hydra.a":"%s","hydra.b":"%s"}}\n' \
    "$(h "$HS")" "$(h "$HY")" "$(h "$JV")" > "$DIGEST"
gate || fail "the older 'hashes' digest shape should still be read"
printf '{"hashes":{"hydra.a":"%s"}}\n' "$(h "$HS")" > "$DIGEST"
gate && fail "a .hydra source added for a recorded module should miss"
echo '{}' > "$DIGEST";    gate && fail "an empty digest should miss"

# --- check-phase1-fresh.py ----------------------------------------------------------------------------------------
P="$TMP/p1"
mkdir -p "$P/heads/haskell/src/main/haskell" "$P/packages/hydra-a/src/main/haskell/Hydra/Sources"
cp "$HS" "$P/packages/hydra-a/src/main/haskell/Hydra/Sources/A.hs"
echo 'name: hydra' > "$P/heads/haskell/package.yaml"; echo 'resolver: x' > "$P/heads/haskell/stack.yaml"
chk() { python3 -I "$HYDRA_ROOT_DIR/bin/lib/check-phase1-fresh.py" "$P" "$@" 2>/dev/null; }

chk && fail "no record should miss"
chk --generated && fail "no record should miss (--generated)"
chk --record-generated
chk && fail "an untested record must not satisfy the default (tested) gate"
chk --generated || fail "an untested record should satisfy --generated"
echo '-- edit' >> "$P/packages/hydra-a/src/main/haskell/Hydra/Sources/A.hs"
chk --generated && fail "an input edit should miss (--generated)"
chk --record
chk || fail "a tested record should satisfy the default gate"
chk --generated || fail "a tested record should satisfy --generated"

echo "PASS: #841 Phase 1 gates read the current digest shape and keep tested and untested records apart"
