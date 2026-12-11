#!/usr/bin/env bash
# Regression test for #672: with the Java host pinned local, bin/sync.sh's Haskell-free fast path is sound only when
# every dist/java tree the local host compiles exists AND is current with its dist/json. A pre-#857 dist/java took
# the fast path and failed in compileJava after 11 minutes. bin/lib/check-local-java-host-fresh.sh must accept
# fresh trees (also ones stamped by another generator host) and name the first missing or stale one.
# Temp root: the repo's top-level entries symlinked, plus a synthetic dist/. Needs only bash, jq, sha256sum.

set -euo pipefail

HYDRA_ROOT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
TMP="$(mktemp -d -t test-672-gate-XXXXXX)"
trap 'rm -rf "$TMP"' EXIT
fail() { echo "FAIL: $*" >&2; exit 1; }

R="$TMP/root"
mkdir -p "$R"
for e in "$HYDRA_ROOT_DIR"/* "$HYDRA_ROOT_DIR"/.git; do
    [ "$(basename "$e")" = dist ] || ln -s "$e" "$R/$(basename "$e")"
done

PKGS="hydra-kernel hydra-haskell hydra-jvm hydra-java hydra-python hydra-scala hydra-lisp hydra-typescript hydra-build"
for p in $PKGS; do
    mkdir -p "$R/dist/json/$p/src/main/json" "$R/dist/java/$p/src/main/java/hydra"
    echo '{"mainModules":[]}' > "$R/dist/json/$p/src/main/json/manifest.json"
    echo "{\"pkg\":\"$p\"}" > "$R/dist/json/$p/src/main/json/mod.json"
    echo "class M {} // $p" > "$R/dist/java/$p/src/main/java/hydra/M.java"
    "$HYDRA_ROOT_DIR/bin/digest.sh" refresh-input --package "$p" --dist-json-root "$R/dist/json" >/dev/null
done
stamp() {  # stamp every tree under the given generator host
    ( export HYDRA_ROOT_DIR="$R" GENERATOR_HOST="$1"
      source "$HYDRA_ROOT_DIR/bin/lib/assemble-common.sh"
      export_generation_env java >/dev/null 2>&1
      for p in $PKGS; do
          "$HYDRA_ROOT_DIR/bin/digest.sh" refresh --inputs "$R/dist/json/$p/build/main/digest.json" \
              --output-dir "$R/dist/java/$p/src/main/java" --output-digest "$R/dist/java/$p/build/main/digest.json" >/dev/null
      done )
}
gate() { "$HYDRA_ROOT_DIR/bin/lib/check-local-java-host-fresh.sh" --root "$R"; }

stamp java
gate >/dev/null || fail "fresh trees should pass"
stamp haskell
gate >/dev/null || fail "trees stamped by another configured generator host should pass"

echo '{"pkg":"hydra-python","changed":true}' > "$R/dist/json/hydra-python/src/main/json/mod.json"
"$HYDRA_ROOT_DIR/bin/digest.sh" refresh-input --package hydra-python --dist-json-root "$R/dist/json" >/dev/null
out="$(gate)" && fail "a tree stale against its dist/json should fail"
[ "$out" = "dist/java/hydra-python is stale against dist/json/hydra-python" ] || fail "unexpected reason: $out"
stamp java

rm "$R/dist/java/hydra-lisp/src/main/java/hydra/M.java"
out="$(gate)" && fail "a missing tree should fail"
[ "$out" = "dist/java/hydra-lisp is missing" ] || fail "unexpected reason: $out"

echo "PASS: #672 local Java host gate accepts fresh trees and names a missing or stale one"
