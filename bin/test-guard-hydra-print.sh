#!/usr/bin/env bash
# Fixture test for bin/guard-hydra-print.py: refusal on lost definitions, --force, hydraAuthored skip, harmless additions.
# Usage: bin/test-guard-hydra-print.sh   (no build needed)
set -euo pipefail
G="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)/guard-hydra-print.py"
T="$(mktemp -d)"; trap 'rm -rf "$T"' EXIT
fail=0
mk() { # dir: fresh packages tree with two modules and a package.json
  local d="$1"; mkdir -p "$d/pkg/src/main/hydra/m"
  printf '{"name":"pkg","textualSources":"all"%s}\n' "${2:-}" > "$d/pkg/package.json"
  printf 'module m.a\n\nterm one = 1\n\nterm two = 2\n' > "$d/pkg/src/main/hydra/m/a.hydra"
  printf 'module m.query\n\ntype Fragment = unit\n\nterm answer = 42\n' > "$d/pkg/src/main/hydra/m/query.hydra"
}
run() { # name expected-rc extra-args... ; the "print" is simulated by overwriting files from $T/<name>/print.sh
  local name="$1" want="$2"; shift 2
  set +e; python3 "$G" snapshot "$T/$name" "$T/$name.snap"; bash "$T/$name.print"
  out=$(python3 "$G" check "$T/$name" "$T/$name.snap" "$@" 2>&1); rc=$?; set -e
  if [ "$rc" = "$want" ]; then echo "ok   $name (rc=$rc)"; else echo "FAIL $name: rc=$rc want $want"; echo "$out"; fail=1; fi
  LAST="$out"
}
A="$T/refuse/pkg/src/main/hydra/m"
mk "$T/refuse"; echo "printf 'module m.a\n\nterm one = 1\n' > $A/a.hydra" > "$T/refuse.print"
run refuse 1; grep -q 'REFUSED m.a' <<<"$LAST" && grep -q 'two' <<<"$LAST" || { echo "FAIL refuse: message lacks module/definition"; fail=1; }
grep -q 'term two' "$A/a.hydra" || { echo "FAIL refuse: file not restored"; fail=1; }

mk "$T/force"; echo "printf 'module m.a\n\nterm one = 1\n' > $T/force/pkg/src/main/hydra/m/a.hydra" > "$T/force.print"
run force 0 --force; grep -q 'term two' "$T/force/pkg/src/main/hydra/m/a.hydra" && { echo "FAIL force: file was restored"; fail=1; }

mk "$T/authored" ',"hydraAuthored":["m.query"]'
echo "printf 'module m.query\n\nterm other = 0\n' > $T/authored/pkg/src/main/hydra/m/query.hydra" > "$T/authored.print"
run authored 0; grep -q 'type Fragment' "$T/authored/pkg/src/main/hydra/m/query.hydra" || { echo "FAIL authored: not restored"; fail=1; }

mk "$T/additive"; echo "printf 'module m.a\n\nterm one = 1\n\nterm two = 2\n\nterm three = 3\n' > $T/additive/pkg/src/main/hydra/m/a.hydra" > "$T/additive.print"
run additive 0

# --- wrapper end-to-end with a stub `stack`: a crash or SIGTERM midway must not leave guarded files truncated ---
W="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
wrapper_case() { # name mode(crash|term)
  local n="$1" mode="$2" R="$T/$1"
  mkdir -p "$R/heads/haskell/bin" "$R/bin" "$R/stubs"
  cp "$W/heads/haskell/bin/print-hydra-sources.sh" "$R/heads/haskell/bin/"; cp "$G" "$R/bin/"
  mk "$R"; mv "$R/pkg" "$R/packages_pkg"; mkdir -p "$R/packages"; mv "$R/packages_pkg" "$R/packages/pkg"
  python3 -I -c "import json,sys;p='$R/packages/pkg/package.json';d=json.load(open(p));d['hydraAuthored']=['m.query'];json.dump(d,open(p,'w'))"
  cat > "$R/stubs/stack" <<STUB
#!/usr/bin/env bash
[ "\$1" = build ] && exit 0
printf 'module m.query\n' > "$R/packages/pkg/src/main/hydra/m/query.hydra"   # truncate the authored module
printf 'module m.a\n' > "$R/packages/pkg/src/main/hydra/m/a.hydra"            # and drop definitions elsewhere
if [ "$mode" = term ]; then sleep 30; fi
exit 1
STUB
  chmod +x "$R/stubs/stack"
  set +e
  if [ "$mode" = term ]; then
    HYDRA_STACK_SLOT_HELD=1 PATH="$R/stubs:$PATH" "$R/heads/haskell/bin/print-hydra-sources.sh" >/dev/null 2>&1 & pid=$!
    sleep 2; kill -TERM "$pid"; wait "$pid"; rc=$?
  else
    HYDRA_STACK_SLOT_HELD=1 PATH="$R/stubs:$PATH" "$R/heads/haskell/bin/print-hydra-sources.sh" >/dev/null 2>&1; rc=$?
  fi
  set -e
  if [ "$rc" != 0 ] && grep -q 'type Fragment' "$R/packages/pkg/src/main/hydra/m/query.hydra" \
     && grep -q 'term two' "$R/packages/pkg/src/main/hydra/m/a.hydra"; then echo "ok   wrapper $mode (rc=$rc, files restored)"
  else echo "FAIL wrapper $mode: rc=$rc or files not restored"; fail=1; fi
}
wrapper_case wcrash crash; wrapper_case wterm term
exit $fail
