#!/usr/bin/env bash
# Fixture test for bin/check-hydra-sources.sh (#1069): a clean module passes; unresolved names (several at once), an
# out-of-order definition, a syntax error and --compare drift each fail with the expected report; the memory guard refuses.
# Usage: bin/test-check-hydra-sources.sh   (needs dist/json, this worktree's or HYDRA_CHECK_DIST_ROOT's; the Python kernel
# is HYDRA_CHECK_KERNEL, else the script's default; prints SKIP and exits 0 without dist/json)
set -euo pipefail
W="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
C="$W/bin/check-hydra-sources.sh"
DIST=${HYDRA_CHECK_DIST_ROOT:-$W}
# Without HYDRA_CHECK_KERNEL the script picks the worktree's dist/python, else the published Python host.
KARGS=(); [ -z "${HYDRA_CHECK_KERNEL:-}" ] || KARGS=(--kernel "$HYDRA_CHECK_KERNEL")
if [ ! -d "$DIST/dist/json" ]; then echo "SKIP: no dist/json"; exit 0; fi
T="$(mktemp -d)"; trap 'rm -rf "$T"' EXIT
SRC="$W/packages/hydra-kernel/src/main/hydra/hydra/core/lib/chars.hydra"
fail=0
run() { # name expected-rc pattern... -- args ; patterns must all appear in the output
  local name="$1" want="$2"; shift 2
  local pats=(); while [ "$1" != "--" ]; do pats+=("$1"); shift; done; shift
  set +e; out=$("$C" "${KARGS[@]}" --dist-root "$DIST" "$@" 2>&1); rc=$?; set -e
  local ok=1; [ "$rc" = "$want" ] || ok=0
  for p in "${pats[@]}"; do grep -q -- "$p" <<<"$out" || ok=0; done
  if [ "$ok" = 1 ]; then echo "ok   $name (rc=$rc)"; else echo "FAIL $name: rc=$rc want $want"; echo "$out"; fail=1; fi
}
cp "$SRC" "$T/clean.hydra"
sed 's/^primitive isLower/primitive isAAA/' "$SRC" > "$T/order.hydra"
sed -e 's/^primitive isSpace : (char: int32)/primitive isSpace : (char: Bar)/' \
    -e 's/^primitive toLower : (char: int32)/primitive toLower : (char: Foo)/' "$SRC" > "$T/names.hydra"
sed 's/^module hydra.core.lib.chars/module hydra.core.lib.chars chars/' "$SRC" > "$T/syntax.hydra"

run clean 0 'check-hydra-sources: OK' -- --no-twin "$T/clean.hydra"
run order 1 "ORDER: hydra.core.lib.chars: definition 'isAAA'" -- --no-twin "$T/order.hydra"
run names 1 "isSpace: unresolved bare name reference: 'Bar'" "toLower: unresolved bare name reference: 'Foo'" -- --no-twin "$T/names.hydra"
run syntax 1 'SYNTAX:' -- --no-twin "$T/syntax.hydra"
# --infer: a well-typed term passes, a wrong argument type is reported by inference (not by name resolution)
printf '# hydra-syntax: 2\n## Inference fixture\nmodule test.infer\n\nimport hydra.core.lib.strings as strings\n\n## Well typed\nterm good = strings.length "abc"\n' > "$T/infer_good.hydra"
printf '# hydra-syntax: 2\n## Inference fixture\nmodule test.infer\n\nimport hydra.core.lib.strings as strings\n\n## Ill typed\nterm bad = strings.length 42:int32\n' > "$T/infer_bad.hydra"
run infer-good 0 'parse, resolve and infer' -- --no-twin --infer "$T/infer_good.hydra"
run infer-bad 1 'INFER:' -- --no-twin --infer "$T/infer_bad.hydra"
# #711: a bare TypeParameter, declared by both hydra.core.typing and hydra.python.syntax, which the build rejects as ambiguous
if [ -d "$DIST/dist/json/hydra-python" ]; then
  printf '# hydra-syntax: 2\n## Ambiguity fixture\nmodule test.ambiguity\n\nimport hydra.core.typing\nimport hydra.python.syntax\n\n## A holder\ntype Holder = record{\n\n  ## The parameter\n  param: TypeParameter}\n' > "$T/ambiguity.hydra"
  run ambiguous-bare-name 1 "ambiguous bare name reference: 'TypeParameter'" -- --no-twin "$T/ambiguity.hydra"
fi
# Main's own files pass: codegen.hydra and reduction.hydra use a bare `type`/`record` that is ambiguous only if the
# synthesized encoder/decoder modules are in scope; the build leaves them out (UpdateJson.java parseUniverse), and so does the tool.
# checking/advanced.hydra is a test module whose definitions are out of order; the build validates main modules only.
CORE="$W/packages/hydra-kernel/src/main/hydra/hydra/core"
run main-files 0 'check-hydra-sources: OK' -- --no-twin "$CORE/codegen.hydra" "$CORE/reduction.hydra" "$CORE/test/checking/advanced.hydra" "$CORE/test/syntax.hydra"
MIN_AVAIL_MB=99999999 run memory-guard 2 'refusing to start' -- --no-twin "$T/clean.hydra"

# The memory watchdog stops a running job (and its children) as soon as MemAvailable is below the floor
start=$(date +%s)
set +e; wd=$(bash -c "$(sed -n '/^guarded() {/,/^}/p' "$C"); MIN_AVAIL_MB=99999999; slow() { sleep 7319 & wait; }; guarded '$T/wd.log' slow; echo rc=\$?" 2>&1); set -e
took=$(( $(date +%s) - start ))
if grep -q 'rc=99' <<<"$wd" && grep -q 'STOPPED: MemAvailable' "$T/wd.log" && [ "$took" -lt 30 ] && ! pgrep -x -f 'sleep 7319' >/dev/null; then
  echo "ok   watchdog (stopped in ${took}s)"; else echo "FAIL watchdog: $wd (${took}s)"; fail=1; fi

# --twin-compare: the driver is generated for a kernel module that has a DSL twin, and not for one that has none
tw=$(python3 "$W/bin/lib/twin-driver.py" --tree "$W" --out "$T/Driver.hs" "$CORE/validate/packaging.hydra")
tn=$(python3 "$W/bin/lib/twin-driver.py" --tree "$W" --out "$T/Driver0.hs" "$T/clean.hydra")
if [ "$tw" = "twins: 1" ] && [ "$tn" = "twins: 0" ] && grep -q 'T0.module_' "$T/Driver.hs"; then
  echo "ok   twin-driver"; else echo "FAIL twin-driver: '$tw' '$tn'"; fail=1; fi

# --compare: the same module with a changed signature, against a one-commit repository holding the original
R="$T/repo"; mkdir -p "$R/m"; cp "$SRC" "$R/m/chars.hydra"
git -C "$R" init -q; git -C "$R" add m; git -C "$R" -c user.name=t -c user.email=t@t commit -q -m base
sed -i 's/^primitive toUpper : (char: int32) → int32/primitive toUpper : (char: int32) → boolean/' "$R/m/chars.hydra"
# the fixture repository has no kernel of its own, so hand it the one the other cases resolved
if [ ${#KARGS[@]} -eq 0 ]; then
  if [ -d "$W/dist/python/hydra-kernel/src/main/python/hydra" ]; then KARGS=(--kernel "$W/dist/python/hydra-kernel/src/main/python")
  else KARGS=(--kernel "$("$W/bin/lib/python-published-host.sh" | tail -1)"); fi
fi
# the wrapper takes its repository from its own location, so run a copy of the scripts inside the fixture repository
mkdir -p "$R/bin/lib" "$R/heads/python/src/main/python" "$R/overlay"
cp "$W/bin/check-hydra-sources.sh" "$R/bin/"; cp "$W/bin/lib/check-hydra-sources.py" "$R/bin/lib/"
cp -r "$W/heads/python/src/main/python/hydra" "$R/heads/python/src/main/python/"
cp -r "$W/overlay/python" "$R/overlay/"
set +e; out=$("$R/bin/check-hydra-sources.sh" "${KARGS[@]}" --dist-root "$DIST" --no-twin --compare HEAD "$R/m/chars.hydra" 2>&1); rc=$?; set -e
if [ "$rc" = 1 ] && grep -q 'definition changed since HEAD: hydra.core.lib.chars.toUpper' <<<"$out"; then
  echo "ok   compare (rc=$rc)"; else echo "FAIL compare: rc=$rc"; echo "$out"; fail=1; fi
[ "$fail" = 0 ] && echo "all passed" || { echo "FAILED"; exit 1; }
