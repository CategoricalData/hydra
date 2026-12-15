#!/usr/bin/env bash
# Scratch demo/test for bin/compare-dist-json-dsl.py: hydra-only definitions are tolerated, real drift still fails.
# Usage: bin/test-compare-dist-json-dsl.sh   (no build needed; uses synthetic fixtures)
set -euo pipefail
HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
CMP="$HERE/compare-dist-json-dsl.py"
T="$(mktemp -d)"; trap 'rm -rf "$T"' EXIT
python3 -I - "$T" <<'PY'
import json, sys, shutil
from pathlib import Path
t = Path(sys.argv[1])
def d(n, body="x"): return {"term": {"name": "m." + n, "body": body}}
def mod(defs, deps=()): return {"name": "m", "metadata": {"description": "M"}, "dependencies": [{"module": x} for x in deps], "definitions": defs}
def write(case, committed, dsl, extra_committed=None):
    for side, m in (("c", committed), ("d", dsl)):
        p = t / case / side / "m.json"; p.parent.mkdir(parents=True, exist_ok=True); p.write_text(json.dumps(m))
    if extra_committed:
        (t / case / "c" / "only.json").write_text(json.dumps(extra_committed))
write("identical", mod([d("a"), d("b")]), mod([d("a"), d("b")]))
write("hydra_only_def", mod([d("a"), d("new"), d("b")], ["x"]), mod([d("a"), d("b")]))
write("hydra_only_module", mod([d("a")]), mod([d("a")]), extra_committed=mod([d("z")]))
write("differs", mod([d("a", "1")]), mod([d("a", "2")]))
write("dsl_only_def", mod([d("a")]), mod([d("a"), d("extra")]))
write("order", mod([d("a"), d("b")]), mod([d("b"), d("a")]))
write("metadata", mod([d("a")]), {**mod([d("a")]), "metadata": {"description": "other"}})
write("authored_stub", mod([d("a", "1")], ["x"]), mod([d("a", "2")]))
PY
fail=0
check() { # case expected-rc [compare options...]
  local case=$1 want=$2; shift 2
  set +e; out=$(python3 "$CMP" "$@" "$T/$case/c" "$T/$case/d" 2>&1); rc=$?; set -e
  if [ "$rc" = "$want" ]; then echo "ok   $case $* (rc=$rc)"; else echo "FAIL $case $*: rc=$rc, expected $want"; echo "$out"; fail=1; fi
}
check identical 0; check hydra_only_def 0; check hydra_only_module 0
check differs 1; check dsl_only_def 1; check order 1; check metadata 1
check authored_stub 1; check authored_stub 0 --authored m; check differs 1 --authored other
echo "--- sample output for hydra_only_def:"; python3 "$CMP" "$T/hydra_only_def/c" "$T/hydra_only_def/d"
exit $fail
