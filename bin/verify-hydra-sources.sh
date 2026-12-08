#!/usr/bin/env bash
# Identity guard for textual sources (#837): regenerate a package's dist/json from the .hydra sources into a
# SCRATCH dist root with update-json-main (the bounded-memory per-package pipeline) and diff the result against
# the real dist/json. Passes iff there is no difference.
#
# Usage (run under bin/with-stack-slot.sh; needs a built update-json-main):
#   bin/verify-hydra-sources.sh [--package NAME] [--flip | --dsl] [--keep] [--heap 10g] [--min-mb 14000]
# --package  which packages/<NAME>/package.json to check; required when more than one package is .hydra-sourced.
#            update-json-main always regenerates every package in the universe; this only scopes which package's
#            dist/json/<NAME>/ subtree is flipped/compared.
# --flip  temporarily sets "textualSources": "all" in packages/<NAME>/package.json for the run (restored on
#         exit); without it the package.json flag decides.
# --dsl   the OTHER direction of the dual-edit check: temporarily removes the "textualSources" fields (keeping only the
#         hydraAuthored modules, which have no twin) so Phase 1
#         regenerates from the Haskell DSL modules, and diffs that against the committed dist/json (which came from
#         the .hydra sources). A difference means the DSL copy has drifted from its .hydra file. Code that exists
#         only in .hydra (no DSL twin; new kernel code is .hydra-only) is NOT a difference: it is listed as
#         "hydra-only: N definitions" and ignored, while a definition both sides share but differ on, or one that
#         only the DSL defines, still fails (see bin/compare-dist-json-dsl.py; test: bin/test-compare-dist-json-dsl.sh).
#
# Writes ONLY under the scratch root (digests and per-package caches live under the dist root); this script checks
# that nothing under dist/ or heads/haskell/.stack-work was modified outside it.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
PACKAGE=
HEAP=10g
MIN_MB=7000
FLIP=0
DSL=0
KEEP=0
while [ $# -gt 0 ]; do
  case "$1" in
    --package) PACKAGE="$2"; shift ;;
    --flip) FLIP=1 ;;
    --dsl) DSL=1 ;;
    --keep) KEEP=1 ;;
    --heap) HEAP="$2"; shift ;;
    --min-mb) MIN_MB="$2"; shift ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
  shift
done
# More than one package is .hydra-sourced, so a run without --package is ambiguous: refuse it rather than silently
# checking hydra-kernel (a defaulted run was once mistaken for hydra-build's check, #711).
SOURCED=$(grep -l '"textualSources"' "$ROOT"/packages/*/package.json 2>/dev/null | sed 's#.*/packages/\(.*\)/package.json#\1#')
if [ -z "$PACKAGE" ]; then
  if [ "$(printf '%s\n' "$SOURCED" | grep -c .)" -gt 1 ]; then
    echo "verify-hydra-sources: --package is required: more than one package is .hydra-sourced:" >&2
    printf '  %s\n' $SOURCED >&2
    exit 2
  fi
  PACKAGE=hydra-kernel
fi
PKG_JSON="$ROOT/packages/$PACKAGE/package.json"
if [ ! -f "$PKG_JSON" ]; then
  echo "verify-hydra-sources: no such package: $PKG_JSON" >&2
  exit 2
fi
if ! grep -q '"textualSources"' "$PKG_JSON"; then
  echo "verify-hydra-sources: $PKG_JSON is missing textualSources — a previous --flip/--dsl run" >&2
  echo "verify-hydra-sources: was interrupted before its cleanup trap could restore it. Fix:" >&2
  echo "verify-hydra-sources:   git checkout -- packages/$PACKAGE/package.json" >&2
  echo "verify-hydra-sources: then re-run." >&2
  exit 2
fi

AVAIL_MB=$(free -m | awk '/^Mem:/ {print $7}')
if [ "$AVAIL_MB" -lt "$MIN_MB" ]; then
  echo "verify-hydra-sources: only ${AVAIL_MB} MB available (< ${MIN_MB}); refusing to start" >&2
  exit 2
fi
# Cap the Haskell heap at the requested size, but never above what the box can spare (leave 3 GB headroom).
case "$HEAP" in
  *g) HEAP_MB=$(( ${HEAP%g} * 1024 )) ;;
  *m) HEAP_MB=${HEAP%m} ;;
  *) echo "verify-hydra-sources: --heap must end in g or m" >&2; exit 2 ;;
esac
SPARE_MB=$(( AVAIL_MB - 3000 ))
if [ "$HEAP_MB" -gt "$SPARE_MB" ]; then HEAP_MB=$SPARE_MB; fi
HEAP="${HEAP_MB}m"

SCRATCH="$(mktemp -d "${TMPDIR:-/tmp}/verify-hydra-sources.XXXXXX")"
PKG_BACKUP=""
cleanup() {
  if [ -n "$PKG_BACKUP" ] && [ -f "$PKG_BACKUP" ]; then cp "$PKG_BACKUP" "$PKG_JSON"; fi
  if [ "$KEEP" = 1 ]; then echo "verify-hydra-sources: scratch kept at $SCRATCH" >&2; else rm -rf "$SCRATCH"; fi
}
# Trap INT/TERM too, not just EXIT: a plain EXIT trap does not fire on SIGKILL, but it also
# would not fire on SIGINT/SIGTERM delivered to a `set -e` script unless explicitly trapped —
# without this, a killed --flip/--dsl run leaves package.json permanently stripped (#711).
trap cleanup EXIT INT TERM

# Print the first lines of the unified diff of EVERY differing file (so each category of difference is visible),
# bounded to ~600 lines overall.
report_diffs() {
  local a="$1" b="$2" n=0
  diff -rq "$a" "$b" | awk '/^Files /{print $2" "$4}' | while read -r fa fb; do
    n=$((n+1)); [ "$n" -gt 60 ] && break
    echo "--- ${fa#$a/}" >&2
    diff -u "$fa" "$fb" | sed -n '3,14p' >&2 || true
  done
  return 0
}

if [ "$FLIP" = 1 ]; then
  PKG_BACKUP="$SCRATCH/package.json.orig"
  cp "$PKG_JSON" "$PKG_BACKUP"
  python3 - "$PKG_JSON" <<'PY'
import json, sys
p = sys.argv[1]
d = json.load(open(p))
d["textualSources"] = "all"
open(p, "w").write(json.dumps(d, indent=2) + "\n")
PY
fi

if [ "$DSL" = 1 ]; then
  PKG_BACKUP="$SCRATCH/package.json.orig"
  cp "$PKG_JSON" "$PKG_BACKUP"
  python3 - "$PKG_JSON" <<'PY'
import json, sys
p = sys.argv[1]
d = json.load(open(p))
d.pop("textualSourcesExclude", None)
# hydraAuthored modules have no DSL twin (only an empty registration stub), so even in this run they are read from their
# .hydra files: a twin that references one of their definitions (e.g. an aggregating test suite) must still resolve.
authored = d.get("hydraAuthored", [])
# update-json-main loads only the main universe and rejects a textualSources entry it does not contain. That universe
# holds every module except the kernel's own test modules: the kernel manifest's testModules, all under hydra.core.test
# (hydra.core.test.utils is a main module). So this main pass leaves out exactly those, and they are added back before
# update-json-test (below). Other packages' test modules, such as hydra.build.test.merkle, are in the main universe.
import os
manifest = os.path.join(os.path.dirname(p), "..", "..", "dist", "json", "hydra-kernel", "src", "main", "json",
                        "manifest.json")
kernel_tests = set(json.load(open(manifest)).get("testModules", [])) if os.path.isfile(manifest) else set()
main_authored = [m for m in authored if not (m in kernel_tests and m.startswith("hydra.core.test."))]
if main_authored:
    d["textualSources"] = {"only": main_authored}
else:
    d.pop("textualSources", None)
open(p, "w").write(json.dumps(d, indent=2) + "\n")
PY
fi

# `stack exec` never rebuilds, so a head edit (e.g. Hydra/TextualSources.hs) without a sync in between would run a
# stale loader and report failures that are not real (#894). Build first (a no-op when nothing changed); this runs
# before the marker is touched, so the stray-file check below does not see the build's .stack-work writes.
echo "verify-hydra-sources: building update-json-main and update-json-test ..."
(cd "$ROOT/heads/haskell" && stack build hydra:exe:update-json-main hydra:exe:update-json-test)

echo "verify-hydra-sources: copying dist/json to $SCRATCH/json ..."
cp -a "$ROOT/dist/json" "$SCRATCH/json"
# The copied digests describe the REAL tree and would make both passes report a cache hit (skipping inference and
# writes), turning the comparison into a tautology. Drop every digest so the scratch run really regenerates.
find "$SCRATCH/json" -path '*/build/*' -name 'digest.json' -delete
rm -f "$SCRATCH/json/build/digest.json"
MARK="$SCRATCH/.marker"
touch "$MARK"

echo "verify-hydra-sources: regenerating from .hydra (heap cap $HEAP) ..."
(cd "$ROOT/heads/haskell" && stack exec update-json-main -- --dist-root "$SCRATCH/json" +RTS -M"$HEAP" -RTS)

STRAY=$(find "$ROOT/dist" "$ROOT/heads/haskell/.stack-work" -newer "$MARK" -type f 2>/dev/null | head -5 || true)
if [ -n "$STRAY" ]; then
  echo "verify-hydra-sources: ERROR: files outside the scratch root were modified:" >&2
  echo "$STRAY" >&2
  exit 3
fi

echo "verify-hydra-sources: comparing $PACKAGE JSON ..."
RC=0
# --dsl compares structurally so .hydra-only definitions are tolerated; --flip/default stay byte-identical.
# hydraAuthored modules have only registration stubs as DSL twins, so --dsl does not compare them.
AUTHORED=$(python3 -c 'import json, sys; print(",".join(json.load(open(sys.argv[1])).get("hydraAuthored", [])))' "$PKG_JSON")
same_tree() {
  if [ "$DSL" = 1 ]; then python3 "$ROOT/bin/compare-dist-json-dsl.py" --authored "$AUTHORED" "$1" "$2"; return; fi
  # A file present only in the committed tree that is not module JSON (no "definitions" key, e.g. the Haskell-written
  # coder-baseline.json / expected-libraries.json that update-json-main prunes in the scratch run, #405) is not a
  # .hydra/DSL difference: list it as ignored and require everything else to be byte-identical.
  python3 - "$1" "$2" <<'PY'
import json, os, re, subprocess, sys
a, b = sys.argv[1], sys.argv[2]
out = subprocess.run(["diff", "-rq", a, b], capture_output=True, text=True).stdout
kept = []
for line in out.splitlines():
    m = re.match(r"Only in (.*): (.*)$", line)
    path = os.path.join(m.group(1), m.group(2)) if m else None
    ignore = False
    if path and path.startswith(a + os.sep) and path.endswith(".json") and os.path.isfile(path):
        try:
            ignore = "definitions" not in json.load(open(path))
        except Exception:
            ignore = False
    if ignore:
        print("verify-hydra-sources: ignored (not module JSON): " + path[len(a) + 1:])
    else:
        kept.append(line)
if kept:
    print("\n".join(kept))
sys.exit(1 if kept else 0)
PY
}
if same_tree "$ROOT/dist/json/$PACKAGE/src/main/json" "$SCRATCH/json/$PACKAGE/src/main/json"; then
  if [ "$DSL" = 1 ]; then echo "verify-hydra-sources: main modules OK (no drift from the DSL twins)"; else echo "verify-hydra-sources: main modules OK (byte-identical to dist/json)"; fi
else
  echo "verify-hydra-sources: FAILED: main modules differ (see above)" >&2
  report_diffs "$ROOT/dist/json/$PACKAGE/src/main/json" "$SCRATCH/json/$PACKAGE/src/main/json"
  RC=1
fi

echo "verify-hydra-sources: regenerating TEST modules from .hydra (heap cap $HEAP) ..."
if [ "$DSL" = 1 ]; then
  # The test pass sees the test universe, so it gets every authored module (main and test), as #958 intended.
  python3 - "$PKG_JSON" <<'PY'
import json, sys
p = sys.argv[1]
d = json.load(open(p))
authored = d.get("hydraAuthored", [])
if authored:
    d["textualSources"] = {"only": authored}
open(p, "w").write(json.dumps(d, indent=2) + "\n")
PY
fi
(cd "$ROOT/heads/haskell" && stack exec update-json-test -- --dist-root "$SCRATCH/json" +RTS -M"$HEAP" -RTS) || { echo "verify-hydra-sources: update-json-test FAILED" >&2; exit 4; }
STRAY=$(find "$ROOT/dist" "$ROOT/heads/haskell/.stack-work" -newer "$MARK" -type f 2>/dev/null | head -5 || true)
if [ -n "$STRAY" ]; then
  echo "verify-hydra-sources: ERROR: files outside the scratch root were modified:" >&2
  echo "$STRAY" >&2
  exit 3
fi
if [ ! -d "$ROOT/dist/json/$PACKAGE/src/test/json" ]; then
  echo "verify-hydra-sources: $PACKAGE has no test modules; skipping test-module comparison"
elif same_tree "$ROOT/dist/json/$PACKAGE/src/test/json" "$SCRATCH/json/$PACKAGE/src/test/json"; then
  if [ "$DSL" = 1 ]; then echo "verify-hydra-sources: test modules OK (no drift from the DSL twins)"; else echo "verify-hydra-sources: test modules OK (byte-identical to dist/json)"; fi
else
  echo "verify-hydra-sources: FAILED: test modules differ (see above)" >&2
  report_diffs "$ROOT/dist/json/$PACKAGE/src/test/json" "$SCRATCH/json/$PACKAGE/src/test/json"
  RC=1
fi
if [ "$RC" = 0 ]; then
  if [ "$DSL" = 1 ]; then echo "verify-hydra-sources: OK ($PACKAGE: the DSL regeneration agrees with dist/json; .hydra-only code is listed above, not an error)"
  else echo "verify-hydra-sources: OK ($PACKAGE: the .hydra-sourced regeneration of main and test modules is byte-identical to dist/json)"; fi
fi
exit $RC
