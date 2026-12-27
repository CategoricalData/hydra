#!/usr/bin/env bash
# Offline check of edited Hydra sources, in minutes and with no Haskell build and no stack-slot lane (#1069, for #672).
# Catches what a full sync would report an hour later: unresolved or ambiguous names, imports used without their alias,
# definitions out of alphabetical order, and type errors in a Haskell twin.
#
# Usage:
#   bin/check-hydra-sources.sh [--package P] [--kernel DIR] [--dist-root DIR] [--compare REV] [--extra-hs-dir DIR] [--infer] [--twin-compare] [--update-json PKG|auto] [--regenerate] [--heap 3g] [--java-host DIR] [--no-resolve] [--no-twin] [FILES...]
#
# FILES    .hydra modules and/or Haskell twins (.hs under packages/*/src/main/haskell) to check. Without FILES, the
#          files changed since the merge-base with origin/main (committed, staged, unstaged, untracked), restricted
#          to --package when given.
# --package   restrict the default file set to packages/P
# --kernel    a generated hydra-kernel Python tree (<root>/dist/python/hydra-kernel/src/main/python); default:
#             $HYDRA_CHECK_KERNEL, then this worktree's, then the published hydra-python host (bin/lib/python-published-host.sh)
# --dist-root a hydra root whose dist/ holds dist/json and dist/haskell for dependency modules (read-only; default:
#             this worktree). Use it to borrow a sibling's generated dist when this worktree has none yet.
# --compare REV  also report definitions added, removed or changed relative to the same modules at REV (name-resolution
#             step; a rewrite that parses cleanly but drops data shows up as a changed or removed definition)
# --extra-hs-dir DIR  put DIR first on the twin import path (repeatable): a directory of generated Haskell modules that
#             shadows the frozen dist/haskell, e.g. a sibling worktree's freshly generated module
# --infer      after resolving, TYPE-INFER the given .hydra modules against their transitive dist/json dependencies on
#             the Python kernel (hydra.core.codegen.infer_modules_given): no JVM, about a minute for a few modules; it
#             catches what name resolution cannot (wrong argument types, nonexistent library functions, field order).
# --twin-compare  compare each given hydra-kernel .hydra module with its Haskell DSL twin, as LoadedUniverseSpec does
#             ("has structurally equal modules"): the .hydra of the modules and of what they import are parsed with the
#             generated Haskell parser under ghc's interpreter, and `show` of each definition is compared with the twin's
#             (after alignDependencies); a difference names the definition and the first differing character with context.
#             No stack build; about 4 minutes of ghc, needs ghc, the frozen dist/haskell, and the twin sources.
# --update-json PKG   the heavier alternative: run the Java host's whole-package update-json (parse, resolve, inference)
#             for package PKG (repeatable; `auto` = the packages of the given .hydra files) into a scratch copy of
#             dist/json. Never writes the worktree's dist/json. A JVM with a fixed --heap (default 3g); needs heap + floor +
#             1.5 GB available. The published Java host cannot read hydra-kernel's or hydra-ext's current syntax, so those
#             need the prebuilt local host (--java-host, else $HYDRA_CHECK_JAVA_HOST, else ../java-host beside this directory).
# --regenerate  OPT-IN, for agents that add or change kernel types: very slow for hydra-kernel (#909 stopped a run after 32 minutes at 100% CPU, still going: the Haskell sync's JSON phase for
#             the package takes 20 to 30 minutes) and needs heap + 7.5 GB free (10.5 GB at the default 3g heap). Use it for other packages, or
#             expect to wait; for the kernel prefer a sync.
#             Before the twin check, rebuild the Haskell of each edited .hydra-sourced package from the branch's
#             .hydra on the PUBLISHED Java host (update-json.sh's driver, then the Java host's Haskell target), into
#             scratch, and put it first on the twin import path. Without it the twins see the frozen dist/haskell, so
#             a branch that adds or changes kernel types gets false "not in scope" errors. Needs a JVM (fixed --heap,
#             default 3g) and heap + MIN_AVAIL_MB of available memory; takes minutes. Nothing under dist/ is written.
# --java-host DIR  with --regenerate, run a prebuilt LOCAL Java host instead of the published one (which cannot read
#             .hydra newer than its release): DIR/classpath is one classpath entry per line (absolute, or relative to DIR)
#             holding hydra.UpdateJson, hydra.TransformJsonToTarget and the kernel and hydra-java classes of current main.
#             No Gradle is run. The default is $HYDRA_CHECK_JAVA_HOST. See /home/josh/hydra-check/java-host.
# --no-resolve / --no-twin   skip the name-resolution or the twin type-check step
#
# Step 1 (name resolution) runs the generated Python kernel's parse_modules over the .hydra files against the dependency
# modules in dist/json, then checks definition order. Step 2 runs `ghc -fno-code -XHaskell2010` over the twins against
# the stack snapshot's read-only package database, writing interface files only under a scratch directory.
# Neither step builds, links, or touches ~/.stack or dist/. Each run caps virtual memory and refuses to start below
# MIN_AVAIL_MB of available memory.
set -euo pipefail
set -E
# Name the step behind any set -e exit (not the failures a `set +e` region handles itself).
trap 'rc=$?; case $- in *e*) echo "check-hydra-sources: a step failed (exit $rc) at line $LINENO: $BASH_COMMAND" >&2 ;; esac' ERR

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
PACKAGE=
KERNEL=${HYDRA_CHECK_KERNEL:-}
DIST_ROOT=
DO_RESOLVE=1
REV=
EXTRA_HS=()
REGEN=0
INFER=()
DO_INFER=0
TWIN_COMPARE=0
TWIN_JSON=${HYDRA_CHECK_TWIN_JSON:-}
INFER_ARG=()
JAVA_HOST=${HYDRA_CHECK_JAVA_HOST:-}
HEAP=3g
DO_TWIN=1
MIN_AVAIL_MB=${MIN_AVAIL_MB:-6144}
PY_VMEM_KB=7500000      # the 1 GB parser thread stack makes a 5 GB cap too tight (peak RSS is far lower)
GHC_VMEM_KB=12000000
PY_TIMEOUT=${PY_TIMEOUT:-1500}
FILES=()
die() { echo "check-hydra-sources: $*" >&2; exit 2; }
# Run a shell function with its output in FILE, in its own process group, and stop it (TERM, then KILL) as soon as
# MemAvailable falls below MIN_AVAIL_MB: the guard applies for the whole run, not only at the start (at 4.6 GB available
# the fleet's lane guard starts pausing other builds). Returns the function's status, or 99 when it was stopped.
guarded() {
  local file="$1" fn="$2" pid avail
  set -m
  "$fn" > "$file" 2>&1 &
  pid=$!
  while kill -0 "$pid" 2>/dev/null; do
    avail=$(free -m | awk '/^Mem:/ {print $7}')
    if [ "$avail" -lt "$MIN_AVAIL_MB" ]; then
      kill -TERM -- "-$pid" 2>/dev/null; sleep 2; kill -KILL -- "-$pid" 2>/dev/null
      wait "$pid" 2>/dev/null
      set +m
      echo "check-hydra-sources: STOPPED: MemAvailable fell to ${avail} MB (< ${MIN_AVAIL_MB}); try again when the machine is quieter" >> "$file"
      return 99
    fi
    sleep 2
  done
  wait "$pid"; local rc=$?
  set +m
  return $rc
}
while [ $# -gt 0 ]; do
  case "$1" in
    --package) PACKAGE="$2"; shift ;;
    --kernel) KERNEL="$2"; shift ;;
    --dist-root) DIST_ROOT="$(cd "$2" && pwd)"; shift ;;
    --compare) REV="$2"; shift ;;
    --extra-hs-dir) EXTRA_HS+=("-i$(cd "$2" && pwd)"); shift ;;
    --regenerate) REGEN=1 ;;
    --infer) DO_INFER=1 ;;
    --twin-compare) TWIN_COMPARE=1 ;;
    --update-json) INFER+=("$2"); shift ;;
    --java-host) JAVA_HOST="$2"; shift ;;
    --heap) HEAP="$2"; shift ;;
    --no-resolve) DO_RESOLVE=0 ;;
    --no-twin) DO_TWIN=0 ;;
    -h|--help) sed -n '2,/^set -euo/p' "${BASH_SOURCE[0]}" | sed '$d;s/^# \{0,1\}//'; exit 0 ;;
    -*) die "unknown argument: $1" ;;
    *) FILES+=("$(cd "$(dirname "$1")" && pwd)/$(basename "$1")") ;;
  esac
  shift
done

[ "$DO_INFER" = 0 ] || INFER_ARG=(--infer)
AVAIL_MB=$(free -m | awk '/^Mem:/ {print $7}')
[ "$AVAIL_MB" -ge "$MIN_AVAIL_MB" ] || die "only ${AVAIL_MB} MB available (< ${MIN_AVAIL_MB}); refusing to start"

if [ ${#FILES[@]} -eq 0 ]; then
  BASE=$(git -C "$ROOT" merge-base HEAD origin/main 2>/dev/null || git -C "$ROOT" merge-base HEAD main)
  PATHSPEC="packages${PACKAGE:+/$PACKAGE}"
  while IFS= read -r f; do
    [ -f "$ROOT/$f" ] && FILES+=("$ROOT/$f")
  done < <({ git -C "$ROOT" diff --name-only "$BASE" -- "$PATHSPEC"
             git -C "$ROOT" ls-files --others --exclude-standard -- "$PATHSPEC"; } | sort -u)
fi
HYDRA_FILES=(); TWIN_FILES=()
for f in "${FILES[@]}"; do
  case "$f" in
    *.hydra) HYDRA_FILES+=("$f") ;;
    */packages/*/src/main/haskell/*.hs) TWIN_FILES+=("$f") ;;
  esac
done
# The worktree the files belong to (their packages/ supply the twins' import path and the --compare history); the
# script may be run from another worktree's copy.
TREE="$ROOT"
if [ ${#FILES[@]} -gt 0 ] && [[ "${FILES[0]}" == */packages/* ]]; then TREE="${FILES[0]%%/packages/*}"; fi
# Dependency modules (dist/json, dist/haskell): --dist-root, else the files' own worktree when it has a dist/json (its
# base matches its sources), else a frozen copy beside this script's directory (hydra-check/), else this worktree.
if [ -z "$DIST_ROOT" ]; then
  if [ -d "$TREE/dist/json/hydra-kernel" ]; then DIST_ROOT="$TREE"
  elif [ -d "$ROOT/../dist/json/hydra-kernel" ]; then DIST_ROOT="$(cd "$ROOT/.." && pwd)"
  else DIST_ROOT="$ROOT"; fi
fi
# dist/haskell for the twins: the dependency root's, else the frozen copy beside this script's directory (said so, once).
HS_DIST_ROOT="$DIST_ROOT"
if [ ! -d "$HS_DIST_ROOT/dist/haskell/hydra-kernel" ] && [ -d "$ROOT/../dist/haskell/hydra-kernel" ]; then
  HS_DIST_ROOT="$(cd "$ROOT/.." && pwd)"
  echo "check-hydra-sources: no dist/haskell under $DIST_ROOT; using the frozen one in $HS_DIST_ROOT for the twins" >&2
fi
echo "check-hydra-sources: ${#HYDRA_FILES[@]} .hydra file(s), ${#TWIN_FILES[@]} Haskell twin(s)"

SCRATCH=$(mktemp -d "${TMPDIR:-/tmp}/check-hydra-sources.XXXXXX")
trap 'chmod -R u+w "$SCRATCH" 2>/dev/null; rm -rf "$SCRATCH"' EXIT  # a read-only kernel copy keeps its modes
# The GHC, the stack snapshot's package database and the head's source dirs (as -i flags), for the twin steps.
ghc_setup() {
  HS="$TREE/heads/haskell"; [ -f "$HS/package.yaml" ] || HS="$ROOT/heads/haskell"
  GHC=${HYDRA_GHC:-$(cd "$HS" && stack path --compiler-exe 2>/dev/null)}
  PKGDB=${HYDRA_PKGDB:-$(cd "$HS" && stack path --snapshot-pkg-db 2>/dev/null)}
  [ -x "$GHC" ] || die "no ghc (set HYDRA_GHC, or install the stack toolchain)"
  [ -d "$PKGDB" ] || die "no stack snapshot package db (set HYDRA_PKGDB)"
}
build_iargs() {
  # The head's library source-dirs, resolved against heads/haskell, with dist/haskell taken from $HS_DIST_ROOT; dirs that do
  # not exist are skipped. (GHC 9.10 defaults to GHC2021, whose PolyKinds gives spurious kind errors, hence -XHaskell2010.)
  IARGS=(${EXTRA_HS[@]+"${EXTRA_HS[@]}"} ${REGEN_ARGS[@]+"${REGEN_ARGS[@]}"})
  local d p
  while IFS= read -r d; do
    case "$d" in
      ../../dist/*) p="$HS_DIST_ROOT/${d#../../}" ;;
      ../../*) p="$TREE/${d#../../}" ;;
      *) p="$HS/$d" ;;
    esac
    if [ -d "$p" ]; then IARGS+=("-i$p"); fi
  done < <(sed -n '/^library:/,/^[a-z]/p' "$HS/package.yaml" | grep -E '^    - [^#]' | sed 's/^    - //')
  [ -d "$HS_DIST_ROOT/dist/haskell/hydra-kernel" ] \
    || die "no dist/haskell/hydra-kernel under $HS_DIST_ROOT: the twins need the generated Haskell (run a sync, or pass --dist-root DIR holding dist/haskell, e.g. /home/josh/hydra-check)"
  return 0
}
FAIL=0

if [ "$DO_RESOLVE" = 1 ] && [ ${#HYDRA_FILES[@]} -gt 0 ]; then
  if [ -z "$KERNEL" ]; then
    KERNEL="$ROOT/dist/python/hydra-kernel/src/main/python"
    if [ ! -d "$KERNEL/hydra" ]; then
      # No generated kernel in this worktree: use the published hydra-python host (a private per-worktree venv, #370),
      # whose parser may predate the newest .hydra syntax; a syntax error it reports then needs a local kernel to confirm.
      echo "check-hydra-sources: no dist/python here; using the published Python host" >&2
      KERNEL=$("$ROOT/bin/lib/python-published-host.sh" | tail -1)
    fi
  fi
  [ -d "$KERNEL/hydra" ] || die "no Python kernel at $KERNEL (run bin/sync-python.sh, or pass --kernel DIR / set HYDRA_CHECK_KERNEL)"
  [ -d "$DIST_ROOT/dist/json" ] || die "no dist/json under $DIST_ROOT (pass --dist-root)"
  # The generated tree lacks the hand-written runtime that overlay/ and the Python head supply, and the head's
  # hydra/__init__.py makes `hydra` a regular package, so the three are merged into one scratch copy.
  KROOT="$SCRATCH/kernel"; mkdir -p "$KROOT"
  cp -r "$KERNEL/hydra" "$KROOT/"; chmod -R u+w "$KROOT"
  OVERLAY="$(cd "$KERNEL/../../../../../.." 2>/dev/null && pwd)/overlay/python/hydra-kernel/src/main/python/hydra"
  [ -d "$OVERLAY" ] || OVERLAY="$ROOT/overlay/python/hydra-kernel/src/main/python/hydra"
  cp -rn "$OVERLAY/." "$KROOT/hydra/"
  cp -rn "$ROOT/heads/python/src/main/python/hydra/." "$KROOT/hydra/"
  echo "== name resolution and definition order"
  set +e
  OUT=$( (ulimit -v "$PY_VMEM_KB"; cd "$SCRATCH" && PYTHONPATH="$KROOT" timeout "$PY_TIMEOUT" python3 \
          "$ROOT/bin/lib/check-hydra-sources.py" --root "$DIST_ROOT" --repo "$TREE" ${REV:+--compare "$REV"} ${INFER_ARG[@]+"${INFER_ARG[@]}"} ${TWIN_JSON:+--twin-json "$TWIN_JSON"} "${HYDRA_FILES[@]}") 2>&1 )
  RC=$?
  set -e
  printf '%s\n' "$OUT" | grep -v '^  Loaded: ' | cut -c1-1500
  if [ "$RC" -eq 124 ]; then
    echo "TIMEOUT after ${PY_TIMEOUT} s in the name-resolution/inference step; the last progress line above names the module it was on" >&2
    echo "      (raise PY_TIMEOUT, or give fewer files / HYDRA_CHECK_INFER_GROUP=<n>)" >&2
  fi
  [ "$RC" -eq 0 ] || FAIL=1
fi

REGEN_ARGS=()
if [ "$REGEN" = 1 ] || [ ${#INFER[@]} -gt 0 ]; then
  echo "== update-json (type inference$([ "$REGEN" = 1 ] && echo ' and Haskell regeneration'))"
  case "$HEAP" in *g) HEAP_MB=$(( ${HEAP%g} * 1024 )) ;; *m) HEAP_MB=${HEAP%m} ;; *) die "--heap must end in g or m" ;; esac
  AVAIL_MB=$(free -m | awk '/^Mem:/ {print $7}')
  # heap + the floor + 1.5 GB for the JVM's own overhead (and Gradle on the published host), so the floor is not hit mid-run
  NEED_MB=$(( MIN_AVAIL_MB + HEAP_MB + 1536 ))
  [ "$AVAIL_MB" -ge "$NEED_MB" ] || die "a JVM step needs ${NEED_MB} MB available (heap + floor + overhead); only ${AVAIL_MB} MB"
  pkgs_of() { printf '%s\n' "$@" | sed -n 's#.*/packages/\([^/]*\)/src/.*#\1#p' | sort -u; }
  FILE_PKGS=$(pkgs_of "${HYDRA_FILES[@]+"${HYDRA_FILES[@]}"}" "${TWIN_FILES[@]+"${TWIN_FILES[@]}"}")
  INFER_PKGS=""
  for i in ${INFER[@]+"${INFER[@]}"}; do
    if [ "$i" = auto ]; then INFER_PKGS="$INFER_PKGS $(pkgs_of "${HYDRA_FILES[@]+"${HYDRA_FILES[@]}"}")"; else INFER_PKGS="$INFER_PKGS $i"; fi
  done
  UPDATE_PKGS=$( { printf '%s\n' $INFER_PKGS; [ "$REGEN" = 1 ] && printf '%s\n' $FILE_PKGS; } | grep . | sort -u || true)
  UJ_PKGS=()
  for p in $UPDATE_PKGS; do
    [ "$(jq -r '.textualSources // "none"' "$TREE/packages/$p/package.json" 2>/dev/null)" != none ] && UJ_PKGS+=(--package "$p")
  done
  [ ${#UJ_PKGS[@]} -gt 0 ] || die "none of the packages (${UPDATE_PKGS:-none}) is .hydra-sourced (package.json textualSources)"
  # A local host is needed for hydra-kernel (the published host cannot parse its parse/core.hydra); default to the prebuilt one.
  if [ -z "$JAVA_HOST" ] && grep -qx hydra-kernel <<<"$UPDATE_PKGS"; then
    for d in "$ROOT/../java-host"; do [ -f "$d/classpath" ] && JAVA_HOST="$(cd "$d" && pwd)"; done
    [ -n "$JAVA_HOST" ] || die "hydra-kernel needs a local Java host (--java-host DIR or HYDRA_CHECK_JAVA_HOST): the published host cannot parse it"
  fi
  JAVA_DIR="$TREE/heads/java"
  if [ -n "$JAVA_HOST" ]; then
    [ -f "$JAVA_HOST/classpath" ] || die "no classpath file in --java-host $JAVA_HOST"
    LOCAL_CP=$(while IFS= read -r e; do [ -n "$e" ] || continue; case "$e" in /*) printf '%s:' "$e" ;; *) printf '%s:' "$JAVA_HOST/$e" ;; esac; done < "$JAVA_HOST/classpath")
    LOCAL_CP=${LOCAL_CP%:}
    HOST_DESC="local host $JAVA_HOST"
  else
    # hydra.json may pin hydra-java to the local host (hostOverrides); the published one is hostVersion
    HV=$(HYDRA_ROOT_DIR="$TREE" python3 "$TREE/bin/lib/hydra-packages.py" host-version hydra-java 2>/dev/null || jq -r '.hostVersion // empty' "$TREE/hydra.json")
    [ -n "$HV" ] || die "cannot resolve the published host version"
    HOST_DESC="published host $HV"
  fi
  SJ="$SCRATCH/json"; mkdir -p "$SJ" "$SCRATCH/hs"
  cp -r "$DIST_ROOT/dist/json/." "$SJ/"; chmod -R u+w "$SJ"
  echo "update-json for: $(printf '%s ' $UPDATE_PKGS) ($HOST_DESC, heap $HEAP; scratch dist/json, nothing written to $TREE)"
  # No `set -e` inside a subshell that is part of an `||` list, so every step exits explicitly.
  jvm_step() {
   (cd "$JAVA_DIR" || exit 1
   if [ -n "$JAVA_HOST" ]; then UJ_CP=$LOCAL_CP; TD_CP=$LOCAL_CP; else
     ./gradlew --quiet --no-daemon -p update-json-driver -PhostVersion="$HV" classes || exit 1
     UJ_CP=$(./gradlew --quiet --no-daemon -p update-json-driver -PhostVersion="$HV" printRuntimeClasspath | tail -1) || exit 1
     ./gradlew --quiet --no-daemon -p target-driver -PhostVersion="$HV" classes || exit 1
     TD_CP=$(./gradlew --quiet --no-daemon -p target-driver -PhostVersion="$HV" printRuntimeClasspath | tail -1) || exit 1
   fi
   java -Xss64m -Xmx"$HEAP" -cp "$UJ_CP" hydra.UpdateJson --hydra-root "$TREE" --dist-json-root "$SJ" "${UJ_PKGS[@]}" || exit 1
   if [ "$REGEN" = 1 ]; then
     for p in $FILE_PKGS; do
       java -Xss64m -Xmx"$HEAP" -cp "$TD_CP" hydra.TransformJsonToTarget --target haskell --package "$p" main \
         --dist-json-root "$SJ" --output "$SCRATCH/hs" || exit 1
     done
   fi  )
  }
  set +e
  guarded "$SCRATCH/jvm.log" jvm_step
  RC=$?
  set -e
  { grep -v '^  hydra-\|^Note: \|^  Loaded: \|^\[ *[0-9.]*s ' "$SCRATCH/jvm.log" || true; } | cut -c1-600 | tail -60
  if [ "$RC" -ne 0 ]; then
    echo "update-json FAILED for $(printf '%s ' $UPDATE_PKGS)" >&2
    grep -q 'trailing input after module' "$SCRATCH/jvm.log" \
      && echo "hint: 'trailing input after module' from the published host usually means this tree's .hydra is newer than that host's parser; use --java-host" >&2
    FAIL=1; REGEN=0
  else
    echo "OK: update-json (parse, resolve, inference) passed for: $(printf '%s ' $UPDATE_PKGS)"
  fi
  if [ "$REGEN" = 1 ]; then
    for p in $FILE_PKGS; do [ -d "$SCRATCH/hs/$p/src/main/haskell" ] && REGEN_ARGS+=("-i$SCRATCH/hs/$p/src/main/haskell"); done
  fi
fi

if [ "$TWIN_COMPARE" = 1 ] && [ ${#HYDRA_FILES[@]} -gt 0 ]; then
  echo "== .hydra vs DSL twin"
  N_TWINS=$(python3 "$ROOT/bin/lib/twin-driver.py" --tree "$TREE" --out "$SCRATCH/Driver.hs" "${HYDRA_FILES[@]}" | sed -n 's/^twins: //p')
  if [ "${N_TWINS:-0}" -eq 0 ]; then
    echo "no given module is a hydra-kernel module with a DSL twin: nothing to compare"
  else
    AVAIL_MB=$(free -m | awk '/^Mem:/ {print $7}')
    # ghc's interpreter peaks near 1 GB here; the watchdog stops the run if available memory falls below the floor anyway
    [ "$AVAIL_MB" -ge $(( MIN_AVAIL_MB + 1024 )) ] || die "--twin-compare needs $(( MIN_AVAIL_MB + 1024 )) MB available (ghc's interpreter); only ${AVAIL_MB} MB"
    ghc_setup; build_iargs; mkdir -p "$SCRATCH/ghc2"
    twin_step() {
      (ulimit -v "$GHC_VMEM_KB"; cd "$SCRATCH" && timeout 1500 "$GHC" -XHaskell2010 -package-db "$PKGDB" -hidir "$SCRATCH/ghc2" \
         -odir "$SCRATCH/ghc2" "${IARGS[@]}" -e main Driver.hs +RTS -M6g -RTS)
    }
    set +e; guarded "$SCRATCH/twin.log" twin_step; RC=$?; set -e
    { grep '^TWIN:\|^    \.hydra:\|^    twin  :' "$SCRATCH/twin.log" || true; } | cut -c1-700
    if [ "$RC" -eq 124 ]; then echo "TIMEOUT: the twin comparison did not finish in 1500 s" >&2; FAIL=1
    elif [ "$RC" -eq 99 ]; then tail -1 "$SCRATCH/twin.log" >&2; FAIL=1
    elif [ "$RC" -ne 0 ]; then
      { grep -A8 ' error' "$SCRATCH/twin.log" || true; } | head -60; FAIL=1
      if grep -qE "not in scope|Could not find module|does not export" "$SCRATCH/twin.log"; then
        echo "hint: a twin names a type or imports a generated module that the dist/haskell in use ($HS_DIST_ROOT/dist/haskell) lacks," >&2
        echo "      because your branch adds or changes kernel types. The Haskell data types are generated by a sync, not defined by the" >&2
        echo "      twins, so adding twins to the file set cannot help. Use a dist/haskell synced after your last type change (omit" >&2
        echo "      --dist-root if your worktree has one), or --regenerate (opt-in, 30+ minutes for the kernel), or --extra-hs-dir DIR." >&2
        echo "      Without one, these twins are UNCHECKED here; the build's verify --dsl covers them." >&2
      fi
    elif grep '^TWIN:' "$SCRATCH/twin.log" | grep -qv 'equal to its DSL twin'; then FAIL=1; fi
  fi
fi

if [ "$DO_TWIN" = 1 ] && [ ${#TWIN_FILES[@]} -gt 0 ]; then
  echo "== twin type-check"
  ghc_setup
  build_iargs
  mkdir -p "$SCRATCH/ghc"
  ghc_step() {
    (ulimit -v "$GHC_VMEM_KB"; cd "$HS" && timeout 3000 "$GHC" -fno-code -XHaskell2010 -package-db "$PKGDB" \
       -fkeep-going -hidir "$SCRATCH/ghc" -odir "$SCRATCH/ghc" "${IARGS[@]}" "${TWIN_FILES[@]}" +RTS -M6g -RTS)
  }
  set +e
  guarded "$SCRATCH/ghc.log" ghc_step
  RC=$?
  set -e
  OUT=$(cat "$SCRATCH/ghc.log")
  # Per twin: FAILED (has an error), OK (compiled without one) or UNCHECKED (never compiled because a module it imports
  # failed; -fkeep-going carries on with every module that does not depend on a failure).
  NBAD=0; NUNCHECKED=0
  for f in "${TWIN_FILES[@]}"; do
    if grep -qF "$f:" <<<"$OUT" && grep -qE "^$f:[0-9]+:[0-9]+: error" <<<"$OUT"; then
      echo "FAILED    $f"; NBAD=$((NBAD+1))
    elif grep -qF "( $f," <<<"$OUT"; then echo "OK        $f"
    else echo "UNCHECKED $f (a module it imports failed)"; NUNCHECKED=$((NUNCHECKED+1)); fi
  done
  if [ "$RC" -ne 0 ]; then
    printf '%s\n' "$OUT" | grep -A8 ' error: ' | head -300
    if grep -qE "not in scope|Could not find module" <<<"$OUT"; then
      echo "hint: 'not in scope' / 'Could not find module' errors in a twin of a module you changed usually mean the dist/haskell in" >&2
      echo "      use ($HS_DIST_ROOT/dist/haskell) lacks a generated type or module your branch adds or changes; they are not twin errors." >&2
      echo "      Use a dist/haskell synced after your last type change (omit --dist-root if your worktree has one), or --regenerate." >&2
    fi
    FAIL=1
  else
    echo "OK: ${#TWIN_FILES[@]} twin(s) type-check"
  fi
fi

[ "$FAIL" -eq 0 ] && echo "check-hydra-sources: OK" || { echo "check-hydra-sources: FAILED" >&2; exit 1; }
