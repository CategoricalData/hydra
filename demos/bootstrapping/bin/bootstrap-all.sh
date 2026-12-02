#!/bin/bash
# Run all bootstrapping paths and compare output against baselines.
#
# This script demonstrates bootstrapping paths:
#   host languages x target languages. Default scope is Java x Python (the
#   2x2 matrix); Haskell is opt-in via --hosts/--targets, reserved for changes
#   that specifically concern Haskell-authoring source.
#
# Each path: loads Hydra modules from language-independent JSON, generates code
# for a target language, builds, runs tests, and compares the output against
# the canonical baselines in the repository.
#
# Subcommands:
#   (none)                                 # Full run: generate + build + test (default)
#   generate [options]                     # Generation + build only (no tests)
#   test [options]                         # Re-run tests on existing generated code
#
# Options:
#   --hosts LANG,...        Run only specified host languages
#   --targets LANG,...      Generate only specified target languages
#   --types-only            Only generate type-defining modules
#   --kernel-only           Only generate kernel modules
#   --tag TAG               Append a tag to the run directory name
#   --runs DIR              Override runs directory (default: $HYDRA_ROOT/bootstrap/runs)
#   --output DIR            Override output directory for generated code (default: /tmp/hydra-bootstrapping-demo)
#   --repeat N              Run tests N times (default: 1)
#   --run RUN               Use a specific run directory (test mode)
#   --paths p1,p2,...       Test only specific paths (test mode)
#   --no-prep               Skip the prep sync and instead assert that dist/ is already fresh for the
#                           selected hosts x targets (bin/lib/check-dist-fresh.sh), failing with the cause if it
#                           is not. For callers that have just synced, such as the staging land chain (#841).
#   --clean                 Force a fresh wipe + recopy of each target dir.
#                           Default is incremental: per-target setup scripts
#                           skip the wipe when their inputs are unchanged.
#                           Pass --clean for cold-start timing measurements.
#
# All generated code goes to /tmp/hydra-bootstrapping-demo with subdirectories:
#   {host}-to-{target}/
# Run metadata and results are persisted to bootstrap/runs/.

# Capture the ORIGINAL argv before the parse loop below consumes it with `shift`; the #814 build-slot guard
# (placed after the scope is parsed) must forward these, not the empty post-parse "$@".
BOOTSTRAP_ORIG_ARGS=("$@")

set -e

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
HYDRA_ROOT="$( cd "$SCRIPT_DIR/../../.." && pwd )"
OUTPUT_BASE="/tmp/hydra-bootstrapping-demo"

# Parse subcommand
SUBCOMMAND="all"
case "${1:-}" in
    generate|test|display)
        SUBCOMMAND="$1"
        shift
        ;;
esac

# Parse arguments
HOSTS="java,python"
TARGETS="java,python"
EXTRA_FLAGS=""
TAG=""
RUNS_DIR="$HYDRA_ROOT/bootstrap/runs"
REPEAT=1
RUN_SPEC=""
PATH_FILTER=""
# Host mode for the pre-sync below. Empty = let bin/sync.sh use its default
# (published-host). --local-host forces the migration-shim path, needed when a
# published host wheel is incompatible with the current kernel (e.g. a
# pre-release window where hydra-python's published wheel lags the kernel).
HOST_MODE_FLAG=""
NO_PREP_SYNC=false

while [ $# -gt 0 ]; do
    case "$1" in
        --hosts) HOSTS="$2"; shift ;;
        --hosts=*) HOSTS="${1#--hosts=}" ;;
        --local-host) HOST_MODE_FLAG="--local-host" ;;
        --published-host) HOST_MODE_FLAG="--published-host" ;;
        --no-prep) NO_PREP_SYNC=true ;;
        --targets) TARGETS="$2"; shift ;;
        --targets=*) TARGETS="${1#--targets=}" ;;
        --types-only) EXTRA_FLAGS="$EXTRA_FLAGS --types-only" ;;
        --kernel-only) EXTRA_FLAGS="$EXTRA_FLAGS --kernel-only" ;;
        --tag) TAG="$2"; shift ;;
        --tag=*) TAG="${1#--tag=}" ;;
        --runs) RUNS_DIR="$2"; shift ;;
        --runs=*) RUNS_DIR="${1#--runs=}" ;;
        --output) OUTPUT_BASE="$2"; shift ;;
        --output=*) OUTPUT_BASE="${1#--output=}" ;;
        --repeat) REPEAT="$2"; shift ;;
        --repeat=*) REPEAT="${1#--repeat=}" ;;
        --run) RUN_SPEC="$2"; shift ;;
        --run=*) RUN_SPEC="${1#--run=}" ;;
        --paths) PATH_FILTER="$2"; shift ;;
        --paths=*) PATH_FILTER="${1#--paths=}" ;;
        --clean) export HYDRA_BOOTSTRAP_CLEAN=1 ;;
        --help|-h)
            sed -n '2,/^$/p' "$0" | sed 's/^# \{0,1\}//'
            exit 0
            ;;
        --*)
            echo "Error: unknown flag '$1'" >&2
            echo "Try: $0 --help" >&2
            exit 1
            ;;
    esac
    shift
done

# Expand "all" for hosts and targets
case "$HOSTS" in
    all) HOSTS="haskell,java,scala,python,typescript" ;;
esac
case "$TARGETS" in
    all) TARGETS="haskell,java,scala,python,typescript,clojure,scheme,common-lisp,emacs-lisp" ;;
esac

# Expand "lisp" alias to the four lisp dialects (matches bin/sync.sh).
expand_lisp() {
    local in="$1"
    local out=""
    IFS=',' read -ra parts <<< "$in"
    for p in "${parts[@]}"; do
        if [ "$p" = "lisp" ]; then
            out="$out,clojure,common-lisp,emacs-lisp,scheme"
        else
            out="$out,$p"
        fi
    done
    echo "${out#,}"
}
HOSTS=$(expand_lisp "$HOSTS")
TARGETS=$(expand_lisp "$TARGETS")

IFS=',' read -ra HOST_LIST <<< "$HOSTS"
IFS=',' read -ra TARGET_LIST <<< "$TARGETS"

# Validate language names
VALID_LANGS="haskell java scala python typescript clojure scheme common-lisp emacs-lisp"
for lang in "${HOST_LIST[@]}" "${TARGET_LIST[@]}"; do
    if ! echo "$VALID_LANGS" | grep -qw "$lang"; then
        echo "Error: unrecognized language '$lang'"
        echo "Valid languages: $VALID_LANGS"
        exit 1
    fi
done

# --- #814 build-slot guard: serialize shared-~/.stack GHC builds fleet-wide. ---
# This script runs `stack test` directly only for a haskell target (_invoke_target_tests), and the haskell host
# and target helpers (invoke-haskell-host.sh, test-haskell-target.sh) guard themselves. Everything else reaches
# GHC only via bin/sync.sh, which takes the slot itself unless its #773/#797 fast path applies. So hold the slot
# only when haskell is in scope (#672): for the test subcommand, an explicit --paths list decides; without one,
# the paths come from the run directory and are not known yet, so hold it conservatively. display never builds.
_bootstrap_needs_slot() {
    case "$SUBCOMMAND" in
        display) return 1 ;;
        test)
            [ -z "$PATH_FILTER" ] && return 0
            case ",$PATH_FILTER," in *haskell*) return 0 ;; esac
            return 1 ;;
    esac
    case ",$HOSTS,$TARGETS," in *,haskell,*) return 0 ;; esac
    return 1
}
if [ -z "${HYDRA_STACK_SLOT_HELD:-}" ] && _bootstrap_needs_slot; then
    exec "$HYDRA_ROOT/bin/with-stack-slot.sh" --label "bootstrap-all.sh" -- "$0" "${BOOTSTRAP_ORIG_ARGS[@]}"
fi

# ============================================================
# Run-directory + JSON utilities — defined early because the prep block
# below calls them; their canonical homes (Shared utilities, further down)
# remain unchanged for callers like do_test/find_run_dir.
# ============================================================

# Create a run directory with timestamp
create_run_dir() {
    local ts
    ts=$(python3 -c 'from datetime import datetime,timezone; t=datetime.now(timezone.utc); print(t.strftime("%Y-%m-%d_%H%M%S") + "_" + f"{t.microsecond//1000:03d}")')
    local dirname="run_${ts}"
    if [ -n "$TAG" ]; then
        dirname="${dirname}_${TAG}"
    fi
    local run_dir="$RUNS_DIR/$dirname"
    mkdir -p "$run_dir"
    echo "$run_dir"
}

json_escape() {
    python3 -c "import json,sys; print(json.dumps(sys.argv[1]))" "$1"
}

# ============================================================
# Prep-phase result-record utilities (issue #481)
# ============================================================
#
# Originally `create_run_dir` was only called from `do_generate`, after
# all prep had succeeded. If prep died (overlay error, sync failure, env
# check, etc.), no `bootstrap/runs/run_*/` directory was ever created
# and the failure was invisible to anything scanning the runs tree.
# These helpers — plus the hoisted `create_run_dir` call further below —
# fix that by leaving `metadata.json` + `prep.json` + `prep.log` behind
# when prep dies.
#
# Schema of `prep.json` (written on prep failure only):
#   { "status": "fail",
#     "stage": "prep:<phaseName>",   # e.g. prep:overlay, prep:sync, prep:env-check
#     "exitCode": N,
#     "firstError": "first matching error/fail line from prep.log, or empty",
#     "prepLog": "prep.log" }
#
# Schema of `metadata.json` on prep failure: same fields as a successful
# run, plus `"status": "fail"` and `"failedStage": "prep:<phaseName>"`.
# `totalTimeSeconds` reflects only the prep duration in that case.

# Run a prep step, mirror its output into the run's prep.log via tee,
# and propagate the step's true exit status (not tee's). On non-zero,
# `set -e` plus the ERR trap below fire, producing a prep.json sentinel.
# (Bash has no `pipefail` enabled in this script, so $PIPESTATUS is used
# explicitly — same pattern as do_generate's setup/invoke/test calls.)
run_prep_step() {
    "$@" 2>&1 | tee -a "$PREP_LOG"
    return ${PIPESTATUS[0]}
}

# Write a preliminary metadata.json. Same shape as the final one written
# by write_metadata, but with `status: "prep"` and `totalTimeSeconds: 0`.
# Overwritten at end-of-run on success.
write_preliminary_metadata() {
    local run_dir=$1
    local overall_start=$2

    local branch commit commit_msg start_time
    branch=$(cd "$HYDRA_ROOT" && git rev-parse --abbrev-ref HEAD 2>/dev/null || echo "unknown")
    commit=$(cd "$HYDRA_ROOT" && git rev-parse --short HEAD 2>/dev/null || echo "unknown")
    commit_msg=$(cd "$HYDRA_ROOT" && git log -1 --format=%s 2>/dev/null || echo "")
    start_time=$(python3 -c "from datetime import datetime,timezone; print(datetime.fromtimestamp($overall_start, timezone.utc).isoformat())")

    cat > "$run_dir/metadata.json" <<ENDJSON
{
  "status": "prep",
  "startTime": "${start_time}",
  "totalTimeSeconds": 0,
  "branch": $(json_escape "$branch"),
  "commit": $(json_escape "$commit"),
  "commitMessage": $(json_escape "$commit_msg"),
  "hosts": $(python3 -c "import json; print(json.dumps('${HOSTS}'.split(',')))" ),
  "targets": $(python3 -c "import json; print(json.dumps('${TARGETS}'.split(',')))" ),
  "outputBase": $(json_escape "$OUTPUT_BASE")
}
ENDJSON
}

# ERR trap: fires on any non-zero exit while PREP_STAGE is set. Writes
# prep.json and updates metadata.json to record the failed stage, then
# re-exits with the original code so the script still terminates non-zero.
prep_failure_trap() {
    local exit_code=$1
    # Guard against re-entry if our own writes fail.
    trap - ERR
    local first_err=""
    if [ -f "$PREP_LOG" ]; then
        # Case-insensitive match against the noisiest signals: lines starting
        # with Error/ERROR/Fatal, GHC-style "<path>:<L>:<C>: error:" lines,
        # Python tracebacks, and explicit FAIL banners. -i means we catch
        # both Java/Python (`Error:`) and Haskell (`error:`) conventions.
        first_err=$(grep -aEi '^(error|fatal|traceback)|: error:|.*Error:|.*Exception:|.*FAIL' "$PREP_LOG" 2>/dev/null | head -1 || true)
    fi
    local prep_end=$(date +%s)
    local prep_secs=$((prep_end - PREP_START))

    cat > "$RUN_DIR/prep.json" <<ENDJSON
{
  "status": "fail",
  "stage": $(json_escape "$PREP_STAGE"),
  "exitCode": ${exit_code},
  "prepTimeSeconds": ${prep_secs},
  "firstError": $(json_escape "$first_err"),
  "prepLog": "prep.log"
}
ENDJSON

    # Rewrite metadata.json with status=fail and the failing stage.
    local start_time branch commit commit_msg
    branch=$(cd "$HYDRA_ROOT" && git rev-parse --abbrev-ref HEAD 2>/dev/null || echo "unknown")
    commit=$(cd "$HYDRA_ROOT" && git rev-parse --short HEAD 2>/dev/null || echo "unknown")
    commit_msg=$(cd "$HYDRA_ROOT" && git log -1 --format=%s 2>/dev/null || echo "")
    start_time=$(python3 -c "from datetime import datetime,timezone; print(datetime.fromtimestamp($PREP_START, timezone.utc).isoformat())")
    cat > "$RUN_DIR/metadata.json" <<ENDJSON
{
  "status": "fail",
  "failedStage": $(json_escape "$PREP_STAGE"),
  "startTime": "${start_time}",
  "totalTimeSeconds": ${prep_secs},
  "branch": $(json_escape "$branch"),
  "commit": $(json_escape "$commit"),
  "commitMessage": $(json_escape "$commit_msg"),
  "hosts": $(python3 -c "import json; print(json.dumps('${HOSTS}'.split(',')))" ),
  "targets": $(python3 -c "import json; print(json.dumps('${TARGETS}'.split(',')))" ),
  "outputBase": $(json_escape "$OUTPUT_BASE")
}
ENDJSON

    echo "" >&2
    echo "Prep phase failed at stage: $PREP_STAGE (exit $exit_code)" >&2
    echo "  Run directory: $RUN_DIR" >&2
    echo "  See: $RUN_DIR/prep.log, $RUN_DIR/prep.json" >&2
    exit "$exit_code"
}

# Prep runs only for subcommands that actually generate code. `test` and
# `display` re-use an existing run directory and must not re-create one.
RUN_DIR=""
case "$SUBCOMMAND" in
    all|generate) DO_PREP=true ;;
    *)            DO_PREP=false ;;
esac

if $DO_PREP; then
    RUN_DIR=$(create_run_dir)
    PREP_LOG="$RUN_DIR/prep.log"
    PREP_START=$(date +%s)
    write_preliminary_metadata "$RUN_DIR" "$PREP_START"
    trap 'prep_failure_trap $?' ERR
    PREP_STAGE="prep:starting"
fi

if $DO_PREP; then

# ============================================================
# Pre-sync: ensure dist/<lang>/ has every package the demo will need
# ============================================================
#
# Each per-cell setup script (setup-<target>-target.sh) and host invoker
# (invoke-<host>-host.sh) used to do its own on-demand assembly via 5-7
# duplicated bash loops calling heads/<lang>/bin/assemble-distribution.sh
# (audit flaw F8). That logic is now centralized here: one bin/sync.sh call
# covers the (host, target) matrix from --hosts/--targets, and per-package
# digest caching makes warm runs near-instant.
#
# The sync invocation derives package×target combinations from --hosts and
# --targets (see bin/sync.sh's docstring for the matrix definition). For
# the bootstrap demo's own logic, only the kernel + per-target coders are
# needed; pg/rdf/ext are no longer in scope (the rollup-everything design
# in hydra-java's build was retired in #309's bindings refactor).
echo ""
echo "[Pre-sync] Overlaying hand-written Haskell runtime onto dist/haskell/..."
# Hydra.Haskell.Lib.* (and the umbrella Hydra.hs, Hydra.Core.Dsl.*) live in
# overlay/haskell/ and are required by dist/haskell/hydra-ext/...
# at GHC time. The bin/sync.sh call below skips Haskell entirely when
# --hosts doesn't include haskell, so the overlay would be missing for
# non-Haskell-host runs (TS, Scala, Lisp hosts) — yet downstream stack
# builds still touch hydra-ext and fail. Always overlay before sync.
PREP_STAGE="prep:overlay"
run_prep_step "$HYDRA_ROOT/heads/haskell/bin/overlay-kernel-runtime.sh"
echo ""
if $NO_PREP_SYNC; then
    echo "[Pre-sync] --no-prep: asserting dist/ is already fresh for the selected hosts × targets..."
    PREP_STAGE="prep:assert-fresh"
    run_prep_step "$HYDRA_ROOT/bin/lib/check-dist-fresh.sh" --hosts "$HOSTS" --targets "$TARGETS"
else
    echo "[Pre-sync] Ensuring dist/ is fresh for the selected hosts × targets..."
    PREP_STAGE="prep:sync"
    run_prep_step "$HYDRA_ROOT/bin/sync.sh" --hosts "$HOSTS" --targets "$TARGETS" --no-tests $HOST_MODE_FLAG
fi
echo ""
PREP_STAGE="prep:env-check"

# ============================================================
# Environment checks
# ============================================================

# Determine which tool families are needed based on selected hosts and targets.
NEED_STACK=false
NEED_JAVA=false
NEED_SCALA=false
NEED_PYTHON=false
NEED_NODE=false
NEED_CLOJURE=false
NEED_SCHEME=false
NEED_SBCL=false
NEED_EMACS=false
for lang in "${HOST_LIST[@]}" "${TARGET_LIST[@]}"; do
    case "$lang" in
        haskell)     NEED_STACK=true ;;
        java)        NEED_JAVA=true ;;
        scala)       NEED_SCALA=true ;;
        python)      NEED_PYTHON=true ;;
        typescript)  NEED_NODE=true ;;
        clojure)     NEED_CLOJURE=true ;;
        scheme)      NEED_SCHEME=true ;;
        common-lisp) NEED_SBCL=true ;;
        emacs-lisp)  NEED_EMACS=true ;;
    esac
done
# All hosts need Stack (to build the Haskell-based bootstrap-from-json generator)
for lang in "${HOST_LIST[@]}"; do
    NEED_STACK=true
done

ENV_ERRORS=()
ENV_WARNINGS=()

# --- Stack / GHC (for Haskell host or target) ---
if $NEED_STACK; then
    if ! command -v stack > /dev/null 2>&1; then
        ENV_ERRORS+=("stack is not installed. Install from https://docs.haskellstack.org/")
    else
        STACK_VER=$(stack --numeric-version 2>/dev/null || echo "0")
        STACK_MAJOR=$(echo "$STACK_VER" | cut -d. -f1)
        if [ "$STACK_MAJOR" -lt 2 ]; then
            ENV_ERRORS+=("stack version $STACK_VER is too old; version 2.x or later is required")
        fi
    fi
fi

# --- Java 11+ (for Java host or target) ---
if $NEED_JAVA; then
    # Try to locate a Java 11+ JDK and set JAVA_HOME.
    if [ -n "${JAVA_HOME:-}" ] && "$JAVA_HOME/bin/java" -version 2>&1 | grep -qE '"(1[1-9]|2[0-9])\.' ; then
        export JAVA_HOME
    elif command -v /usr/libexec/java_home > /dev/null 2>&1; then
        JAVA_HOME=$(/usr/libexec/java_home -v 11 2>/dev/null || true)
        if [ -n "${JAVA_HOME:-}" ]; then
            export JAVA_HOME
        fi
    fi

    # Validate that java is available and is 11+.
    JAVA_CMD="${JAVA_HOME:+$JAVA_HOME/bin/}java"
    if ! command -v "$JAVA_CMD" > /dev/null 2>&1; then
        ENV_ERRORS+=("java is not installed. JDK 11 or later is required.")
    else
        JAVA_VER=$("$JAVA_CMD" -version 2>&1 | head -1 | sed -E 's/.*"([0-9]+).*/\1/')
        if [ -n "$JAVA_VER" ] && [ "$JAVA_VER" -lt 11 ] 2>/dev/null; then
            ENV_ERRORS+=("Java $JAVA_VER is too old; version 11 or later is required (found: $("$JAVA_CMD" -version 2>&1 | head -1))")
        fi
    fi

    # Block Rosetta-2 x86_64 JDKs on Apple Silicon (causes ~20x slowdown and bogus
    # benchmark timings). Set HYDRA_ALLOW_ROSETTA_JDK=1 to proceed anyway.
    if [ "$(uname -s)" = "Darwin" ] && [ "$(uname -m)" = "arm64" ]; then
        if command -v "$JAVA_CMD" > /dev/null 2>&1 && file "$(command -v "$JAVA_CMD")" | grep -q x86_64; then
            ROSETTA_MSG="x86_64 JDK detected on Apple Silicon (runs under Rosetta 2, ~20x slower than a native arm64 JDK). Current: $("$JAVA_CMD" -version 2>&1 | head -1)"
            if [ "${HYDRA_ALLOW_ROSETTA_JDK:-}" = "1" ]; then
                ENV_WARNINGS+=("$ROSETTA_MSG")
            else
                ENV_ERRORS+=("$ROSETTA_MSG. Point JAVA_HOME at a native arm64 JDK, or set HYDRA_ALLOW_ROSETTA_JDK=1 to proceed anyway.")
            fi
        fi
    fi
fi

# --- Python 3.12+ (for Python host or target) ---
if $NEED_PYTHON; then
    # Check for any usable Python 3.12+.
    # Look on PATH first, then in the hydra-python venvs (matching invoke-python-host.sh).
    HYDRA_PYTHON_DIR="$HYDRA_ROOT/heads/python"
    PYTHON_CMD=""
    for candidate in pypy3 python3 python \
        "$HYDRA_PYTHON_DIR/.venv-pypy/bin/pypy3" \
        "$HYDRA_PYTHON_DIR/.venv/bin/python3"; do
        if command -v "$candidate" > /dev/null 2>&1 || [ -x "$candidate" ]; then
            PY_VER=$("$candidate" -c 'import sys; print(f"{sys.version_info.major}.{sys.version_info.minor}")' 2>/dev/null || echo "0.0")
            PY_MAJOR=$(echo "$PY_VER" | cut -d. -f1)
            PY_MINOR=$(echo "$PY_VER" | cut -d. -f2)
            if [ "$PY_MAJOR" -ge 3 ] && [ "$PY_MINOR" -ge 12 ] 2>/dev/null; then
                PYTHON_CMD="$candidate"
                break
            fi
        fi
    done

    if [ -z "$PYTHON_CMD" ]; then
        ENV_ERRORS+=("Python 3.12 or later is required but not found. Create a venv: cd heads/python && python3.12 -m venv .venv")
    fi

    # Check for pytest (needed for Python target testing).
    for t in "${TARGET_LIST[@]}"; do
        if [ "$t" = "python" ]; then
            if [ -n "$PYTHON_CMD" ] && ! "$PYTHON_CMD" -m pytest --version > /dev/null 2>&1; then
                ENV_WARNINGS+=("pytest is not installed; Python target tests will fail. Install with: pip install pytest")
            fi
            break
        fi
    done

    # Check for pypy3 (recommended for Python host).
    for h in "${HOST_LIST[@]}"; do
        if [ "$h" = "python" ]; then
            if ! command -v pypy3 > /dev/null 2>&1 && [ ! -x "$HYDRA_PYTHON_DIR/.venv-pypy/bin/pypy3" ]; then
                ENV_WARNINGS+=("pypy3 is not installed. PyPy3 is strongly recommended for Python host (CPython is very slow for term-level generation).")
            fi
            break
        fi
    done
fi

# --- Clojure CLI (for Clojure target) ---
if $NEED_CLOJURE; then
    if ! command -v clojure > /dev/null 2>&1; then
        ENV_ERRORS+=("clojure CLI is not installed. Install from https://clojure.org/guides/install")
    fi
fi

# --- Scheme (for Scheme target) ---
if $NEED_SCHEME; then
    if ! command -v guile > /dev/null 2>&1 && ! command -v chibi-scheme > /dev/null 2>&1; then
        ENV_ERRORS+=("No Scheme implementation found. Install guile or chibi-scheme.")
    fi
fi

# --- SBCL (for Common Lisp target) ---
if $NEED_SBCL; then
    if ! command -v sbcl > /dev/null 2>&1; then
        ENV_ERRORS+=("sbcl is not installed. Install from https://www.sbcl.org/")
    fi
fi

# --- Emacs (for Emacs Lisp target) ---
if $NEED_EMACS; then
    if ! command -v emacs > /dev/null 2>&1; then
        ENV_ERRORS+=("emacs is not installed. Install Emacs 28+.")
    fi
fi

# --- Node (for TypeScript target) ---
# Minimum is Node 18 (ESM stable, native fetch); Node 19 is verified to work
# end-to-end for TS-as-host on this branch (#126). Node 20+ is recommended for
# the latest LTS stability but not required.
if $NEED_NODE; then
    if ! command -v node > /dev/null 2>&1 || ! command -v npm > /dev/null 2>&1; then
        ENV_ERRORS+=("node + npm are required for TypeScript target. Install Node.js 18+.")
    else
        NODE_VER=$(node --version 2>/dev/null | sed 's/^v//' | cut -d. -f1)
        if [ -n "$NODE_VER" ] && [ "$NODE_VER" -lt 18 ] 2>/dev/null; then
            ENV_ERRORS+=("node $NODE_VER detected; Hydra-TypeScript requires Node 18+.")
        fi
    fi
fi

# Report results. Mirror to prep.log so the prep-failure trap can extract
# `firstError` from the same place as for overlay/sync failures.
if [ ${#ENV_ERRORS[@]} -gt 0 ]; then
    {
        echo "Environment check FAILED:"
        for msg in "${ENV_ERRORS[@]}"; do
            echo "  ERROR: $msg"
        done
        if [ ${#ENV_WARNINGS[@]} -gt 0 ]; then
            for msg in "${ENV_WARNINGS[@]}"; do
                echo "  WARNING: $msg"
            done
        fi
    } 2>&1 | tee -a "$PREP_LOG"
    # Trip set -e + the prep ERR trap so we leave a prep.json record on disk,
    # rather than `exit 1`-ing past the trap.
    false
fi
if [ ${#ENV_WARNINGS[@]} -gt 0 ]; then
    {
        echo "Environment check:"
        for msg in "${ENV_WARNINGS[@]}"; do
            echo "  WARNING: $msg"
        done
        echo ""
    } 2>&1 | tee -a "$PREP_LOG"
fi

# Prep complete — clear the trap so do_generate's per-cell failures are
# handled by its own status-recording logic, not rewritten as prep failures.
trap - ERR
PREP_STAGE=""

fi  # if $DO_PREP

# ============================================================
# Shared utilities
# ============================================================

baseline_dir_for_target() {
    echo "dist/$1/hydra-kernel"
}

ext_for_target() {
    case "$1" in
        haskell)     echo ".hs" ;;
        java)        echo ".java" ;;
        scala)       echo ".scala" ;;
        python)      echo ".py" ;;
        typescript)  echo ".ts" ;;
        clojure)     echo ".clj" ;;
        scheme)      echo ".scm" ;;
        common-lisp) echo ".lisp" ;;
        emacs-lisp)  echo ".el" ;;
    esac
}

format_time() {
    local secs=$1
    if [ "$secs" -lt 60 ]; then
        echo "${secs}s"
    else
        local mins=$((secs / 60))
        local rem=$((secs % 60))
        echo "${mins}m ${rem}s"
    fi
}

# Convert a time string like "3.6s", "1m 36.1s", "1m 36.1", or "100ms" to total seconds (decimal)
parse_time_to_secs() {
    local raw=$1
    # Handle millisecond format (e.g. "0ms", "100ms")
    if [[ "$raw" =~ ^([0-9]+)ms$ ]]; then
        python3 -c "print(${BASH_REMATCH[1]} / 1000.0)"
        return
    fi
    # Strip trailing 's' if present
    raw="${raw%s}"
    if [[ "$raw" =~ ^([0-9]+)m\ (.+)$ ]]; then
        # "Xm Y.Z" format
        local mins="${BASH_REMATCH[1]}"
        local secs="${BASH_REMATCH[2]}"
        python3 -c "print(${mins} * 60 + ${secs})"
    elif [[ "$raw" =~ ^[0-9]+\.?[0-9]*$ ]]; then
        # Plain seconds (e.g. "3.6")
        echo "$raw"
    else
        # Unrecognized format - return empty to avoid invalid JSON
        echo ""
    fi
}

capitalize() {
    local first="${1:0:1}"
    local rest="${1:1}"
    printf '%s%s' "$(echo "$first" | tr '[:lower:]' '[:upper:]')" "$rest"
}

# create_run_dir is defined earlier (the prep block needs it). See the
# "Run-directory + JSON utilities" section above.

# Remove any output base directory left over from a prior run. OUTPUT_BASE holds
# disposable generated code (nothing in this script or its callers reads a prior
# run's output back), so there's no reason to keep it around — a previous version
# of this function renamed it to <dir>.1, .2, etc. "to preserve" it, but nothing
# ever read those either, so they just accumulated (multiple GB per kill/retry
# cycle) until disk ran out. Clean up before each run instead.
preserve_existing_output() {
    if [ -d "$OUTPUT_BASE" ]; then
        rm -rf "$OUTPUT_BASE"
    fi
}

# Find the latest (or specified) run directory
find_run_dir() {
    if [ -n "$RUN_SPEC" ]; then
        if [ -d "$RUNS_DIR/$RUN_SPEC" ]; then
            echo "$RUNS_DIR/$RUN_SPEC"; return
        fi
        if [ -d "$RUNS_DIR/run_$RUN_SPEC" ]; then
            echo "$RUNS_DIR/run_$RUN_SPEC"; return
        fi
        local match
        match=$(ls -1d "$RUNS_DIR"/run_* 2>/dev/null | grep "$RUN_SPEC" | tail -1)
        if [ -n "$match" ]; then
            echo "$match"; return
        fi
        echo "Error: No run directory found matching '$RUN_SPEC'" >&2
        return 1
    fi
    local latest
    latest=$(ls -1d "$RUNS_DIR"/run_* 2>/dev/null | sort | tail -1)
    if [ -z "$latest" ]; then
        echo "Error: No run directories found in $RUNS_DIR" >&2
        return 1
    fi
    echo "$latest"
}

# json_escape is defined earlier (the prep block needs it).

# Compare generated output against baseline. The human-readable report goes to
# stderr (so it reaches the console/log via the caller's `tee`); only the JSON
# summary is written to stdout, for clean command-substitution capture.
#
# $3 (diff_file), if given, receives a unified diff (`diff -u <baseline>
# <generated>`) for every differing file, appended one after another so the
# run directory keeps a durable, line-level record of what changed (#671).
compare_output() {
    local host=$1
    local target=$2
    local diff_file=$3
    local demo_dir="$OUTPUT_BASE/${host}-to-${target}"
    local ext
    ext=$(ext_for_target "$target")
    local baseline_proj
    baseline_proj=$(baseline_dir_for_target "$target")
    local baseline_dir="$HYDRA_ROOT/$baseline_proj"

    local total=0 identical=0 different=0 missing_in_baseline=0
    local diff_files=()

    if [ -n "$diff_file" ]; then
        : > "$diff_file"
    fi

    while IFS= read -r f; do
        local rel="${f#$demo_dir/}"
        local lang_dir
        case "$target" in
            haskell)     lang_dir="haskell" ;;
            java)        lang_dir="java" ;;
            scala)       lang_dir="scala" ;;
            python)      lang_dir="python" ;;
            typescript)  lang_dir="typescript" ;;
            clojure)     lang_dir="clojure" ;;
            scheme)      lang_dir="scheme" ;;
            common-lisp) lang_dir="common-lisp" ;;
            emacs-lisp)  lang_dir="emacs-lisp" ;;
        esac
        local src_root
        case "$rel" in
            src/main/${lang_dir}/*) src_root="src/main" ;;
            src/test/${lang_dir}/*) src_root="src/test" ;;
            *) src_root="" ;;
        esac
        local mod_path="${rel#${src_root}/${lang_dir}/}"
        local ref="$baseline_dir/${src_root}/${lang_dir}/$mod_path"

        if [ -f "$ref" ]; then
            total=$((total + 1))
            if diff -q "$f" "$ref" > /dev/null 2>&1; then
                identical=$((identical + 1))
            else
                different=$((different + 1))
                diff_files+=("$mod_path")
                if [ -n "$diff_file" ]; then
                    {
                        echo "=== $mod_path ==="
                        diff -u "$ref" "$f" || true
                        echo ""
                    } >> "$diff_file"
                fi
            fi
        else
            missing_in_baseline=$((missing_in_baseline + 1))
        fi
    done < <(find "$demo_dir" -name "*${ext}" 2>/dev/null | sort)

    echo "  Comparison against baseline ($baseline_proj):" >&2
    echo "    Matched to baseline:  $total" >&2
    echo "    Identical:            $identical" >&2
    if [ "$different" -gt 0 ]; then
        echo "    Different:            $different" >&2
        for df in "${diff_files[@]}"; do
            echo "      DIFF: $df" >&2
        done
    fi
    if [ "$missing_in_baseline" -gt 0 ]; then
        echo "    No baseline found:    $missing_in_baseline" >&2
    fi

    # Return JSON fragment
    local diff_json="[]"
    if [ "${#diff_files[@]}" -gt 0 ]; then
        diff_json=$(python3 -c "import json,sys; print(json.dumps(sys.argv[1:]))" "${diff_files[@]}")
    fi
    echo "{\"total\":${total},\"identical\":${identical},\"different\":${different},\"diffFiles\":${diff_json}}"
}

# Parse timing and file counts from a bootstrap log file → JSON
parse_bootstrap_log() {
    local logfile=$1

    # The bootstrap log can contain multiple "Done: N main + M test files"
    # lines: setup-{java,python}-target.sh now invokes the per-package
    # assembler for missing coder packages, and each invocation prints its
    # own "Done:" line. The host's actual bootstrap output is the LAST one.
    # Take only that to avoid concatenating fileCounts across runs.
    local done_line
    done_line=$(grep "Done:" "$logfile" 2>/dev/null | tail -1 || true)
    local main_files test_files
    main_files=$(echo "$done_line" | sed -n 's/.*Done: *\([0-9]*\) main.*/\1/p')
    test_files=$(echo "$done_line" | sed -n 's/.*+ *\([0-9]*\) test.*/\1/p')
    main_files="${main_files:-0}"
    test_files="${test_files:-0}"

    # Main gen time: "Generated N files." followed by "Time: Xs" on next line.
    # tail -1 mirrors the done_line fix: take the last (host's own) timing.
    local main_time_raw
    main_time_raw=$(grep -A1 "Generated.*files" "$logfile" | grep -v "test" | grep -v "generation" | grep "Time:" | tail -1 | sed 's/.*Time: *//')
    local main_time_secs=""
    if [ -n "$main_time_raw" ]; then
        main_time_secs=$(parse_time_to_secs "$main_time_raw")
    fi

    # Test gen time: "Generated N test files." followed by "Time: Xs" on next line
    local test_time_raw
    test_time_raw=$(grep -A1 "Generated.*test files" "$logfile" | grep "Time:" | tail -1 | sed 's/.*Time: *//')
    local test_time_secs=""
    if [ -n "$test_time_raw" ]; then
        test_time_secs=$(parse_time_to_secs "$test_time_raw")
    fi

    local main_json="{\"fileCount\":${main_files}"
    if [ -n "$main_time_secs" ] && [ "$main_time_secs" != "" ]; then
        main_json="${main_json},\"timeSeconds\":${main_time_secs}"
    fi
    main_json="${main_json}}"

    local test_json="{\"fileCount\":${test_files}"
    if [ -n "$test_time_secs" ] && [ "$test_time_secs" != "" ]; then
        test_json="${test_json},\"timeSeconds\":${test_time_secs}"
    fi
    test_json="${test_json}}"

    echo "{\"main\":${main_json},\"test\":${test_json}}"
}

# Write metadata.json to a run directory
write_metadata() {
    local run_dir=$1
    local overall_start=$2
    local overall_secs=$3

    local branch commit commit_msg start_time
    branch=$(cd "$HYDRA_ROOT" && git rev-parse --abbrev-ref HEAD 2>/dev/null || echo "unknown")
    commit=$(cd "$HYDRA_ROOT" && git rev-parse --short HEAD 2>/dev/null || echo "unknown")
    commit_msg=$(cd "$HYDRA_ROOT" && git log -1 --format=%s 2>/dev/null || echo "")
    start_time=$(python3 -c "from datetime import datetime,timezone; print(datetime.fromtimestamp($overall_start, timezone.utc).isoformat())")

    # `status: "ok"` lets sweep tooling tell a successful run from a prep-failed
    # one (which carries `status: "fail"` + `failedStage`). See #481.
    cat > "$run_dir/metadata.json" <<ENDJSON
{
  "status": "ok",
  "startTime": "${start_time}",
  "totalTimeSeconds": ${overall_secs},
  "branch": $(json_escape "$branch"),
  "commit": $(json_escape "$commit"),
  "commitMessage": $(json_escape "$commit_msg"),
  "hosts": $(python3 -c "import json; print(json.dumps('${HOSTS}'.split(',')))" ),
  "targets": $(python3 -c "import json; print(json.dumps('${TARGETS}'.split(',')))" ),
  "outputBase": $(json_escape "$OUTPUT_BASE")
}
ENDJSON
}

# Invoke the target language's test runner inside <demo_dir>, with
# HYDRA_BENCHMARK_OUTPUT pointing at <bench_file>. Returns the test runner's
# exit code; the caller is responsible for set +e / set -e around the call
# if it needs to inspect a non-zero exit without aborting under `set -e`.
#
# A single source of truth for the per-target test invocation. Two callers:
# run_tests_for_path (first run per path) and the --repeat loop in
# do_generate (additional runs).
_invoke_target_tests() {
    local target=$1
    local demo_dir=$2
    local bench_file=$3

    cd "$demo_dir"
    case "$target" in
        haskell)
            HYDRA_BENCHMARK_OUTPUT="$bench_file" stack test 2>&1
            ;;
        java)
            HYDRA_BENCHMARK_OUTPUT="$bench_file" ./gradlew test 2>&1
            ;;
        python)
            HYDRA_BENCHMARK_OUTPUT="$bench_file" HYDRA_JSON_DIR="$HYDRA_ROOT/dist/json/hydra-kernel/src/main/json" pytest src/test/ 2>&1
            ;;
        clojure)
            HYDRA_BENCHMARK_OUTPUT="$bench_file" clojure -M -m run-tests 2>&1
            ;;
        scheme)
            if command -v guile > /dev/null 2>&1; then
                HYDRA_BENCHMARK_OUTPUT="$bench_file" guile -L src/main/scheme -L src/test/scheme -L src/main/scheme -s run-tests.scm 2>&1
            else
                HYDRA_BENCHMARK_OUTPUT="$bench_file" chibi-scheme -I src/main/scheme -I src/test/scheme -I src/main/scheme run-tests.scm 2>&1
            fi
            ;;
        common-lisp)
            HYDRA_BENCHMARK_OUTPUT="$bench_file" HYDRA_LISP_DIST_BASE="$demo_dir" \
                sbcl --noinform --non-interactive --no-userinit --load src/test/common-lisp/run-tests.lisp 2>&1
            ;;
        emacs-lisp)
            HYDRA_BENCHMARK_OUTPUT="$bench_file" HYDRA_LISP_DIST_BASE="$demo_dir" \
                emacs --batch --load run-tests.el 2>&1
            ;;
    esac
}

# Run tests for a single path, writing benchmark JSON to run_dir
run_tests_for_path() {
    local path_key=$1
    local run_dir=$2
    local repeat=$3

    local target="${path_key##*-to-}"
    local demo_dir="$OUTPUT_BASE/${path_key}"

    for ((i=1; i<=repeat; i++)); do
        local bench_file
        if [ "$repeat" -eq 1 ]; then
            bench_file="$run_dir/${path_key}.benchmark.json"
        else
            bench_file="$run_dir/${path_key}_${i}.benchmark.json"
        fi

        if [ "$repeat" -gt 1 ]; then
            echo "    Test run $i/$repeat..."
        fi

        local test_exit=0
        set +e
        _invoke_target_tests "$target" "$demo_dir" "$bench_file"
        test_exit=$?
        set -e

        if [ "$test_exit" -ne 0 ]; then
            echo "    Tests FAILED (exit $test_exit)"
            return $test_exit
        fi
    done
    return 0
}

# ============================================================
# Generate subcommand (generate + build, no tests)
# ============================================================

do_generate() {
    local run_tests=$1  # "true" or "false"
    local TOTAL_PATHS=$(( ${#HOST_LIST[@]} * ${#TARGET_LIST[@]} ))
    # Reuse the run directory already created at script top by the prep block
    # (see #481). PREP_START is set there; reuse it so totalTimeSeconds covers
    # prep + generate, matching pre-#481 semantics.
    local OVERALL_START=$PREP_START

    preserve_existing_output

    local mode_label="Generate"
    if [ "$run_tests" = "true" ]; then
        mode_label="Generate + Test"
    fi

    echo "=========================================================================="
    echo "  Hydra Bootstrapping — ${mode_label} — $(date '+%Y-%m-%d %H:%M:%S')"
    echo "=========================================================================="
    echo ""
    echo "  Host languages:   ${HOST_LIST[*]}"
    echo "  Target languages: ${TARGET_LIST[*]}"
    echo "  Total paths:      $TOTAL_PATHS"
    echo "  Extra flags:     ${EXTRA_FLAGS:- (none)}"
    echo "  Output base:      $OUTPUT_BASE"
    echo "  Run directory:    $RUN_DIR"
    if [ "$run_tests" = "true" ] && [ "$REPEAT" -gt 1 ]; then
        echo "  Test repeats:     $REPEAT"
    fi
    echo ""
    echo "=========================================================================="
    echo ""

    local PATH_NUM=0
    local ANY_FAIL=0

    for host in "${HOST_LIST[@]}"; do
        for target in "${TARGET_LIST[@]}"; do
            PATH_NUM=$((PATH_NUM + 1))
            local path_key="${host}-to-${target}"

            echo "----------------------------------------------------------------------"
            echo "  Path ${PATH_NUM}/${TOTAL_PATHS}: ${path_key}"
            echo "----------------------------------------------------------------------"
            echo ""

            local path_start
            path_start=$(date +%s)

            local exit_code=0
            local demo_dir="$OUTPUT_BASE/${path_key}"
            local logfile="$RUN_DIR/${path_key}.log"

            # Set up target directory (clean + copy static files)
            set +e
            "$SCRIPT_DIR/setup-${target}-target.sh" "$demo_dir" 2>&1 | tee "$logfile"
            exit_code=${PIPESTATUS[0]}

            # Generate code
            if [ $exit_code -eq 0 ]; then
                "$SCRIPT_DIR/invoke-${host}-host.sh" --target "$target" --output "$OUTPUT_BASE" --include-tests --kernel-only $EXTRA_FLAGS 2>&1 | tee -a "$logfile"
                exit_code=${PIPESTATUS[0]}
            fi

            # Build and test
            if [ $exit_code -eq 0 ] && [ "$run_tests" = "true" ]; then
                local bench_file="$RUN_DIR/${path_key}.benchmark.json"
                HYDRA_BENCHMARK_OUTPUT="$bench_file" "$SCRIPT_DIR/test-${target}-target.sh" "$demo_dir" 2>&1 | tee -a "$logfile"
                exit_code=${PIPESTATUS[0]}
            fi
            set -e

            local path_end
            path_end=$(date +%s)
            local path_secs=$((path_end - path_start))

            echo ""
            if [ "$exit_code" -ne 0 ]; then
                echo "  Status: FAILED (exit code $exit_code)"
                ANY_FAIL=1

                cat > "$RUN_DIR/${path_key}.json" <<ENDJSON
{"status":"fail","pathTimeSeconds":${path_secs}}
ENDJSON
            else
                echo "  Status: completed"

                local gen_json
                gen_json=$(parse_bootstrap_log "$logfile")

                # compare_output writes its human-readable report to stderr (tee'd
                # into the log below) and per-file unified diffs to $diff_path; only
                # the JSON summary comes back on stdout, for clean capture (#671).
                local diff_path="$RUN_DIR/${path_key}.diff"
                local comp_json
                comp_json=$(compare_output "$host" "$target" "$diff_path" 2> >(tee -a "$logfile" >&2))

                local status="pass"
                local diff_count
                diff_count=$(echo "$comp_json" | python3 -c "import json,sys; print(json.load(sys.stdin).get('different',0))" 2>/dev/null || echo "0")
                if [ "$diff_count" -gt 0 ]; then
                    status="diff"
                    comp_json=$(echo "$comp_json" | python3 -c "
import json, sys
obj = json.load(sys.stdin)
obj['diffFile'] = sys.argv[1]
print(json.dumps(obj))
" "${path_key}.diff")
                else
                    rm -f "$diff_path"
                fi

                # Extract test run time from the log
                local test_run_time
                test_run_time=$(grep "Test time:" "$logfile" 2>/dev/null | tail -1 | sed 's/.*Test time: *//' | sed 's/s$//')

                # Build per-path JSON
                local test_results_json=""
                if [ -n "$test_run_time" ] && [ "$test_run_time" != "" ]; then
                    test_results_json=",\"testRunTimeSeconds\":${test_run_time}"
                fi

                cat > "$RUN_DIR/${path_key}.json" <<ENDJSON
{
  "status": "${status}",
  "generation": ${gen_json},
  "comparison": ${comp_json},
  "pathTimeSeconds": ${path_secs}${test_results_json}
}
ENDJSON

                # For repeat > 1, run additional test iterations
                if [ "$run_tests" = "true" ] && [ "$REPEAT" -gt 1 ]; then
                    # First run already happened via setup script (wrote .benchmark.json)
                    # Rename it to _1.benchmark.json and run remaining repeats
                    local bench_file="$RUN_DIR/${path_key}.benchmark.json"
                    if [ -f "$bench_file" ]; then
                        mv "$bench_file" "$RUN_DIR/${path_key}_1.benchmark.json"
                    fi
                    for ((ri=2; ri<=REPEAT; ri++)); do
                        echo "    Additional test run $ri/$REPEAT..."
                        local extra_bench="$RUN_DIR/${path_key}_${ri}.benchmark.json"
                        local test_exit=0
                        set +e
                        _invoke_target_tests "$target" "$demo_dir" "$extra_bench"
                        test_exit=$?
                        set -e
                        if [ "$test_exit" -ne 0 ]; then
                            echo "    Tests FAILED on repeat $ri"
                            break
                        fi
                    done
                fi
            fi

            echo "  Path time: $(format_time $path_secs)"
            echo ""
        done
    done

    local OVERALL_END=$(date +%s)
    local OVERALL_SECS=$((OVERALL_END - OVERALL_START))

    write_metadata "$RUN_DIR" "$OVERALL_START" "$OVERALL_SECS"

    # Display summary matrix
    display_matrix "$RUN_DIR"

    echo "  Total time:      $(format_time $OVERALL_SECS)"
    echo "  Run directory:   $RUN_DIR"
    echo "  Dashboard:       bin/run-bootstrapping-demo.sh dashboard"
    echo ""

    if [ "$ANY_FAIL" -ne 0 ]; then
        return 1
    fi
}

# ============================================================
# Test subcommand (re-run tests on existing generated code)
# ============================================================

do_test() {
    local RUN_DIR
    RUN_DIR=$(find_run_dir) || exit 1

    local meta_file="$RUN_DIR/metadata.json"
    if [ ! -f "$meta_file" ]; then
        echo "Error: No metadata.json found in $RUN_DIR" >&2
        exit 1
    fi

    local output_base
    output_base=$(python3 -c "import json; print(json.load(open('$meta_file')).get('outputBase', '/tmp/hydra-bootstrapping-demo'))")

    # Determine paths to test
    local paths_to_test=()
    if [ -n "$PATH_FILTER" ]; then
        IFS=',' read -ra paths_to_test <<< "$PATH_FILTER"
    else
        for f in "$RUN_DIR"/*.json; do
            local base
            base=$(basename "$f" .json)
            if [ "$base" = "metadata" ]; then continue; fi
            if [[ "$base" == *.benchmark ]]; then continue; fi
            paths_to_test+=("$base")
        done
    fi

    echo "=========================================================================="
    echo "  Hydra Bootstrapping — Test Phase — $(date '+%Y-%m-%d %H:%M:%S')"
    echo "=========================================================================="
    echo ""
    echo "  Run directory:  $RUN_DIR"
    echo "  Output base:    $output_base"
    echo "  Paths:          ${paths_to_test[*]}"
    echo "  Repeat:         $REPEAT"
    echo ""
    echo "=========================================================================="
    echo ""

    OUTPUT_BASE="$output_base"

    for path_key in "${paths_to_test[@]}"; do
        local path_json="$RUN_DIR/${path_key}.json"
        if [ -f "$path_json" ]; then
            local status
            status=$(python3 -c "import json; print(json.load(open('$path_json')).get('status','?'))")
            if [ "$status" = "fail" ]; then
                echo "  Skipping $path_key (generation failed)"
                echo ""
                continue
            fi
        fi

        local target="${path_key##*-to-}"
        local demo_dir="$output_base/${path_key}"

        if [ ! -d "$demo_dir" ]; then
            echo "  Skipping $path_key (directory not found: $demo_dir)"
            echo ""
            continue
        fi

        echo "  Testing $path_key ($REPEAT repeat(s))..."
        run_tests_for_path "$path_key" "$RUN_DIR" "$REPEAT" || true
        echo ""
    done

    display_matrix "$RUN_DIR"

    echo "  Run directory: $RUN_DIR"
    echo "  Dashboard:     bin/run-bootstrapping-demo.sh dashboard"
    echo ""
}

# ============================================================
# Display matrix from run directory
# ============================================================

display_matrix() {
    local run_dir=$1
    # Delegate to the standalone dashboard renderer, which is also used by
    # bin/run-bootstrapping-demo.sh dashboard. It accepts a parent runs dir
    # plus a specific run name.
    python3 "$HYDRA_ROOT/bin/bootstrapping-dashboard.py" \
        --dir "$(dirname "$run_dir")" \
        --run "$(basename "$run_dir")"
}

# ============================================================
# Main dispatch
# ============================================================

case "$SUBCOMMAND" in
    generate)
        do_generate "false"
        ;;
    test)
        do_test
        ;;
    all)
        do_generate "true"
        ;;
    display)
        RUN_DIR=$(find_run_dir) || exit 1
        echo "Displaying results from: $RUN_DIR"
        display_matrix "$RUN_DIR"
        ;;
esac
