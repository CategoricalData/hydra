#!/usr/bin/env bash
# Top-level synchronization script for Hydra.
#
# Computes the (package, target) sync matrix needed to bootstrap from a
# given set of hosts into a given set of targets, then regenerates each
# entry. A sync run with flags `--hosts X --targets Y` produces the
# dist/ state that `run-bootstrapping-demo.sh --hosts X --targets Y`
# consumes; the flag names match so the two commands compose. Note
# that the flag semantics are inverted between the two scripts:
# sync.sh's --hosts names languages whose host capability is to be
# *built* (Phase 4 emits each target's coder into host's language),
# while bootstrap's --hosts names existing hosts to *use* as
# generators. Likewise, sync.sh's --targets names languages to emit
# into (an output), while bootstrap's --targets names targets to
# generate into during the demo (an input expectation about dist/).
#
# Usage:
#   bin/sync.sh                                  # all × all (every language)
#   bin/sync.sh --hosts H1,H2 --targets T1,T2    # Cartesian subset
#   bin/sync.sh --hosts H1,H2                    # targets mirror hosts
#   bin/sync.sh --targets T1,T2                  # hosts mirror targets
#   bin/sync.sh --no-tests                       # skip target-lang tests
#   bin/sync.sh --local-host                     # build the Haskell host from
#                                                # local source (default consumes
#                                                # published hydra-kernel/haskell
#                                                # from Hackage; #370)
#   bin/sync.sh --help
#
# For the default java/python matrix (Haskell is opt-in),
# use bin/sync-default.sh, which is a thin wrapper around this script.
#
# Languages for --hosts / --targets:
#   haskell, java, python, scala, go, typescript, clojure, scheme,
#   common-lisp, emacs-lisp.
#   Aliases: 'all' expands to all ten; 'lisp' expands to the four Lisp
#   dialects (clojure,common-lisp,emacs-lisp,scheme). Aliases can mix
#   with explicit names, e.g. 'java,lisp'.
#
# Go is a "head bud" today: it generates as a target (kernel only) but
# cannot yet host generation of any coder package in Go (Phase 4 host=go
# rows are skipped). See issue #289.
#
# Sync matrix (derived from hosts + targets):
#
#   Every language L in (hosts ∪ targets) gets:
#     (hydra-kernel, L)                -- kernel for that language
#
#   Every language L in (hosts ∪ targets) gets:
#     (hydra-L, haskell)               -- coder for L, in Haskell
#                                         (because the Haskell head drives
#                                         every downstream generation)
#
#   Every (host, target) pair with host ≠ haskell gets:
#     (hydra-target, host)             -- target's coder, in host's language
#                                         (so the host can emit target code)
#
# Packages NOT in the matrix: hydra-rocq, hydra-wasm, hydra-ext, hydra-pg,
# hydra-rdf. These are extensions, not bootstrapping dependencies.
# Generate them on demand via bin/sync-packages.sh:
#
#   bin/sync-packages.sh hydra-pg                       # pg into every target
#   bin/sync-packages.sh hydra-pg --targets haskell     # pg into haskell only

set -euo pipefail

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
HYDRA_ROOT="$( cd "$SCRIPT_DIR/.." && pwd )"
HYDRA_HASKELL_DIR="$HYDRA_ROOT/heads/haskell"

# NOTE (#730/#773): the build-slot re-exec that formerly lived here has moved
# *below* argument parsing (see "#730 build-slot guard" after LANG_UNION is known).
# It must run after we can tell whether this is a Haskell-free fast-path sync
# (#773) — such a sync spawns no shared-~/.stack GHC build, so it must NOT hold the
# fleet build-slot and block Haskell syncs behind it. Parsing args first is cheap
# (pure shell) and nothing between here and there touches ~/.stack.
#
# Capture the ORIGINAL argv HERE, before the parse loop below consumes it with
# `shift`. The relocated re-exec must forward these — not the post-parse "$@"
# (which is empty), or the re-exec'd sync.sh would see no args and default to
# all×all instead of the requested scope.
SYNC_ORIG_ARGS=("$@")

source "$HYDRA_ROOT/bin/lib/common.sh"
# The hydra.json config readers (generator_config, language_config) used by assemble_generator_coder_copies below.
# Function definitions only; they read $HYDRA_ROOT_DIR at call time.
source "$HYDRA_ROOT/bin/lib/assemble-common.sh"

# #824: per-phase wall-clock timing, so a CI run's log gives the breakdown of where
# bin/sync.sh spends its time. Wraps (for this process only) common.sh's banner1: each
# banner first reports how long the previous section took, then the usual banner. The
# final banner1_done therefore reports the last phase and the total. timed_echo does
# the same for the per-package "--- X ---" sub-steps. Grep the log for "[timing]".
_SYNC_T0=$SECONDS
_SYNC_TLAST=$SECONDS
_SYNC_TLABEL=""
_sync_timing_flush() {
    if [ -n "$_SYNC_TLABEL" ]; then
        echo "[timing] END   $_SYNC_TLABEL: $((SECONDS - _SYNC_TLAST))s (total $((SECONDS - _SYNC_T0))s)"
    fi
    _SYNC_TLAST=$SECONDS
}
eval "_common_banner1() $(declare -f banner1 | tail -n +2)"
banner1() {
    _sync_timing_flush
    _SYNC_TLABEL="$1"
    _common_banner1 "$1"
    echo "[timing] START $1 (total $((SECONDS - _SYNC_T0))s)"
}
timed_echo() {
    _sync_timing_flush
    _SYNC_TLABEL="$1"
    echo "$1"
    echo "[timing] START $1 (total $((SECONDS - _SYNC_T0))s)"
}

raise_open_file_limit 4096

ALL_LANGS="haskell java python scala go typescript clojure scheme common-lisp emacs-lisp"

NO_TESTS=false
HOSTS_ARG=""
TARGETS_ARG=""
# #370: Haskell host mode. published (default) → the head links published
# hydra-kernel/hydra-haskell from Hackage; local → build the whole host from
# source. Phase 0 + Phase 1 must agree on this, else the head double-builds.
HOST_MODE=published

# Per-host mode for the Python native heal/re-export. The global HOST_MODE
# (set by --local-host/--published-host) is the default, but a per-host
# hostOverrides entry in hydra.json can route just one host local while the
# rest stay published — e.g. hostOverrides:{"python":"local"} when the published
# hydra-python wheel is incompatible with the current kernel (#370/#472). The
# is-published check encodes exactly that decision: it exits non-zero when the
# host resolves to local. An explicit --local-host still forces all hosts local.
python_host_mode() {
    if [ "$HOST_MODE" = "local" ]; then
        echo local
    elif ! python3 "$HYDRA_ROOT/bin/lib/hydra-packages.py" is-published hydra-python >/dev/null 2>&1; then
        echo local
    else
        echo published
    fi
}

# Per-host mode for the Haskell host build (the head links published hydra-kernel
# + hydra-haskell from Hackage in "published" mode, or compiles them from local
# source in "local" mode). Same per-host override mechanism as python_host_mode:
# hostOverrides:{"haskell":"local"} routes just the Haskell host local — needed
# when a backward-incompatible kernel change (e.g. #446's InferenceContext-drop)
# means no published kernel can compile the current DSL sources, but the rest of
# the build can still consume published artifacts. is-published hydra-haskell
# (and hydra-kernel) exits non-zero when the host resolves to local.
haskell_host_mode() {
    if [ "$HOST_MODE" = "local" ]; then
        echo local
    elif ! python3 "$HYDRA_ROOT/bin/lib/hydra-packages.py" is-published hydra-haskell >/dev/null 2>&1; then
        echo local
    else
        echo published
    fi
}

# Per-host mode for the Java coder DSL→JSON build (the coder compiles + runs
# against the published net.fortytwo.hydra:hydra-java in "published" mode, or
# against the locally-generated dist/java kernel via the :compileHeadsExtrasJava
# rollup in "local" mode). Same per-host override mechanism as python_host_mode:
# hostOverrides:{"java":"local"} routes just the Java host local — needed when a
# backward-incompatible kernel change (e.g. the #494 FileExtension move) means the
# published hydra-java cannot compile the current Java coder DSL sources. An
# explicit --local-host still forces all hosts local. is-published hydra-java
# exits non-zero when the host resolves to local.
java_host_mode() {
    if [ "$HOST_MODE" = "local" ]; then
        echo local
    elif ! python3 "$HYDRA_ROOT/bin/lib/hydra-packages.py" is-published hydra-java >/dev/null 2>&1; then
        echo local
    else
        echo published
    fi
}

while [ $# -gt 0 ]; do
    case "$1" in
        --no-tests)
            NO_TESTS=true
            ;;
        --published-host)
            HOST_MODE=published
            ;;
        --local-host)
            HOST_MODE=local
            ;;
        --hosts)
            HOSTS_ARG="$2"
            shift
            ;;
        --hosts=*)
            HOSTS_ARG="${1#--hosts=}"
            ;;
        --targets)
            TARGETS_ARG="$2"
            shift
            ;;
        --targets=*)
            TARGETS_ARG="${1#--targets=}"
            ;;
        --help|-h)
            sed -n '2,/^$/p' "$0" | sed 's/^# \{0,1\}//'
            exit 0
            ;;
        *)
            die "Unknown argument: $1 (try --help)"
            ;;
    esac
    shift
done

# Expand the comma-separated lang list, with two aliases:
#   'all'  -> every supported language
#   'lisp' -> all four Lisp dialects (clojure,common-lisp,emacs-lisp,scheme)
# Aliases can mix with explicit names: 'java,lisp' expands to
# 'java clojure common-lisp emacs-lisp scheme'. Duplicates are tolerated;
# the caller dedups via 'sort -u' as needed.
expand_langs() {
    local input="$1"
    if [ -z "$input" ]; then
        echo "$ALL_LANGS"
        return
    fi
    local out=""
    local item
    for item in $(echo "$input" | tr ',' ' '); do
        case "$item" in
            all)  out="$out $ALL_LANGS" ;;
            lisp) out="$out clojure common-lisp emacs-lisp scheme" ;;
            *)    out="$out $item" ;;
        esac
    done
    echo "$out" | xargs
}

# Default: if neither --hosts nor --targets given, both = all (symmetric).
# If only --hosts given, --targets mirrors it.
# If only --targets given, --hosts mirrors it.
if [ -z "$HOSTS_ARG" ] && [ -z "$TARGETS_ARG" ]; then
    HOSTS_ARG="all"
    TARGETS_ARG="all"
elif [ -z "$TARGETS_ARG" ]; then
    TARGETS_ARG="$HOSTS_ARG"
elif [ -z "$HOSTS_ARG" ]; then
    HOSTS_ARG="$TARGETS_ARG"
fi

HOSTS=$(expand_langs "$HOSTS_ARG")
TARGETS=$(expand_langs "$TARGETS_ARG")

validate_lang() {
    local l="$1"
    for valid in $ALL_LANGS; do
        if [ "$l" = "$valid" ]; then return 0; fi
    done
    return 1
}

for l in $HOSTS $TARGETS; do
    if ! validate_lang "$l"; then
        die "Unknown language '$l'. Valid: $ALL_LANGS, all"
    fi
done

# (hosts ∪ targets) preserving the order in which languages first appear.
# We deliberately don't `sort -u` here — Java and Python are higher-value
# than Lisp, so when --targets all expands, we want them assembled (and
# tested) before the Lisp dialects so failures surface earlier.
LANG_UNION=$(printf '%s\n' $HOSTS $TARGETS | awk '!seen[$0]++' | xargs)

# ────────────────────────────────────────────────────────────────────
# #773: Haskell-free fast path.
# ────────────────────────────────────────────────────────────────────
# The default generation host went Java (#703/#559) so that generating code
# needs no local Haskell compile — but the sync *pipeline* still used the
# Haskell toolchain as its orchestration backbone (Phase 0's unconditional
# 930-module `stack build`, Phase 1/1.5/2, the Phase 5 dist/haskell re-assemble).
# For a sync whose hosts ∪ targets contains no Haskell work at all, that whole
# backbone is dead weight: on a cold `.stack-work` a single java→python cell
# cost 171 min, almost entirely GHC. Phases 3/4/5 already drive non-Haskell
# hosts through heads/<host>/bin/assemble-distribution.sh → the Java/Python/
# Scala/TypeScript transform-json-to-target.sh drivers (published host + Maven
# coders, zero GHC — the same primitive the #703 cold-seeder trusts).
#
# Take the fast path when ALL of:
#   - haskell is in neither --hosts nor --targets (nothing compiles the Haskell
#     kernel/coders this run) — this now covers the 4 Lisp dialects too, since
#     #787 removed Phase 3's Lisp-specific GENERATOR_HOST=haskell override, AND
#   - go is in neither (heads/go/bin/assemble-distribution.sh generates through the Haskell host,
#     so a go sync builds GHC however it starts), AND
#   - dist/json is present (the transform source of truth; it is git-tracked, so
#     this holds on any checkout — guarded defensively regardless), AND
#   - dist/json is current with packages/** (check-sources-fresh.py, below).
#     hydra-build no longer needs to be fresh (#672): it was the one package whose regeneration
#     needed the Haskell seed (bootstrap-from-json, the 930-module library), so the fast path used to
#     require every dist/<L>/hydra-build to be fresh (#797). Its non-Haskell targets now seed through
#     the published Java target-driver (generators.bootstrapSeedHost), so the fast path regenerates
#     it like any other package.
#   - if the Java host is local (--local-host, or hostOverrides["java"] = "local"), dist/java already holds
#     the kernel and coder trees that host's build compiles (see the check below). The other local hosts read
#     trees that Phase 3 regenerates before Phase 4 runs them, and --local-host builds no Haskell host when
#     haskell is out of scope (#672).
#
# When taken, we skip Phase 0 (the stack build + cold Haskell seed + overlay),
# Phase 1 (sync-haskell.sh), Phase 1.5's heal + update-json-main (its outputs
# feed only the skipped Phase-2 dist/haskell build; Phase 5's native drivers are
# the authoritative JSON regen anyway), Phase 2 (dist/haskell coders), and the
# Phase 5 dist/haskell consistency re-assemble. The CI `git diff dist/haskell`
# consistency of hydra-<lang> coders simply "lags to the next sync" that includes
# haskell — a trade-off the existing Phase 5 comment already contemplates — and
# nothing in this run reads dist/haskell, so it is sound.
HASKELL_FREE_FAST_PATH=false
# #672 (F1): the fast path skips Phase 1 (module sources -> dist/json), so it is only sound when
# dist/json is current with packages/** (.hydra, Haskell DSL sources, package.json). Without this
# check, a source edit followed by a non-Haskell sync silently left dist/json stale.
# check-sources-fresh.py compares against the stamp recorded after Phase 1 below or, on a cold tree,
# against the merge-base with origin/main. When it is stale, the Java driver regenerates the changed packages'
# dist/json if it can (#672 Step B: bin/lib/java-phase1.sh, which says why when it cannot).
# This runs on every path (#672 C1): when it leaves dist/json current, the full path's Phase 1 skips GHC's
# DSL -> JSON export and only builds the Haskell target from dist/json.
_sources_fresh() {
    # Fresh, perhaps because a pull brought sources and dist/json together: record that, so the stamp is exact again.
    if python3 "$HYDRA_ROOT/bin/lib/check-sources-fresh.py" "$HYDRA_ROOT"; then
        python3 "$HYDRA_ROOT/bin/lib/check-sources-fresh.py" "$HYDRA_ROOT" --record
        return 0
    fi
    local stale why
    stale="$(python3 "$HYDRA_ROOT/bin/lib/check-sources-fresh.py" "$HYDRA_ROOT" --stale-packages)" || return 1
    [ -n "$stale" ] || return 1
    echo "Module sources changed in: $(echo $stale). Regenerating their dist/json with the Java driver (#672)."
    if ! why="$("$HYDRA_ROOT/bin/lib/java-phase1.sh" --root "$HYDRA_ROOT" $stale)"; then
        echo "$why: not taking the Haskell-free fast path."
        return 1
    fi
    python3 "$HYDRA_ROOT/bin/lib/check-sources-fresh.py" "$HYDRA_ROOT" --record
}
SOURCES_CURRENT=false
if [ -d "$HYDRA_ROOT/dist/json" ] && _sources_fresh; then
    SOURCES_CURRENT=true
fi
if ! grep -qxE 'haskell|go' <<< "$(printf '%s\n' $LANG_UNION)" \
   && [ "$SOURCES_CURRENT" = true ]; then
    # bin/digest.sh (the fast path's input-digest seeding below) resolves paths via $HYDRA_ROOT_DIR.
    export HYDRA_ROOT_DIR="$HYDRA_ROOT"
    HASKELL_FREE_FAST_PATH=true
    # The fast path generates through the Java host (generators.default). When that host is local (--local-host, or
    # no published version: hostOverrides["java"] = "local"), it is the local build, which compiles the dist/java kernel and coder trees
    # themselves (packages/hydra-java/build.gradle, main source set), so it cannot regenerate them from nothing. A
    # cold, partial or stale dist/java is therefore seeded first, from the committed dist/json, by the published host,
    # which parses no .hydra (bin/lib/seed-local-java-host.sh; CI's generate job does the same, #672). Only if that
    # fails does the sync take the normal path, where the Haskell host seeds it. Stale matters as much as missing:
    # trees generated before a kernel type change build a host that emits the old constructors, and the run fails in
    # compileJava after minutes of generation.
    if [ "$(java_host_mode)" = local ]; then
        if ! _why="$("$HYDRA_ROOT/bin/lib/seed-local-java-host.sh" --root "$HYDRA_ROOT")"; then
            echo "$_why and the Java host is local: not taking the Haskell-free fast path."
            HASKELL_FREE_FAST_PATH=false
        fi
    fi
fi

# --- #730 build-slot guard: serialize shared-~/.stack GHC builds fleet-wide. ---
# sync.sh is THE chokepoint — every sync-*.sh execs it, and it drives the Haskell
# host build. Re-exec under bin/with-stack-slot.sh unless we already hold the slot
# (reentrant pass-through), this is a help-only invocation, or this is a #773
# Haskell-free fast-path sync (no shared-~/.stack GHC build runs, so holding the
# fleet slot would only block Haskell syncs behind non-GHC work). Internal scripts
# it calls (transform-json-to-target, assemble-*, sync-haskell) inherit fd 9 — no guard.
if [ -z "${HYDRA_STACK_SLOT_HELD:-}" ] && [ "$HASKELL_FREE_FAST_PATH" != "true" ]; then
  # Forward the ORIGINAL argv (captured before the parse loop), not "$@" — the loop
  # above shifted "$@" empty, and passing that would re-run sync.sh as all×all.
  exec "$HYDRA_ROOT/bin/with-stack-slot.sh" --label "sync.sh $HOSTS_ARG/$TARGETS_ARG" -- "$0" ${SYNC_ORIG_ARGS[@]+"${SYNC_ORIG_ARGS[@]}"}
fi

# Ensure JAVA_HOME is set to a native arm64 JDK 19 if any host or target is java.
need_java=false
for l in $LANG_UNION; do
    if [ "$l" = "java" ]; then need_java=true; break; fi
done
if [ "$need_java" = "true" ]; then
    if [ -z "${JAVA_HOME:-}" ]; then
        if command -v /usr/libexec/java_home &>/dev/null; then
            export JAVA_HOME="$(/usr/libexec/java_home 2>/dev/null || true)"
        fi
    fi
    if [ -z "${JAVA_HOME:-}" ]; then
        echo "ERROR: JAVA_HOME is not set. Java compilation requires a JDK 19 install." >&2
        echo "Set JAVA_HOME to a native arm64 JDK 19 and retry." >&2
        exit 1
    fi
    echo "Using JAVA_HOME=$JAVA_HOME"
    check_native_jdk
fi

START_TIME=$SECONDS

print_elapsed() {
    ELAPSED=$((SECONDS - START_TIME))
    MINUTES=$((ELAPSED / 60))
    SECS=$((ELAPSED % 60))
    echo ""
    echo "Total elapsed time: ${MINUTES}m ${SECS}s"
}
trap print_elapsed EXIT

NO_TESTS_FLAG=""
if [ "$NO_TESTS" = true ]; then
    NO_TESTS_FLAG="--no-tests"
fi

banner1 "Hydra sync-all"
echo "  Hosts:   $HOSTS"
echo "  Targets: $TARGETS"
echo "  Union:   $LANG_UNION"
echo ""

# #846: a buggy installed coder can block its own replacement. The native coder drivers compile the new
# coder source against dist/<lang>/ trees that the INSTALLED coder emitted; when that coder is a broken
# intermediate version, those trees fail to compile and the corrected coder is never exported. When a
# native coder step fails, restore the committed (last known-good) coder JSON of every host-native coder
# package that differs from HEAD and re-run the sync once: the dist/haskell seed check below reseeds the
# restored coders through the Java host, the generator stamps invalidate whatever the buggy coder emitted,
# and the native drivers re-export the coders from their current source. See
# bin/lib/restore-committed-coders.sh. A failure with nothing to restore, or on the re-run, is a real one.
native_coder_step_failed() {  # native_coder_step_failed <step description>
    local restored
    if [ -z "${HYDRA_COMMITTED_CODER_RETRY:-}" ]; then
        restored="$("$HYDRA_ROOT/bin/lib/restore-committed-coders.sh" "$HYDRA_ROOT")" || die "$1 failed, and restoring the committed coder JSON failed too"
        if [ -n "$restored" ]; then
            echo ""
            echo "$1 failed. The installed coder may be blocking its own replacement (#846)."
            echo "Restored the committed coder JSON of: $(printf '%s\n' "$restored" | paste -sd' ' -)"
            echo "Re-running the sync once with the committed coders installed..."
            echo ""
            unset HYDRA_IN_SYNC HYDRA_PHASE5_HOST_MODE  # set by Phase 5; the re-run starts clean
            HYDRA_COMMITTED_CODER_RETRY=1 exec "$0" ${SYNC_ORIG_ARGS[@]+"${SYNC_ORIG_ARGS[@]}"}
        fi
    fi
    die "$1 failed"
}

# Every package with a dist/json main tree.
json_packages() {
    local d
    for d in "$HYDRA_ROOT"/dist/json/*/src/main/json; do d="${d%/src/main/json}"; echo "${d##*/}"; done
}

# Seed the INPUT digests (dist/json/<pkg>/build/{main,test}/digest.json) of the given packages via the pure-bash,
# Haskell-free `digest.sh refresh-input`. Every assembler's assemble_refresh_digest hard-fails when the input digest
# of a set it generated is absent (bin/lib/assemble-common.sh). The main set is seeded when the package has a
# src/main/json tree; the test set when it has a src/test/json tree (tracked for hydra-kernel/hydra-build/hydra-pg),
# via the test-source-set mode (universe source hash). With --missing-only, a digest already on disk is left as it
# is: on the Haskell path Phase 1's update-json-main/update-json-test write the authoritative ones (with the #701
# Merkle closure hashes), and only the gaps need filling.
seed_package_input_digests() {  # seed_package_input_digests [--missing-only] <pkg>...
    local missing_only=false pkg json
    if [ "${1:-}" = "--missing-only" ]; then missing_only=true; shift; fi
    json="$HYDRA_ROOT/dist/json"
    for pkg in $(printf '%s\n' "$@" | awk 'NF && !seen[$0]++'); do
        if [ -d "$json/$pkg/src/main/json" ] \
           && { [ "$missing_only" != true ] || [ ! -f "$json/$pkg/build/main/digest.json" ]; }; then
            "$HYDRA_ROOT/bin/digest.sh" refresh-input \
                --package "$pkg" \
                --dist-json-root "$json" || exit 1
        fi
        if [ -d "$json/$pkg/src/test/json" ] \
           && { [ "$missing_only" != true ] || [ ! -f "$json/$pkg/build/test/digest.json" ]; }; then
            "$HYDRA_ROOT/bin/digest.sh" refresh-input \
                --package "$pkg" --source-set test \
                --dist-json-root "$json" || exit 1
        fi
    done
}

# Assemble the default generator host's compiled copy of each in-scope language's coder package,
# dist/<generator-host>/<coder-pkg> (#831). Every target's generator stamp includes that copy ("coder-copy" in
# bin/lib/assemble-common.sh's generator_stamp_inputs), and an absent copy hashes as "absent". On a cold sync these
# copies were produced only by Phase 4 (the Java host's STATIC_DEPS and target loop), after Phases 2 and 3 had
# stamped their trees against "absent", so those trees were stale right after the sync that wrote them. Assembling
# the copies first means Phases 2/3 stamp against the real copies, and Phase 4's own calls digest-hit. hydra-jvm
# precedes hydra-java (dependency order), and hydra-java precedes the rest, since the generator host's own coder
# copy is part of the stamp of every other package it assembles. No-op when the generator host is haskell (Phase 2
# builds the dist/haskell copies itself) or has no head of its own (e.g. java-published: its copy is always absent).
assemble_generator_coder_copies() {
    local HYDRA_ROOT_DIR="$HYDRA_ROOT" gen L pkg pkgs=""
    gen="${GENERATOR_HOST:-$(generator_config '.default')}"
    [ -n "$gen" ] || die "assemble_generator_coder_copies: no GENERATOR_HOST and no generators.default in hydra.json"
    if [ "$gen" = "haskell" ] || [ ! -x "$HYDRA_ROOT/heads/$gen/bin/assemble-distribution.sh" ]; then
        return 0
    fi
    for L in $LANG_UNION; do
        pkgs="$pkgs $(language_config "$L" coderPackage)" || die "no coder package for $L"
    done
    grep -qx hydra-java <<< "$(printf '%s\n' $pkgs)" && pkgs="hydra-java $pkgs"
    pkgs="hydra-jvm $pkgs"
    for pkg in $(printf '%s\n' $pkgs | awk 'NF && !seen[$0]++'); do
        echo ""
        timed_echo "--- $pkg -> $gen (generator coder copy, #831) ---"
        "$HYDRA_ROOT/heads/$gen/bin/assemble-distribution.sh" "$pkg"
    done
}

if [ "$HASKELL_FREE_FAST_PATH" = "true" ]; then
    banner1 "Phases 0–2 skipped (#773 Haskell-free fast path: haskell ∉ hosts ∪ targets)"
    echo "  No Haskell kernel/coder build this run — Phases 3/4/5 drive the"
    echo "  requested cells through the published Java/Python/Scala/TypeScript hosts."
    echo ""
else
# ────────────────────────────────────────────────────────────────────
# Phase 0: Ensure essential Haskell executables are built.
# ────────────────────────────────────────────────────────────────────
# Every downstream phase invokes these via `stack exec`. The phase1-fresh
# cache below can skip sync-haskell.sh entirely on warm runs, so we
# cannot rely on sync-haskell.sh's own Step 1 build. On a fresh CI
# checkout with .stack-work/ empty, skipping sync-haskell.sh means no
# executables — and every subsequent `stack exec` fails.
#
# This stack build is a no-op on warm local trees (seconds to confirm)
# and one-time cost on cold CI (amortized by actions/cache on ~/.stack).
# Unconditional ensures correctness — EXCEPT it is skipped entirely on the
# #773 Haskell-free fast path above (no `stack exec` runs this sync).

# #370: emit the head's build files for the chosen host mode BEFORE the Phase-0
# stack build, so Phase 0 and Phase 1 (sync-haskell.sh, below) build the host
# identically — otherwise Phase 0 (local) + Phase 1 (published) double-build and
# thrash .stack-work. The committed package.yaml/stack.yaml are the hand-maintained
# LOCAL-mode source of truth; published mode transiently rewrites them, restored on
# EXIT. Mirrors sync-haskell.sh's own mode wiring (and is skipped there via the
# already-generated files when sync.sh drives the sync).
# Effective Haskell-host mode: the global HOST_MODE, unless a per-host
# hostOverrides entry routes the Haskell host local (e.g. a breaking kernel change
# the published kernel can't compile — #446). Computed once so the banner, build
# files, overlay, and sync-haskell.sh flag all agree.
HASKELL_HOST_MODE="$(haskell_host_mode)"
echo "  Haskell host mode: $HASKELL_HOST_MODE"
if [ "$HASKELL_HOST_MODE" = "published" ]; then
    _sync_restore_head_build_files() {
        git -C "$HYDRA_ROOT" checkout -q -- \
            heads/haskell/package.yaml heads/haskell/stack.yaml 2>/dev/null || true
    }
    # bash EXIT traps replace rather than stack: re-include print_elapsed
    # (registered above) so published mode keeps the elapsed-time summary.
    trap '_sync_restore_head_build_files; print_elapsed' EXIT
fi
python3 "$HYDRA_ROOT/bin/lib/generate-head-haskell-build.py" --mode "$HASKELL_HOST_MODE"

# #376/#703: dist/haskell/ is gitignored (untracked), so a genuinely cold checkout
# has it ABSENT. Everything below — overlay-kernel-runtime.sh, the Phase 0
# stack build, sync-haskell.sh's own Phase 1 — assumes dist/haskell/hydra-kernel/
# already exists on disk as a source-dir. Detect cold-start (see the per-package
# check below) and seed dist/haskell/ from the
# tracked dist/json/ BEFORE anything tries to compile against it. Mirrors the
# JAVA_JSON_SENTINEL / HYDRA_INCLUDE_JAVA_PYTHON cold-start pattern below for
# dist/json/hydra-{java,python}.
#
# #703: seeds via the JAVA host (heads/java/bin/seed-dist-haskell.sh), a pure
# schema-walking JSON->Haskell-text decoder with no compiled-type dependency on any
# published hydra-kernel shape — replacing the retired Haskell cold-seeder
# (heads/haskell/json-driver/, deleted), which linked a published hydra-kernel and
# broke on every kernel-shape change. See docs/build-system.md for the invariant.
#
# The seed alone is not enough to build the LOCAL host: the published hydra-haskell
# coder it reads through may predate a kernel addition's own coder-emission logic
# (e.g. #684's "always import Data.Void" rule). patch-void-import.sh applies the one
# bootstrap patch (Step 8, extending-hydra-core.md) currently known to bridge that
# gap; it is idempotent and a no-op once a locally-built, current host regenerates
# this file for real (see the script's own header for the full invariant).
# #825/#846: absence is not the only trigger, and the kernel is not the only package. A rebase past a
# JSON change leaves a dist/haskell/<pkg> STALE against dist/json/<pkg> (the head then fails with "Not in
# scope"), and a deleted generated file such as dist/haskell/hydra-java/.../Coder.hs leaves it INCOMPLETE
# (the head fails with "Could not find module", and the Haskell regeneration that would restore it needs
# that same head). bin/lib/check-haskell-seed.py reports each package that is absent, incomplete, or whose
# seed stamp (a content hash of dist/json/<pkg>, written by the seeder and by heads/haskell's assemblers)
# is missing or differs. Only those packages are reseeded, and ALWAYS through the Java host seeder, never
# the Haskell host being rebuilt (#459 circular-seed guard). Phase 1's own regeneration refreshes the
# kernel stamp below so it does not trigger a redundant reseed next time.
HASKELL_SEED_CHECK="$HYDRA_ROOT/bin/lib/check-haskell-seed.py"
HASKELL_SEED_STALE="$(python3 "$HASKELL_SEED_CHECK" stale "$HYDRA_ROOT" $(python3 "$HYDRA_ROOT/bin/lib/hydra-packages.py" list))"
if [ -n "$HASKELL_SEED_STALE" ]; then
    echo ""
    echo "Seeding dist/haskell/ from tracked dist/json/ via the Java-host cold seeder (#703):"
    printf '%s\n' "$HASKELL_SEED_STALE" | sed 's/^/  /; s/\t/: /'
    "$HYDRA_ROOT/heads/java/bin/seed-dist-haskell.sh" --repo-root "$HYDRA_ROOT" \
        --packages "$(printf '%s\n' "$HASKELL_SEED_STALE" | cut -f1 | paste -sd, -)"
    "$HYDRA_ROOT/heads/java/bin/patch-void-import.sh" --repo-root "$HYDRA_ROOT"
    "$HYDRA_ROOT/heads/java/bin/patch-parameter-shape.sh" --repo-root "$HYDRA_ROOT"
    echo ""
fi

# The head compiles dist/haskell/hydra-kernel/ (a package.yaml source-dir) which
# includes hand-written runtime modules (Hydra.Core.Overlay.Haskell.Lib.*, the umbrella Hydra.hs)
# that live in the top-level overlay/haskell/ tree (#418). The dist Overlay/ location is
# gitignored and empty on a cold tree, so they must be overlaid into dist/ BEFORE
# this stack build — otherwise GHC can't find them. (sync-haskell.sh's own overlay
# step runs in Phase 1, too late for Phase 0; this is the fix for that ordering.)
# In published mode the overlay skips the kernel-main runtime (it's in the dep).
HYDRA_HASKELL_HOST_MODE="$HASKELL_HOST_MODE" "$HYDRA_HASKELL_DIR/bin/overlay-kernel-runtime.sh"

(cd "$HYDRA_HASKELL_DIR" && stack build \
    hydra:exe:update-json-main \
    hydra:exe:update-json-test \
    hydra:exe:update-json-manifest \
    hydra:exe:update-json-kernel \
    hydra:exe:verify-json-kernel \
    hydra:exe:bootstrap-from-json \
    hydra:exe:digest-check) || exit 1
echo ""

# ────────────────────────────────────────────────────────────────────
# Phase 1: DSL → JSON + Haskell kernel / hydra-haskell regen + lexicon.
# ────────────────────────────────────────────────────────────────────
# This refreshes dist/json/** (the source of truth consumed by every
# downstream phase) and dist/haskell/{hydra-kernel,hydra-haskell}/.
# It also runs stack test (unless --no-tests) and regenerates the lexicon.
#
# Shell-level shortcut: if every DSL source under packages/ matches
# its recorded hash in dist/json/build/digest.json, skip Phase 1
# entirely. This is sub-second and avoids ~30+ seconds of Haskell
# startup when nothing has changed.
#
# When --no-tests is NOT set, we still run Phase 1 unconditionally so
# 'stack test' executes — the JSON-side cache is independent of
# whether the test suite has been run since last invocation.

PHASE1_FRESH_CHECK="$HYDRA_ROOT/bin/lib/check-phase1-fresh.py"

# #344/#346/#370: the native generators are the SOLE writers of
# dist/json/hydra-{java,python}/ — the legacy Haskell DSL copies have been
# deleted. Phase 1 never writes hydra.{java,python}.* (hydraJavaModules /
# hydraPythonModules are []). On a cold tree where the JSON is missing, we seed it
# in Phase 1.5 via the native drivers (published hosts), which need only the fresh
# kernel JSON — not a built local host. HYDRA_INCLUDE_JAVA_PYTHON flags cold-start
# so Phase 1.5 always re-seeds (vs. the warm freshness gate).
JAVA_JSON_SENTINEL="$HYDRA_ROOT/dist/json/hydra-java/src/main/json/hydra/java/coder.json"
PYTHON_JSON_SENTINEL="$HYDRA_ROOT/dist/json/hydra-python/src/main/json/hydra/python/coder.json"
JVM_JSON_SENTINEL="$HYDRA_ROOT/dist/json/hydra-jvm/src/main/json/hydra/jvm/serde.json"
if [ ! -f "$JAVA_JSON_SENTINEL" ] || [ ! -f "$PYTHON_JSON_SENTINEL" ] || [ ! -f "$JVM_JSON_SENTINEL" ]; then
    export HYDRA_INCLUDE_JAVA_PYTHON=1
    echo ""
    echo "Cold-start detected (missing hydra-java/hydra-python/hydra-jvm JSON);"
    echo "Phase 1.5 will seed it via the native Java/Python/JVM drivers (published hosts)."
    echo ""
fi

# Single-tier short-circuit. The phase1-fresh check covers every input
# that affects Phase 1's outputs (DSL sources + heads/haskell runtime,
# test infra, exec/, stack config). The recorded hash is stamped only
# after a fully-green sync-haskell.sh run, so a hit is safe regardless
# of --no-tests; a miss (including the no-cache fresh-checkout case)
# falls through to a real Phase 1 run. With --no-tests, the record of a
# successful untested Phase 1 also counts (#841): nothing would run tests.
PHASE1_FRESH_SCOPE=""
[ "$NO_TESTS" = true ] && PHASE1_FRESH_SCOPE="--generated"
if [ -x "$PHASE1_FRESH_CHECK" ] \
   && "$PHASE1_FRESH_CHECK" "$HYDRA_ROOT" $PHASE1_FRESH_SCOPE >/dev/null 2>&1; then
    banner1 "Phase 1: DSL → JSON + Haskell kernel (skipped — every input clean)"
    echo ""
else
    banner1 "Phase 1: DSL → JSON + Haskell kernel"
    echo ""
    JSON_CURRENT_FLAG=""
    if [ "$SOURCES_CURRENT" = true ]; then
        JSON_CURRENT_FLAG="--json-current"
        # Phase 1 skips update-json-main/update-json-test, which write the input digests, but sync-haskell.sh
        # assembles the downstream packages' main trees itself: fill the gaps first (the gap-fill below runs after).
        seed_package_input_digests --missing-only $(json_packages)
    fi
    "$HYDRA_HASKELL_DIR/bin/sync-haskell.sh" --"$HASKELL_HOST_MODE"-host $NO_TESTS_FLAG $JSON_CURRENT_FLAG
    # #825: Phase 1 regenerated dist/haskell/hydra-kernel from the DSL, so it matches the JSON again.
    python3 "$HASKELL_SEED_CHECK" record "$HYDRA_ROOT" hydra-kernel
fi
# #672 (F1): dist/json is now current with packages/** — stamp it for the fast-path gate above.
python3 "$HYDRA_ROOT/bin/lib/check-sources-fresh.py" "$HYDRA_ROOT" --record

# Fill any gap in the package input digests before anything below assembles. Phase 1 writes them (update-json-main
# for every package with DSL sources, update-json-test for the test sets), but Phase 1 is skipped when its
# freshness record (heads/haskell/.stack-work/phase1-*-cache.txt) survives while the gitignored dist/json/*/build/
# trees do not, e.g. a cold sync after removing the untracked dists. Phase 1.5's heal then assembles hydra-build,
# Phase 2 every coder and Phase 3/4 the rest, and each assemble_refresh_digest hard-fails on the missing input
# digest ("input digest not found: dist/json/hydra-build/build/main/digest.json"). Every package with a dist/json
# tree, not just the in-scope ones: the assemblers below reach out-of-scope packages too (hydra-build in the heal,
# the #846 coder re-assemble, Phase 4's static host deps). --missing-only keeps Phase 1's digests where it wrote them.
seed_package_input_digests --missing-only $(json_packages)

# ────────────────────────────────────────────────────────────────────
# Phase 1.5: Auto-heal stale hydra-java / hydra-python / hydra-scala coder
# JSON (#406, extended to native-DSL edits + Scala by #632).
# ────────────────────────────────────────────────────────────────────
# Per #344, Phase 1 re-exports the hydra.java.* / hydra.python.* coder JSON
# only on cold-start (HYDRA_INCLUDE_JAVA_PYTHON, set above when a sentinel is
# missing). On a WARM tree it skips them — but dist/json/hydra-{java,python,scala}/
# coder.json feeds Phase 2's dist/haskell/hydra-{java,python,scala}/Coder.hs, which
# is compiled into the core `hydra` library. Two things can make that JSON stale on
# a warm tree: a kernel rename rippling into the coders (#406), or a direct edit to
# a native DSL coder source with no kernel rename involved (#632's defect C — the
# freshness gate previously hashed a #346-deleted legacy Haskell DSL path and so
# never detected this case). Either way, an undetected staleness leaves Phase 2
# emitting a Coder.hs against outdated JSON, and the next `stack build` either dies
# outright (#406) or silently compiles a stale coder (#632).
#
# hydra-java and hydra-python heal via their NATIVE drivers against the PUBLISHED
# hosts (#346/#370); hydra-scala heals via its native driver, which has no
# published-host mode yet and always runs local (see generate-hydra-scala-from-
# scala.sh). Each needs only dist/json/hydra-kernel (fresh from Phase 1), NOT a
# built local host — so this sidesteps the #406 chicken-and-egg entirely (the
# native generators no longer have to wait for Phase 4). The legacy Haskell-DSL
# heal (update-json-main --include-java-python) is gone: hydraJavaModules and
# hydraPythonModules are both [] now that their Haskell DSL sources are deleted.
#
# check-java-python-json-fresh.py keys on the translated kernel JSON (the #406
# rename signal) and the current native DSL source trees for all three languages
# (the #632 direct-edit signal), so this gate now correctly covers both triggers
# and all three languages.
JP_FRESH_CHECK="$HYDRA_ROOT/bin/lib/check-java-python-json-fresh.py"
# The JSON stamp (JP_FRESH_CHECK) can be restored without the untracked dist/<generator-host>/hydra-kernel tree
# (e.g. a CI stack-work cache with a new key). "JSON fresh" then skips the heal, which is also what pre-assembles the
# trees the local-host compile needs, and assemble_generator_coder_copies fails on the empty kernel tree (#1076).
# Treat an absent or empty generator-host kernel tree as a miss. Only when that step would run: a non-Haskell
# generator host with a head of its own, so a Haskell-only sync is unaffected.
generator_kernel_trees_present() {
    local gen first
    gen="${GENERATOR_HOST:-$(generator_config '.default')}" || return 1
    # Fail safe: when the generator host cannot be determined, answer "absent" (run the heal), never "present".
    [ -n "$gen" ] || return 1
    if [ "$gen" = "haskell" ] || [ ! -x "$HYDRA_ROOT/heads/$gen/bin/assemble-distribution.sh" ]; then
        return 0
    fi
    first="$(find "$HYDRA_ROOT/dist/$gen/hydra-kernel/src/main" -type f -print -quit 2>/dev/null)"
    [ -n "$first" ]
}

heal_java_python_native() {
    # Forward the sync's host mode to both native drivers, exactly as the Phase 5
    # invocation does. Phase 1.5's banner says "published hosts" because that is the
    # default seeding path, but when the user passes --local-host (e.g. the published
    # hydra-python wheel or hydra-java jar is incompatible with the current kernel —
    # the #370/#472 migration-shim case, the #494 FileExtension move for Java, and
    # the #467 hydra.core.dsl.lib.* additions) this heal must also run local, or it hits
    # the broken published artifact and aborts the whole sync.
    #
    # In LOCAL mode the native driver's bootstrap shim compiles the host's DSL coder
    # against the generated dist/<host>/ source trees (the Java rollup's gradle source
    # set in packages/hydra-java/build.gradle pulls in dist/java/hydra-{kernel,haskell,
    # java,lisp,python,scala,typescript}; it needs hydra.core.typed.TypedTerm, the effect
    # type, hydra.core.file.*, AND hydra.java.syntax.* etc.). On a COLD tree those trees do
    # not exist yet — they are normally produced in Phase 3/4, which run AFTER this heal
    # — and the driver's own self-bootstrap is suppressed under HYDRA_IN_SYNC to avoid
    # recursion. So pre-assemble the host packages the rollup compiles against, from the
    # fresh JSON first (cheap Layer-1 JSON->target transforms; no host compile). Warm
    # trees digest-skip these. Published mode does not touch dist/<host>/, so skip there.
    local jm pm pkg
    jm="$(java_host_mode)"
    pm="$(python_host_mode)"
    # hydra-build (#560 red-main incident): json-driver/build.gradle and the
    # Python native driver's PYTHONPATH both reference dist/{java,python}/hydra-build
    # (heads/java/src/main/java/hydra/Generation.java and heads/python/.../generation.py
    # call the generated hydra.build.Routing). Unlike hydra-kernel/hydra-java/etc. below,
    # this pre-assembly is UNCONDITIONAL — hydra-build has no published artifact in
    # EITHER language (there is no "published mode" that skips dist/ for it the way
    # there is for hydra-kernel), so both json-driver's compile and the Python heal
    # below need it present regardless of jm/pm. On a cold checkout this phase runs
    # before Phase 3 (which normally populates dist/<lang>/hydra-build), so without
    # this seed json-driver's :compileJava fails with "package hydra.build does not
    # exist" the moment it reaches Generation.java. Cheap Layer-1 JSON->target
    # transform, digest-skipped on a warm tree.
    "$HYDRA_ROOT/heads/java/bin/assemble-distribution.sh" hydra-build || return 1
    "$HYDRA_ROOT/heads/python/bin/assemble-distribution.sh" hydra-build || return 1
    if [ "$jm" = "local" ]; then
        # Mirror the srcDirs in packages/hydra-java/build.gradle so the local rollup
        # compiles against a complete dist/java on a cold checkout.
        # hydra-jvm must precede hydra-java (dependency order). (#505)
        #
        # #633: packages/hydra-java/build.gradle's :hydra-java:compileHeadsExtrasJava
        # source set is ONE ATOMIC Gradle compile unit spanning ALL 8 dist/java/hydra-*
        # trees below. It needs every one of them present simultaneously to compile at
        # all — not each package individually self-referential (only hydra-kernel and
        # hydra-java individually self-import their own generated namespace; the other
        # 6 don't). Since this loop populates the 8 trees ONE AT A TIME via the
        # java-driver's transform-json-to-target.sh (which falls back to
        # compileHeadsExtrasJava whenever target-driver's published-classpath probe
        # fails — e.g. a Java coder signature change ahead of the published host, see
        # #630/#633), every early package's fallback attempt fails on a
        # not-yet-populated LATER package in this same loop. Force the WHOLE loop
        # through the Haskell generator (which has no dist/java dependency at all —
        # confirmed via heads/haskell/bin/transform-json-to-target.sh) so it seeds all
        # 8 trees from a genuinely non-circular path first. Scoped tightly to this loop
        # only via the per-command `VAR=val cmd` prefix form (exports GENERATOR_HOST
        # into just this one child process, not this shell), so Phase 3/4 and every
        # other caller keep the java-default's bytecode win for non-circular
        # generation. This is orthogonal to the #459 circular-seed guard in
        # assemble-common.sh (which handles hydra-build's own, different, per-package
        # circularity) — that guard is untouched.
        for pkg in hydra-kernel hydra-haskell hydra-jvm hydra-java hydra-lisp hydra-python hydra-scala hydra-typescript; do
            GENERATOR_HOST=haskell "$HYDRA_ROOT/heads/java/bin/assemble-distribution.sh" "$pkg" || return 1
        done
    fi
    HYDRA_IN_SYNC=1 "$HYDRA_ROOT/bin/generate-hydra-java-from-java.sh" \
        "--$jm-host" || return 1
    if [ "$pm" = "local" ]; then
        # The Python local shim imports the coder runtime from dist/python/hydra-{kernel,python}.
        for pkg in hydra-kernel hydra-python; do
            "$HYDRA_ROOT/heads/python/bin/assemble-distribution.sh" "$pkg" || return 1
        done
    fi
    HYDRA_IN_SYNC=1 "$HYDRA_ROOT/bin/generate-hydra-python-from-python.sh" \
        "--$pm-host" || return 1
    # hydra-scala (#632): no published-host mode yet (the driver always runs
    # local — see generate-hydra-scala-from-scala.sh), so no host-mode flag.
    # Only run when the Scala native JSON tree exists at all — a tree that has
    # never generated Scala (e.g. --targets java,python only, ever) has no
    # coder.json to heal, and Phase 5 (or a future sync that does include
    # scala) seeds it from scratch.
    #
    # KNOWN LIMITATION (#632/#634): unlike Java/Python above, this heal is NOT
    # guaranteed to succeed even when it runs. generate-hydra-scala-from-scala.sh
    # invokes `sbt runMain hydra.updateScalaJson`, and packages/hydra-scala/
    # build.sbt's unmanagedSourceDirectories compiles that driver in the SAME
    # sbt project as dist/scala/hydra-scala, dist/scala/hydra-build, and 7 other
    # dist/scala/hydra-* trees — none of which have been refreshed yet at this
    # point (Phase 3/4 haven't run). If a native Scala DSL edit is substantial
    # enough that those still-stale dist/scala/ trees now fail to compile
    # against it, `sbt runMain` never reaches updateScalaJson, and this heal
    # cannot succeed no matter how it's invoked — pre-assembling dist/scala/
    # hydra-scala first wouldn't help, since that assembly itself reads the
    # same stale dist/json/hydra-scala this heal exists to refresh. This is a
    # hard circular dependency, confirmed via #630's real validation run; #632
    # closes the DETECTION gap (the freshness gate above now correctly flags a
    # native Scala DSL edit as stale) but not this HEAL gap. Breaking the cycle
    # needs either #634 (move Phase 5 ahead of Phase 2, eliminating the
    # ordering that makes any pre-assembly stale-by-construction) or formalizing
    # #630's workaround (a standalone dist/json/hydra-scala pre-seed run before
    # the full sync). Out of #632's minimal-fix scope; tracked as #634.
    #
    # A failure here does not invalidate the java/python heals above (both
    # already ran and returned before reaching this point), so it is reported
    # but does not abort the sync — sync.sh continues, and Phase 2's Scala
    # build will surface the same staleness loudly (via #632's fix B) rather
    # than the java/python fix being silently discarded alongside it.
    if [ -d "$HYDRA_ROOT/dist/json/hydra-scala/src/main/json" ]; then
        HYDRA_IN_SYNC=1 "$HYDRA_ROOT/bin/generate-hydra-scala-from-scala.sh" || \
            echo "  WARNING: hydra-scala native heal failed (#632/#634 known circularity); continuing. See sync.sh comment above heal_java_python_native()'s Scala branch."
    fi
}
# hydra-scala input-digest seed (#509). hydra-scala is host-native like
# hydra-jvm/java/python: its coder JSON is committed and re-derived by the Phase 5
# Scala driver, but the Phase-1.5 local-mode java rollup (assemble-distribution.sh
# hydra-scala) AND the Phase-2 coder assembly both gate on
# dist/json/hydra-scala/build/main/digest.json via assemble_refresh_digest. Unlike
# the Java/Python digests (refreshed inside generate-hydra-java-from-java.sh), nothing
# seeds the Scala digest. Do it here — BEFORE the Phase 1.5 heal — so the earliest
# consumer finds it. Cheap no-op when present; the JSON itself is not re-derived.
if [ ! -f "$HYDRA_ROOT/dist/json/hydra-scala/build/main/digest.json" ] && \
   [ -d "$HYDRA_ROOT/dist/json/hydra-scala/src/main/json" ]; then
    echo "Seeding hydra-scala input digest for assembly gate (#509)..."
    # #416: promoted pure-bash executor (was `stack exec digest-check -- refresh-input`).
    "$HYDRA_ROOT/bin/digest.sh" refresh-input \
       --package hydra-scala \
       --dist-json-root "$HYDRA_ROOT/dist/json" || exit 1
    echo ""
fi

if [ -x "$JP_FRESH_CHECK" ]; then
    if [ "${HYDRA_INCLUDE_JAVA_PYTHON:-0}" = "1" ]; then
        banner1 "Phase 1.5: cold-start native Java/Python/JVM/Scala coder JSON (#346/#505/#632)"
        echo ""
        heal_java_python_native || native_coder_step_failed "Phase 1.5 native coder heal"
        "$JP_FRESH_CHECK" "$HYDRA_ROOT" --record || true
        # #505: hydra-jvm JSON was just seeded; re-run update-json-main so that
        # packages whose inference was skipped (e.g. hydra-scala → hydra.jvm.serde)
        # now resolve correctly and get written.
        echo "  Re-running update-json-main to resolve hydra-jvm-dependent packages..."
        (cd "$HYDRA_HASKELL_DIR" && stack exec update-json-main) || exit 1
        echo ""
    elif ! "$JP_FRESH_CHECK" "$HYDRA_ROOT" || ! generator_kernel_trees_present; then
        banner1 "Phase 1.5: re-exporting stale hydra-java/hydra-python/hydra-jvm/hydra-scala coder JSON (#406/#505/#632)"
        echo ""
        heal_java_python_native || native_coder_step_failed "Phase 1.5 native coder heal"
        "$JP_FRESH_CHECK" "$HYDRA_ROOT" --record || true
        echo ""
    fi
fi

# ────────────────────────────────────────────────────────────────────
# Phase 2: Each coder (hydra-<L> for L ∈ union) regenerated in Haskell.
# ────────────────────────────────────────────────────────────────────
# Every host in any future phase drives target-language code generation
# through the Haskell head, so each needed coder must exist under
# dist/haskell/hydra-<L>/. hydra-haskell was done in Phase 1.

# #831: the generator host's coder copies first, so the Phase 2/3 trees stamp against them (see the function).
assemble_generator_coder_copies

banner1 "Phase 2: Coder Haskell dists for (hosts ∪ targets)"
echo ""
for L in $LANG_UNION; do
    # hydra-haskell is already regenerated by Phase 1.
    if [ "$L" = "haskell" ]; then continue; fi
    # Map language name to package name.
    case "$L" in
        java|python|scala|go|typescript)  pkg="hydra-$L" ;;
        clojure|scheme|common-lisp|emacs-lisp)  pkg="hydra-lisp" ;;
        *)                  die "Internal: no coder package for $L" ;;
    esac
    echo ""
    timed_echo "--- $pkg (Haskell) ---"
    "$HYDRA_HASKELL_DIR/bin/assemble-distribution.sh" "$pkg"
done
# #846: the head compiles the dist/haskell copy of every coder package (heads/haskell/package.yaml), not only those
# of the languages in hosts ∪ targets. Phase 1.5 may just have re-exported a native coder's JSON, so re-assemble each
# native coder package whose dist/haskell copy no longer matches its dist/json. The change then reaches dist/haskell
# in this run, instead of waiting for the next sync's seed check. hydra-jvm precedes hydra-java (dependency order).
for pkg in $(python3 "$HASKELL_SEED_CHECK" stale "$HYDRA_ROOT" hydra-jvm hydra-java hydra-python hydra-scala | cut -f1); do
    echo ""
    timed_echo "--- $pkg (Haskell; its dist/json changed, #846) ---"
    "$HYDRA_HASKELL_DIR/bin/assemble-distribution.sh" "$pkg"
done
fi  # end: Haskell-free fast path skips Phases 0–2 (#773)

# #773: On the Haskell-free fast path, Phase 1's `update-json-main` — which
# normally writes each package's INPUT digest (dist/json/<pkg>/build/main/
# digest.json) — did not run. The Phase 3/4 assemblers below call
# assemble_refresh_digest after generating, which HARD-FAILS when that input
# digest is absent (bin/lib/assemble-common.sh), so seed it here for every
# in-scope package via the pure-bash, Haskell-free `digest.sh refresh-input`
# (the #416 promotion the Scala-digest seed already used). Idempotent and cheap;
# a warm tree already has these but re-seeding is the honest on-disk digest.
#
# hydra-build is included (#672): its generation no longer needs the Haskell seed (it seeds through the
# published Java target-driver, generators.bootstrapSeedHost), so a refreshed digest that flips it to
# "stale" costs a published-Java regeneration, not the 930-module Haskell build.
if [ "$HASKELL_FREE_FAST_PATH" = "true" ]; then
    echo ""
    echo "Seeding package input digests (Haskell-free; #773/#416)..."
    _fastpath_pkgs="hydra-kernel hydra-build hydra-rdf hydra-pg"
    for L in $LANG_UNION; do
        case "$L" in
            java)                                   _fastpath_pkgs="$_fastpath_pkgs hydra-jvm hydra-java" ;;
            python|scala|typescript)                _fastpath_pkgs="$_fastpath_pkgs hydra-$L" ;;
            clojure|scheme|common-lisp|emacs-lisp)  _fastpath_pkgs="$_fastpath_pkgs hydra-lisp" ;;
        esac
    done
    # Static host deps the Phase 4 host compiles against (see STATIC_DEPS below):
    # every non-Haskell host imports the full sibling-coder set, so their input
    # digests must exist even when the language isn't itself a target this run.
    for H in $HOSTS; do
        case "$H" in
            java|python|scala|typescript)
                _fastpath_pkgs="$_fastpath_pkgs hydra-haskell hydra-jvm hydra-java hydra-python hydra-scala hydra-lisp hydra-typescript" ;;
        esac
    done
    # Both source sets: the assembler also processes the test set when the package has a src/test/json tree, and
    # Phase 1's update-json-test (skipped here) normally writes that input digest.
    seed_package_input_digests $_fastpath_pkgs
    unset _fastpath_pkgs
    echo ""
    # #831: the generator host's coder copies first, so the Phase 3 trees stamp against them (see the function).
    assemble_generator_coder_copies
fi

# ────────────────────────────────────────────────────────────────────
# Phase 3: hydra-kernel + hydra-pg + hydra-rdf into every language.
# ────────────────────────────────────────────────────────────────────
# Haskell kernel is already done by Phase 1. We dispatch through each
# target's assemble-distribution.sh (Layer 2), which calls Layer 1 for
# both main and test source sets and applies any per-target post-
# processing (e.g. Java/Python TestGraph patches, Lisp Coder.java
# PartialVisitor fix). Calling Layer 1 directly here would skip those
# patches and break tests for the affected combinations.
#
# hydra-pg and hydra-rdf are independent packages in 0.15 (they were
# bundled into hydra-java/hydra-python via --include-ext in 0.14).
# Hand-written host runtime under heads/java/src/main/java/hydra/rdf/
# imports hydra.rdf.syntax.*, so dist/java/hydra-rdf/ must be populated
# before the Java host compiles.
#
# Cold-start bootstrap for the self-hosting coder packages (hydra-{jvm,java,python,scala};
# sourceLanguage != haskell in their package.json, so Phase 3's kernel/build/rdf/pg loop
# below never touches them) plus two haskell-sourced packages (hydra-haskell, hydra-lisp)
# that Phase 3 ALSO never touches (its loop is hardcoded to kernel/build/rdf/pg only).
# Multiple consumers need these assembled from dist/json/ (tracked) before anything
# compiles against them, and none of that assembly is covered elsewhere:
#   - Each self-hosting package needs ITSELF assembled into ITS OWN target language
#     (dist/java/hydra-java, dist/python/hydra-python, dist/scala/hydra-scala) before
#     packages/hydra-<lang>'s own DSL source can compile — it imports its own generated
#     hydra.core.dsl.<lang>.* wrapper modules (packages/hydra-java/build.gradle srcDirs).
#   - hydra-java (and hydra-scala, transitively) also needs hydra-jvm (shared JVM serde
#     helpers, "sourceLanguage": "java") assembled into the SAME target — hydra.jvm.serde.*
#     is a compiled-import dependency of hydra-java's/hydra-scala's own generated Serde.
#   - heads/scala/src/main/scala/hydra/Generation.scala imports hydra.{java,python,scala,
#     haskell,lisp,typescript}.{coder,language} UNCONDITIONALLY at the top of the file (its
#     multi-target dispatch table for writeJava/writePython/writeScala/writeHaskell/writeLisp/
#     writeTypeScript), so dist/scala/{hydra-jvm,hydra-java,hydra-python,hydra-scala,
#     hydra-haskell,hydra-lisp,hydra-typescript} must ALL exist before ANY Scala head code
#     compiles, not just when generating those targets specifically. hydra-haskell/hydra-lisp
#     are "sourceLanguage": "haskell" (like hydra-kernel), but Phase 3's loop below is
#     hardcoded to kernel/build/rdf/pg, so they need the same explicit seeding here.
# On a genuinely cold checkout, none of these directories exist and nothing else creates
# them (confirmed: this bug predates #497, reproduces on main from an equally cold dist/,
# unrelated to the hydra.core.print.* rename).
#
# #756: hydra-typescript was missing from the scala list below even though
# Generation.scala needs it just as unconditionally as the other six — on a sync where
# scala is a --targets-only language (not in --hosts), this was the sole cold-start path
# that could have assembled it (Phase 4's STATIC_DEPS pre-assembly, which does list
# hydra-typescript for scala, only runs when scala is literally in --hosts). The gap let
# Phase 5's native Scala DSL->JSON driver fail an sbt compile ("value typeScript is not a
# member of hydra") that was then silently swallowed by that phase's `|| echo WARNING...`
# fallback. Fixed in an earlier pass of this issue; see the Phase 5 sentinel gate below,
# which now fails loudly instead of swallowing if the prerequisite is still missing.
#
# #756 (round 2): all three blocks below previously guarded on a directory-exists
# sentinel (`[ ! -d dist/<lang>/<pkg> ]`) — a no-op once the dir had been created even
# ONCE in a worktree's lifetime, so a subsequently STALE dist/<lang>/<pkg> (its source
# dist/json/<pkg> changed, but the dir was never re-assembled) was never refreshed; only
# a wholly MISSING dir triggered assembly. This surfaced concretely for Scala: a stale
# dist/scala/hydra-scala (old hydra.scala.dsl.syntax wrapper, since-changed function
# arity) broke the Scala native DSL->JSON driver's sbt compile against the Phase 5
# sentinel gate above, once that gate stopped silently swallowing the failure (the
# round-1 fix). Fixed for all three languages by dropping the directory-exists guard and
# always invoking assemble-distribution.sh for every listed package when that language
# is in LANG_UNION. Safe and cheap to call unconditionally: every assemble-distribution.sh
# (java/python/scala) already does its own digest-based freshness check
# (assemble_check_fresh in bin/lib/assemble-common.sh, backed by pure-bash/jq
# bin/digest.sh — no host compile) and no-ops when dist/json/<pkg> hasn't changed —
# mirroring how Phase 5's own native-generator freshness gate (check-phase5-fresh.py)
# already works for java/python.
if grep -qx java <<< "$(printf '%s\n' $LANG_UNION)"; then
    for pkg in hydra-jvm hydra-java; do
        echo ""
        echo "Ensuring dist/java/$pkg is fresh; assemble-distribution.sh self-skips via its own"
        echo "digest check when dist/json/$pkg hasn't changed..."
        "$HYDRA_ROOT/heads/java/bin/assemble-distribution.sh" "$pkg"
    done
fi
if grep -qx python <<< "$(printf '%s\n' $LANG_UNION)"; then
    echo ""
    echo "Ensuring dist/python/hydra-python is fresh; assemble-distribution.sh self-skips via"
    echo "its own digest check when dist/json/hydra-python hasn't changed..."
    "$HYDRA_ROOT/heads/python/bin/assemble-distribution.sh" hydra-python
fi
if grep -qx scala <<< "$(printf '%s\n' $LANG_UNION)"; then
    for pkg in hydra-jvm hydra-java hydra-python hydra-scala hydra-haskell hydra-lisp hydra-typescript; do
        echo ""
        echo "Ensuring dist/scala/$pkg is fresh (heads/scala/Generation.scala imports all seven"
        echo "packages unconditionally); assemble-distribution.sh self-skips via its own"
        echo "digest check when dist/json/$pkg hasn't changed..."
        "$HYDRA_ROOT/heads/scala/bin/assemble-distribution.sh" "$pkg"
    done
fi

banner1 "Phase 3: hydra-kernel + hydra-build + hydra-pg + hydra-rdf into each language"
echo ""
for L in $LANG_UNION; do
    if [ "$L" = "haskell" ]; then continue; fi
    # Go remains a "head bud" (#289): only hydra-kernel meaningful today.
    if [ "$L" = "go" ]; then
        echo ""
        timed_echo "--- hydra-kernel -> $L ---"
        "$HYDRA_ROOT/heads/$L/bin/assemble-distribution.sh" hydra-kernel
        continue
    fi
    for pkg in hydra-kernel hydra-build hydra-rdf hydra-pg; do
        echo ""
        timed_echo "--- $pkg -> $L ---"
        case "$L" in
            java|python|scala|typescript)
                "$HYDRA_ROOT/heads/$L/bin/assemble-distribution.sh" "$pkg"
                ;;
            clojure|scheme|common-lisp|emacs-lisp)
                # #787: the #719 GENERATOR_HOST=haskell override that used to live here is
                # obsolete -- #735 moved the scale-distinctness test-case filter into kernel
                # data (both drivers now implement it identically), and #727 gave all 4 Lisp
                # dialects a real scale-preserving decimal, so the filter never drops anything
                # for them anyway. Use the default (Java) generator host like every other
                # full head.
                "$HYDRA_ROOT/heads/lisp/bin/assemble-distribution.sh" "$pkg" "$L"
                ;;
            *)
                die "Internal: no assembler for $L"
                ;;
        esac
    done
done

# ────────────────────────────────────────────────────────────────────
# Phase 4: Each (host, target) pair with host ≠ haskell.
# ────────────────────────────────────────────────────────────────────
# (host, target) ≠ haskell means host needs target's coder in host's
# own language. E.g., Python host bootstrapping to Scheme needs
# dist/python/hydra-lisp/ — the Lisp coder in Python.

banner1 "Phase 4: Cross-host coders (hydra-<target> in host's language)"
echo ""
for H in $HOSTS; do
    if [ "$H" = "haskell" ]; then continue; fi
    # Go remains a "head bud" (#289): no DSL infrastructure, can't host generation.
    # TypeScript was promoted by #126 and now has heads/typescript/bin/assemble-distribution.sh;
    # let it through.
    if [ "$H" = "go" ]; then continue; fi

    # Static host dependencies. Hand-written sources under heads/<H>/ may
    # reference hydra-<X> classes at compile time even when X is not in
    # --targets. e.g. heads/java/src/main/java/hydra/Generation.java imports
    # hydra.lisp.* and hydra.typeScript.*, so dist/java/{hydra-lisp,hydra-
    # typescript} must exist before any later phase triggers a heads/java
    # gradle compile (Phase 5 native DSL→JSON, test runs, etc.). The Layer-1
    # assembler is cheap (JSON→target transform, no host compile required)
    # and digest-skips on warm runs, so we always pre-assemble these here.
    #
    # Each host's source set imports five sibling-language packages
    # (verified by grep of heads/<H>/src/main/<H>/): hydra-haskell,
    # hydra-java, hydra-python, hydra-scala, hydra-lisp. The Java head
    # additionally imports hydra-typescript. Listing all five (or six)
    # here ensures any --hosts H bootstrap-demo run finds a fresh
    # dist/<H>/hydra-* regardless of --targets — closing #445.
    case "$H" in
        java)
            STATIC_DEPS="hydra-haskell hydra-jvm hydra-java hydra-python hydra-scala hydra-lisp hydra-typescript"
            ;;
        python)
            STATIC_DEPS="hydra-haskell hydra-jvm hydra-java hydra-python hydra-scala hydra-lisp"
            ;;
        scala)
            STATIC_DEPS="hydra-haskell hydra-jvm hydra-java hydra-python hydra-scala hydra-lisp hydra-typescript"
            ;;
        typescript)
            STATIC_DEPS="hydra-haskell hydra-jvm hydra-java hydra-python hydra-scala hydra-lisp"
            ;;
        *)
            STATIC_DEPS=""
            ;;
    esac
    for dep in $STATIC_DEPS; do
        echo ""
        timed_echo "--- $dep -> $H (host static dep) ---"
        "$HYDRA_ROOT/heads/$H/bin/assemble-distribution.sh" "$dep"
    done

    for T in $TARGETS; do
        # Map target language to its coder package.
        case "$T" in
            haskell)             pkg="hydra-haskell" ;;
            java|python|scala|go|typescript)   pkg="hydra-$T" ;;
            clojure|scheme|common-lisp|emacs-lisp)  pkg="hydra-lisp" ;;
            *)                   die "Internal: no coder package for $T" ;;
        esac
        echo ""
        timed_echo "--- $pkg -> $H ---"
        # Dispatch to host H's assembler so post-processing patches apply.
        case "$H" in
            java|python|scala|typescript)
                "$HYDRA_ROOT/heads/$H/bin/assemble-distribution.sh" "$pkg"
                ;;
            clojure|scheme|common-lisp|emacs-lisp)
                "$HYDRA_ROOT/heads/lisp/bin/assemble-distribution.sh" "$pkg" "$H"
                ;;
            *)
                die "Internal: no assembler for $H"
                ;;
        esac
    done
done

# ────────────────────────────────────────────────────────────────────
# Phase 5: Native DSL→JSON for hydra-java and hydra-python (#344).
# ────────────────────────────────────────────────────────────────────
# Re-generate dist/json/hydra-java/ from the Java DSL sources, and
# dist/json/hydra-python/ from the Python DSL sources. The native
# generators are the SOLE writers of these JSON trees (#344/#346/#370) —
# the legacy Haskell-DSL copies under packages/hydra-{java,python}/
# src/main/haskell/ have been deleted; see the Phase 1 comment above.
# On a warm tree, Phase 1 doesn't touch this JSON at all; this phase is
# what (re)generates it from the native sources.
#
# Diff diagnostic: we snapshot the JSON tree as it was going into this
# phase (from the previous native-generator run, or cold-seeded by
# Phase 1.5), run the native generator, then report the number of files
# that differ (without failing).
#
# Skip when the relevant host is not in HOSTS (the native generator
# needs the host's coder package compiled, which is only built when
# that language is a host).

# Sentinels indicating each native host is fully built (i.e. has the host's
# hydra-<lang> dist with the DSL meta-modules a native DSL→JSON run needs).
JAVA_HOST_SENTINEL="$HYDRA_ROOT/dist/java/hydra-java/src/main/java/hydra/java/dsl/Syntax.java"
PYTHON_HOST_SENTINEL="$HYDRA_ROOT/dist/python/hydra-python/src/main/python/hydra/python/dsl/syntax.py"
# #756: the Scala native DSL -> JSON driver needs dist/scala/hydra-typescript (among
# other dist/scala/hydra-* packages Generation.scala imports unconditionally; see the
# Phase 1.5 cold-start block above) to be assembled BEFORE sbt compiles the driver.
# hydra-typescript is the one most likely to be missing in a scoped sync (it's the only
# one of those packages that Phase 4's STATIC_DEPS list also keys on scala being in
# --hosts specifically, not just LANG_UNION), so it's the sentinel here.
SCALA_HOST_SENTINEL="$HYDRA_ROOT/dist/scala/hydra-typescript/src/main/scala/hydra/typescript/coder.scala"

native_generate_and_report() {
    local lang="$1"        # java | python
    local script="$2"      # bin/generate-hydra-<lang>-from-<lang>.sh
    local sentinel="$3"    # host-built sentinel file
    shift 3
    local extra=("$@")     # extra args (e.g. --pypy)
    local json_dir="$HYDRA_ROOT/dist/json/hydra-$lang/src/main/json"

    if [ ! -f "$sentinel" ]; then
        echo "  skipping: native $lang host not built (missing $sentinel)."
        echo "  hydra-$lang JSON remains as written by the last native-generator run (or Phase 1.5 cold-seed)."
        return 0
    fi
    if [ ! -d "$json_dir" ]; then
        echo "  skipping: $json_dir not present"
        return 0
    fi

    # Phase 5 freshness gate: skip the demo entirely when every input is
    # byte-identical to the last successful run. The demo's outputs are a
    # pure function of the hashed inputs, so a hash match guarantees the
    # current dist/json/hydra-<lang>/ is correct. Set HYDRA_FORCE_PHASE5=1
    # to bypass (e.g. to validate the cached output really is reproducible).
    if [ "${HYDRA_FORCE_PHASE5:-0}" != "1" ]; then
        if python3 "$HYDRA_ROOT/bin/lib/check-phase5-fresh.py" "$HYDRA_ROOT" "$lang"; then
            return 0
        fi
    fi

    local snap_dir; snap_dir=$(mktemp -d)
    cp -R "$json_dir"/. "$snap_dir/"

    "$script" "${extra[@]+"${extra[@]}"}" || native_coder_step_failed "Phase 5 native $lang DSL -> JSON"

    local mismatched=0
    local total=0
    while IFS= read -r f; do
        total=$((total + 1))
        local rel="${f#$json_dir/}"
        if [ -f "$snap_dir/$rel" ] && ! cmp -s "$f" "$snap_dir/$rel"; then
            mismatched=$((mismatched + 1))
        fi
    done < <(find "$json_dir" -type f -name '*.json')

    rm -rf "$snap_dir"

    if [ "$mismatched" -gt 0 ]; then
        echo "  hydra-$lang: native output differs from snapshot on $mismatched/$total JSON files (native is authoritative)."
        # Native overwrote dist/json/hydra-<lang>/, so the downstream
        # dist/<lang>/hydra-<lang>/ is now derived from a stale JSON
        # version. Regenerate it from the native JSON so all downstream
        # state is consistent.
        echo "  hydra-$lang: regenerating dist/$lang/hydra-$lang from native JSON..."
        "$HYDRA_ROOT/heads/$lang/bin/assemble-distribution.sh" "hydra-$lang"

        # Phase 5 runs last, but its output (dist/json/hydra-<lang>/) is an
        # input to the Phase 2 build of dist/haskell/hydra-<lang>/ — the Haskell
        # coder that bootstrap-from-json compiles. The native generators are the
        # sole writers of dist/json/hydra-<lang>/ (#344/#346/#370; see the Phase 1
        # comment above), so a native coder change reaches dist/haskell only if we
        # re-assemble it here from the just-written native JSON; otherwise it lags
        # to the next sync and the CI consistency gate (git diff dist/json
        # dist/haskell) fails.
        #
        # This re-assemble flows through the normal freshness gate: Phase 1's
        # update-json-main now folds the native hydra.<lang>.* source hashes into
        # dist/json/hydra-<lang>/build/main/digest.json (the assembler's input
        # digest), so assemble_check_fresh correctly sees the change and rebuilds.
        # No output-digest force-drop is needed (that was the #400 workaround,
        # now removed — the input digest is honest).
        #
        # NOTE: now that the legacy Haskell DSL copies are gone and Phase 1 never
        # writes hydra.{java,python}.* JSON, there's no producer-ordering conflict
        # left to reconcile — moving this native DSL→JSON step ahead of Phase 2
        # and deleting this re-assemble block is a viable simplification, just not
        # done yet. Left as a future cleanup rather than bundled here.
        #
        # #773: on the Haskell-free fast path, haskell ∉ hosts ∪ targets and the
        # Haskell execs were never built (Phase 0 skipped), so we cannot — and
        # need not — refresh dist/haskell here. The native JSON + dist/<lang>/
        # re-assemble above keep this run's requested cells consistent; the
        # dist/haskell coder mirror simply "lags to the next sync" that includes
        # haskell, exactly the trade-off the NOTE above already contemplates.
        if [ "$HASKELL_FREE_FAST_PATH" = "true" ]; then
            echo "  hydra-$lang: skipping dist/haskell re-assemble (#773 Haskell-free fast path; lags to next haskell-inclusive sync)."
        else
            echo "  hydra-$lang: regenerating dist/haskell/hydra-$lang from native JSON..."
            "$HYDRA_ROOT/heads/haskell/bin/assemble-distribution.sh" "hydra-$lang"
            echo "  hydra-$lang: rebuilding Haskell executables so bootstrap-from-json embeds the new coder..."
            ( cd "$HYDRA_ROOT/heads/haskell" && stack build )
        fi
    else
        echo "  hydra-$lang: native output matches snapshot on all $total JSON files."
    fi

    # Record the input hash so the next sync can skip this demo when
    # nothing relevant has changed.
    python3 "$HYDRA_ROOT/bin/lib/check-phase5-fresh.py" "$HYDRA_ROOT" "$lang" --record
}

# Phase 5 is always run for hydra-java and hydra-python (#344): the native
# generators are the authoritative DSL→JSON path. Phase 1 only writes their
# JSON on a cold-start bootstrap (when no JSON exists). In any warm state,
# native is the only writer — drift from the legacy Haskell DSL is silently
# accepted because the Haskell DSL never runs.
banner1 "Phase 5: Native DSL→JSON for Java/Python coders (#344)"
echo ""
# HYDRA_IN_SYNC tells the generator scripts not to re-invoke sync.sh
# (which would recurse). Standalone invocations of those scripts run
# sync.sh themselves to ensure the cross-language dist trees their
# gradle compile imports from are populated.
export HYDRA_IN_SYNC=1
# Expose the host mode to the Phase 5 freshness gate (check-phase5-fresh.py) so
# a published<->local switch invalidates the cache even when source inputs are
# unchanged. Without this, flipping --local-host on a warm tree would be skipped
# as "fresh" and the native re-export would never actually re-run under the new
# host. Forwarded to the Python driver as a CLI flag below; the Java native pass
# has no published/local switch, so its freshness is mode-independent.
export HYDRA_PHASE5_HOST_MODE="$(python_host_mode)"
# Skip a language's native DSL→JSON pass entirely when that language is
# not requested at all (hosts ∪ targets) — e.g. a TypeScript-only sync
# (--hosts typescript --targets typescript) has no reason to spin up
# Java's full kernel build or Python's pypy driver, and on a tree where
# both heads were built previously the sentinel-based skip alone won't
# catch them. Gate on LANG_UNION, not HOSTS alone (#632 defect A): a
# `--targets python` sync with python absent from --hosts still needs
# this regen to pick up a native-DSL coder change, or dist/json/hydra-python
# silently stays stale.
if grep -qx java <<< "$(printf '%s\n' $LANG_UNION)"; then
    timed_echo "--- hydra-java (native Java DSL → JSON) ---"
    # Forward the sync's host mode to the Java coder driver, exactly as the Python
    # block does below. Without this, `sync.sh --local-host` would leave Phase 5's
    # Java re-export on the published host, defeating --local-host when the published
    # hydra-java jar is incompatible with the current kernel (the #494 FileExtension
    # move and the #467 hydra.core.dsl.lib.* additions are exactly this case).
    JAVA_HOST_MODE_FLAG="--$(java_host_mode)-host"   # per-host: hostOverrides[java]=local OR global --local-host
    native_generate_and_report java \
        "$HYDRA_ROOT/bin/generate-hydra-java-from-java.sh" \
        "$JAVA_HOST_SENTINEL" \
        "$JAVA_HOST_MODE_FLAG"
else
    timed_echo "--- hydra-java (skipped: java not in hosts ∪ targets) ---"
fi
if grep -qx python <<< "$(printf '%s\n' $LANG_UNION)"; then
    timed_echo "--- hydra-python (native Python DSL → JSON) ---"
    # Forward the sync's host mode to the Python coder driver. The wrapper
    # defaults to --published-host; without this, `sync.sh --local-host` would
    # silently leave Phase 5's Python re-export on the published host, defeating
    # the whole point of --local-host (e.g. when the published hydra-python wheel
    # is incompatible with the current kernel — the #370 migration-shim case).
    # The Java block above forwards its host mode the same way (#494).
    PY_HOST_MODE_FLAG="--$(python_host_mode)-host"   # per-host: hostOverrides[python]=local OR global --local-host
    # Use PyPy when available — ~4x faster than CPython.
    if command -v pypy3 >/dev/null 2>&1; then
        native_generate_and_report python \
            "$HYDRA_ROOT/bin/generate-hydra-python-from-python.sh" \
            "$PYTHON_HOST_SENTINEL" \
            "$PY_HOST_MODE_FLAG" --pypy
    else
        native_generate_and_report python \
            "$HYDRA_ROOT/bin/generate-hydra-python-from-python.sh" \
            "$PYTHON_HOST_SENTINEL" \
            "$PY_HOST_MODE_FLAG"
    fi
else
    timed_echo "--- hydra-python (skipped: python not in hosts ∪ targets) ---"
fi
# #509: hydra-scala native DSL → JSON. Writes 4 of 5 source modules byte-identically;
# Coder.json has simplified bodies (pending full translation).
#
# #756: gate on SCALA_HOST_SENTINEL (mirroring JAVA_HOST_SENTINEL/PYTHON_HOST_SENTINEL
# above) so a missing build-input prerequisite (dist/scala/hydra-typescript not yet
# assembled) is reported as a clear skip rather than an sbt compile failure swallowed by
# a bare `||`. The Phase 1.5 cold-start block above now unconditionally re-assembles
# (not just creates-if-missing) every dist/scala/<pkg> Generation.scala needs — including
# this sentinel's package — on every sync where scala is in LANG_UNION, so hitting the
# skip branch here would mean that block's package list has fallen out of sync with
# Generation.scala's imports again (e.g. a new sibling-language import added without a
# matching list update) — not a normal, expected path. With the prerequisite kept fresh,
# a non-zero exit from the driver past this point is a real compile/driver failure (not a
# missing or stale prerequisite) and is NOT swallowed.
if grep -qx scala <<< "$(printf '%s\n' $LANG_UNION)"; then
    timed_echo "--- hydra-scala (native Scala DSL → JSON) ---"
    if [ ! -f "$SCALA_HOST_SENTINEL" ]; then
        echo "  skipping: scala host prerequisite not built (missing $SCALA_HOST_SENTINEL)."
        echo "  hydra-scala JSON remains as written by the last native-generator run (or the Haskell DSL pass)."
    else
        "$HYDRA_ROOT/bin/generate-hydra-scala-from-scala.sh" || native_coder_step_failed "Phase 5 native scala DSL -> JSON"
    fi
else
    timed_echo "--- hydra-scala (skipped: scala not in hosts ∪ targets) ---"
fi
unset HYDRA_IN_SYNC

banner1_done "Sync complete!"
