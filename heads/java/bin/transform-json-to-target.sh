#!/usr/bin/env bash
# #459 Layer 1 transform: JSON -> target language, scoped to a single package, via the
# JAVA host. Sibling to heads/haskell/bin/transform-json-to-target.sh, matching its CLI
# contract so assemble-distribution.sh scripts can call either behind --generator-host.
#
# Usage:
#   transform-json-to-target.sh <target> <pkg> [main|test] [--output <dir>]
#                               [--dist-json-root <dir>] [OPTIONS]
#
# Compiles hydra.TransformJsonToTarget (heads/java/target-driver/) against the PUBLISHED
# Java host + every published target-coder artifact from Maven Central, plus the local
# hydra-build overlay (not published; see target-driver/build.gradle) — no local Java
# head build required. This is the #459 counterpart to the Haskell bootstrap-from-json
# exec: one process, invoked per (package, source-set) pair.
#
# Target must be one of: java, python, scala, typescript, clojure, scheme, common-lisp,
#                        emacs-lisp, haskell.
#
# Extra flags forwarded: --include-dsls, --include-tests (test source-set implies this).
#
# Published-host / local-host fallback (#459, mirrors #370's --local-host shim for the
# DSL->JSON path): tries target-driver's PUBLISHED-artifact classpath first. If that fails
# to resolve (e.g. the #417 hostOverrides:local shim blocking a not-yet-republished
# hydra-java version), falls back AUTOMATICALLY to packages/hydra-java's local headsExtras
# classpath — the full local dist/java rollup, same shim :hydra-java:compileHeadsExtrasJava
# already uses for the DSL->JSON path (bin/update-java-json.sh --local-host). Unlike that
# script, no explicit flag is needed here: sync.sh callers don't know or care which mode
# is active, so detection is automatic and the fallback is logged to stderr.
#
# hostOverrides["java"] = "local" (#727/#719 un-red): target-driver's PUBLISHED-artifact
# classpath can resolve FINE yet still be semantically stale (not merely absent). This
# tool's own generic transcription logic -- including hydra.core.print.Core.term's rendering
# of a Literal.decimal, used when baking `expected`-value fixtures into EVERY target's
# generated test file -- comes from the published hydra-kernel/hydra-java 0.17.6 jars,
# which predate #719's printDecimal scale-fidelity fix (BigDecimal("42.0") instead of
# "42" for a scale-0 decimal). This bug shows on EVERY --target (java/python/scala/ts),
# regardless of that target's own hostOverrides entry, because it lives in the JVM
# RUNTIME CLASSES target-driver links against (hydra-kernel/hydra-java), not in any
# per-target coder artifact. So the override key checked here is "java" (this tool's
# own host), not $TARGET -- an explicit hostOverrides["java"]="local" must force the
# local classpath the same way an unresolvable artifact would, so target-driver's own
# runtime dependencies stay in sync with local source instead of a stale publish.

set -euo pipefail

if [ $# -lt 2 ]; then
    echo "Usage: $0 <target> <package> [main|test] [OPTIONS]" >&2
    exit 1
fi

TARGET="$1"
PACKAGE="$2"
shift 2

SOURCE_SET="main"
if [ $# -gt 0 ] && [[ "$1" != --* ]]; then
    SOURCE_SET="$1"
    shift
fi

TEST_FLAG=""
if [ "$SOURCE_SET" = "test" ]; then
    TEST_FLAG="--include-tests"
fi

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
HYDRA_JAVA_HEAD="$( cd "$SCRIPT_DIR/.." && pwd )"
HYDRA_ROOT_DIR="$( cd "$HYDRA_JAVA_HEAD/../.." && pwd )"

DIST_JSON_ROOT="$HYDRA_ROOT_DIR/dist/json"
OUTPUT=""
EXTRA_ARGS=()
while [ $# -gt 0 ]; do
    case "$1" in
        --output) OUTPUT="$2"; shift 2 ;;
        --dist-json-root) DIST_JSON_ROOT="$2"; shift 2 ;;
        *) EXTRA_ARGS+=("$1"); shift ;;
    esac
done
if [ -z "$OUTPUT" ]; then
    echo "Usage: $0 <target> <package> [main|test] --output <dir> [OPTIONS]" >&2
    exit 1
fi

cd "$HYDRA_JAVA_HEAD"

# HYDRA_HOST_VERSION forwards -PhostVersion to target-driver (see its build.gradle),
# pinning the published-host classpath explicitly instead of deriving it from
# hydra.json. Used by the cold-seed path (#703) to bypass a hostOverrides:local
# shim that would otherwise make target-driver's classpath unresolvable. An env
# var (not a CLI flag) so it threads transparently through run_layer1_transform /
# assemble-distribution.sh without changing their argument-forwarding contract.
GRADLE_HOST_PROP=()
if [ -n "${HYDRA_HOST_VERSION:-}" ]; then
    GRADLE_HOST_PROP=(-PhostVersion="$HYDRA_HOST_VERSION")
fi

# hostOverrides["java"] forces the local classpath even when the published artifact
# resolves fine (it may be resolvable yet semantically stale — #727/#719). Checked
# against "java", not $TARGET: this tool's runtime classes (hydra.core.print.Core etc.) come
# from published hydra-kernel/hydra-java regardless of which --target is requested.
#
# Checked UNCONDITIONALLY w.r.t. HYDRA_HOST_VERSION (#761) — NOT gated on it being unset.
# The two concerns are orthogonal: HYDRA_HOST_VERSION pins a version to make the published
# classpath *resolvable* (the cold-seed path, #703); hostOverrides["java"]=local means
# the published classpath is resolvable but *semantically stale* and must not be used
# regardless. Gating this check on HYDRA_HOST_VERSION being empty meant the cold-seed
# path (which always sets HYDRA_HOST_VERSION) silently skipped the override entirely and
# used the published host even when hostOverrides["java"]=local was explicitly set.
#
# Gated on SOURCE_SET=test (#729): the #719 staleness this override guards against —
# hydra.core.print.Core.term's printDecimal rendering "42.0" for a scale-0 literal — only
# manifests in rendered `expected`-value TEST fixtures, never in main-source structural
# generation. Forcing local for `main` too creates a real bootstrap circularity: the local
# headsExtras build compiles packages/hydra-java's FULL main source set (including the
# hydra.sources.java.* DSL-authoring classes, e.g. Language.java), which imports
# hydra.core.model.* from dist/java/hydra-kernel — but on a fresh checkout dist/java/ is
# gitignored and doesn't exist yet, and this main-source seed call is one of the first
# steps that would populate it (seed-dist-haskell.sh, #703).
#
# ALSO gated on HYDRA_HOST_VERSION being unset (#747, re-fix): the #703 cold-seed path
# always sets HYDRA_HOST_VERSION (see its own header comment — "needed only because the
# shim blocks hydra-packages.py's... resolution, not because the cold-seed path itself
# is shimmed"), i.e. that path was always meant to stay on the published host regardless
# of hostOverrides["java"]. #761 removed the HYDRA_HOST_VERSION-empty gate to fix a
# different problem (the override being silently skipped for every OTHER caller) but in
# doing so also made the cold-seed path's test-set call eligible for FORCE_LOCAL — and
# that call's `compileHeadsExtrasJava` task compiles packages/hydra-java's full main
# source set against dist/java/hydra-kernel, which plus the overlay/stack-build chain it
# pulls in, cold-seed has no simple way to pre-populate without reaching back into
# sync.sh's own later-phase machinery (overlay-kernel-runtime.sh, Phase 0's stack build).
# Simplest correct fix, preserving #761's actual intent (every OTHER local-mode caller,
# e.g. a real --local-host sync, still forces local on test): treat HYDRA_HOST_VERSION as
# the unambiguous "this is the #703 cold-seed path" signal and restore its immunity,
# narrowly, rather than trying to make the cold-seed path itself locally-buildable.
OVERRIDE_RAW=$(python3 -c "
import json
try:
    with open('$HYDRA_ROOT_DIR/hydra.json') as f:
        cfg = json.load(f)
    print(cfg.get('hostOverrides', {}).get('java', ''))
except Exception:
    pass
" 2>/dev/null || true)
FORCE_LOCAL=0
if [ "$OVERRIDE_RAW" = "local" ] && [ "$SOURCE_SET" = "test" ] && [ -z "${HYDRA_HOST_VERSION:-}" ]; then
    FORCE_LOCAL=1
fi

# freshen_heads_extras_deps — the local headsExtras build compiles Bootstrap.java
# (and friends) against dist/java/hydra-build as plain source input. Gradle has no
# notion that this source tree can be semantically stale relative to
# dist/json/hydra-build (it only notices ABSENCE, via checkDistJavaKernelPopulated's
# analogous hydra-kernel check). Unlike assemble-distribution.sh's own digest-gated
# regen, nothing here re-checked dist/java/hydra-build freshness, so a warm but
# outdated tree (predating a hydra.build DSL change) would compile successfully
# against the OLD symbol set and any caller expecting the new one (e.g.
# hydra.Bootstrap) failed with "cannot find symbol" rather than a clear staleness
# error (#788). Re-assemble hydra-build first, through the same digest-checked
# assembler every other caller uses (a no-op when already fresh), so both
# compileHeadsExtrasJava fallback branches below compile against a fresh tree.
#
# Skip entirely when dist/haskell/hydra-kernel is absent (the #703 cold-seed
# case): assemble-distribution.sh hydra-build's Layer 1 call is routed by the
# #459 circular-seed guard (assemble-common.sh's run_layer1_transform) through
# generators.bootstrapSeedHost (haskell) — heads/haskell/bin/transform-json-to-
# target.sh — which itself runs `stack build hydra:exe:bootstrap-from-json`
# against dist/haskell/hydra-kernel. During a cold seed, THIS script is one of
# the callers currently seeding that very kernel tree (seed-dist-haskell.sh
# invokes it with --target haskell), so calling the freshener here creates a
# genuine data-dependency cycle: seed dist/haskell/hydra-kernel -> freshen
# dist/java/hydra-build -> stack build needs dist/haskell/hydra-kernel (#788
# regression, reverted from main as 3a1781b2d8 / 36aa572319, caught by CI's
# cold-clone-haskell + haskell jobs — "Could not find module Hydra.Kernel").
# Safe to skip: nothing in the cold-seed path consumes dist/java/hydra-build's
# freshness yet (its only cold-seed reader is this script's OWN classpath
# build, immediately below, for whichever --target was actually requested);
# bin/sync.sh's later Phase 1.5 heal_java_python_native unconditionally
# pre-assembles hydra-build again once the kernel is seeded and a real stack
# build is possible, so the digest gate still applies before anything that
# matters (the hydra-java rollup compile) runs.
#
# #672: hydra-build's Java and Python seeds now go through the published Java target-driver
# (generators.bootstrapSeedHost = java-published), not the Haskell generator, so the cycle above no
# longer exists for this freshener's own call. The skip is kept as is: it is conservative, and changing
# cold-seed behaviour needs a cold-clone CI run to validate.
freshen_heads_extras_deps() {
    if [ "${HYDRA_COLD_SEED_IN_PROGRESS:-}" != "1" ] && [ -d "$HYDRA_ROOT_DIR/dist/haskell/hydra-kernel" ]; then
        "$HYDRA_JAVA_HEAD/bin/assemble-distribution.sh" hydra-build >&2
    else
        echo "transform-json-to-target.sh: dist/haskell/hydra-kernel absent or incomplete" \
             "(cold seed in progress); skipping hydra-build freshen to avoid" \
             "a circular stack build (#788)." >&2
    fi
}

# #768: the local headsExtras fallback needs dist/java/hydra-kernel as input. During a cold seed that
# directory is this step's own (not yet written) output, so the compile cannot succeed and, left alone,
# thrashes for hours before a Gradle OOM. Fail immediately with the actual cause, and bound every local
# compile by a timeout (HYDRA_LOCAL_COMPILE_TIMEOUT, default 30m) so a doomed one can never run for hours.
local_heads_extras_compile() {
    if [ "${HYDRA_COLD_SEED_IN_PROGRESS:-}" = "1" ] && [ ! -d "$HYDRA_ROOT_DIR/dist/java/hydra-kernel" ]; then
        echo "transform-json-to-target.sh: cannot cold-seed: the published hydra-java $HYDRA_HOST_VERSION host"              "does not compile this tree's driver sources (typically a repo-wide rename not yet published),"              "and the local fallback needs dist/java/hydra-kernel, which does not exist on a cold checkout."              "Publish a post-change host and bump hostVersion (docs/release-workflow.md, #768)." >&2
        exit 1
    fi
    # GNU `timeout` is absent on stock macOS; coreutils installs it as `gtimeout`.
    # --foreground keeps gradlew in the caller's process group: otherwise, under a TTY (e.g. tmux),
    # the Gradle client is stopped by SIGTTOU/SIGTTIN on terminal access and the timeout's SIGTERM
    # never lands on the stopped process, so the step hangs forever.
    local timeout_cmd=""
    if command -v timeout >/dev/null 2>&1; then
        timeout_cmd=timeout
    elif command -v gtimeout >/dev/null 2>&1; then
        timeout_cmd=gtimeout
    else
        echo "transform-json-to-target.sh: neither timeout nor gtimeout found;" \
             "running the local headsExtras compile without a time bound." >&2
    fi
    if [ -n "$timeout_cmd" ]; then
        set -- "$timeout_cmd" --foreground "${HYDRA_LOCAL_COMPILE_TIMEOUT:-30m}" ./gradlew
    else
        set -- ./gradlew
    fi
    if ! "$@" --quiet :hydra-java:compileHeadsExtrasJava </dev/null >&2; then
        echo "transform-json-to-target.sh: local headsExtras compile failed or timed out" \
             "(HYDRA_LOCAL_COMPILE_TIMEOUT=${HYDRA_LOCAL_COMPILE_TIMEOUT:-30m}); see #768." >&2
        exit 1
    fi
}

# Compile target-driver against the published host, retrying once: a transient Maven resolution failure must not
# send a cold seed down the local fallback, which a cold checkout cannot build. Gradle's output goes to a log whose
# tail is printed on failure, so an unresolvable classpath can be told apart from a real compile error.
PUBLISHED_COMPILE_LOG=$(mktemp)
trap 'rm -f "$PUBLISHED_COMPILE_LOG"' EXIT
# Retries only resolution failures (Maven Central answers 429 when several CI runs resolve the same artifacts at
# once), with backoff; a compile error fails at once.
published_target_driver_classes() {
    local attempt delay
    for attempt in 1 2 3 4; do
        if ./gradlew --quiet "${GRADLE_HOST_PROP[@]}" -p target-driver classes >"$PUBLISHED_COMPILE_LOG" 2>&1; then
            return 0
        fi
        grep -qE 'Could not (resolve|GET|get resource)|status code (429|5[0-9][0-9])|timed out' "$PUBLISHED_COMPILE_LOG" \
            || break
        [ "$attempt" = 4 ] && break
        delay=$((30 * attempt * attempt))
        echo "transform-json-to-target.sh: published-host resolution failed (attempt $attempt); retrying in ${delay}s." >&2
        sleep "$delay"
    done
    echo "transform-json-to-target.sh: target-driver compile against the published host failed; gradle output:" >&2
    tail -40 "$PUBLISHED_COMPILE_LOG" >&2
    return 1
}

JAVA_CP=""
if [ "$FORCE_LOCAL" = "1" ]; then
    echo "transform-json-to-target.sh: hostOverrides[java]=local;" \
         "using local headsExtras build (published artifact may be stale, not just absent)." >&2
    freshen_heads_extras_deps
    local_heads_extras_compile
    JAVA_CP=$(./gradlew --quiet :hydra-java:printHeadsExtrasRuntimeClasspath | tail -1)
elif published_target_driver_classes; then
    JAVA_CP=$(./gradlew --quiet "${GRADLE_HOST_PROP[@]}" -p target-driver printRuntimeClasspath | tail -1)
elif [ "${HYDRA_TRANSFORM_PUBLISHED_ONLY:-0}" = "1" ]; then
    # Set by transform-json-to-target-published.sh, the hydra-build seed host (#672): the local headsExtras build
    # compiles dist/java/hydra-build, the very tree being seeded, so falling back to it would be circular.
    echo "transform-json-to-target.sh: published-host classpath unresolvable (target-driver," \
         "hostVersion ${HYDRA_HOST_VERSION:-unset}), and this is a published-only seed run; no local fallback." >&2
    exit 1
else
    echo "transform-json-to-target.sh: published-host classpath unresolvable" \
         "(target-driver); falling back to local headsExtras build" \
         "(#417 hostOverrides shim or similar — see #459)." >&2
    freshen_heads_extras_deps
    local_heads_extras_compile
    JAVA_CP=$(./gradlew --quiet :hydra-java:printHeadsExtrasRuntimeClasspath | tail -1)
fi

# -Xss large for deeply nested type inference; -Xmx large for many bindings. Mirrors
# update-java-json.sh's JVM flags for the DSL->JSON path.
java -Xss64m -Xmx8g -cp "$JAVA_CP" hydra.TransformJsonToTarget \
    --target "$TARGET" --package "$PACKAGE" \
    --dist-json-root "$DIST_JSON_ROOT" --output "$OUTPUT" \
    $TEST_FLAG "${EXTRA_ARGS[@]+"${EXTRA_ARGS[@]}"}"
