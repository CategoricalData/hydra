#!/usr/bin/env bash
# Layer 1 transform: JSON -> target language, scoped to a single package.
#
# Usage:
#   transform-json-to-target.sh <target> <pkg> [main|test] [--output <dir>]
#                               [--dist-json-root <dir>] [OPTIONS]
#
# Runs the Haskell bootstrap-from-json exec to generate <target>-language
# sources for <pkg>'s modules. The full per-package JSON universe is loaded
# (so cross-package type references resolve), but only <pkg>'s modules are
# actually written to <output>.
#
# Target must be one of: haskell, java, python, scala, go, clojure, scheme,
#                        common-lisp, emacs-lisp.
#
# Per-target convenience wrappers (transform-json-to-{haskell,java,...}.sh)
# forward to this script.
#
# This is a Layer 1 transform per feature_290_packaging-plan.md:
# stateless, single (package, source-set) pair per invocation.

# --- #814 build-slot guard: this script runs `stack build`/`exec`/`test` directly, so serialize it under the
# shared-~/.stack slot unless already held (reentrant: sync.sh and the other guarded drivers call it). Placed
# before any argument parsing so the ORIGINAL argv is forwarded; help-only invocations skip the slot. ---
if [ -z "${HYDRA_STACK_SLOT_HELD:-}" ] && [ "${1:-}" != "--help" ] && [ "${1:-}" != "-h" ]; then
  exec "$( cd "$( dirname "${BASH_SOURCE[0]}" )/../../.." && pwd )/bin/with-stack-slot.sh" --label "transform-json-to-target.sh" -- "$0" "$@"
fi

set -euo pipefail

if [ $# -lt 2 ]; then
    echo "Usage: $0 <target> <package> [main|test] [OPTIONS]" >&2
    echo "" >&2
    echo "Targets:  haskell, java, python, scala, go, typescript, clojure," >&2
    echo "          scheme, common-lisp, emacs-lisp" >&2
    echo "Packages: hydra-kernel, hydra-haskell, hydra-java, hydra-python," >&2
    echo "          hydra-scala, hydra-go, hydra-lisp, hydra-pg, hydra-rdf" >&2
    echo "" >&2
    echo "Extra args (e.g. --output, --include-tests) are forwarded to" >&2
    echo "bootstrap-from-json." >&2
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

# --source-set test adds --include-tests; main is the default.
TEST_FLAG=""
if [ "$SOURCE_SET" = "test" ]; then
    TEST_FLAG="--include-tests"
fi

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
HYDRA_HASKELL_DIR="$( cd "$SCRIPT_DIR/.." && pwd )"
HYDRA_ROOT_DIR="$( cd "$HYDRA_HASKELL_DIR/../.." && pwd )"

source "$HYDRA_ROOT_DIR/bin/lib/common.sh"

cd "$HYDRA_HASKELL_DIR"

# Ensure the exec is built (fast no-op if already up to date). Capture output
# so a build failure (e.g. a coder DSL source and its generated dist/json
# disagree on a signature) is surfaced instead of silently discarded (#632).
TRANSFORM_BUILD_LOG="$(mktemp)"
if ! stack build hydra:exe:bootstrap-from-json >"$TRANSFORM_BUILD_LOG" 2>&1; then
    echo "transform-json-to-target: stack build failed:" >&2
    tail -30 "$TRANSFORM_BUILD_LOG" >&2
    rm -f "$TRANSFORM_BUILD_LOG"
    exit 1
fi
rm -f "$TRANSFORM_BUILD_LOG"

# Choose load flags based on which package we're scoping to:
#   - Baseline (hydra-kernel/hydra-haskell): always loaded.
#   - Coder packages (hydra-java/python/scala/lisp): loaded via --include-coders.
#   - Other packages (hydra-pg/hydra-rdf/hydra-rocq/hydra-typescript/hydra-ext/
#     hydra-wasm): auto-loaded by bootstrap-from-json based on --package.
# The --package <pkg> flag narrows modsToGenerate to that package and (for
# non-baseline non-coder packages) auto-loads its main+DSL modules.
# #416: the per-package coder-load decision is promoted data
# (hydra.build.publishsets.coderBaselineNames → coder-baseline.json); read it via the
# shared package_requires_coders helper instead of a hardcoded case "$PACKAGE".
# Baseline (hydra-kernel, hydra-haskell) needs nothing; every other package needs
# --include-coders (coder packages themselves + ext/data-domain packages whose modules
# reference coder-package types). An unknown package defaults to needing coders.
if package_requires_coders "$PACKAGE" "$HYDRA_ROOT_DIR"; then
    LOAD_FLAGS="--include-coders"
else
    LOAD_FLAGS=""
fi

# `stack exec` resolves to PATH, which can pick up a stale binary from
# ~/.local/bin/. Invoke the stack-built binary by absolute path to
# guarantee we run the exec that was just rebuilt by `stack build` above.
BOOTSTRAP_FROM_JSON_BIN=$(stack path --local-install-root)/bin/bootstrap-from-json
"$BOOTSTRAP_FROM_JSON_BIN" \
    --target "$TARGET" \
    $LOAD_FLAGS \
    --package "$PACKAGE" \
    $TEST_FLAG \
    "$@" \
    $RTS_FLAGS
