#!/usr/bin/env bash
# #703 bootstrap patch (Step 8, extending-hydra-core.md) for #857's Parameter/Result shape change.
# The PUBLISHED hydra-haskell coder (0.18.1) predates Parameter.name becoming optional and the new
# Parameter.annotations / Result.annotations fields. When the Java-host cold seed of dist/haskell emits a
# primitive signature, it writes `Typing.parameterName = (Model.Name "x")` with no `Just`, and no
# annotations fields at all, so the seeded hydra-kernel fails to compile against its own (current)
# Hydra.Core.Typing. This is the same chicken-and-egg as patch-void-import.sh: nothing can build the local
# host that would emit the right shape without first getting past these files.
#
# The patch wraps each bare parameter name in `Just` and adds `annotations = Nothing` to each Parameter and
# Result record that lacks the field, in every seeded dist/haskell package. It is idempotent and
# self-verifying: records already in the current shape are left alone, so it is a no-op on output from a
# host that knows the new shape. The next GENERATOR_HOST=haskell regeneration overwrites every file it
# touches. See docs/build-system.md for the invariant this documents.
#
# TODO(#857): delete this script and its call sites (bin/sync.sh, .github/workflows/ci.yml) once a
# published host carries the new Parameter/Result shape (0.18.2). Drop the companion shim with it:
# hydra.json's hostOverrides "python": "local" (the published 0.18.1 hydra-python cannot encode an optional
# Parameter.name, so the Phase 1.5 native coder heal must run on the local Python host).
#
# Usage:
#   heads/java/bin/patch-parameter-shape.sh [--repo-root DIR]
set -euo pipefail

SCRIPT_DIR="$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )"
HYDRA_JAVA_HEAD="$( cd "$SCRIPT_DIR/.." && pwd )"

REPO_ROOT="${HYDRA_ROOT_DIR:-}"
while [ $# -gt 0 ]; do
    case "$1" in
        --repo-root) REPO_ROOT="$2"; shift 2 ;;
        --repo-root=*) REPO_ROOT="${1#--repo-root=}"; shift ;;
        *) echo "Unknown argument: $1" >&2; exit 2 ;;
    esac
done
if [ -z "$REPO_ROOT" ]; then
    REPO_ROOT="$( cd "$HYDRA_JAVA_HEAD/../.." && pwd )"
fi

TYPING="$REPO_ROOT/dist/haskell/hydra-kernel/src/main/haskell/Hydra/Core/Typing.hs"
if [ ! -f "$TYPING" ]; then
    echo "patch-parameter-shape.sh: $TYPING not found (did the seed step run first?)" >&2
    exit 1
fi
if ! grep -q 'parameterAnnotations ::' "$TYPING"; then
    echo "patch-parameter-shape.sh: Hydra.Core.Typing has no parameterAnnotations field; nothing to patch."
    exit 0
fi

python3 - "$REPO_ROOT/dist/haskell" <<'PY'
import glob, re, sys

name_re = re.compile(r'^(\s*)Typing\.parameterName = (\(Model\.Name "[^"]*"\)),$', re.M)

def record_end(text, start):
    """The index just past the '}' closing the record whose body starts at `start`."""
    depth = 1
    while depth:
        c = text[start]
        depth += (c == "{") - (c == "}")
        start += 1
    return start

def top_level(body):
    """The record body with nested braces removed, so only its own fields remain."""
    while True:
        stripped = re.sub(r"\{[^{}]*\}", "", body)
        if stripped == body:
            return body
        body = stripped

def add_annotations(text, ctor, field):
    out, last, count = [], 0, 0
    for m in re.finditer(r"Typing\.%s \{\n(\s*)" % ctor, text):
        body = text[m.end():record_end(text, m.end())]
        if ("Typing.%s =" % field) in top_level(body):
            continue
        out.append(text[last:m.end()])
        out.append("Typing.%s = Nothing,\n%s" % (field, m.group(1)))
        last = m.end()
        count += 1
    out.append(text[last:])
    return "".join(out), count

names = params = results = files = 0
for path in glob.glob(sys.argv[1] + "/**/*.hs", recursive=True):
    with open(path) as f:
        text = f.read()
    if "Typing.Parameter {" not in text and "Typing.Result {" not in text:
        continue
    new, n = name_re.subn(lambda m: "%sTyping.parameterName = (Just %s)," % (m.group(1), m.group(2)), text)
    new, p = add_annotations(new, "Parameter", "parameterAnnotations")
    new, r = add_annotations(new, "Result", "resultAnnotations")
    if new != text:
        with open(path, "w") as f:
            f.write(new)
        files += 1
    names += n; params += p; results += r
print("patch-parameter-shape.sh: %d files patched (%d names wrapped in Just, %d Parameter and %d Result "
      "records given annotations)" % (files, names, params, results))
PY
