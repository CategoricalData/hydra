---
name: sync
description: "Run bin/sync.sh to regenerate code across the host × target matrix (default all × all, or a scoped language list). Also covers the per-language wrappers (sync-java, sync-python, sync-haskell, sync-typescript, sync-go, sync-scala, the Lisp dialects, sync-default, sync-bench). Does not run target tests; use the test skill."
---

# Full host × target sync

## When to run

User-invoked. Typical triggers:

- After Haskell source changes that need to propagate to all targets
- Before a release
- After resolving a kernel-types-cache-gap (see the
  "Stale dist/haskell artifacts after
  non-baseline edits" entry in
  [references/pitfalls.md](references/pitfalls.md))

## Procedure

If `the arguments` is empty (no scoping list passed), full all-hosts ×
all-targets:

``bash
bin/sync.sh --hosts all --targets all
``

This is the **full matrix**. Note the asymmetry vs `bootstrap`:
`sync` defaults to `all`; `bootstrap` defaults to the
haskell/java/python triad.

If `the arguments` is a comma-separated language list, apply it to both
hosts and targets (Cartesian):

``bash
bin/sync.sh --hosts the arguments --targets the arguments
``

So `sync` haskell,java` runs `--hosts haskell,java --targets haskell,java`
— four combinations.

## Examples

- `sync` — full matrix
- `sync` haskell,java,python` — bootstrapping triad (use
  `sync-default` for the same triad via a more direct wrapper)
- `sync` haskell` — just regenerate Haskell against Haskell

## Long-running command guidance

A full `bin/sync.sh` matrix can take 30 minutes or more. Capture full
stdout+stderr to a temp file (don't pipe through `grep`/`tail` —
diagnostic context will be lost). Give the user a brief status update
every ~10 minutes.

If sync fails, investigate and fix the root cause, then re-run from
the failing step forward. Don't re-run steps that already succeeded.
Common failures are documented in `docs/troubleshooting.md` and
[pitfalls](references/pitfalls.md).

## Arguments

`[lang1,lang2,...]`

## Per-target and per-host wrappers

Scoped wrappers exist for single-language cases; each is a thin wrapper over `bin/sync.sh`.
Read the matching reference before running one, since each has caveats (what it does not regenerate, whether it runs tests).

| Wrapper | Reference |
|---------|-----------|
| `bin/sync-default.sh` (java/python matrix, Haskell opt-in) | [references/default.md](references/default.md) |
| `heads/haskell/bin/sync-haskell.sh` (Phase 1 only) | [references/haskell.md](references/haskell.md) |
| `bin/sync-java.sh` | [references/java.md](references/java.md) |
| `bin/sync-python.sh` | [references/python.md](references/python.md) |
| `bin/sync-scala.sh` | [references/scala.md](references/scala.md) |
| `bin/sync-typescript.sh` | [references/typescript.md](references/typescript.md) |
| `bin/sync-go.sh` | [references/go.md](references/go.md) |
| `bin/sync-clojure.sh` | [references/clojure.md](references/clojure.md) |
| `bin/sync-common-lisp.sh` | [references/common-lisp.md](references/common-lisp.md) |
| `bin/sync-emacs-lisp.sh` | [references/emacs-lisp.md](references/emacs-lisp.md) |
| `bin/sync-scheme.sh` | [references/scheme.md](references/scheme.md) |
| `bin/sync-bench.sh` (hydra-bench; opt-in, not part of the full sync) | [references/bench.md](references/bench.md) |

None of the wrappers runs target-language tests; use the `test` skill for that.
