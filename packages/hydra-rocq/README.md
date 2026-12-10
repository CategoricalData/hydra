# hydra-rocq

Rocq coder for Hydra. Generates Rocq source from Hydra kernel modules.

## Status

Generation-only target. The coder emits Rocq files from kernel JSON; there
is no Rocq-side runtime, harness, or test driver — generated output is
checked by running `rocq compile` against it, not by reproducing the kernel's
test suite in Rocq. Rocq does not currently participate in the
mutual-self-hosting set; it is a downstream emission target only.

## Layout

```
packages/hydra-rocq/
└── src/main/haskell/Hydra/Sources/Rocq/
    ├── Coder.hs          # the main Hydra-to-Rocq translation
    ├── Environment.hs    # supporting DSL helpers for emission
    ├── Generate.hs       # higher-level generation entry point
    ├── Language.hs       # Rocq-specific language metadata
    ├── Manifest.hs       # the hydra-rocq package manifest
    ├── Serde.hs          # Rocq syntax serializer
    ├── Syntax.hs         # AST of a subset of Rocq
    └── Utils.hs          # shared helpers
```

The coder is a "head bud" in the current docs vocabulary: it lives in
`packages/hydra-rocq/` but has no corresponding `heads/rocq/` runtime
directory yet, because the Rocq toolchain itself plays that role at
output-validation time.

## Generating Rocq

The Rocq coder is driven by the standard cross-language generation pipeline.
A scoped sync that emits Rocq:

```bash
bin/sync.sh --hosts haskell --targets rocq
```

(Rocq is currently only a target, never a host, since there is no Rocq
runtime for the kernel.) Output lands in `dist/rocq/`.

## Known limitations

See the open issues tagged with `rocq` and the
[design violations](https://github.com/CategoricalData/hydra/blob/main/docs/recipes/maintenance.md) recipe for
ongoing work. The largest current issue is that some terms emit Rocq
that exceeds reasonable `rocq compile` memory bounds (see #326); the underlying
fix is in the Rocq coder's handling of inner typeLambdas.

## See also

- [Hydra root README](https://github.com/CategoricalData/hydra/blob/main/README.md) — overall project context
- [`packages/hydra-kernel/`](https://github.com/CategoricalData/hydra/tree/main/packages/hydra-kernel) — the kernel that the
  Rocq coder emits
