# Kernel and DSL authoring pitfalls

Known traps when adding primitives, definitions and schema changes. See also [docs/agents/pitfalls.md](../../../../docs/agents/pitfalls.md).

### Primitive registration

A primitive class can exist but be invisible at runtime if it isn't registered
in `Libraries.java` / `Libraries.hs` / `libraries.py` /
`Libraries.scala` / `libraries.clj`.

Two-tier check (post-#156): the **canonical registry** is the
`PrimitiveDefinition` in `packages/hydra-kernel/src/main/haskell/Hydra/Sources/Kernel/Lib/<Sub>.hs`.
The **host-side registries** (e.g. `Libraries.hs` `hydraLib<Sub>` lists)
pair each primitive's universal metadata with a native impl. A primitive
is "unknown" if either:
- The canonical `PrimitiveDefinition` is missing (validator-time error during sync).
- The host registry doesn't bind the name to a native impl (runtime "unknown primitive").

Always check both layers when debugging.

### Primitive definition list alphabetical-order trap

The kernel validator (`hydra.core.validate.packaging`) requires the
`definitions` list in each `Hydra/Sources/Kernel/Lib/<Sub>.hs` module to be
in lexical alphabetical order by primitive name. Numeric suffixes
sort lexically, not numerically: `bigintToInt16` < `bigintToInt32` <
`bigintToInt64` < `bigintToInt8` (because `'1' < '3' < '6' < '8'`).

The validator fails with `definitions out of order: <X> precedes <Y>`.

### Empty `description` field fails the documentation validator

`hydra.core.validate.packaging`'s documentation rule (`checkDefinitionDocumentation`)
flags any `PrimitiveDefinition` whose `description` is the empty string. The
description is a required field on the type but the validator treats `""` as
"undocumented". When using `toPrimitive` or `primNoDef`, always pass a
non-empty description.

### Definition.primitive arm: every Definition consumer needs updating

When adding `DefinitionPrimitive` to the `Definition` union, every site
that does `cases _Definition (var "def") Nothing [...]` with a missing
arm becomes a runtime crash (non-exhaustive pattern). Even with a
`(Just default)` fall-through, semantics are usually wrong for the
primitive arm. Sites to audit in `packages/hydra-kernel/src/main/haskell/Hydra/Sources/`:
`Analysis.hs`, `Environment.hs`, `Generation.hs`, `Validate/Packaging.hs`,
plus `Sources/Test/Generation.hs`. The original kernel migration left
these incomplete and surfaced as a `Non-exhaustive patterns in case`
crash inside `Validate/Packaging.hs:definitionName` during the first
sync after adding the first `hydra.lib.<sub>` module that emitted
primitives.

### `tryIncrementalInference` dirty set must be filtered by `targetMods`

`Hydra.Generation.tryIncrementalInference` takes two `[Module]` arguments:
`universeMods` (full type-resolution context) and `targetMods` (the
modules the caller is authorized to write). The two are not the same —
`update-json-main` deliberately excludes native-owned namespaces from
`targetMods` (currently `hydra.java.*` and `hydra.python.*` per #344;
those are produced by native generators under `bin/generate-hydra-{java,
python}-from-{java,python}.sh`, not by the Haskell DSL).

When extending the dirty-detection logic in `tryIncrementalInference`,
intersect the final dirty set with `targetMods` before partitioning. The
transitive-closure walk over `moduleDependencies` (added in #347) runs
on `universeMods` for correctness — modules outside `targetMods` can be
upstream of dirty modules — but only modules in both the closure *and*
`targetMods` should be re-inferred and re-written. Without this filter,
the legacy Haskell-DSL copies of native-owned packages clobber the
native generators' canonical JSON output on disk.

The `cleanMods` set (modules whose typed JSON is loaded for inference
context) should still span `universeMods \\ dirtyMods` — wider than
`targetMods` — so cross-package type references resolve.

### Schema-extending `hydra.core.packaging.Module` or `Package` ramifies into DSL term sources

`dist/haskell/hydra-kernel/.../Sources/Decode/Packaging.hs` and
`Sources/Encode/Packaging.hs` contain 1500–2000 line nested-AST Hydra
*Term* representations of the per-type encoders and decoders, generated
during a prior `bootstrap-from-json --synthesize-sources` run. They are
imported by `Hydra.Sources.Kernel.Terms.All` as `DecodeModule`/
`EncodeModule` and are part of `kernelTermsModules`, so `update-json-kernel`
infers them every run.

Adding a field to `Module` or `Package` (or reordering) is therefore
*not* a localized change: the new field must be threaded through the
DSL term AST in both files, with carefully-matched paren counts. Worse,
`update-json-kernel` may report success while emitting JSON that doesn't
match the on-disk source schema, because the term-DSL files encode their
own (now-stale) view of the schema.

The `comments`/`metadata` fields were added this way under #402 (now closed), in the
sequence: (1) reorder existing fields, (2) add the field, (3) populate. The takeaway for the
next such change: don't attempt it as a sidecar to unrelated work — the regen pipeline (the
term-DSL Encode/Decode sources above) must be updated in tandem.

### Lazy `readFile` keeps the handle open across a subsequent `writeFile`

Standard Haskell pitfall, but it specifically bit `readPerPackageDigest`
during #347: `readFile` returns a lazy String backed by an open handle,
which isn't closed until the string is fully consumed. If the caller
then immediately calls `writeFile` on the same path, the write fails
with "resource busy (file is locked)".

Fix: force evaluation of the read content before returning, e.g.
`length s \`seq\` return (parse s)`. The `parse` call alone is not
enough — laziness in the parser means the underlying string may not
be fully consumed even after parsing nominally completes.

Affects any `readDigest`/`readPerPackageDigest`/`readDigestV2`-style
function in `Hydra.Digest` that might be followed by `writeFile` to
the same path during a single `update-json-main` run.
