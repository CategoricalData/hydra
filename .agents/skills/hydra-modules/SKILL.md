---
name: hydra-modules
description: "Write and validate Hydra modules in the textual .hydra syntax: file layout, reserved words, overlay namespaces, doc comments, the dual-edit rule for modules that still have a Haskell DSL twin, and the commands that check a module. Use when adding or editing any .hydra file, a primitive, or a kernel definition. New code is .hydra, never a host DSL."
---

# Writing and validating `.hydra` modules

New Hydra code is written as textual `.hydra` modules, not in a host DSL (Haskell, Java, Python or Scala).
Read [AGENTS.md](../../../AGENTS.md) first for the rules on what may still be touched in the Haskell DSL.

## Where modules live

- Kernel modules: `packages/hydra-kernel/src/main/hydra/<namespace as path>.hydra`
  (for example `hydra.core.docs` is `.../hydra/core/docs.hydra`). Tests use the same layout, because
  `textualSources` is `all`.
- Other packages opt in through `"textualSources"` in their `package.json`.
- A module with no Haskell DSL twin is listed in `"hydraAuthored"` in the package's `package.json`;
  it also needs the empty registration placeholder described in
  [Textual sources](../../../docs/build-system.md#textual-hydra-sources).
- Nothing under `dist/` is ever edited by hand. The build reads the `.hydra` file; a change made only to a DSL twin
  never reaches it.

## Shape of a module

```
# hydra-syntax: 2
## A one-line module description
module hydra.core.docs

import hydra.core.packaging

## Doc comment for the type
type DocSegment = union{

  ## Doc comment for the variant
  ref: EntityReference,
  text: string}
```

Definitions start with `type`, `term` or `primitive`.
A primitive carries named parameters and doc lines:
`primitive isAlpha (char: int32) : boolean`, with `@param` and `@return` lines in its `##` comment.
The grammar, doc comment rules, imports and file layout are in
[docs/specification/syntax.md](../../../docs/specification/syntax.md) §6;
the learn-by-example version is the
[Textual syntax by example](https://github.com/CategoricalData/hydra/wiki/Textual-syntax-by-example) wiki page.

## Gotchas

- **Reserved words.** Names such as `type`, `term`, `module`, `import`, `record`, `union`, `list`, `map`, `set`,
  `string`, `unit`, `cases`, `unwrap` and the numeric type names cannot be used bare as names;
  write them in backticks. Field labels in record, injection and `cases` positions may be bare.
  The full list is in [syntax.md §2.7](../../../docs/specification/syntax.md).
- **Overlay naming.** Names containing an `overlay.<lang>` segment (`hydra.core.overlay.<lang>.*`,
  `hydra.<pkg>.overlay.<lang>.*`) are host-native source under `overlay/` and never written as `.hydra`;
  every other `hydra.*` name is translingual. See [docs/overlays.md](../../../docs/overlays.md#namespace-convention).
- **Alphabetical order.** Definitions within a module are alphabetical, without exception.
  Record fields and union variants are ordered meaningfully, not alphabetically.
- **Documentation is required.** An empty `description` fails the documentation validator.
- **Fail immediately.** Never write a definition that silently returns a default or swallows an error.

## Idioms

- Model data with records and unions, and let types carry the constraint instead of an ad hoc check
  (a union of the allowed cases rather than a string plus a validity test).
- Copy the import block from an existing module of the same kind and use the standard aliases.
- Find an analogous module and mirror it before inventing structure.
- Read the [Coding style](https://github.com/CategoricalData/hydra/wiki/Coding-style) wiki page before writing.
- Primitives also need registration in each host; see [docs/recipes/adding-primitives.md](../../../docs/recipes/adding-primitives.md).

## Validating a change

1. If the module still has a Haskell DSL twin, edit both sides in the same commit and keep them byte-identical.
   Regenerate the `.hydra` text from the DSL with `heads/haskell/bin/print-hydra-sources.sh <module-name>`
   **before** syncing, since the sync reads `.hydra`.
2. Check identity against the checked-in JSON: `bin/verify-hydra-sources.sh --package <name>`.
3. Regenerate and test with the `sync` and `test` skills. For kernel test modules, also run
   `bin/regenerate-spec.sh --tests` (the `regenerate-spec` skill), which CI gates on.
4. A parse or type error names the module and offset; fix the source rather than the generated JSON.

Known traps are in [references/pitfalls.md](references/pitfalls.md).
