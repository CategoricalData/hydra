# Hydra changelog

All notable changes to the Hydra project are documented in this file.

This changelog tracks changes across all Hydra implementations
(Haskell, Java, Python, Scala, TypeScript, Clojure, Common Lisp, Emacs Lisp, Scheme)
and supporting infrastructure.

The format is inspired by [Keep a Changelog](https://keepachangelog.com/en/1.0.0/)
and [Apache TinkerPop](https://github.com/apache/tinkerpop/blob/master/CHANGELOG.asciidoc).

Pre-1.0 versions are listed below.
Untagged versions correspond to in-repository version bumps that were not pushed as Git tags or Hackage releases;
they are documented here for completeness.

---

## [0.18.2] - 2026-12-14

Syntax release: the `.hydra` textual syntax gets the revised canonical form from [#857](https://github.com/CategoricalData/hydra/issues/857). Built-in type constructors
apply by juxtaposition, sets and maps carry a `set`/`map` head, `given`/`left`/`right` take plain arguments,
primitive signatures are curried, and constraints move to a trailing `where` clause.
Every kernel `.hydra` source is reprinted in the new form.
The parser still accepts the 0.18.1 forms, so most existing files keep working; the exceptions are listed under
Breaking changes, and the [0.18.1 → 0.18.2 migration guide](https://claude.ai/artifact/65YxYRHtjmues853kfLcGf)
walks through them with examples.
The release also brings a type-aware second pass to `.hydra` name resolution, omitted `none` fields, the operator
and destructuring sugar, declaration-order comparison of union values, a VS Code grammar with a bundled language
server, and the Coq-to-Rocq rename.

### Breaking changes

#### `.hydra` syntax

See the [migration guide](https://claude.ai/artifact/65YxYRHtjmues853kfLcGf) for old/new examples of each item,
and for a mechanical migration procedure.

- **Six newly reserved words** ([#857](https://github.com/CategoricalData/hydra/issues/857)): `case`, `class`, `instance`, `kind`, `where` and `with` can no longer be
  used bare as variable names, binders, type variables, type references or the heads of `Name{…}` sugar; the
  parser fails with `reserved word used bare: <word>`.
  Field positions are unaffected (`record{kind: string}`, `Foo{kind = x}` and `Foo/kind` still parse), except a
  bare unit field such as `Color{with}`, which must be backticked.
  Definitions named with these words still parse, but every reference to them must be backticked.
  Rename or backtick (``λ`kind`. … `kind` ``) affected identifiers before reprinting, since the reprint tools must
  parse the file first.
  `lazy` was never reserved in code, despite the 0.18.1 specification listing it, and remains usable as an
  identifier.
- **A leading `∀` in a type definition builds `Type.forall`** ([#857](https://github.com/CategoricalData/hydra/issues/857)): `type Box = ∀a. record{value: a}` now reads
  as a scheme with no variables whose body is `forall a. record{…}`, the same as `type Box = forall a. …` always
  did and as the new `type Box a = …` form.
  In 0.18.1 the `∀` header's variables stayed on the `TypeScheme`.
  No error is raised; only hand-written `type … = ∀…` is affected, since the 0.18.1 printer wrote `forall`.
  A constraint header (`type T = ∀a. (ordering a) ⇒ …`) is kept in the module and printed back, but inference
  ignores it, as it did in 0.18.1: the variable becomes an unconstrained `forall a.`, and nothing fails or warns.
- **A leading `forall` in a term signature opens the type parameters** ([#857](https://github.com/CategoricalData/hydra/issues/857)): `term idf : forall a. a → a = …`
  now reads as type parameter `a`, one parameter of type `a` and result `a`.
  In 0.18.1 only `∀` opened the header, so the same text was a signature with no parameters whose result type was
  `Type.forall(a, a → a)`.
  To keep the old reading, parenthesize: `term idf : (forall a. a → a) = …`.
  Let-binding ascriptions (`x:(…)`) are unchanged: only `∀` opens their header.
- **A trailing `@{…}` in a signature annotates the parameter or result, not its type** ([#857](https://github.com/CategoricalData/hydra/issues/857)): in a term or
  primitive signature, `int32@{tag = "x"} → string` now yields `Parameter{type = int32, annotations = {tag = "x"}}`
  with an unannotated type; a `description` key is lifted into the parameter's or result's description.
  A non-map annotation in that position (`int32@foo → string`) and a non-string `description` are errors.
  An annotation the type continues past, such as `map int32 @{k = v} string`, stays on the type.
  To keep a type annotation, parenthesize: `(int32@{tag = "x"}) → string`; the 0.18.2 printer writes it that way.
  Type definitions and let ascriptions are unaffected.
- **Doc comments: a second prose paragraph is description, not comments** ([#878](https://github.com/CategoricalData/hydra/issues/878)): in a `##` doc block, every line
  before the first `@key` line is now the description, with blank `##` lines kept as paragraph breaks, and
  `EntityMetadata.comments` come only from `## @comment` lines.
  In 0.18.1 the second prose paragraph became `comments`, one entry per line, and later paragraphs were dropped.
  The change is silent: a 0.18.1-printed block such as a description, a blank `##`, a comment paragraph and then
  `## @availableSince 0.15` now reads as a two-paragraph description with `comments = []`.
  Where the paragraph was meant as comments, prefix each line with `@comment ` and drop the blank `##` before the
  key lines.
  A reprint cannot do this for you, because it parses with the new rules first.
- **Missing import aliases are a parse error** ([#884](https://github.com/CategoricalData/hydra/issues/884)): a dotted name whose prefix is the last
  segment of a bare import, such as `math.cos` after `import hydra.core.lib.math`, now fails at parse time with
  `math.cos: no binding; did you mean `import hydra.core.lib.math as math`?`.
  In 0.18.1 the name was kept as the absolute name `math.cos` and failed later as an undefined reference.
  Fix: `import hydra.core.lib.math as math`, or write `cos` or `hydra.core.lib.math.cos`.
  A file that already conformed to the specification (every dependency has an import line) is affected only if
  it used an absolute dotted name for an unimported module whose prefix collides with a bare import's trailing
  segments.
- **Canonical printed form changed** ([#857](https://github.com/CategoricalData/hydra/issues/857)): `hydra.core.print.*` and `print-hydra-sources` now write the 0.18.2
  forms listed under Highlights, and a printed module starts with the comment line `# hydra-syntax: 2`
  (informational; the parser treats it as an ordinary comment and does not check it).
  Tools that compare printed text byte for byte will see different output.
  Output in the new form is **not readable by a 0.18.1 parser**: once a file is reprinted it needs 0.18.2.
  Migration: fix the items above first, then reprint each file's text with the library function
  `hydra.core.print.packaging.reformatModule : string → either string string`, which preserves `#` comments.
  There is no command-line tool for it yet; `print-hydra-sources` and `bin/reprint-hydra-sources.sh` print only
  Hydra's own kernel modules and do not read user files.
  `reformatModule` is context-free (no type environment), so it does not omit `none` fields, does not apply the
  wrapper and injection corrections, and may add import lines for the kernel modules a file depends on; review
  the diff.
  The VS Code extension's Format Document uses the comment-stripping `parseModule` path and so drops hand-written
  `#` comments.
- **Deprecated input forms** ([#857](https://github.com/CategoricalData/hydra/issues/857)): the 0.18.1 spellings `list<T>`, `map<K, V>` (and the other angle-bracket
  constructors), `wrap(T)`, headless `{…}` set and map literals, the parenthesized primitive signature
  `primitive f (p: T) : R` and the `(c) ⇒` constraint header are still accepted in 0.18.2 but are deprecated and
  will be removed in a later release; reprint to adopt the new forms.
  `given(x)`, `left(x)` and `right(x)` are **not** deprecated: they stay valid as a keyword applied to a
  parenthesized argument, and the printer simply writes `given x`, `left x`, `right (f x)`.
- **Printed modules leave out `none` fields** ([#877](https://github.com/CategoricalData/hydra/issues/877)): with a type environment, the module printer omits a record
  field whose value is a bare `none` and whose type is `optional<T>`.
  A reader with the same type environment fills the fields back in; a reader without one gets the record as
  written, minus those fields.
  Only the typed module printer (used by `print-hydra-sources` for the kernel) omits fields; `reformatModule`
  keeps every field.
  To print every kernel field, use `print-hydra-sources --full-fields`.

#### Other breaking changes

- **`hydra.core.typing.Parameter`** ([#857](https://github.com/CategoricalData/hydra/issues/857)): `Parameter.name` is now optional, and `Parameter` and `Result` gain an
  `annotations` field.
  Host-native code that constructs these values directly must be updated.
  Two new packaging validation rules check primitive parameter names: unnamed primitive parameters are an error,
  and a parameter-name mismatch is a warning.
- **Coq is now Rocq** ([#871](https://github.com/CategoricalData/hydra/issues/871)): the `hydra-coq` package is now `hydra-rocq`, its modules move from `hydra.coq.*`
  to `hydra.rocq.*`, the Haskell executable `generate-coq` is now `generate-rocq`, and the `.v` runtime moves
  from `src/main/coq/` to `src/main/rocq/`.
  The package is not published, so only source-checkout users are affected.
- **hydra-build module renames** ([#631](https://github.com/CategoricalData/hydra/issues/631)): `hydra.build.packagingProfile` is now `hydra.build.packaging`, and
  `hydra.build.manifestWriter` is now `hydra.build.manifests`.
- **Union values compare by declaration order** ([#848](https://github.com/CategoricalData/hydra/issues/848)): equality and ordering primitives on every host now order
  union values by the declared order of their variants (via the new `hydra.core.ordering.termOrderKey`), ignore
  annotations at any depth, and store map keys and set elements with their annotations stripped.
  Sets and maps of union values can therefore iterate and print in a different order than in 0.18.1.
- **Stricter type validation** ([#848](https://github.com/CategoricalData/hydra/issues/848)): a deep comparability check rejects function- and effect-bearing types
  (including through named types) as map keys, set elements, and the operands of equality and ordering
  constraints.
  `void` is allowed in `either`, union variants, function codomains and `effect`, and is rejected as an
  `optional` element.
- **`hydra.pg.subtermGraph` encoding changed** ([#864](https://github.com/CategoricalData/hydra/issues/864)): property graphs produced by 0.18.1 differ in shape.
  Edge labels and property keys now use erased steps, so their set is bounded by the schema: collection indexes
  move into an `index` edge property, and edge labels are qualified as `<owner label>.<step>`; ids keep the full
  path.
  Every non-folded subterm now has a containment edge, where 0.18.1 had edges only for variable references.
  A leaf is now any data-like term (literals, unit and collections of them), and it folds into a property of its
  parent unless it is a list, set or map element, which now gets its own vertex.
  Record, wrap and injection vertices are labelled by their nominal type name, not their printed structural type.
  The new `hydra.pg.subtypeGraph` derives the matching property-graph schema.
- **GraphSON 3.0 type names** ([#753](https://github.com/CategoricalData/hydra/issues/753)): extended types use the `gx:` prefix, and the Int64 and Date types are
  written `g:Int64` and `g:Date`; `ByteBuffer` is `gx:ByteBuffer`.
  GraphSON output from `hydra-pg` changes for those types.
- **Cross-host float-to-decimal results** ([#783](https://github.com/CategoricalData/hydra/issues/783), [#819](https://github.com/CategoricalData/hydra/issues/819)): `float32ToDecimal` and `float64ToDecimal` now produce the
  shortest round-trip digits at minimal scale on every host, so some hosts return different decimals (and JSON
  output) than in 0.18.1.

### Highlights

- **Revised textual syntax** ([#857](https://github.com/CategoricalData/hydra/issues/857)). The parser accepts, and the printer writes:
  - built-in type constructors applied by juxtaposition, like any named type: `list int32`,
    `map string (list int32)`, `wrap int32`, `either string int32`;
  - headed collection literals, `set{1:int32, 2:int32}` and `map{"a" = 1:int32}`, with `set{}` and `map{}` as
    the empty forms;
  - keyword constructors applied to a plain argument: `given x`, `left x`, `right (f x)`;
  - curried primitive signatures with optionally named parameters,
    `primitive ifElse : ∀x. (p: boolean) → (t: lazy x) → (f: lazy x) → x`;
  - constraints as a trailing `where` clause,
    `primitive compare : ∀x. (x: x) → (y: x) → Comparison where ordering x`;
  - projection and unwrap paths, `Person/firstName` and `Meters/`;
  - declared type parameters, `type Pair a b = (a, b)`, which mean the same as `type Pair = forall a, b. (a, b)`
    and `type Pair = ∀a, b. (a, b)`;
  - `@{…}` annotations on individual signature parameters and results, with a `description` key lifted into the
    parameter's or result's description.

  Every Unicode token now has a permanent ASCII spelling that the parser accepts everywhere: `\` for `λ`,
  `/\` for `Λ`, `forall` for `∀`, `->` for `→`, `=>` for `⇒`, `.<T>` for `⟨T⟩`, and `!` for `¬`.
  Syntax-revision tests cover the parser and printer, and `docs/specification/syntax.md` and the
  Textual syntax by example wiki page are rewritten for the new forms.
- **Operator, pipeline and destructuring sugar** ([#811](https://github.com/CategoricalData/hydra/issues/811)): parse-only infix sugar for arithmetic (`+ - * /`),
  comparison (`< <= == >= >`), boolean (`&& || !`) and pipelines (`x |> f`), desugared to `hydra.core.lib.*`
  primitive applications.
  Binary operators must be surrounded by whitespace, so `a/b` and `a<b` are not operator expressions.
  Destructuring patterns for pairs and typed records work in `let` and `λ`.
- **Omitted `none` fields** ([#877](https://github.com/CategoricalData/hydra/issues/877)): a record term in a `.hydra` module may leave out its `none`-valued optional
  fields, and the reader fills them in from the record type, as the JSON format does.
  Leaving out a non-optional field is an error that names the field and the record type.
- **Type-aware second pass in `.hydra` name resolution** ([#887](https://github.com/CategoricalData/hydra/issues/887), [#842](https://github.com/CategoricalData/hydra/issues/842)): `parseModules` has parsed in two passes
  since 0.18.1 (first to learn the names each file declares, then each file again against the dependency modules
  plus those stage-one modules, rejecting duplicate module names).
  0.18.2 gives the second pass a type environment (`parseModuleWithTypes`), so wrapper and injection correction
  and `none` filling see every file's types, including types declared in other files of the same call.
  `T{x}` over a wrapper type becomes `wrap(T){x}` before names are resolved, so `x` resolves like any other name.
  Errors carry the path of their source file.
- **VS Code extension and language server** ([#806](https://github.com/CategoricalData/hydra/issues/806), [#836](https://github.com/CategoricalData/hydra/issues/836)): the in-repository extension under `editors/vscode/`
  highlights the 0.18.2 syntax (with frozen 0.18.1 fixtures tested in CI), offers snippets and Lean-style
  `\lambda`-type abbreviations, and bundles a first increment of the new `hydra-lsp` language server for
  diagnostics and whole-document formatting.
  The extension is not yet published to a marketplace; install it from a CI VSIX artifact or a local build.
- **Rocq** ([#871](https://github.com/CategoricalData/hydra/issues/871)): Hydra's Coq support is renamed to Rocq throughout, and the coder now reserves Rocq's keywords,
  requires a declared module outside `hydra.*`, and prefixes record constructors from other namespaces.

### New features

- **Property-graph schemas from type graphs** ([#864](https://github.com/CategoricalData/hydra/issues/864)): `hydra.pg.subtypeGraph` derives a property-graph schema from
  a type graph, as the subtype-graph twin of `hydra.pg.subtermGraph`, with conformance tests and specification.
- **Term unification and modal assertions** ([#713](https://github.com/CategoricalData/hydra/issues/713)): the kernel gains `hydra.core.modal` (types for modally
  qualified assertions), `TermConstraint` and `TermUnificationError`, and term unification over the data
  fragment (`unifyTerms`, `unifyTermConstraints`, `joinTerms`).
- **Staged JSON coder** ([#850](https://github.com/CategoricalData/hydra/issues/850)): `compileEncoder`, `compileDecoder` and `jsonCoder` build a reusable JSON coder per
  type, tested to agree with `fromJson`/`toJson`; the Python `equality.equal` overlay gains a native fast path.
- **Value constraints** ([#734](https://github.com/CategoricalData/hydra/issues/734)): the new `hydra.core.constraints.model` module defines a typed vocabulary for value
  constraints.
- **Declarative package descriptors** ([#851](https://github.com/CategoricalData/hydra/issues/851)): every `package.json` declares its module membership and generation
  profiles; `hydra.build.format` gains module-source and generation-profile types, and `hydra.build.profiles`
  evaluates them; a CI guard checks that each descriptor reproduces its `manifest.json`.
- **Annotation validation** ([#715](https://github.com/CategoricalData/hydra/issues/715), [#872](https://github.com/CategoricalData/hydra/issues/872)): annotation terms on types are validated against the lexical
  environment of their node, and package validation reports these errors for type definitions too.
- **Type source spans** ([#833](https://github.com/CategoricalData/hydra/issues/833)): the textual parser records source spans for type nodes
  (`parseTypeWithSpans`, `hydra.core.positions.spanAtTypePath`), including types embedded in terms.
- **Doc comments** ([#878](https://github.com/CategoricalData/hydra/issues/878)): multi-line field docs and multi-paragraph definition docs round-trip, and
  `EntityMetadata` comments are written as `## @comment` lines (see Breaking changes for the reading rule).
- **Comment-preserving reformat** ([#842](https://github.com/CategoricalData/hydra/issues/842)): the new library function `hydra.core.print.packaging.reformatModule`
  parses a module's text comment-aware and reprints it in the canonical form, keeping `#` comments before term,
  type, `let`, lambda and `case` bodies.
  It is the supported reprint entry point for user `.hydra` files; it is not yet wired into a CLI.
- **Missing import aliases** ([#884](https://github.com/CategoricalData/hydra/issues/884)): a dotted name whose prefix is the last segment of a
  bare import is reported as a missing import alias rather than an unresolved name.
- **Mixed modules** ([#380](https://github.com/CategoricalData/hydra/issues/380)): `generateSourceFiles` prints a module with both type and term definitions once.
- **Checked property-graph schema derivation** ([#898](https://github.com/CategoricalData/hydra/issues/898)): `hydra.pg.subtypeGraph.encodeTypeGraphChecked` derives a
  property-graph schema and fails, naming the definition and path, on function-typed and polymorphic positions and
  on forall variables, instead of producing a partial schema; it has its own section in the subtype-graph spec.
- **Kernel test specification pages** ([#891](https://github.com/CategoricalData/hydra/issues/891)): `bin/regenerate-spec.sh --tests` renders every kernel test module as a
  Markdown page under `docs/specification/tests/`, and CI checks that the checked-in pages are current.
- **`hydra-migrate`** ([#926](https://github.com/CategoricalData/hydra/issues/926)): a migration tool in the `hydra-build` Python package that rewrites `.hydra` sources from
  one Hydra version to another by parsing with the old version, migrating the module JSON and printing with the new
  one. Its first target is 0.18.1 to 0.18.2; every one of the 197 `.hydra` files in the 0.18.1 release migrates and
  reparses to the same module. Run it with `pip install hydra-build` and
  `python -m hydra.build.overlay.python.migrate.cli --from 0.18.1 --to 0.18.2 --check src/` (`--in-place` to
  rewrite). Trailing `# note` comments are dropped with a warning, and output follows the canonical printer.

### Bug fixes

- [#883](https://github.com/CategoricalData/hydra/issues/883): `graphToTermGraph` resolves named types from `schemaTypes`, not `boundTypes`.
- [#853](https://github.com/CategoricalData/hydra/issues/853): `synthesizeType` types type-applied empty leaves from their arguments, so absent optional fields no longer
  fail with "untyped optional none".
- [#854](https://github.com/CategoricalData/hydra/issues/854): `fromJson` names a record decoded through a type application after the applied type, not the wrapper.
- [#740](https://github.com/CategoricalData/hydra/issues/740): `encodeType`/`encodeTypeNamed` wrap nested type-application encoders, mirroring the decoder fix.
- [#711](https://github.com/CategoricalData/hydra/issues/711): a transparent schema alias unifies with its body by expansion, never by binding the alias name, and
  strict hosts no longer eagerly expand a self-referential alias.
- [#842](https://github.com/CategoricalData/hydra/issues/842): `reformatModule` preserves `#` comments before term, type, `let`, lambda and `case` bodies.
- [#763](https://github.com/CategoricalData/hydra/issues/763): `printFloat32`/`printFloat64` print subnormals, negative zero and the exponent boundary consistently on
  the Scala, TypeScript and Scheme hosts.
- [#783](https://github.com/CategoricalData/hydra/issues/783), [#819](https://github.com/CategoricalData/hydra/issues/819): `float32ToDecimal`/`float64ToDecimal` agree across Haskell, Java, Python, TypeScript, Clojure and
  the Lisp hosts (see Breaking changes).
- [#866](https://github.com/CategoricalData/hydra/issues/866): the TypeScript coder types named-type parameters and return types instead of emitting `any`.
- [#865](https://github.com/CategoricalData/hydra/issues/865): the TypeScript bootstrap CLI's fallback library list includes `functions` and `ordering`, and a new check
  keeps each host's fallback list in step with its overlay library directory.
- [#876](https://github.com/CategoricalData/hydra/issues/876): the Python coder escapes docstrings that a raw literal cannot represent.
- [#882](https://github.com/CategoricalData/hydra/issues/882): Python structural comparison orders generated union variants by a coder-emitted `__variants__`, fixing a
  crash on mixed variants of non-kernel unions (which broke SHACL serialization).
- [#879](https://github.com/CategoricalData/hydra/issues/879), [#880](https://github.com/CategoricalData/hydra/issues/880), [#881](https://github.com/CategoricalData/hydra/issues/881): the SHACL coder encodes unit values as typed nodes, requires variant presence on union
  branches with optional or set payloads, handles `decimal` (as `xsd:decimal`), and erases `forall` and
  application types instead of skipping them.
- [#734](https://github.com/CategoricalData/hydra/issues/734): the Java coder emits codecs for wrapper types by eta-expanding point-free bindings, and sizes call sites
  from the eta-expanded form.
- [#846](https://github.com/CategoricalData/hydra/issues/846), [#672](https://github.com/CategoricalData/hydra/issues/672): a missing or stale generated coder copy no longer wedges a worktree; `bin/sync.sh` reseeds absent or
  stale `dist/haskell` packages through the Java seeder and restores committed coder JSON after a failed coder step.
- [#885](https://github.com/CategoricalData/hydra/issues/885): the `sync-haskell.sh` test cache hashes every `dist/haskell` package, so a change confined to an extension
  package no longer skips `stack test`.
- [#789](https://github.com/CategoricalData/hydra/issues/789): `writeModuleJson` and `generateSourcesWithTransform` verify their output, so a truncated write is no longer
  cached.
- [#813](https://github.com/CategoricalData/hydra/issues/813): the Python test runner's benchmark JSON records real per-test outcomes.
- [#897](https://github.com/CategoricalData/hydra/issues/897): the printer backticks name segments that do not start with a letter, so digit-leading names parse back.
- [#857](https://github.com/CategoricalData/hydra/issues/857): a shortened import prefix is a parse-time error, the abutting `a/b` is neither a path nor division, and the
  printer, parser, generated pages and syntax specification agree on annotations, names and declarations.
- [#867](https://github.com/CategoricalData/hydra/issues/867): `verify-json-kernel`/`update-json-kernel` substitute textual sources, so `.hydra`-only kernel definitions are
  no longer reported as drift.
- [#884](https://github.com/CategoricalData/hydra/issues/884): the Java and Python bootstrap drivers no longer apply the overlay redirect to library names inside string
  literals.

### Improvements

- The kernel's documentation and error messages use the `optional`/`given`/`none` vocabulary instead of
  `Maybe`/`Just`/`Nothing`, and "print" instead of "show" ([#401](https://github.com/CategoricalData/hydra/issues/401)).
- The TypeScript host generates modules in one batch, bisecting on failure, instead of rebuilding the codegen
  graph per module ([#820](https://github.com/CategoricalData/hydra/issues/820)).
- Golden-output tests for the Pegasus, C++ and Rust coders, and schema-validity tests for the hydra-ext syntax
  modules ([#816](https://github.com/CategoricalData/hydra/issues/816)).

### Documentation

- New specification chapters ([#886](https://github.com/CategoricalData/hydra/issues/886)): the formal data model (grammars, well-formedness, and types as terms),
  the type system (judgments, inference with elaboration, class constraints, unification and checking), the
  reduction semantics, and encodings with the conformance law; the specification index and validation chapter are
  updated to match. They are drafts, transcribed from the kernel; follow-up work is tracked under [#886](https://github.com/CategoricalData/hydra/issues/886).
- `docs/specification/syntax.md` is rewritten for [#857](https://github.com/CategoricalData/hydra/issues/857): token spellings, the canonical forms, reserved words,
  `where` clauses, the two-pass module read order with its type-aware second pass ([#887](https://github.com/CategoricalData/hydra/issues/887)), and the omitted-field
  rule ([#877](https://github.com/CategoricalData/hydra/issues/877)).
- The Textual syntax by example wiki page uses the new forms throughout.
- The type and primitive specification pages are regenerated in the 0.18.2 notation, and the primitive pages show
  `.hydra` declarations ([#857](https://github.com/CategoricalData/hydra/issues/857)).
- The kernel-change recipe gains a "Ship a JSON migration" step: every breaking kernel change ships a module-JSON
  migration for `hydra-migrate` ([#926](https://github.com/CategoricalData/hydra/issues/926)).
- The [0.18.1 → 0.18.2 migration guide](https://claude.ai/artifact/65YxYRHtjmues853kfLcGf) lists every breaking
  and reprinted `.hydra` form with old/new examples and a mechanical migration procedure.
- The other hand-written specification pages use the 0.18.2 type notation ([#857](https://github.com/CategoricalData/hydra/issues/857)); the data model notes that
  omitted `none` fields are surface syntax ([#877](https://github.com/CategoricalData/hydra/issues/877)); the validation spec covers annotation terms on type definitions
  ([#872](https://github.com/CategoricalData/hydra/issues/872)); the ordering spec covers comparable types, `void` placement and declared variant order ([#848](https://github.com/CategoricalData/hydra/issues/848)).
- A README quick start, getting-started examples fixed against the published 0.18.1 APIs, a corrected
  contributor-setup for fresh clones, and Lisp README pointers to `overlay/` ([#509](https://github.com/CategoricalData/hydra/issues/509)).
- `CONTRIBUTING.md` guides outside contributors and their agents ([#583](https://github.com/CategoricalData/hydra/issues/583)) and mentions the devcontainer, which now
  has default and full tiers matching CI's toolchain ([#895](https://github.com/CategoricalData/hydra/issues/895)).
- Recipes and troubleshooting cover running `print-hydra-sources` (the kernel's own reprint tool) before a sync
  ([#380](https://github.com/CategoricalData/hydra/issues/380)), cold-worktree twin edits ([#887](https://github.com/CategoricalData/hydra/issues/887)), two-pass head changes ([#877](https://github.com/CategoricalData/hydra/issues/877)), Python coder edits ([#882](https://github.com/CategoricalData/hydra/issues/882)) and the
  cold-seed driver retry ([#768](https://github.com/CategoricalData/hydra/issues/768)).

### Internal and build changes

- Haskell-free fast path ([#672](https://github.com/CategoricalData/hydra/issues/672)): non-Haskell syncs skip the Haskell phases when sources are fresh, and
  `hydra-build` is seeded for non-Haskell targets through the published Java target driver.
- Digest and freshness fixes ([#841](https://github.com/CategoricalData/hydra/issues/841)): cache misses name their cause, untested Phase 1 runs are recorded separately,
  and `bootstrap --no-prep` checks freshness instead of re-syncing.
- The agent harness moved to the separate hydra-agents project, consumed as a submodule ([#583](https://github.com/CategoricalData/hydra/issues/583)).
- The cold-seed target-driver compile retries on Maven Central rate limits and caches Gradle dependencies in CI
  ([#768](https://github.com/CategoricalData/hydra/issues/768)); a fast CI gate guards against publish lag ([#737](https://github.com/CategoricalData/hydra/issues/737)); the cold-clone Haskell CI job's timeout is 330 minutes
  ([#592](https://github.com/CategoricalData/hydra/issues/592)).
- The build slot is granted first come, first served ([#672](https://github.com/CategoricalData/hydra/issues/672)).
- `hydra-lsp` is a new, unpublished package with Haskell and TypeScript targets ([#836](https://github.com/CategoricalData/hydra/issues/836)).

## [0.18.1] - 2026-11-20

Textual-sources release: the whole `hydra-kernel` is now authored as textual `.hydra` files, including the
primitive library `hydra.core.lib.*`, and the textual syntax gains the sugar, parsers, and tooling needed to carry it.
Also lands translingual tail-call optimization for the Scala and TypeScript coders, named provisions and
primitive parameter names, the property-graph encoding of term graphs, and a large body of host-specific bootstrap
and CI fixes.

### Breaking changes

- **Type renames** ([#837](https://github.com/CategoricalData/hydra/issues/837)): four types whose variant names clashed with other kernel types are renamed.
  Any code, JSON, or `.hydra` text that names them must be updated.
  - `hydra.core.regex.QuantifierRange` is now `hydra.core.regex.Range`.
  - `hydra.ext.azure.dtld.SchemaPrimitive` is now `PrimitiveSchema`, and `SchemaComplex` is now `ComplexSchema`.
  - `hydra.rust.syntax.TypePath` is now `PathType`.
- **New primitive signature syntax in `.hydra`** ([#837](https://github.com/CategoricalData/hydra/issues/837)): a `primitive` definition names its parameters,
  `primitive ifElse ∀x.(p: boolean, t: lazy x, f: lazy x) : x`, instead of the old arrow chain
  (`primitive ifElse : ∀t. boolean → lazy t → lazy t → t`).
  Parameter and result descriptions move into `@param` and `@return` doc lines.
  The arrow-chain form is for `term` signatures only.
- **Raw `case` keyword is now `cases`** ([#810](https://github.com/CategoricalData/hydra/issues/810)): the textual-syntax case statement keyword matches `Term.cases`.
- **`hydra.core.json.bootstrap` is now `hydra.core.bootstrap`** ([#791](https://github.com/CategoricalData/hydra/issues/791)).
- **`and` and `or` are lazy in their second operand** ([#802](https://github.com/CategoricalData/hydra/issues/802)): both are marked lazy, mirroring `ifElse`, and the
  Java and Python hosts add thunk-accepting overloads.

### Highlights

- **The whole kernel is `.hydra`-sourced** ([#837](https://github.com/CategoricalData/hydra/issues/837), [#711](https://github.com/CategoricalData/hydra/issues/711), [#710](https://github.com/CategoricalData/hydra/issues/710), [#497](https://github.com/CategoricalData/hydra/issues/497)):
  every `hydra-kernel` module, including all `hydra.core.lib.*` primitive modules and the test modules, is sourced from
  `packages/hydra-kernel/src/main/hydra/**/*.hydra`; Phase 1 reads that text instead of the Haskell DSL.
  The Haskell DSL modules remain as a twin that must stay byte-identical (the dual-edit rule).
  `bin/verify-hydra-sources.sh` is the identity guard (it is not run by CI),
  and `heads/haskell/bin/print-hydra-sources.sh` regenerates the text from the DSL.
  A package may textually source only modules it owns.
- **Named primitive parameters** ([#837](https://github.com/CategoricalData/hydra/issues/837)): all 292 primitives print with named parameters and `@param`/`@return`
  descriptions, carried through the kernel metadata.
- **`parseModules`** ([#842](https://github.com/CategoricalData/hydra/issues/842)): `hydra.core.parse.packaging.parseModules` reads `.hydra` text into modules and is the
  supported entry point for downstream code generation from textual sources
  (see `docs/recipes/downstream-codegen.md`).
- **Kernel JSON on the classpath** ([#786](https://github.com/CategoricalData/hydra/issues/786)): the published `hydra-kernel` jar bundles the kernel's JSON modules, so
  Java downstream projects no longer need a source checkout to load the kernel.
- **Tail-call optimization on more hosts** ([#709](https://github.com/CategoricalData/hydra/issues/709)): shared `TcoLoopPlan`/`TcoStep` kernel types and a
  `lowerSelfTailRecursion` pass, consumed by the new Scala (`@tailrec`) and TypeScript lowerings.
- **Named provisions** ([#725](https://github.com/CategoricalData/hydra/issues/725)): primitives and tests carry named requirements and recommendations,
  spec prose is ported into module and primitive metadata, and the generated spec pages render comments and lifecycle.
- **Term graphs as property graphs** ([#738](https://github.com/CategoricalData/hydra/issues/738)): `hydra.pg.subtermGraph` encodes a term graph as a property graph,
  with specification pages (`docs/specification/pg/subterm-graph.md`).

### New features

- **Textual syntax sugar** ([#809](https://github.com/CategoricalData/hydra/issues/809), [#811](https://github.com/CategoricalData/hydra/issues/811)): nominal construction and elimination sugar
  (`record`/`inject`/`wrap {...}`, `project`/`unwrap [...]`), applied `case` sugar, and monadic `do` blocks
  (`do either`, `do list`, `do optional`, `do effect`).
- **Source spans** ([#815](https://github.com/CategoricalData/hydra/issues/815)): the parsers track source offsets and record term spans through the new
  `hydra.core.positions` module; spans are round-trip-exempt surface trivia.
- **Parsers and printers** ([#710](https://github.com/CategoricalData/hydra/issues/710), [#497](https://github.com/CategoricalData/hydra/issues/497)): `hydra.core.parse.core` (term, type, and type scheme parser),
  parse/print for packaging, doc-comment parsing into `EntityMetadata`, and `line:col` parse errors.
  A signature-level `lazy` keyword round-trips `Parameter.isLazy` ([#800](https://github.com/CategoricalData/hydra/issues/800)),
  and raw `cases(...)` accepts the `_` default field ([#822](https://github.com/CategoricalData/hydra/issues/822)).
- **JSON** ([#776](https://github.com/CategoricalData/hydra/issues/776), [#777](https://github.com/CategoricalData/hydra/issues/777)): `JsonWriterOptions` and `printJsonWith` for configurable JSON layout,
  and `\uXXXX` escapes with surrogate pairs in the JSON parser.
- **Error printers** ([#778](https://github.com/CategoricalData/hydra/issues/778)): real printers for inference and extraction errors replace placeholder constants.
- **Spec generator** ([#723](https://github.com/CategoricalData/hydra/issues/723)): the `hydra.RegenerateSpec` driver and `bin/regenerate-spec.sh` now exist,
  and the module-reference pages under `docs/specification/` are generated by them.
  The module reference is still partial (only the primitives and four kernel type modules are covered).
  Primitive pages show named signatures (`isAlpha(char: int32) → boolean`) with Parameters and Returns entries,
  type pages list fields and variants, and headings use local names so in-page links work.
- **Build system in Hydra** ([#788](https://github.com/CategoricalData/hydra/issues/788)): the lib-pass partition (`isLibModule`, `partitionLibModules`) moves into the
  translingual `hydra.build.modules`, consumed by the Java, Scala, and Haskell drivers.
- **Bootstrap matrix** ([#769](https://github.com/CategoricalData/hydra/issues/769)): `docs/bootstrap-matrix.md` persists the N×N cross-host generation matrix.
- **Build slot tooling** ([#730](https://github.com/CategoricalData/hydra/issues/730), [#814](https://github.com/CategoricalData/hydra/issues/814)): `with-stack-slot.sh` gains a second lane, priorities, pinning, and a memory guard,
  and scripts that run bare `stack` re-exec under it.
- **CI** ([#821](https://github.com/CategoricalData/hydra/issues/821), [#700](https://github.com/CategoricalData/hydra/issues/700)): an inference-cost guard (time and peak memory) and a dedicated haskell-tests job.

### Bug fixes

- [#799](https://github.com/CategoricalData/hydra/issues/799): shadow-renaming of variables was decoupled across three layers (`unshadowVariables`,
  `analyzeFunctionTermWithGather`, the Java coder's `dedupBindings`).
- [#803](https://github.com/CategoricalData/hydra/issues/803), [#804](https://github.com/CategoricalData/hydra/issues/804), [#805](https://github.com/CategoricalData/hydra/issues/805): printed import aliases and bare names now round-trip.
- [#798](https://github.com/CategoricalData/hydra/issues/798): a `Term.variable` encodes and decodes as `{"@var": "name"}` at any JSON position.
- [#817](https://github.com/CategoricalData/hydra/issues/817): `printFloat32`/`printFloat64` for subnormals in the Common Lisp, Emacs Lisp, and Clojure hosts.
- [#779](https://github.com/CategoricalData/hydra/issues/779): the Python coder no longer breaks on nested module names.
- [#752](https://github.com/CategoricalData/hydra/issues/752): `PropertyType.required` was hardcoded to true.
- [#751](https://github.com/CategoricalData/hydra/issues/751), [#832](https://github.com/CategoricalData/hydra/issues/832), [#838](https://github.com/CategoricalData/hydra/issues/838): the SHACL serializer emits blank nodes for anonymous shape references, RDF lists for
  `sh:in`/`sh:and`/`sh:or`/`sh:xone`, definition references under `sh:node`/`sh:not`/`sh:and`/`sh:or`/`sh:xone`,
  and qualified value shapes with their counts.
- [#754](https://github.com/CategoricalData/hydra/issues/754): IRI strings are escaped in the rdf4j serializer.
- [#748](https://github.com/CategoricalData/hydra/issues/748), [#781](https://github.com/CategoricalData/hydra/issues/781): `inferInGraphContext` routes through the discharge-and-finalize tail, and
  `inferModules` seeds its graph from both universe and target modules.
- [#764](https://github.com/CategoricalData/hydra/issues/764): `refreshModule` fails loudly on dropped bindings; binding dedup and primitive shadowing are fixed.
- [#649](https://github.com/CategoricalData/hydra/issues/649): the Python coder merges a type and a term that share a module path.
- [#780](https://github.com/CategoricalData/hydra/issues/780): generated Javadoc escapes backslashes and `*/`.
- [#782](https://github.com/CategoricalData/hydra/issues/782): simple Unicode case mapping on the Common Lisp and Emacs Lisp hosts.
- [#775](https://github.com/CategoricalData/hydra/issues/775): `mapSet` is unregistered on hosts that never implemented it.
- [#289](https://github.com/CategoricalData/hydra/issues/289), [#762](https://github.com/CategoricalData/hydra/issues/762), [#801](https://github.com/CategoricalData/hydra/issues/801): stale post-rename paths in the Go overlay imports, the TypeScript bootstrap driver,
  and the Common Lisp and Emacs Lisp test loaders.
- [#741](https://github.com/CategoricalData/hydra/issues/741), [#747](https://github.com/CategoricalData/hydra/issues/747), [#757](https://github.com/CategoricalData/hydra/issues/757), [#771](https://github.com/CategoricalData/hydra/issues/771), [#787](https://github.com/CategoricalData/hydra/issues/787), [#823](https://github.com/CategoricalData/hydra/issues/823), [#831](https://github.com/CategoricalData/hydra/issues/831): sync and cold-seed fixes
  (target assembly order, `hostOverrides` immunity, overlay hashing in the freshness gate, downstream assembly after
  overlay re-apply, the generator stamp's coder-copy component).
- [#736](https://github.com/CategoricalData/hydra/issues/736): CI pins JDK 11 for the Haskell job after `ubuntu-latest` moved to JDK 25.
- [#755](https://github.com/CategoricalData/hydra/issues/755): effects fixes (Type.effect encoder arms, Python `map_list`, Emacs Lisp loading).
- [#812](https://github.com/CategoricalData/hydra/issues/812): the Clojure/Scheme `testEnv` redirect applies to generated test trees only.
- [#768](https://github.com/CategoricalData/hydra/issues/768): the cold-seed driver step fails fast when its local fallback cannot succeed.
- [#825](https://github.com/CategoricalData/hydra/issues/825): `dist/haskell/hydra-kernel` is reseeded when stale relative to `dist/json`.
- [#839](https://github.com/CategoricalData/hydra/issues/839): the assemble freshness gate refreshes a stale input digest after a rebase instead of failing, and never rewrites a current one.
- [#826](https://github.com/CategoricalData/hydra/issues/826): Lisp coders reference nullary effect primitives by call.
- [#827](https://github.com/CategoricalData/hydra/issues/827): overlay variant-order tables are checked against `model.json`.
- [#772](https://github.com/CategoricalData/hydra/issues/772), [#756](https://github.com/CategoricalData/hydra/issues/756): several silent failures in the sync scripts and vitest/Scala drivers now fail loudly.

### Improvements

- Python DSL phantom types are threaded through combinator signatures ([#731](https://github.com/CategoricalData/hydra/issues/731), [#732](https://github.com/CategoricalData/hydra/issues/732), [#818](https://github.com/CategoricalData/hydra/issues/818)).
- Hackage and PyPI batch publish sets are derived from the package registry ([#573](https://github.com/CategoricalData/hydra/issues/573), [#577](https://github.com/CategoricalData/hydra/issues/577)).
- Pre-existing namespace leftovers from the 0.18.0 rename are cleaned up in Lisp, Scala, TypeScript, and Java bootstrap
  drivers ([#767](https://github.com/CategoricalData/hydra/issues/767), [#729](https://github.com/CategoricalData/hydra/issues/729)).
- `/bootstrap`, `/sync-default`, `/test`, and the pre-push gate default to Java and Python, with Haskell opt-in
  ([#773](https://github.com/CategoricalData/hydra/issues/773)); the bootstrap demo holds the build slot only for its own `stack` calls ([#797](https://github.com/CategoricalData/hydra/issues/797)).
- `bin/sync.sh` prints per-phase timing ([#824](https://github.com/CategoricalData/hydra/issues/824)), and the CI Haskell job is split to stay within the runner time limit.
- `with-stack-slot.sh` fails fast on low disk before a build ([#789](https://github.com/CategoricalData/hydra/issues/789)).
- `bin/verify-hydra-sources.sh --dsl` runs the dual-edit guard in reverse, regenerating from the Haskell DSL twins and
  comparing with the committed JSON ([#837](https://github.com/CategoricalData/hydra/issues/837)).
- `docs/hydra-lexicon.txt` prints primitives with named parameters, matching the generated spec pages
  ([#723](https://github.com/CategoricalData/hydra/issues/723)).

### Documentation

- `docs/specification/syntax.md` gains the module-level grammar, doc comments, import aliasing, file layout,
  `@param`/`@return`, and the named-parameter primitive signature.
- The kernel README, `docs/implementation.md`, `docs/build-system.md`, and the test and primitive recipes describe the
  `.hydra` sources and the dual-edit rule.
- The hand-written primitive spec pages use the `hydra.core.lib.*` namespace.
- Recipes and READMEs document the decoder/encoder fixpoint guard ([#760](https://github.com/CategoricalData/hydra/issues/760)), keeping derived modules out of
  re-inference ([#758](https://github.com/CategoricalData/hydra/issues/758)), the hydra-ext coder testing pattern ([#699](https://github.com/CategoricalData/hydra/issues/699)), scripts with no automated caller
  ([#714](https://github.com/CategoricalData/hydra/issues/714)), overlay-versus-prune ordering ([#645](https://github.com/CategoricalData/hydra/issues/645)), the Phase 1 memory envelope ([#592](https://github.com/CategoricalData/hydra/issues/592)),
  and the Rust coder's home in `hydra-rust` ([#382](https://github.com/CategoricalData/hydra/issues/382)).

---

## [0.18.0] - 2026-09-29

Module-naming systematization release: every kernel and package module moves onto a uniform
`hydra.core.*` / `hydra.<pkg>.*` grammar, completing the package ⊃ module ⊃ definition containment
tower. The rename touches every module, definition, and cross-host reference in the codebase; this
release exists primarily to ship it as its own coordinated batch. Also lands the translingual regex
primitive pipeline and several silent-correctness fixes in the coder layer.

### Highlights

- **Module-name grammar systematization** ([#729](https://github.com/CategoricalData/hydra/issues/729)):
  every `hydra.*` module renamed onto a uniform package-derived prefix — kernel modules move to
  `hydra.core.*`, package modules to `hydra.<pkg>.*` — closing the long-standing inconsistency where
  a package name had no structural relationship to the module names it contained. The rename spans
  every host (Haskell, Java, Python, Scala, TypeScript, all four Lisp dialects) and required fixing
  stale namespace references, overlay-directory paths, and `hostOverrides` shims across every driver
  and bootstrap script that had hardcoded the old grammar. Further consolidation (a structurally
  enforced package↔prefix law) is tracked for 0.18.1. The kernel package itself is still published as
  `hydra-kernel` (its modules are under `hydra.core.*`); the `hydra-core` package rename #729 called for
  is under review because that name is taken on PyPI and npm
  ([#770](https://github.com/CategoricalData/hydra/issues/770)).
- **Translingual regex primitives** ([#603](https://github.com/CategoricalData/hydra/issues/603)):
  `hydra.lib.regex` primitives (`find`, `findAll`, `matches`, `replace`, `replaceAll`, `split`) now run
  every pattern through the shared `hydra.regex` parse/print pipeline instead of handing raw pattern
  strings to each host's native engine, so a pattern means the same thing on every host. Includes a
  host-independent conformance suite and a leftmost-longest alternation fix in the PCRE/POSIX printers.
- **Silent-corruption fixes across the coder layer**
  ([#744](https://github.com/CategoricalData/hydra/issues/744),
  [#765](https://github.com/CategoricalData/hydra/issues/765),
  [#649](https://github.com/CategoricalData/hydra/issues/649)): fixed data-corrupting bugs in the
  JSON-Schema/Avro/GraphQL/GraphSON/Protobuf coders (extended integer widths, map-key handling), the
  kernel's encode/decode generators (reversed type-parameter order on 2+-param polymorphic types), and
  the Python coder (silently dropping a module's types when types and terms share a file path).
- **Specification-docs generator, kernel side** ([#723](https://github.com/CategoricalData/hydra/issues/723)):
  a new metadata-only doc coder (`generateModuleDoc`) and `hydra.markdown` model, the translingual core
  for generating the module-reference pages under `docs/specification/`. *Erratum:* the Java driver that
  `bin/regenerate-spec.sh` invokes (`hydra.RegenerateSpec`) did not ship in 0.18.0, so the pages are still
  hand-maintained; the driver is pending under #723.

### New features

- **[#603](https://github.com/CategoricalData/hydra/issues/603)** host-independent regex conformance
  suite covering the minimal-core grammar (literals, classes, quantifiers, alternation, anchors,
  grouping) across all 9 hosts.
- **[#723](https://github.com/CategoricalData/hydra/issues/723)** `hydra.markdown` type module and
  `generateModuleDoc`, the metadata-only doc coder intended to back self-generated spec pages.
- **[#382](https://github.com/CategoricalData/hydra/issues/382)** the Rust coder is split out of
  `hydra-ext` into its own first-class `hydra-rust` package.

### Bug fixes

- **[#744](https://github.com/CategoricalData/hydra/issues/744)** silent data corruption in
  JSON-Schema/Avro/GraphQL/GraphSON/Protobuf coders for extended integer widths and map-key handling.
- **[#765](https://github.com/CategoricalData/hydra/issues/765)** kernel encode/decode generators
  emitted reversed type-parameter order for 2+-param polymorphic types.
- **[#649](https://github.com/CategoricalData/hydra/issues/649)** Python coder silently dropped a
  module's types when types and terms targeted the same output file path.
- **[#572](https://github.com/CategoricalData/hydra/issues/572)** TypeScript kernel-JSON test
  bridge's compact-form decode heuristic mishandled nullary union arms.
- **[#761](https://github.com/CategoricalData/hydra/issues/761)** cold-seed generation ignored
  `hostOverrides.java=local`, silently pulling the published Java host jar instead.
- **[#736](https://github.com/CategoricalData/hydra/issues/736)** Java build now pins JDK 11 via a
  Gradle toolchain block, instead of depending on ambient `JAVA_HOME`.

### Improvements

- **[#327](https://github.com/CategoricalData/hydra/issues/327)** new `hydra.diff` schema-diff type
  module; `Term.Inject` comparison is now by variant name.
- **[#573](https://github.com/CategoricalData/hydra/issues/573)** per-registry publish sets (Hackage,
  Maven, PyPI, npm) are now derived from the package registry itself instead of 13 hand-maintained
  lists — closes a recurring class of silent release-time drift.
- **[#735](https://github.com/CategoricalData/hydra/issues/735)** cross-host decimal-scale test
  filtering now driven by a translingual `scaleDistinct` capability tag instead of hand-copied
  per-host skip lists.

### Documentation

- **[#655](https://github.com/CategoricalData/hydra/issues/655)** documented the overlay-emission
  "implementation wins" decision for bare primitive references (`docs/overlays.md`).

---

## [0.17.7] - 2026-09-14

Correctness-hardening point release on the 0.17.x line, consolidating the 0.17.6 breaking batch. It
closes a family of silent cross-host correctness bugs in the equality, ordering, integer-narrowing
and string primitives, and adds the systematic test coverage that exposed them. No kernel-surface
breaking changes.

### Highlights

- **Silent-wrong primitives corrected across hosts**
  ([#745](https://github.com/CategoricalData/hydra/issues/745),
  [#742](https://github.com/CategoricalData/hydra/issues/742)): new shared cross-host fixtures
  uncovered ~a dozen primitives (`equal`/`compare` on collections, float equality, `bigintToIntN`
  narrowing, `parseUint*` bounds, astral-plane string ops) that returned wrong results on one or more
  non-Haskell hosts while appearing to pass. All are now correct and verified per-host against the
  Haskell reference oracle.
- **Systematic test-coverage hardening**
  ([#749](https://github.com/CategoricalData/hydra/issues/749)): new kernel coverage for previously
  untested primitive behavior (equality/ordering collection depth, `notEqual`, `functions.const`/`flip`),
  which drove wiring those primitives into every host's default-implementation fallback.
- **Scale-preserving decimals across every lossy-double host**
  ([#727](https://github.com/CategoricalData/hydra/issues/727),
  [#719](https://github.com/CategoricalData/hydra/issues/719)): `Literal.decimal` gains a real
  scale-preserving representation (coefficient + scale) in the Scheme, Emacs Lisp, Common Lisp and
  TypeScript runtimes and coders, and the generated `Literal.Decimal` `equals`/`compareTo` on Java,
  Python and Scala stop ignoring scale. The `scaleDistinctTestNames` skip list — which had been
  masking the gap on five hosts — is deleted, so decimal scale is now verified everywhere rather
  than excused.

### Bug fixes

- **[#745](https://github.com/CategoricalData/hydra/issues/745)** silent-wrong equality/ordering,
  `bigintToIntN` narrowing, `parseUint32/64` bounds, and astral-plane `charAt`/`splitOn`/`compare`
  across the eight non-Haskell hosts.
- **[#742](https://github.com/CategoricalData/hydra/issues/742)** structural `equal`/`compare` on
  maps, sets and nested decimals no longer falls back to scale-blind or print-based comparison
  (including a hand-inlined Scala primitive that shadowed the overlay fix).
- **[#743](https://github.com/CategoricalData/hydra/issues/743)** kernel JSON decoder now rejects an
  `Either` object carrying both `left` and `right` keys instead of silently resolving one arm.
- **[#740](https://github.com/CategoricalData/hydra/issues/740)** the recursive parametric union decoder
  now emits an explicit type application instead of an untyped lambda, so recursive parametric-union
  types generate and compile on the Java host; also fixes `update-json-kernel` reconcile to build a
  complete inference universe so drifted kernel modules re-infer.
- **[#720](https://github.com/CategoricalData/hydra/issues/720)** Python's
  `hydra.lib.equality`/`ordering` did not satisfy IEEE `totalOrder` for floats, mis-ordering `NaN`
  and signed zero.
- **[#722](https://github.com/CategoricalData/hydra/issues/722)** two `kernelDefaultCoreProfile`
  correctness defects: rule ids that referred to rules no longer present, and a stubbed
  `isValidName` that accepted every name.

### Improvements

- **[#749](https://github.com/CategoricalData/hydra/issues/749)** `notEqual`/`const`/`flip` wired
  into each host's `#609` default-implementation fallback; orphaned Avro coder test suite recovered.
- **[#730](https://github.com/CategoricalData/hydra/issues/730)** a shared `~/.stack` build slot
  (`bin/with-stack-slot.sh`) replaces the pgrep slot mechanic, serializing concurrent GHC builds
  across the fleet behind a real mutex. The wrapper is now portable to macOS: `flock(1)` is
  util-linux and absent there, so it is emulated via Perl's `flock()` where missing, and the
  GNU-only `date -Is`/`date -d` calls are replaced with portable equivalents. Its bypass path also
  no longer re-execs forever. Without these, every entry point that routes through the slot —
  `bin/sync.sh`, `bin/test.sh`, `bin/run-bootstrapping-demo.sh` and `bin/prepare-release.sh` —
  failed immediately on macOS.
- **[#600](https://github.com/CategoricalData/hydra/issues/600)** the five published TypeScript
  packages are subpath-import-only (uniform export surface).
- **[#716](https://github.com/CategoricalData/hydra/issues/716)** `hydra.paths` reshaped onto the
  term-graph model (`TermGraph`/`TypeGraph`), aligning path steps with the term and type grammars
  and adding the link view of a graph; `mapKey`/`mapValue` collapse into a single `mapEntry` step.
- **[#701](https://github.com/CategoricalData/hydra/issues/701)** module cache freshness is now a
  Merkle hash over each module's dependency closure, so a change deep in the closure correctly
  invalidates dependents.
- **[#559](https://github.com/CategoricalData/hydra/issues/559)** host-agnostic build: the
  remaining hand-coded host build logic is promoted into `hydra.build.*`, with Java as the
  definitive second host.
- **[#721](https://github.com/CategoricalData/hydra/issues/721)** `checkNestedModuleNames` packaging
  check enforces the module-namespace no-prefix rule.

### Documentation

- **[#508](https://github.com/CategoricalData/hydra/issues/508)** de-Claude-speak documentation pass:
  style-guide section added, stale paths and dead links repaired, agent-operations wiki pages moved
  into `claude/`, and a `getting-started.md` guardrail against re-adding a TypeScript root export.

## [0.17.6] - 2026-08-30

Point release on the 0.17.x line, and the last backward-incompatible batch before the 1.0 surface
freeze. Five kernel-surface changes land together as the "0.17 breaking batch":
`null` becomes `isEmpty`, `read*`/`show*` become `parse*`/`print*`, `TypeScheme.constraints` and
`TypeVariableConstraints.classes` change shape, and the constructor primitives are finalized.
Alongside them, a genuine soundness gap in type inference is fixed — class constraints now propagate
through function-domain positions — and the cold-seed path is rebuilt on the Java host so that
breaking core-type changes are no longer structurally impossible to bootstrap.

**Backward-incompatible.** All five surface changes below alter the published kernel. Code written
against 0.17.5 must be updated:

- **[#682]** `hydra.lib.{lists,sets,maps,strings}.null` -> `.isEmpty`.
- **[#691]** the `read*`/`show*` family -> `parse*`/`print*`.
- **[#683]** `TypeScheme.constraints`: `optional<map>` -> plain `map`.
- **[#685]** `TypeVariableConstraints.classes`: `list` -> `set`.
- **[#687]** constructor primitives finalized: `lists.pure` is removed; `optionals.given`,
  `eithers.left`/`right` and `pairs.pair` are added.

[#682]: https://github.com/CategoricalData/hydra/issues/682
[#683]: https://github.com/CategoricalData/hydra/issues/683
[#685]: https://github.com/CategoricalData/hydra/issues/685
[#687]: https://github.com/CategoricalData/hydra/issues/687
[#691]: https://github.com/CategoricalData/hydra/issues/691

### Highlights

- **Class constraints propagate through contravariant positions**
  ([#702](https://github.com/CategoricalData/hydra/issues/702)): inference silently dropped a class
  constraint when the constrained type variable was bound through the **domain** (input) position of a
  higher-order function argument, while transferring it correctly in output positions — a real soundness
  gap in the type checker. It had been papered over twice by freezing `encodeMap`/`encodeSet` to
  monomorphic `Int`. Both freezes and the [#554](https://github.com/CategoricalData/hydra/issues/554)
  `toPrimitive` stopgap are now removed, the definitions re-polymorphized, and a domain-position
  regression test added. A `sets.filter` overlay lands across Java, Python, Scala, TypeScript and the
  Lisp dialects as its first consumer.
- **Cold-seed rebuilt on the Java host**
  ([#703](https://github.com/CategoricalData/hydra/issues/703)): CI's cold-seed steps compiled HEAD's
  kernel `Types` source against the *published* Hackage `hydra-kernel`, which is sound only for additive
  changes and structurally impossible for any breaking core-type-shape change — the root of a recurring
  red-CI class (#500, #608, #617, #417, #683). The Haskell cold-seeder (`ColdSeedMain`, `typesmods/`,
  Check-2) is deleted and replaced by a data-driven Java-host schema-walking seed
  (`seed-dist-haskell.sh`), which decodes `dist/json` and emits Haskell text without ever linking
  HEAD types against a published kernel.
- **`hydra.paths` completed** ([#716](https://github.com/CategoricalData/hydra/issues/716)):
  the step unions are realigned with the `hydra.core` term and type grammars — missing variants
  added (`annotatedAnnotation`, `eitherLeft`/`eitherRight`, `effect`), undirected steps given a
  direction, and variants named after retired constructors renamed. `hydra.print.paths` is rewritten
  as serialization-only (printers, parsers and a round-trip law), and the graph view moves to a new
  `hydra.shredding` module (`shredGraph`/`shredTerm`/`shredSchema`), which the Graphviz coder now
  consumes.
- **`hydra.lib.ordering` is genuinely structural on every host**
  ([#718](https://github.com/CategoricalData/hydra/issues/718)): the Java, Python and Scala overlay
  implementations fell back to comparing *printed strings* for non-literal and mixed-variant terms,
  contradicting the normative `ordering-and-equality.md` (records field-by-field in declaration
  order, unions by declared-variant order then payload, wrappers by wrapped value, decimals by
  numeric value then scale — with no print-based fallback anywhere). All three are now structural;
  Java delegates to the generated `compareTo`.
- **Bash driver-layer audit** ([#714](https://github.com/CategoricalData/hydra/issues/714)):
  a prerequisite to the remaining #416 promotion. Six dead build scripts superseded by
  `transform-json-to-target.sh` are deleted, and the #608 oil-and-water and #540 header-idempotency
  regression harnesses are wired into `test-regressions.sh`.

- **Backward-compatibility and deprecation policy**
  ([#676](https://github.com/CategoricalData/hydra/issues/676)): adds the normative spec chapter defining
  what "compatible" means after 1.0 — the additivity calculus, the deprecation/rename mechanism, and
  enforcement. `LifecycleInfo.deprecatedSince` moves from defined-but-unused to populated on **32**
  kernel primitives slated for 0.18 deprecation, via a new `deprecatedSince` DSL helper.
- **Effect-sequencing contract specified and tested**
  ([#675](https://github.com/CategoricalData/hydra/issues/675)): `hydra.lib.effects` carries a sequencing
  contract — effects composed in a specified order, exactly once each, with `bind`'s continuation deferred
  until the prior effect has run. On the lazy Haskell host this falls out of the evaluation model; on the
  eight eager hosts it depended entirely on each hand-written interpreter. The obligations are now written
  into `effects.md` and backed by ordering-observation tests for `bind`/`foldList`/`mapList`/`mapOptional`.
- **Non-GC memory-discipline investigation**
  ([#678](https://github.com/CategoricalData/hydra/issues/678)): Hydra's data model says nothing about
  allocation, freeing, or ownership, which is what gates Swift, Rust, C++ and C as runtime hosts. This
  investigation delivers per-language verdicts plus leak-free proof-of-concept implementations — Rust
  (`Box` structural ownership), C++ (`unique_ptr` + arena) and C (arena), all ASan/LSan-clean on
  construct-and-drop of a recursive `Term` — and an airtight analysis of Swift's class-forcing requirement.
- **Build system promotion continues** ([#416](https://github.com/CategoricalData/hydra/issues/416)):
  adds `hydra.build.Registry`, which models per-language build identity as data (name / coder package /
  family) with per-script scope lists. `syncMatrix` and `langExpansion` are rewired onto it, and the
  hardcoded language lists in the test and bench scripts are retired in favour of a generated
  `languages.json`. Later in the cycle: `publishsets.reverseDepClosure` and
  `publishsets.requiresCoders` promote reverse-dependency propagation and per-package coder-loading
  into data, an `expected-libraries.json` artifact lets the Common Lisp and Emacs Lisp harnesses
  fail fast on a missing `hydra.lib`, and a host-independent `apply-assembly-plan.sh` executor
  (with a conformance test) takes over the Java `assemble-distribution` Step 0.
- **Serialization specification chapter**
  ([#674](https://github.com/CategoricalData/hydra/issues/674)): documents serializability, the
  encode/decode contract, and the round-trip law; `isSerializable` now forbids `void`
  ([#690](https://github.com/CategoricalData/hydra/issues/690)), and `hydra.lib.functions.absurd` is added
  as the void eliminator ([#684](https://github.com/CategoricalData/hydra/issues/684)).

### Bug fixes

- **Hoisting silently produced terms with free variables**
  ([#717](https://github.com/CategoricalData/hydra/issues/717)):
  `augmentBindingsWithNewFreeVars` returned a binding *unchanged* when a captured variable had no
  type in the context, yielding a top-level binding with free variables — a term valid before
  hoisting and invalid after, produced with no error. It is now total and fails loudly, per the
  kernel's fail-immediately rule.
- **TypeScript `div`/`mod` used truncating semantics**
  ([#677](https://github.com/CategoricalData/hydra/issues/677)): corrected to floor/Knuth division via
  shared bigint helpers, with an `Optional` codomain; the dead `maybeDiv`/`maybeMod` are deleted and an
  emitted-path test added.
- **Overlay lag behind the `null` -> `isEmpty` rename**
  ([#682](https://github.com/CategoricalData/hydra/issues/682)): the Java, Python, Scala, TypeScript and
  Lisp overlays each kept a stale spelling (`isEmpty_`, a half-renamed Python `null` impl, and Lisp
  camelCase where the coder emits snake_case), breaking generation until reconciled.
- **`check-haskell-def-completeness` could not resolve qualified assembly references**
  ([#683](https://github.com/CategoricalData/hydra/issues/683)), surfaced once the #703 cold-clone path
  began reaching the check.
- **Void-typed definitions leaked into DSL-ref generation**
  ([#684](https://github.com/CategoricalData/hydra/issues/684)): `absurd` and friends are now excluded
  across all hosts.
- **Scheme bootstrap loader gaps** ([#641](https://github.com/CategoricalData/hydra/issues/641)):
  missing `functions.scm`/`ordering.scm` in the native-lib load list, missing defaults in the def-module
  load list, and a guile-only import allowlist.
- **Bootstrap diff detail was swallowed** ([#671](https://github.com/CategoricalData/hydra/issues/671)):
  now persisted to `<run>/<path>.diff`, with `compare_output`'s return value no longer discarded.
  Separately, `compare_output` mis-derived the `src/main` vs `src/test` root per file
  ([#706](https://github.com/CategoricalData/hydra/issues/706)).
- **Nested duplicate output path** ([#664](https://github.com/CategoricalData/hydra/issues/664)) from
  `hydra-kernel` being hardcoded into `defaultOutput`.
- **Bootstrap codegen exceptions hid their stack traces**
  ([#707](https://github.com/CategoricalData/hydra/issues/707)) in `bootstrap.ts`.

### Release tooling

- `bin/check-release-env.sh` ([#704](https://github.com/CategoricalData/hydra/issues/704)) adds a
  publish-time toolchain preflight, after JDK- and twine-version problems cost real time at 0.17.5.
- The TypeScript head's node floor is lowered to `^18.0.0 || >=20.0.0`, the true vitest constraint
  ([#708](https://github.com/CategoricalData/hydra/issues/708)).
- Hydra does not create GitHub Releases; the detached `.asc` signature stays in `release-artifacts/`
  until [#441](https://github.com/CategoricalData/hydra/issues/441)
  ([#508](https://github.com/CategoricalData/hydra/issues/508)).

### Known issues

- The `hostOverrides` shim is pinned to `{java: local, python: local}` for the duration of the breaking
  batch, since the new kernel surface is by definition absent from published 0.17.5. It must be retired
  once 0.17.6 is visible in Maven Central and PyPI
  ([#508](https://github.com/CategoricalData/hydra/issues/508)).
- **`hydra-ext` does not ship to Maven Central for Java**, as in 0.17.4 and 0.17.5: the Java coder's
  visitor-pattern inner interface still collides with an enclosing type named `Visitor`
  ([#643](https://github.com/CategoricalData/hydra/issues/643)), so the package does not compile for
  that target. It publishes to Hackage and PyPI as usual.
- The breaking batch leaves three deliberate 0.18 tails, each separately tracked:
  `effects.pure` is retained provisionally pending a name decision
  ([#688](https://github.com/CategoricalData/hydra/issues/688)); the `printable` type class that would
  promote the print/parse convention into enforced dispatch awaits
  [#497](https://github.com/CategoricalData/hydra/issues/497); and the literal conversion lattice is
  gated on [#129](https://github.com/CategoricalData/hydra/issues/129) via
  [#689](https://github.com/CategoricalData/hydra/issues/689). Anticipated `TypeClassConstraint`
  variants remain open as [#686](https://github.com/CategoricalData/hydra/issues/686) — the `set`
  element type must stay orderable as variants are added.

---

## [0.17.5] - 2026-08-19

Point release on the 0.17.x line. Two language-surface changes lead: sum-type eliminators unify on
`match` (scrutinee-first), and the primitive set is tentatively finalized — `strings.lines`/`unlines`
are removed in favour of `hydra.formatting` term helpers. A symlink-aware filesystem family lands
across all ten hosts, and Hydra's own build system continues its migration into Hydra.

**Backward-incompatible.** The `cases` -> `match` rename and the `strings.lines`/`unlines` removal
both change the published kernel surface. Code written against 0.17.4 that uses `Optionals.cases`
or `strings.lines`/`strings.unlines` must be updated.

### Highlights

- **Sum-type eliminators unify on `match`** ([#615](https://github.com/CategoricalData/hydra/issues/615)):
  the `cases`/`match` helper pair is flipped to a single scrutinee-first `match` convention across the
  Haskell, Java, Python, and Scala DSLs, the `optionals.cases` -> `optionals.match` kernel primitive,
  and the corresponding implementations in TypeScript and all four Lisp dialects.
- **Primitive set tentatively finalized** ([#417](https://github.com/CategoricalData/hydra/issues/417)):
  `strings.lines` and `strings.unlines` are removed as primitives; their semantics are preserved as
  `hydra.formatting.lines`/`unlines` term helpers, with overlay implementations dropped across all ten
  hosts and callers repointed.
- **Symlink-aware filesystem primitives** ([#666](https://github.com/CategoricalData/hydra/issues/666)):
  `status(followLinks)`, `createSymlink`, and `readSymlink` land with native implementations for every
  host — Haskell, Java, Python, Scala, TypeScript, Clojure, Common Lisp, Scheme, and Emacs Lisp.
- **Build system promotion continues** ([#416](https://github.com/CategoricalData/hydra/issues/416)):
  adds `hydra.build.walk` extension-glob helpers (`extensionOf`/`filterByExtension`/`matchesExtension`)
  and `hydra.build.comparereportlogic`, a set of pure snapshot-compare decision helpers.

### Bug fixes

- **`math.range` was inclusive of both bounds** ([#647](https://github.com/CategoricalData/hydra/issues/647)),
  silently fabricating an extra element in index arithmetic.
- **Java coder TCO-`cases` codegen** dropped enclosing-method type parameters from union-variant casts
  (found via [#666](https://github.com/CategoricalData/hydra/issues/666)).
- **`ShaclRdf` promoted to a DSL module** ([#652](https://github.com/CategoricalData/hydra/issues/652))
  so the SHACL pipeline works outside Haskell.
- **Cold-seed shim portability**: the R22 bootstrap shim used GNU-only `\+` and `\b`, which fail under
  BSD `sed` on macOS ([#417](https://github.com/CategoricalData/hydra/issues/417)).
- **Bootstrap Haskell target missing `unix`**: the demo's static `package.yaml` was not updated when
  `System.Posix.Files` entered the kernel overlay, breaking every `*-to-haskell` bootstrap cell
  ([#670](https://github.com/CategoricalData/hydra/issues/670)).
- **Bootstrap comparison scored Scala and TypeScript cells as passing without comparing anything**:
  `compare_output`'s target switch was missing both languages, so the baseline path was malformed,
  every file counted as "no baseline found", and a zero-file comparison reported `pass`. A Scala or
  TypeScript *target* cell could never fail ([#671](https://github.com/CategoricalData/hydra/issues/671)).

### Known issues

- A pre-#630 post-generation text pass rewrites `hydra.lib.<sub>` -> `hydra.overlay.<lang>.lib.<sub>`
  in generated **doc comments** as well as code, because its quote-prefix guard does not recognize
  mid-sentence prose references. Affects two kernel doc strings in `src/main`
  (`hydra.error.system`, `hydra.error.packaging`) plus ~20 generated docstrings in the test tree;
  cosmetic only, no behavioral impact. Tracked as part of
  [#633](https://github.com/CategoricalData/hydra/issues/633).
- Bootstrap comparison diff detail is not persisted to the run directory
  ([#671](https://github.com/CategoricalData/hydra/issues/671)).

---

## [0.17.4] - 2026-08-09

Point release on the 0.17.x line. Fixes an inference bug that mis-typed generated Java and Python for
`readFile`, adds the `divide` primitive, and restores `hydra-ext` to the published package set. Release
validation also surfaced a family of pre-existing cross-host code-generation defects — none of which the
per-host CI jobs can catch, because only the bootstrap exercises one host generating *another*.

### Highlights

- **Output-only nominal generalization fixed** ([#637](https://github.com/CategoricalData/hydra/issues/637),
  with [#638](https://github.com/CategoricalData/hydra/issues/638) /
  [#639](https://github.com/CategoricalData/hydra/issues/639) /
  [#640](https://github.com/CategoricalData/hydra/issues/640)): a nominal type appearing only in the
  *output* position of a primitive's signature was generalized to a free type variable instead of resolving
  as nominal, mis-typing the generated Java and Python for `readFile`. Also widens universe closure and adds
  a `kernelTypeUniverse` helper, an effect DSL builder, and `effects`/`files`/`text`/`system` lib wrappers.
- **`divide` primitive** ([#317](https://github.com/CategoricalData/hydra/issues/317)): now present in the
  published kernel. This also clears the cold-clone dangle, since a cold seed against published 0.17.4
  resolves `DefMath.divide`.
- **`hydra-ext` republished** ([#636](https://github.com/CategoricalData/hydra/issues/636)): back in the
  published set after its absence from 0.17.1–0.17.3, shipping to Hackage and PyPI.

### Bug fixes

- **Overlay-lib redirection skipped for the Haskell target**
  ([#630](https://github.com/CategoricalData/hydra/issues/630)):
  the Java, Python, Scheme, Clojure and Common Lisp heads resolved the overlay lib directory using an
  all-lowercase path and did not lower-case the names they scanned. Haskell's overlay tree is capitalized
  (`Hydra/Overlay/Haskell/Lib/`), so every `hydra.lib.*` redirect silently failed and the generated Haskell
  imported `Hydra.Lib.*` instead of `Hydra.Overlay.Haskell.Lib.*`, producing hundreds of type errors. The
  defect was invisible on case-sensitive filesystems, where the failed directory check falls back to a
  hard-coded list that happens to be correct. The Python head carried *two* independent copies of this scan;
  only the one in `generation.py` feeds the Haskell coder.
- **Lisp-as-host bootstrap** ([#520](https://github.com/CategoricalData/hydra/issues/520),
  [#630](https://github.com/CategoricalData/hydra/issues/630)): the four Lisp head decode drivers called
  `from_json` with a stale 4-argument signature, and the Lisp bootstrap-driver coders were not pre-bound with
  `overlaySubs`.
- **Python-as-host dropped the `Graph` argument** ([#630](https://github.com/CategoricalData/hydra/issues/630)):
  `overlaySubs` was not threaded into the Python head's `write_*` wrappers.
- **Clojure `resolve-coder` and `decimal-to-float32`**
  ([#630](https://github.com/CategoricalData/hydra/issues/630)): a stray parenthesis closed a `case` early,
  making an unsupported-default block run unconditionally; and `(float (.doubleValue ...))` threw on
  `Float.MAX_VALUE`, now saturating via `(.floatValue (bigdec x))`.
- **Cold-seeder failed on macOS** ([#630](https://github.com/CategoricalData/hydra/issues/630)): the #376
  cold seeder used a bare `sed -i -e`, which is GNU-only and aborts immediately under BSD `sed`.

### Release engineering

- **Review checkpoint before Maven Central publishes**
  ([#591](https://github.com/CategoricalData/hydra/issues/591)): `HYDRA_JAVA_PUBLISH_HOLD=1` uploads the
  aggregated Java deployment as `USER_MANAGED`, so it validates and then holds for review instead of
  publishing automatically. This mirrors `HYDRA_SCALA_PUBLISH_HOLD` and makes an upload reversible — a held
  deployment can be dropped, whereas an automatic one cannot be undone.

### Known issues

- **`hydra-ext` is not published to Maven Central**
  ([#643](https://github.com/CategoricalData/hydra/issues/643)): it does not compile for the Java target,
  because the visitor-pattern inner interface the Java coder emits collides with the enclosing `Visitor`
  type in `hydra.cpp.syntax`. Only Java is affected; the Python coder emits sibling classes rather than
  nested ones. ext ships to Hackage and PyPI at 0.17.4 and is expected to rejoin the Java set once fixed.
- **TypeScript no longer self-hosts**
  ([#642](https://github.com/CategoricalData/hydra/issues/642)): the TypeScript host's JSON decoder fails to
  decode most of the kernel, so `typescript-as-host` code generation is broken. No published artifact is
  affected — `dist/typescript` is generated by the Haskell host and passes its test suite.

## [0.17.3] - 2026-08-01

Point release on the 0.17.x line, focused on **release-artifact integrity**. The 0.17.2 release shipped
two defects that every existing check missed because they validated only the generated `dist/` tree, never
the packaged artifact: the `hydra-build` sdist shipped 3 of 8 modules, and the published Java `hydra-kernel`
jar was a whole [#417](https://github.com/CategoricalData/hydra/issues/417) rename behind. This release adds
an artifact-level publish-completeness gate that inspects the actual uploaded archive, closing that class of
defect across all five registries.

### Highlights

- **Artifact-content completeness gate** ([#621](https://github.com/CategoricalData/hydra/issues/621)):
  every publish path (Hackage sdist, Maven-Java jar, Maven-Scala jar, PyPI wheel, npm tarball) now inspects
  the *packaged* archive and hard-fails if any module a package's manifest declares is missing. The gate also
  asserts the post-#417 class names are present in the Java kernel jar.

### Bug fixes

- **PyPI wheels dropped non-`hydra.*` roots** ([#621](https://github.com/CategoricalData/hydra/issues/621)):
  the wheel packaging hardcoded `packages = ["src/main/python/hydra"]`, silently omitting `hydra-pg`'s
  `com.gdblab.*` and `openGql.*` modules. The generator now ships every emitted top-level root.

### Improvements

- **CI guard for dist-tree completeness** ([#524](https://github.com/CategoricalData/hydra/issues/524)):
  asserts every manifest `mainModules` namespace is emitted into `dist/haskell`, catching the 0.17.2
  `hydra-build` truncation at the tree level (the artifact gate is the packaged-archive counterpart).
- **Manifest generation extracted** into `Hydra.ManifestGeneration`, and the structurally-unneeded #607
  sed shims dropped ([#622](https://github.com/CategoricalData/hydra/issues/622)).
- **Release-verification signing fix** ([#441](https://github.com/CategoricalData/hydra/issues/441)):
  sign the reproducible uncompressed `.tar` and verify the `.asc` against the GitHub Release asset.
- **Java CI signing gate** ([#591](https://github.com/CategoricalData/hydra/issues/591)): `publishToMavenLocal`
  skips gpg signing when no key is present.

### Internal

- Version bump to 0.17.3; `hostVersion` advanced to 0.17.2 and the temporary #417 Java/Python local-host
  shims removed now that 0.17.2 is published on the registries
  ([#417](https://github.com/CategoricalData/hydra/issues/417)).

## [0.17.2] - 2026-07-28

Point release on the 0.17.x line. Themes: promotion of the generator's routing and manifest
logic into Hydra (`hydra.build.*`), per-package API-doc publishing across Java/Scala/Python,
constraint-polymorphic arithmetic, and new effectful stream/file primitives. Includes the base64
binary-literal rename `literals.binaryToString`/`stringToBinary` → `binaryToBase64`/`base64ToBinary`,
a step toward [#417](https://github.com/CategoricalData/hydra/issues/417) (which remains in progress).

### Highlights

- **Build system promoted into Hydra**: the three generator drivers now consume `hydra.build.routing`
  ([#560](https://github.com/CategoricalData/hydra/issues/560)) and `hydra.build.manifest`
  ([#607](https://github.com/CategoricalData/hydra/issues/607)), retiring the legacy static prefix
  tables; the cold-seeder oil-and-water violation is fixed
  ([#608](https://github.com/CategoricalData/hydra/issues/608)) and guarded
  ([#617](https://github.com/CategoricalData/hydra/issues/617)).
- **Per-package API docs** for all doc-bearing hosts: JavaDoc restructured with cross-links and a fixed
  tag→CI→Pages chain ([#616](https://github.com/CategoricalData/hydra/issues/616)), plus mirrored
  Scaladoc ([#619](https://github.com/CategoricalData/hydra/issues/619)) and Python API docs
  ([#620](https://github.com/CategoricalData/hydra/issues/620)).
- **Constraint-polymorphic arithmetic**: a `numeric` type class with enforcement and value-level dispatch
  ([#566](https://github.com/CategoricalData/hydra/issues/566)), reflected on the target hosts
  ([#618](https://github.com/CategoricalData/hydra/issues/618)).

### New features

- Standard-stream primitives: `stdin`/`stdout`/`stderr` ([#526](https://github.com/CategoricalData/hydra/issues/526)).
- Recursive flag for `hydra.lib.files.listDirectory` ([#527](https://github.com/CategoricalData/hydra/issues/527)).
- Hydra-specific regex syntax with per-target translation (`hydra.read.regex` / `hydra.show.regex`)
  ([#567](https://github.com/CategoricalData/hydra/issues/567)).
- Constraint-polymorphic arithmetic: `numeric` type class + value-level dispatch
  ([#566](https://github.com/CategoricalData/hydra/issues/566)).
- Aggregated Java + Scala Maven publishing into a single Central Portal deployment
  ([#591](https://github.com/CategoricalData/hydra/issues/591)).

### Improvements

- Generator drivers consume `hydra.build.routing` ([#560](https://github.com/CategoricalData/hydra/issues/560))
  and `hydra.build.manifest` ([#607](https://github.com/CategoricalData/hydra/issues/607)).
- Fixed the cold-seeder oil-and-water violation ([#608](https://github.com/CategoricalData/hydra/issues/608))
  and extended `check-oil-and-water.py` to catch cold-seeder imports of unpublished `Hydra.Build.*`
  ([#617](https://github.com/CategoricalData/hydra/issues/617)).
- Moved non-kernel packages to strict validation, clearing the #575 backlog
  ([#580](https://github.com/CategoricalData/hydra/issues/580)).
- Decoupled `Hydra.Sources.Test.All` from `Hydra.Sources.All`'s re-export list
  ([#601](https://github.com/CategoricalData/hydra/issues/601)).
- Renamed `hydra.json.schema` to resolve the module-vs-namespace-prefix conflict that broke
  file-per-module hosts ([#532](https://github.com/CategoricalData/hydra/issues/532)).
- Coders route `hydra.lib.*` overlay imports by overlay-module existence, not name-matching
  `hydra.lib.defaults` ([#568](https://github.com/CategoricalData/hydra/issues/568)).
- Per-package JavaDoc/Scaladoc/Python-doc publishing
  ([#616](https://github.com/CategoricalData/hydra/issues/616),
  [#619](https://github.com/CategoricalData/hydra/issues/619),
  [#620](https://github.com/CategoricalData/hydra/issues/620)).
- Aligned Java-host Scala/TypeScript generation with Haskell on expression layout (line-wrapping,
  declaration order) ([#612](https://github.com/CategoricalData/hydra/issues/612)).

### Bug fixes

- **TypeScript** — added the missing CI job (zero prior coverage)
  ([#571](https://github.com/CategoricalData/hydra/issues/571)); fixed the
  `verify-distribution.sh` smoke-test import so the gate actually gates
  ([#578](https://github.com/CategoricalData/hydra/issues/578)); emit `hydra.parse.regex`'s
  `regexSequence` before its alternation use (TS2448)
  ([#604](https://github.com/CategoricalData/hydra/issues/604)).
- **Build and sync** — `sync.sh` Phase 3 digest-cache now sees cross-package deps on moved kernel
  symbols, fixing stale downstream output ([#606](https://github.com/CategoricalData/hydra/issues/606)).
- **Numeric constraints** — `#566` polymorphism now reflected on the target hosts (targets were
  monomorphizing `int32->int32->int32`) ([#618](https://github.com/CategoricalData/hydra/issues/618)).

---

## [0.17.1] - 2026-07-18

Consolidation release on the 0.17.x line, built against published 0.17.0 hosts. Themes:
generated term-reference DSLs, a translingual package-validation framework, promotion of the
build system into Hydra (`hydra-build`), and broad TypeScript-host and cross-host hardening.

### Highlights

- **Generated term-reference DSLs** ([#467](https://github.com/CategoricalData/hydra/issues/467)):
  kernel term modules now emit one typed, rename-safe reference per definition into every target
  language; the Java and Python coder sources were pivoted onto them, retiring ~700 stringly-typed
  inline references.
- **Package validation** ([#574](https://github.com/CategoricalData/hydra/issues/574),
  [#575](https://github.com/CategoricalData/hydra/issues/575)): a translingual `hydra.validate.*`
  framework with per-package `ValidationProfile`s (undeclared-dependency gate, naming/ordering/docs
  checks). See the [Validation](https://github.com/CategoricalData/hydra/wiki/Validation) wiki page.
- **`hydra-build` package** ([#546](https://github.com/CategoricalData/hydra/issues/546)):
  build-orchestration logic that lived only in host scripts is now translingual Hydra
  (`hydra.build.*`), extracted into a dedicated package.

### New features

- Generated term-reference DSLs ([#467](https://github.com/CategoricalData/hydra/issues/467));
  follow-ups: `TypedName` refs to derived encode/decode/show
  ([#555](https://github.com/CategoricalData/hydra/issues/555)), non-kernel packages
  ([#556](https://github.com/CategoricalData/hydra/issues/556)).
- Translingual package-validation framework ([#574](https://github.com/CategoricalData/hydra/issues/574),
  [#575](https://github.com/CategoricalData/hydra/issues/575)).
- DSL-authoring registration guards: fail-fast completeness checks for the Java/Python/Scala DSL sources
  ([#554](https://github.com/CategoricalData/hydra/issues/554)).
- `hydra-build` package: `hydra.build.modules`
  ([#529](https://github.com/CategoricalData/hydra/issues/529)), `hydra.build.reconcile`
  ([#530](https://github.com/CategoricalData/hydra/issues/530)), extracted from the kernel
  ([#546](https://github.com/CategoricalData/hydra/issues/546)).
- Effectful `hydra.lib.system` primitive library ([#498](https://github.com/CategoricalData/hydra/issues/498)).
- SHA-256 cryptographic hash primitive in `hydra.lib` ([#524](https://github.com/CategoricalData/hydra/issues/524)).
- `hydra-jvm` package: shared JVM serde helpers relocated out of `hydra.java.serde`
  ([#505](https://github.com/CategoricalData/hydra/issues/505)).
- Internalized the Hydra-TinkerPop bindings (formerly HydraPop)
  ([#442](https://github.com/CategoricalData/hydra/issues/442)).
- Compact unit-valued variants in the JSON encoding ([#520](https://github.com/CategoricalData/hydra/issues/520)).
- Structured generation-provenance record (digest v2) ([#413](https://github.com/CategoricalData/hydra/issues/413),
  [#523](https://github.com/CategoricalData/hydra/issues/523)).
- Metadata sidecar + content/version-addressed freshness (`moduleFormatVersion`)
  ([#415](https://github.com/CategoricalData/hydra/issues/415)).
- Worker + issue hierarchy: agent/worker framework, cross-worktree messaging, issue-proposal queue
  (contributor process only) ([#557](https://github.com/CategoricalData/hydra/issues/557)).

### Improvements

- Type inference for annotations ([#229](https://github.com/CategoricalData/hydra/issues/229)).
- Fixed the signature / definition split in primitive definitions
  ([#502](https://github.com/CategoricalData/hydra/issues/502)).
- DSL usability passes across the host-native Java/Python/Scala surfaces
  ([#430](https://github.com/CategoricalData/hydra/issues/430),
  [#553](https://github.com/CategoricalData/hydra/issues/553)).
- Audited the Scala and Lisp-family coders for the unconditional `hydra.lib.*` overlay-import rewrite
  ([#569](https://github.com/CategoricalData/hydra/issues/569)).

### Bug fixes

- **TypeScript host** — V8 stack budget on ts→Java ([#390](https://github.com/CategoricalData/hydra/issues/390));
  effectful libs not generated / 484 tsc errors ([#503](https://github.com/CategoricalData/hydra/issues/503));
  15 effect/file inference cases ([#504](https://github.com/CategoricalData/hydra/issues/504));
  ts→ts self-host regression ([#507](https://github.com/CategoricalData/hydra/issues/507)); npm packages
  bundling a duplicate kernel ([#584](https://github.com/CategoricalData/hydra/issues/584)); broken npm
  entry points ([#587](https://github.com/CategoricalData/hydra/issues/587));
  `hydra.test.build.modules.allTests` gen-universe gap ([#588](https://github.com/CategoricalData/hydra/issues/588)).
- **TypeScript coder** — reactivated `hydra.lib.*` tests: lazy show-calling let bindings + compact
  `LiteralType` expansion ([#564](https://github.com/CategoricalData/hydra/issues/564)); `binaryToBytes`
  registration + base64 decode in `decodeUtf8` ([#561](https://github.com/CategoricalData/hydra/issues/561));
  `hydra.test.build.*` emission after the #546 split
  ([#570](https://github.com/CategoricalData/hydra/issues/570)); `HYDRA_DEFAULT_IMPLS` in the test runner
  ([#536](https://github.com/CategoricalData/hydra/issues/536)); overlay-import rewrite no longer captures
  `hydra.lib.defaults` ([#565](https://github.com/CategoricalData/hydra/issues/565)).
- **Lisp family** — clj→clj bootstrap hang in `generate_source_files`
  ([#479](https://github.com/CategoricalData/hydra/issues/479)); Common Lisp `test_graph.lisp` loader
  forward-reference ([#496](https://github.com/CategoricalData/hydra/issues/496)); Scheme maps
  last-writer-wins in `union` ([#545](https://github.com/CategoricalData/hydra/issues/545)); Emacs Lisp
  bootstrap `wrong-type-argument (listp :string)` ([#586](https://github.com/CategoricalData/hydra/issues/586));
  `hydra.build.*` regeneration into the Lisp dialects ([#544](https://github.com/CategoricalData/hydra/issues/544)).
- **Kernel and coders** — Java binary-literal signed-byte emission
  ([#528](https://github.com/CategoricalData/hydra/issues/528)); `hydra.json.Decode.fromJson`
  parametric-type support ([#531](https://github.com/CategoricalData/hydra/issues/531)); stale 2-param
  `Coder` shape in Java/Scala test bootstrap ([#552](https://github.com/CategoricalData/hydra/issues/552));
  Java Javadoc ampersand escaping ([#493](https://github.com/CategoricalData/hydra/issues/493)); Scala
  coder over-generalizing `Schema[S,T,V,E]` args, breaking `hydra-pg`
  ([#589](https://github.com/CategoricalData/hydra/issues/589)); kernel dead-code/TODO cleanup
  ([#538](https://github.com/CategoricalData/hydra/issues/538)).
- **Publishing and packaging** — self-broken 0.16.0 `hydra-kernel`/`hydra-python` wheels
  ([#472](https://github.com/CategoricalData/hydra/issues/472)).
- **Lib and build** — `hydra.lib.files` copy/removeDirectory/status overlays across all nine hosts
  ([#525](https://github.com/CategoricalData/hydra/issues/525)); standalone-kernel SHA dependency
  ([#542](https://github.com/CategoricalData/hydra/issues/542)); lexicon's empty Types section
  ([#539](https://github.com/CategoricalData/hydra/issues/539)); silent lexicon-generation failure since
  the coders moved to in-memory synthesis ([#448](https://github.com/CategoricalData/hydra/issues/448));
  duplicated generated-file header in `generate-head-haskell-build.py`
  ([#540](https://github.com/CategoricalData/hydra/issues/540)); `.gitignore` untracking 41 duplicate
  overlaid-runtime copies under `dist/haskell/` ([#501](https://github.com/CategoricalData/hydra/issues/501));
  `bin/prepare-release.sh` Java quality check repointed to `dist/java/hydra-pg` tests after
  ([#511](https://github.com/CategoricalData/hydra/issues/511)).
- **Tests and CI** — restored default-primitive-implementation testing
  ([#388](https://github.com/CategoricalData/hydra/issues/388),
  [#549](https://github.com/CategoricalData/hydra/issues/549)); reactivated ignored kernel test cases
  ([#513](https://github.com/CategoricalData/hydra/issues/513),
  [#550](https://github.com/CategoricalData/hydra/issues/550)); wired + split out the regression harnesses
  ([#535](https://github.com/CategoricalData/hydra/issues/535),
  [#563](https://github.com/CategoricalData/hydra/issues/563)); Scala/Go/Lisp self-containment gates
  ([#537](https://github.com/CategoricalData/hydra/issues/537)); manifest-JSON-tracked CI check
  ([#541](https://github.com/CategoricalData/hydra/issues/541)); per-package test-digest freshness
  ([#551](https://github.com/CategoricalData/hydra/issues/551)); overlay-file restoration in
  `test-stale-output-prune.sh` ([#558](https://github.com/CategoricalData/hydra/issues/558)); DSL-aware
  sync-freshness fingerprint ([#562](https://github.com/CategoricalData/hydra/issues/562)).

### Documentation

- Corrected 0.17.0 Maven coordinates and added npm/Scala release channels, TypeScript/Scala/Lisp
  Getting-started sections, and issue/PR templates
  ([#519](https://github.com/CategoricalData/hydra/issues/519)).

---

## [0.17.0] - 2026-07-01

Major themes: first-class support for effects and I/O in the kernel, TypeScript and
Scala reaching publishable parity with the other hosts, and continued maturation of
the published-host build model.

### Highlights

- **Effects and I/O** ([#286](https://github.com/CategoricalData/hydra/issues/286),
  [#288](https://github.com/CategoricalData/hydra/issues/288),
  [#494](https://github.com/CategoricalData/hydra/issues/494)): a new `effect` variant
  on `hydra.core.Type` for representing effectful computations; new kernel modules
  `hydra.file` (`FilePath`, `FileType`, `FileStatus`, `FileExtension`), `hydra.time`
  (`Timespec`), and `hydra.error.file`; new primitive libraries `hydra.lib.effects`,
  `hydra.lib.files`, and `hydra.lib.text` with byte-level I/O; and a new
  `EffectfulTestCase` mechanism so the common test suite can exercise effectful
  primitives across hosts.
- **TypeScript is a complete implementation**
  ([#462](https://github.com/CategoricalData/hydra/issues/462)): self-hosts and passes
  the common test suite, with a per-package npm publish pipeline
  ([#492](https://github.com/CategoricalData/hydra/issues/492)).
- **Scala publishing**: per-package Maven Central publish infrastructure
  ([#491](https://github.com/CategoricalData/hydra/issues/491)).
- **Published-host build model**: published mode now compiles the kernel from the
  co-generated `dist/haskell` rather than Hackage, removing the need for a
  `haskell=local` shim ([#500](https://github.com/CategoricalData/hydra/issues/500));
  the oil-and-water principle and cold-build workflow for `dist/haskell` are documented
  ([#376](https://github.com/CategoricalData/hydra/issues/376)).
- **Kernel hygiene**: `uniqueLabel` (apostrophe suffixes) replaced by `chooseUniqueLabel`
  (numeric suffixes) in `hydra.names`
  ([#436](https://github.com/CategoricalData/hydra/issues/436)).

### Implementations

Eight hosts self-host and pass the common test suite across five families: Haskell,
Java, Python, Scala, and the four Lisp dialects (Clojure, Common Lisp, Scheme, Emacs
Lisp), with TypeScript now joining as a complete host/target. Go remains a "head bud"
(the coder still has emission bugs and the head's runtime is largely placeholder; it
does not yet host the test suite).

### New Features

- Translingual cross-reference convention for `doc` strings: doc-escape tags render to
  each host's native doc syntax (Javadoc, Haddock, Sphinx, TSDoc)
  ([#433](https://github.com/CategoricalData/hydra/issues/433)).
- Neo4j JSON-artifact validation demo, exercised across Java, Python, Haskell, and
  TypeScript ([#510](https://github.com/CategoricalData/hydra/issues/510)).

### Improvements

- The Java/Maven publish set now covers every official Hydra target language, one coder
  package per implementation family
  ([#468](https://github.com/CategoricalData/hydra/issues/468)).
- JVM Maven artifact groups are bifurcated to `net.fortytwo.hydra.java` and
  `net.fortytwo.hydra.scala`, so the Java and Scala (and future Clojure) publish sets
  never collide on coordinates
  ([#519](https://github.com/CategoricalData/hydra/issues/519)).
- Host-specific third-party integrations (the former `bindings/` tree) are folded into
  `overlay/`, unifying hand-written host-native source under one tree
  ([#511](https://github.com/CategoricalData/hydra/issues/511)).
- The coder de-parameterizes context and error types, simplifying generated coder
  signatures ([#518](https://github.com/CategoricalData/hydra/issues/518)).
- TypeScript-to-Java generation now emits the `hydra.lib.*` aggregate namespace
  interfaces (`Maps`, `Strings`, etc.)
  ([#499](https://github.com/CategoricalData/hydra/issues/499)).

---

## [0.16.1] - 2026-06-16

Major themes: the first release built by bootstrapping from previously published
packages, the first full 9 × 9 cross-implementation bootstrapping sweep, and
published-package self-containment fixes for the artifacts that bootstrap rests on.

### Highlights

- **Bootstrap from published packages**: the build links the published 0.16.0 hosts
  (Hackage / Maven Central / PyPI) and uses them to build the next version of Hydra,
  resting on 0.16.0's forward-compatibility guarantees — the published-host consume
  model with a `--local-host` shim, used for the first time in a release
  ([#370](https://github.com/CategoricalData/hydra/issues/370)). 0.16.1 still builds
  against **local** Haskell and Python hosts (`hostOverrides`), because the published
  0.16.0 artifacts it would otherwise consume are the very ones being repaired below.
- **First full 9 × 9 bootstrapping sweep** — every implementation generating every
  other; dozens of cross-host issues surfaced and fixed
  ([#409](https://github.com/CategoricalData/hydra/issues/409), ongoing).
- **Published-package self-containment**: relocate each host's hand-written runtime
  into `overlay/<lang>/hydra-kernel/` so it ships inside the published `hydra-kernel`
  artifact — Python `hydra.python.util` into the wheel
  ([#461](https://github.com/CategoricalData/hydra/issues/461),
  [#472](https://github.com/CategoricalData/hydra/issues/472)) and the Haskell
  authoring DSL + `Libraries`/`Terms` into the sdist
  ([#473](https://github.com/CategoricalData/hydra/issues/473)). Generalized to a
  uniform `overlay/ = transform(packages) + copy(overlay)` model across all hosts
  ([#434](https://github.com/CategoricalData/hydra/issues/434)).
- **Kernel self-containment via generated `hydra.lib.*` registries**: primitive
  names are derived from generated `PrimitiveDefinition` def-modules rather than
  hand-written name strings, in every host
  ([#473](https://github.com/CategoricalData/hydra/issues/473)).
- **In-memory encode/decode synthesis**: derived `hydra.{encode,decode}.*` modules
  are synthesized at build time and excluded from `dist/`, with the synthesizer (not
  inference) as the authority for their annotations
  ([#448](https://github.com/CategoricalData/hydra/issues/448),
  [#476](https://github.com/CategoricalData/hydra/issues/476)).
- **Release hardening**: Apache source-release compliance (signed source archive,
  LICENSE/NOTICE bundling, KEYS) ([#441](https://github.com/CategoricalData/hydra/issues/441)),
  per-package publish orchestrators ([#449](https://github.com/CategoricalData/hydra/issues/449)),
  and packaging-boundary verification gated in CI and at publish time
  ([#472](https://github.com/CategoricalData/hydra/issues/472)).

### New features

- Published-host consume model wired through `bin/sync.sh` for all three hosts
  (`--published-host` default, `--local-host` shim), with the version basis keyed
  off `hydra.json` and the `VERSION` file retired
  ([#370](https://github.com/CategoricalData/hydra/issues/370),
  [#347](https://github.com/CategoricalData/hydra/issues/347)).
- Java and Python coder DSL sources made the sole source of truth; the legacy
  Haskell DSL copies were deleted and cross-package references resolve by name
  ([#346](https://github.com/CategoricalData/hydra/issues/346)).
- Per-host `verify-distribution.sh` self-containment gates (Haskell stages the
  per-package trio and `stack build`s it; Python installs the wheels into an
  isolated venv and imports the kernel modules; Java resolves the published jars
  from an offline consumer), run in CI and as a hard gate in `bin/prepare-release.sh`
  ([#472](https://github.com/CategoricalData/hydra/issues/472)).
- Apache-compliant canonical source archive: signed + checksummed `git archive`
  tarball as the release of record, root `NOTICE`, `KEYS`, and a release-verify CI
  workflow ([#441](https://github.com/CategoricalData/hydra/issues/441)).
- Per-package publish orchestrators `publish-maven.sh` / `publish-pypi.sh` with
  dependency-closure and leaves-first ordering checks
  ([#449](https://github.com/CategoricalData/hydra/issues/449)).
- `hydra-typescript` published as a target Java/Maven + PyPI artifact
  ([#468](https://github.com/CategoricalData/hydra/issues/468)).
- Java coder emits a fluent builder for every generated record type
  ([#465](https://github.com/CategoricalData/hydra/issues/465)); Python coder emits
  per-field `with_<field>` copy-update methods and a fluent builder
  ([#466](https://github.com/CategoricalData/hydra/issues/466)).

### Improvements

- Drop the vestigial `InferenceContext` parameter from the `Primitive.implementation`
  carrier across all hosts; add a graph-free `funT` coder and six `lists` default
  implementations ([#446](https://github.com/CategoricalData/hydra/issues/446)).
- Derive package routing from declared modules; split derived generation into broad
  `mainDslModules` and scoped `mainEncodingModules`
  ([#474](https://github.com/CategoricalData/hydra/issues/474),
  [#475](https://github.com/CategoricalData/hydra/issues/475)).
- Hash JSON content into the per-package input digest; add `digest-check
  refresh-input` and a CI guard that force-regenerates and diffs
  `dist/haskell/hydra-{java,python}` ([#469](https://github.com/CategoricalData/hydra/issues/469)).
- Per-package inference seeds downstream packages from each package's full universe
  while inferring only write targets, fixing `hydra-scala` inference within the CI
  heap budget; declare the `hydra-java` dependency in `hydra-scala` for cold
  ordering ([#470](https://github.com/CategoricalData/hydra/issues/470)).
- Remove the vestigial `Lib/Defaults` registry and empty `defaultLibModules`
  manifest field from all hosts ([#437](https://github.com/CategoricalData/hydra/issues/437)).
- Bundle LICENSE + NOTICE into Java jars (`META-INF`) and Python wheels
  (`dist-info`); declare Apache-2.0 in the Scala build
  ([#441](https://github.com/CategoricalData/hydra/issues/441)).
- Mark lazy parameters on the Scala and Common Lisp primitive registries so eager
  coders thunk correctly ([#453](https://github.com/CategoricalData/hydra/issues/453),
  [#477](https://github.com/CategoricalData/hydra/issues/477),
  [#425](https://github.com/CategoricalData/hydra/issues/425)).
- Staging-loop WIP-commit gate to keep `WIP:` commits off `origin/main`
  ([#466](https://github.com/CategoricalData/hydra/issues/466)).

### Bug fixes

- **Python wheel self-containment**: the `hydra-kernel` wheel now ships
  `hydra.python.util`; gated by a packaging-boundary smoke test in CI and
  `publish-pypi.sh` ([#472](https://github.com/CategoricalData/hydra/issues/472),
  [#461](https://github.com/CategoricalData/hydra/issues/461)).
- **Haskell sdist self-containment**: track the generated `Hydra/Dsl/Terms.hs`
  (was gitignored) so the committed dist exports `ToPrimName`, fixing the cold
  build of the published `hydra-kernel`
  ([#473](https://github.com/CategoricalData/hydra/issues/473)).
- Decode synthesizer threads the fully-applied result type into wrap/record/union
  decoder bodies, so derived decoders emit `DataRow<v>` rather than raw `DataRow`,
  fixing Java and Scala generic decode compilation
  ([#476](https://github.com/CategoricalData/hydra/issues/476)).
- Scala coder emits explicit type arguments for polymorphic non-primitive
  references under a type application (e.g. `requireField`), fixing `Any`-inference
  of curried decoder lambda parameters in `decode/typed`
  ([#434](https://github.com/CategoricalData/hydra/issues/434)).
- Common Lisp and Emacs Lisp: move the hand-written runtime to a dialect-tier path
  so it no longer collides with the generated `hydra.lib.*` def-modules
  ([#434](https://github.com/CategoricalData/hydra/issues/434)).
- Python coder uses the binding `TypeScheme` as the authoritative source for
  parameter and return types ([#488](https://github.com/CategoricalData/hydra/issues/488));
  fixes a duplicate `self` parameter in builders
  ([#478](https://github.com/CategoricalData/hydra/issues/478)).
- Sort term definitions by name in source-file generation so non-Haskell hosts emit
  deterministic alphabetical Haskell output (host-independent of `Maps.elems`
  iteration order) ([#489](https://github.com/CategoricalData/hydra/issues/489)).
- Java coder serializes the `static` method modifier (previously a non-exhaustive
  case) ([#465](https://github.com/CategoricalData/hydra/issues/465)); JavaDoc
  `@link`/`@param` sanitization for strict doclint
  ([#449](https://github.com/CategoricalData/hydra/issues/449)).
- Scala host writer appends a trailing newline when missing, fixing a Lisp-target
  byte mismatch ([#463](https://github.com/CategoricalData/hydra/issues/463)).
- Clojure host: silent wrapping `bigint_to_int{8,16,32,64}` casts per the kernel
  contract ([#483](https://github.com/CategoricalData/hydra/issues/483)); load-order
  and `--kernel-only` filter fixes after kernel renames
  ([#425](https://github.com/CategoricalData/hydra/issues/425)); load the
  `hydra-haskell` baseline for Clojure→Haskell rebuilds
  ([#487](https://github.com/CategoricalData/hydra/issues/487),
  [#460](https://github.com/CategoricalData/hydra/issues/460)).
- Lisp-dialect bootstrap fixes: emit JSON object entries as 2-element `Pair` lists
  rather than dotted cons ([#452](https://github.com/CategoricalData/hydra/issues/452),
  also fixing [#16](https://github.com/CategoricalData/hydra/issues/16)); read
  module names via the correct struct accessor
  ([#471](https://github.com/CategoricalData/hydra/issues/471)); drop stale
  surplus flag arguments from `generate-source-files` calls
  ([#457](https://github.com/CategoricalData/hydra/issues/457),
  [#458](https://github.com/CategoricalData/hydra/issues/458),
  [#464](https://github.com/CategoricalData/hydra/issues/464)); rename eta-wrapped
  projection/unwrap parameters to avoid kernel shadowing
  ([#428](https://github.com/CategoricalData/hydra/issues/428)); propagate a
  non-zero exit from the Scheme test runner on failures and fix Scheme float
  scientific-notation formatting for `|x| >= 1e7`
  ([#447](https://github.com/CategoricalData/hydra/issues/447)).
- Cross-host target dispatch: Common Lisp and Clojure hosts dispatch Scala and
  TypeScript targets ([#482](https://github.com/CategoricalData/hydra/issues/482),
  [#483](https://github.com/CategoricalData/hydra/issues/483)); Scala/Java host
  target-dispatch completions ([#5](https://github.com/CategoricalData/hydra/issues/5),
  [#7](https://github.com/CategoricalData/hydra/issues/7),
  [#17](https://github.com/CategoricalData/hydra/issues/17)).
- TypeScript test runtime reads the kernel JSON field names `body`/`signature`
  (not legacy `term`/`typeScheme`); `lists.nub` dedups by canonical JSON
  ([#485](https://github.com/CategoricalData/hydra/issues/485)).
- Sync robustness: always reassemble `dist/python` under `HYDRA_IN_SYNC` to heal
  partial-dist state ([#480](https://github.com/CategoricalData/hydra/issues/480));
  persist the run dir on bootstrap prep-phase failures
  ([#481](https://github.com/CategoricalData/hydra/issues/481)); complete per-host
  static deps so the bootstrap demo finds fresh dist
  ([#445](https://github.com/CategoricalData/hydra/issues/445)).
- Pin the Python target test interpreter to Python ≥ 3.12
  ([#486](https://github.com/CategoricalData/hydra/issues/486)); Emacs Lisp / Scheme
  target test-runner re-copy robustness
  ([#456](https://github.com/CategoricalData/hydra/issues/456)).
- JavaDoc Pages publish rewritten to build a combined site from the CI-generated
  `dist/java/` artifact, fixing the failure mode where `pages.yml` ran against a
  bare checkout with no `dist/java/` present
  ([#450](https://github.com/CategoricalData/hydra/issues/450)).

### Documentation

- Document the `overlay/` self-containment model, the published-host consume model
  for all three hosts, the `hydra.json` version / host-version basis, and a
  migration-shims recipe ([#434](https://github.com/CategoricalData/hydra/issues/434),
  [#370](https://github.com/CategoricalData/hydra/issues/370),
  [#347](https://github.com/CategoricalData/hydra/issues/347)).
- Document the kernel self-containment / `hydra.lib.*` def-module model and the
  derived-module no-inference invariant
  ([#473](https://github.com/CategoricalData/hydra/issues/473),
  [#466](https://github.com/CategoricalData/hydra/issues/466)); generated Java and
  Python record builders documented in the DSL guides
  ([#465](https://github.com/CategoricalData/hydra/issues/465),
  [#466](https://github.com/CategoricalData/hydra/issues/466)).
- Use absolute GitHub URLs in package READMEs so links resolve when published
  standalone ([#454](https://github.com/CategoricalData/hydra/issues/454)); bundle a
  README into each Python package dir for sdist metadata
  ([#418](https://github.com/CategoricalData/hydra/issues/418)).

---

## [0.16.0] - 2026-06-09

Major themes: primitive-metadata reification, self-hosting coder DSLs with all
eight hosts passing the common test suite, finalized `hydra.packaging`, and a
deep kernel-vocabulary cleanup.

### Highlights

- **`PrimitiveDefinition` and per-namespace registry modules** with host-independent
  specs for every standard-library primitive ([#156](https://github.com/CategoricalData/hydra/issues/156), [#319](https://github.com/CategoricalData/hydra/issues/319)).
- **Self-hosting coder DSLs; all eight hosts pass the common test suite**, including
  the completed TypeScript head ([#344](https://github.com/CategoricalData/hydra/issues/344), [#126](https://github.com/CategoricalData/hydra/issues/126)).
- **Finalized `hydra.packaging`** and a unified `Module.dependencies` field ([#369](https://github.com/CategoricalData/hydra/issues/369), [#354](https://github.com/CategoricalData/hydra/issues/354)).
- **Kernel-vocabulary cleanup**: `maybe`→`optional` across kernel and hosts, plus
  order-preserving JSON objects ([#401](https://github.com/CategoricalData/hydra/issues/401), [#398](https://github.com/CategoricalData/hydra/issues/398)).

### New features

- Reify `PrimitiveDefinition` in `hydra.packaging` with per-namespace `hydra.lib.<sub>` registries ([#156](https://github.com/CategoricalData/hydra/issues/156)).
- Host-independent `comments` specifications for all standard-library primitives ([#319](https://github.com/CategoricalData/hydra/issues/319)).
- Kernel-oriented style checks in `hydra.validate.*` ([#321](https://github.com/CategoricalData/hydra/issues/321), [#351](https://github.com/CategoricalData/hydra/issues/351), [#352](https://github.com/CategoricalData/hydra/issues/352)), on a reshaped validation API ([#320](https://github.com/CategoricalData/hydra/issues/320)).
- Promote the JSON Schema coder to a full DSL coder ([#350](https://github.com/CategoricalData/hydra/issues/350)).
- Transpose coder sources into host-native DSLs for self-hosting ([#344](https://github.com/CategoricalData/hydra/issues/344), [#358](https://github.com/CategoricalData/hydra/issues/358)).
- `Term`-typed annotations replacing `Map<Name, Term>` ([#386](https://github.com/CategoricalData/hydra/issues/386)).
- Language-specific EDSL features on the kernel `Language` ([#233](https://github.com/CategoricalData/hydra/issues/233)).
- Primitive-metadata-driven laziness in eager coders ([#391](https://github.com/CategoricalData/hydra/issues/391)).
- `/test` skill and `bin/test.sh` for target-language test validation ([#387](https://github.com/CategoricalData/hydra/issues/387)).
- Automatic differentiation: a `grad` transform ([#324](https://github.com/CategoricalData/hydra/issues/324)).
- `hydra.show.error.pg` for `InvalidGraphError` ([#374](https://github.com/CategoricalData/hydra/issues/374)).

### Improvements

- Finalize `hydra.packaging`: `Binding`→`TypeDefinition`, `Module`/`Package` `comments`, `moduleName` cleanup ([#369](https://github.com/CategoricalData/hydra/issues/369), [#396](https://github.com/CategoricalData/hydra/issues/396), [#402](https://github.com/CategoricalData/hydra/issues/402), [#404](https://github.com/CategoricalData/hydra/issues/404)).
- Merge `Module.termDependencies`/`typeDependencies` into one `dependencies` field ([#354](https://github.com/CategoricalData/hydra/issues/354)).
- Resolve the `maybe`/`optional` ambiguity across kernel and all hosts ([#401](https://github.com/CategoricalData/hydra/issues/401)).
- Order-preserving JSON objects; order-sensitive `Value` equality ([#398](https://github.com/CategoricalData/hydra/issues/398)).
- Rename `Namespace`→`ModuleName` ([#316](https://github.com/CategoricalData/hydra/issues/316)) and the phantom DSL types to `Typed*` ([#397](https://github.com/CategoricalData/hydra/issues/397)).
- Move from a type-class enum to type-class names ([#275](https://github.com/CategoricalData/hydra/issues/275)).
- Repackage "eval lib" modules as kernel lib modules; promote remaining sources ([#260](https://github.com/CategoricalData/hydra/issues/260), [#355](https://github.com/CategoricalData/hydra/issues/355), [#356](https://github.com/CategoricalData/hydra/issues/356)).
- Reshape `hydra.context` into `InferenceContext` ([#368](https://github.com/CategoricalData/hydra/issues/368)).
- Streamline the Haskell, Java, Python, and Scala syntax models, re-pinning Java to SE 21 and Python to the 3.14 PEG grammar ([#297](https://github.com/CategoricalData/hydra/issues/297)).
- Adopt persistent immutable collections across hosts ([#359](https://github.com/CategoricalData/hydra/issues/359), [#360](https://github.com/CategoricalData/hydra/issues/360), [#361](https://github.com/CategoricalData/hydra/issues/361), [#362](https://github.com/CategoricalData/hydra/issues/362)).
- Migrate underscored kernel definition names to camelCase ([#348](https://github.com/CategoricalData/hydra/issues/348)).
- Tidy qualified/unqualified imports in the Haskell DSL sources ([#308](https://github.com/CategoricalData/hydra/issues/308)).
- Eliminate the `Hydra.Module.Compat` shim ([#315](https://github.com/CategoricalData/hydra/issues/315)).
- Homogenize writer conventions across target languages ([#339](https://github.com/CategoricalData/hydra/issues/339)).
- Disambiguate format-version field naming across JSON metadata ([#412](https://github.com/CategoricalData/hydra/issues/412)).
- Per-package DSL→JSON build with per-package incremental inference ([#381](https://github.com/CategoricalData/hydra/issues/381), [#395](https://github.com/CategoricalData/hydra/issues/395)).
- Prune stale `dist/` outputs; self-heal digests; exclude digests from VCS; reconcile drift; fail loud ([#357](https://github.com/CategoricalData/hydra/issues/357), [#393](https://github.com/CategoricalData/hydra/issues/393), [#405](https://github.com/CategoricalData/hydra/issues/405), [#378](https://github.com/CategoricalData/hydra/issues/378), [#379](https://github.com/CategoricalData/hydra/issues/379), [#392](https://github.com/CategoricalData/hydra/issues/392), [#414](https://github.com/CategoricalData/hydra/issues/414)).
- Accept all valid (host, target) pairs in the generation drivers ([#421](https://github.com/CategoricalData/hydra/issues/421)).
- Move Gradle build infrastructure into `heads/java/`; remove top-level `pixi.toml` ([#384](https://github.com/CategoricalData/hydra/issues/384), [#385](https://github.com/CategoricalData/hydra/issues/385)).
- Eliminate post-generation test patches; fix loader/runner kludges; re-enable test timing ([#307](https://github.com/CategoricalData/hydra/issues/307), [#309](https://github.com/CategoricalData/hydra/issues/309), [#311](https://github.com/CategoricalData/hydra/issues/311)).
- Performance/benchmarks and usability assessments ([#277](https://github.com/CategoricalData/hydra/issues/277), [#283](https://github.com/CategoricalData/hydra/issues/283)).
- Split the Hackage distribution into per-package distributions ([#418](https://github.com/CategoricalData/hydra/issues/418)).

### Bug fixes

- Encode `uint32` JSON literals as numbers, not strings ([#431](https://github.com/CategoricalData/hydra/issues/431)).
- Satisfy or suppress warnings in generated Java ([#349](https://github.com/CategoricalData/hydra/issues/349)).
- Restore JSON parser test cases (polymorphic case handling, ordering fallback) ([#336](https://github.com/CategoricalData/hydra/issues/336)).
- Keep annotations through `termAlternatives`/`typeAlternatives` adaptation ([#353](https://github.com/CategoricalData/hydra/issues/353)).
- Scala host decodes module JSON containing term definitions ([#342](https://github.com/CategoricalData/hydra/issues/342)).
- Java coder: fix exponential `let`-bound `cases` cost ([#372](https://github.com/CategoricalData/hydra/issues/372)) and explicit type args on `PersistentMap.ofEntries` ([#394](https://github.com/CategoricalData/hydra/issues/394)).
- Python-host codegen: drop extra `pyStringToPyStrings` wrapping ([#367](https://github.com/CategoricalData/hydra/issues/367)).
- `escape_literal_char` no longer mangles RDF triples ([#363](https://github.com/CategoricalData/hydra/issues/363)).
- Sync robustness: stale coder JSON, omitted native modules, dead helper, bad source dirs ([#406](https://github.com/CategoricalData/hydra/issues/406), [#400](https://github.com/CategoricalData/hydra/issues/400), [#411](https://github.com/CategoricalData/hydra/issues/411), [#408](https://github.com/CategoricalData/hydra/issues/408)).
- Cross-host self-hosting fixes (Scala, TypeScript, and the four Lisp dialects) ([#422](https://github.com/CategoricalData/hydra/issues/422), [#423](https://github.com/CategoricalData/hydra/issues/423), [#424](https://github.com/CategoricalData/hydra/issues/424), [#429](https://github.com/CategoricalData/hydra/issues/429), [#444](https://github.com/CategoricalData/hydra/issues/444), [#366](https://github.com/CategoricalData/hydra/issues/366), [#389](https://github.com/CategoricalData/hydra/issues/389), [#407](https://github.com/CategoricalData/hydra/issues/407), [#425](https://github.com/CategoricalData/hydra/issues/425), [#426](https://github.com/CategoricalData/hydra/issues/426), [#427](https://github.com/CategoricalData/hydra/issues/427), [#432](https://github.com/CategoricalData/hydra/issues/432), [#438](https://github.com/CategoricalData/hydra/issues/438), [#439](https://github.com/CategoricalData/hydra/issues/439), [#443](https://github.com/CategoricalData/hydra/issues/443)).

### Removed

- Removed the `bigfloat` literal type from `FloatType` and `FloatValue` ([#330](https://github.com/CategoricalData/hydra/issues/330)).
  Arbitrary-precision floating-point values were inconsistently supported
  across host languages (Java/Scala in particular lacked a true IEEE 754
  arbitrary-precision implementation), and nothing in the codebase relied on
  them. `FloatType` and `FloatValue` now have only `float32` and `float64`
  variants. Removed library primitives: `bigfloatToBigint`, `bigfloatToFloat32`,
  `bigfloatToFloat64`, `bigintToBigfloat`, `float32ToBigfloat`,
  `float64ToBigfloat`, `readBigfloat`, `showBigfloat`, `roundBigfloat`. New
  primitives `float32ToFloat64` and `float64ToFloat32` (the latter lossy)
  replace the removed bigfloat-routed conversions.
- Removed `heads/haskell/bin/assemble-hackage-sdist.sh` ([#418](https://github.com/CategoricalData/hydra/issues/418)), the 0.15-era
  bridge that flattened the multi-source-dir Haskell head into one self-contained
  `hydra` sdist. Superseded by the per-package assembler (see Improvements).

### Documentation

- Comprehensive documentation refresh for 0.16 ([#383](https://github.com/CategoricalData/hydra/issues/383))
  spanning nine tracks across READMEs, `docs/`, the wiki, CLAUDE.md, and
  in-source kernel comments.
- New `docs/json-format.md` reference describing the canonical JSON wire format
  (tagged-union duality, optional-field rules, IEEE 754 sentinels, integer
  threshold).
- New wiki pages: `Design` (rationale behind each major choice) and `Inference`
  (HM type inference with class constraints).
- Cross-checked every prose doc against current code; corrected drift in
  primitive-checking sections of `docs/recipes/maintenance.md`, the `Primitive`
  shape in `docs/implementation.md` and `docs/recipes/adding-primitives.md`,
  and the build-system narrative.
- Wove motivation ("the why") through the existing doc surface rather than
  collecting it into separately-titled sidebars; landed an inference-overview
  centerpiece on the wiki ([#377](https://github.com/CategoricalData/hydra/issues/377)).
- Aligned doc vocabulary with the LambdaGraph paper and the literature review
  for the design space Hydra inhabits.
- Net-new READMEs for `packages/hydra-kernel`, `packages/hydra-ext`,
  `packages/hydra-coq`, and `packages/hydra-wasm`; top-level `README.md`
  now carries a canonical packages table.
- Audited and refreshed the Claude surface: CLAUDE.md "Where to look up X"
  table extended with rows for `docs/getting-started.md`, `docs/json-format.md`,
  and the `Design` / `Inference` wiki pages; hard-rules block reordered by
  violation frequency; `claude/pitfalls.md` superseded entries folded into
  `docs/troubleshooting.md` / recipes.
- Project-descriptor strings reviewed and aligned across 24 build / packaging
  files (Hackage synopsis, Maven Central description, PyPI / conda-forge
  classifiers, Hydra-format `package.json` files).
- `docs/index.html` (the GitHub Pages landing page) refreshed with audience
  hops into wiki Concepts / Design, `docs/getting-started.md`, and the GitHub
  repo, plus the full published-artifact list across Hackage, Maven Central,
  PyPI, and conda-forge.
- In-source kernel-code rationale comments added at key Sources sites covering
  injection / pair / either / unit-void duality, error taxonomy, variant
  records, inference-context threading, validation profiles, reduction state,
  lexical filters, name mangling, scoping, variable handling, defaults
  integration, and Tarjan SCC choice rationale. JSON encode/decode modules
  cross-reference `docs/json-format.md`.
- Filed `Primitive.implementation` carrier-simplification follow-up
  ([#446](https://github.com/CategoricalData/hydra/issues/446))
  to drop the unused `InferenceContext` and `Graph` parameters once the
  `Lib/Defaults/` integration ([#437](https://github.com/CategoricalData/hydra/issues/437))
  lands.

---

## [0.15.0] - 2026-04-29

A structural-cleanup release.
The repository is reorganized into a three-tree
`packages/` (DSL sources) / `heads/` (per-host runtime) / `dist/` (generated output)
layout ([#290](https://github.com/CategoricalData/hydra/issues/290)), the kernel is simplified ([#251](https://github.com/CategoricalData/hydra/issues/251), [#292](https://github.com/CategoricalData/hydra/issues/292), [#332](https://github.com/CategoricalData/hydra/issues/332)), and Java + Python now
ship as per-package publishable artifacts on Maven Central / PyPI / conda-forge
([#305](https://github.com/CategoricalData/hydra/issues/305)).
Incremental, content-hash-based caches accelerate the sync pipeline ([#247](https://github.com/CategoricalData/hydra/issues/247)).
Three new generation-only targets — Coq ([#326](https://github.com/CategoricalData/hydra/issues/326)), WebAssembly ([#325](https://github.com/CategoricalData/hydra/issues/325)), and an
automatic-differentiation demo ([#324](https://github.com/CategoricalData/hydra/issues/324)) — are in progress as Claude collaborations.

### Highlights

- **Three-tree repository layout**: `packages/` (DSL), `heads/` (host runtime),
  `dist/` (generated) ([#290](https://github.com/CategoricalData/hydra/issues/290)).
- **Per-package distributions** for Java (4 Maven artifacts) and Python (5 wheels):
  `hydra-kernel`, `hydra-pg`, `hydra-rdf`, `hydra-{java,python}`, plus `hydra-ext`
  on PyPI ([#305](https://github.com/CategoricalData/hydra/issues/305)).
- **Kernel simplifications**: `Function`/`Elimination` removed ([#332](https://github.com/CategoricalData/hydra/issues/332)),
  `FunctionPrimitive` removed ([#251](https://github.com/CategoricalData/hydra/issues/251)), `Hydra.Ext.*` prefix retired ([#331](https://github.com/CategoricalData/hydra/issues/331)),
  `Context` error wrapper gone ([#292](https://github.com/CategoricalData/hydra/issues/292)).
- **Incremental caches** across the sync pipeline; ~70x speedup on no-op resync ([#247](https://github.com/CategoricalData/hydra/issues/247)).
- **JSON kernel format v1** with formal wire-format spec and four-field rename ([#343](https://github.com/CategoricalData/hydra/issues/343)).
- **Three new generation-only targets** (in progress): Coq ([#326](https://github.com/CategoricalData/hydra/issues/326)), WebAssembly ([#325](https://github.com/CategoricalData/hydra/issues/325)),
  automatic-differentiation demo ([#324](https://github.com/CategoricalData/hydra/issues/324)).

### New features

- Per-package distributions ([#305](https://github.com/CategoricalData/hydra/issues/305)): standalone Maven / PyPI / conda-forge builds,
  generated `build.gradle` / `pyproject.toml` per package, transitive dep resolution.
- JSON kernel format v1 ([#343](https://github.com/CategoricalData/hydra/issues/343)): formal spec at `docs/json-format.md`,
  four-field rename to `typeScheme`, `Module` field reorder, `formatVersion` stamp.
- `decimal` literal type in the kernel ([#338](https://github.com/CategoricalData/hydra/issues/338)) across all hosts.
- Type-directed JSON encoder with idiomatic optional encoding ([#314](https://github.com/CategoricalData/hydra/issues/314), [#318](https://github.com/CategoricalData/hydra/issues/318)).
- Incremental type inference plus content-hash caches ([#247](https://github.com/CategoricalData/hydra/issues/247)).
- Coq generation target ([#326](https://github.com/CategoricalData/hydra/issues/326), in progress): `hydra-coq` package, 131/131 `.v` files pass `coqc`.
- WebAssembly target ([#325](https://github.com/CategoricalData/hydra/issues/325), in progress): `hydra-wasm` package, M4 closure mechanism.
- Automatic-differentiation demo ([#324](https://github.com/CategoricalData/hydra/issues/324), in progress): symbolic source-to-source.
- `hydra.show.error` module ([#265](https://github.com/CategoricalData/hydra/issues/265)): consolidated error-message builders.
- `hydra.lib.maybes.toList` primitive ([#257](https://github.com/CategoricalData/hydra/issues/257)).
- NaN / Inf round-tripping through JSON and per-language serdes ([#312](https://github.com/CategoricalData/hydra/issues/312), [#318](https://github.com/CategoricalData/hydra/issues/318), [#330](https://github.com/CategoricalData/hydra/issues/330)).
- Typeclass inference test group ([#274](https://github.com/CategoricalData/hydra/issues/274)).
- Term and type linters ([#232](https://github.com/CategoricalData/hydra/issues/232)).
- Validation for modules and graphs ([#155](https://github.com/CategoricalData/hydra/issues/155)).
- User-defined-function (UDF) support and DSL-vs-primitive overrides
  ([#62](https://github.com/CategoricalData/hydra/issues/62), [#63](https://github.com/CategoricalData/hydra/issues/63), [#102](https://github.com/CategoricalData/hydra/issues/102), [#158](https://github.com/CategoricalData/hydra/issues/158)).
- Stale-source detection across sync entrypoints ([#228](https://github.com/CategoricalData/hydra/issues/228)).

### Improvements

- Sync infrastructure: matrix tool, per-package orchestrator, per-language wrappers ([#290](https://github.com/CategoricalData/hydra/issues/290)).
- TestGraph post-generation patches eliminated; DSL emits `TestEnv` refs directly.
- Minimized standard imports in generated Haskell ([#161](https://github.com/CategoricalData/hydra/issues/161)); improved auto-aliases ([#322](https://github.com/CategoricalData/hydra/issues/322)).
- Removed kernel term dependencies from the interpreter ([#257](https://github.com/CategoricalData/hydra/issues/257)).
- Removed `Graph` and `Context` arguments from primitive implementations ([#266](https://github.com/CategoricalData/hydra/issues/266)).
- Refactored kernel term modules: split rewriting/schemas, renamed show.meta → codegen,
  moved `Coder` to `coders`, merged `extract.helpers` ([#221](https://github.com/CategoricalData/hydra/issues/221)).
- Removed Aeson and HsYAML dependencies; YAML coder moved to `hydra-ext` ([#261](https://github.com/CategoricalData/hydra/issues/261)).
- Lisp recursive let bindings via SCC ([#341](https://github.com/CategoricalData/hydra/issues/341)); parenthesis cleanup ([#84](https://github.com/CategoricalData/hydra/issues/84)).
- Everything-to-everything bootstrapping demo ([#254](https://github.com/CategoricalData/hydra/issues/254)).
- Re-enabled skipped Python tests; `disabledForPython` retired ([#263](https://github.com/CategoricalData/hydra/issues/263)).
- Promoted host-specific code in `packages/` into per-head locations ([#337](https://github.com/CategoricalData/hydra/issues/337)).
- Migrated `hydra.common` Java module out ([#10](https://github.com/CategoricalData/hydra/issues/10)).
- Test infrastructure unification under `UniversalTestCase` ([#246](https://github.com/CategoricalData/hydra/issues/246)).
- Default property graph → RDF mapping ([#296](https://github.com/CategoricalData/hydra/issues/296)).
- 13 unsafe partial primitives replaced with `Maybe`-returning alternatives ([#201](https://github.com/CategoricalData/hydra/issues/201)).
- Java generated code uses standard `java.util` collection interfaces ([#313](https://github.com/CategoricalData/hydra/issues/313)).
- `Term.union` renamed to `Term.inject` ([#334](https://github.com/CategoricalData/hydra/issues/334)).
- Inconsistencies in domain DSLs cleaned up ([#219](https://github.com/CategoricalData/hydra/issues/219)).
- Coder packages moved out of hydra-haskell ([#182](https://github.com/CategoricalData/hydra/issues/182)).
- Java package-naming scheme revised ([#223](https://github.com/CategoricalData/hydra/issues/223)).
- Decimal used (instead of bigfloat) for JSON numbers ([#340](https://github.com/CategoricalData/hydra/issues/340)).
- Hydra kernel moved out of hydra-haskell ([#282](https://github.com/CategoricalData/hydra/issues/282)).

### Bug fixes

- `substInTypeScheme` capture-unsafe substitution under nested forall binders.
- Java `Float64` arithmetic primitives corrected for current `PrimitiveFunction` API.
- Clojure decimal handling: value-based equality, `BigInteger` return from `decimal_to_bigint`.
- Scheme runtime R7RS imports for `sets.scm` / `maps.scm` / `eithers.map_set`.
- Python coder defaults corrected from `Py.Name` to `Py.Expression`.
- Scala host JSON-decode failure on modules containing term definitions ([#342](https://github.com/CategoricalData/hydra/issues/342)).
- Lisp coder mutually-recursive let bindings for Clojure ([#341](https://github.com/CategoricalData/hydra/issues/341)).

### Documentation

- Documentation refresh for the 0.15 packaging restructure ([#290](https://github.com/CategoricalData/hydra/issues/290), [#331](https://github.com/CategoricalData/hydra/issues/331)); CLAUDE.md,
  READMEs, recipes, demos, and seven wiki pages updated.
- Code-generation recipe rewritten for the per-package dist layout ([#282](https://github.com/CategoricalData/hydra/issues/282)).
- New `maintenance.md` recipe consolidates non-source-file scans, stale generated
  detection, design-violation checks, and freshness checks.
- Documentation style guide added at `docs/documentation-style-guide.md`.
- Cross-worktree messaging protocol documented in CLAUDE.md.
- Decimal type documented in the lexicon and per-language READMEs ([#338](https://github.com/CategoricalData/hydra/issues/338)).
- JSON encoding format docs updated for idiomatic optional encoding ([#314](https://github.com/CategoricalData/hydra/issues/314)).

---

## [0.14.1] - 2026-03-30

Patch release.
Regenerates all implementations after a fix to the group eval primitive ([#281](https://github.com/CategoricalData/hydra/issues/281)),
and relocates the property-graph and RDF/SHACL "ext" modules into hydra-java and hydra-python.

### Improvements

- Moved PG, RDF, and SHACL ext modules from hydra-ext into hydra-java and hydra-python.

### Bug fixes

- Group eval primitive fix; all targets regenerated ([#281](https://github.com/CategoricalData/hydra/issues/281)).
- JavaDoc HTML-entity escaping in generated `DestructuringPattern.java`.

---

## [0.14.0] - 2026-03-29

Major release adding four new complete Hydra implementations — Scala ([#273](https://github.com/CategoricalData/hydra/issues/273)),
Clojure ([#278](https://github.com/CategoricalData/hydra/issues/278)), Common Lisp, and Scheme — bringing the total to seven bootstrapping hosts
(plus Emacs Lisp, which passes the test suite but does not yet participate in bootstrapping).
Also includes kernel simplifications, an Avro bidirectional coder ([#301](https://github.com/CategoricalData/hydra/issues/301)),
eval primitives ([#281](https://github.com/CategoricalData/hydra/issues/281)), new demos, and significant performance work on the Scheme host.

### Highlights

- **Four new complete implementations**: Hydra-Scala ([#273](https://github.com/CategoricalData/hydra/issues/273)), Hydra-Clojure ([#278](https://github.com/CategoricalData/hydra/issues/278)),
  Hydra-Common Lisp, and Hydra-Scheme pass the common test suite and can serve as
  bootstrapping hosts.
  The four Lisp dialects share a single coder and serializer.
- **Kernel simplifications**: removed `RowType`/`WrappedType` ([#82](https://github.com/CategoricalData/hydra/issues/82)),
  unified `Graph`/`TypeContext`/`InferenceContext` ([#192](https://github.com/CategoricalData/hydra/issues/192)),
  replaced `Module.elements` with `Module.definitions` ([#214](https://github.com/CategoricalData/hydra/issues/214)),
  consolidated error types ([#268](https://github.com/CategoricalData/hydra/issues/268)), and promoted all staging modules to DSL sources ([#267](https://github.com/CategoricalData/hydra/issues/267)).
- **Avro bidirectional coder** ([#301](https://github.com/CategoricalData/hydra/issues/301)) with property graph pipeline demo.
- **Scheme bootstrap performance**: 58 minutes → 5.7 minutes via O(1) vhash data structures
  and IEEE 754 float precision fixes.

### Breaking changes

- Removed legacy adapter framework; replaced by the staging-promoted variant ([#236](https://github.com/CategoricalData/hydra/issues/236), [#295](https://github.com/CategoricalData/hydra/issues/295)).
- Replaced legacy Flow monad with Either ([#245](https://github.com/CategoricalData/hydra/issues/245)).
- Removed `Module.elements`; use `Module.definitions` ([#214](https://github.com/CategoricalData/hydra/issues/214)).
- Removed `RowType` and `WrappedType` ([#82](https://github.com/CategoricalData/hydra/issues/82)).
- Renamed `hydra.accessors` to `hydra.paths` ([#271](https://github.com/CategoricalData/hydra/issues/271)).
- Renamed `hydra.tarjan` and merged into `hydra.sorting` ([#220](https://github.com/CategoricalData/hydra/issues/220)).
- Merged `hydra.constraints` into `hydra.query` ([#272](https://github.com/CategoricalData/hydra/issues/272)).
- Moved `hydra.workflow` to hydra-ext ([#270](https://github.com/CategoricalData/hydra/issues/270)).
- Consolidated `hydra.compute` into `hydra.util` ([#269](https://github.com/CategoricalData/hydra/issues/269)).
- Removed `hydra.describe` ([#216](https://github.com/CategoricalData/hydra/issues/216)) and types from `hydra.mantle` ([#217](https://github.com/CategoricalData/hydra/issues/217)).
- Replaced `OtherError` with task-specific error types ([#268](https://github.com/CategoricalData/hydra/issues/268)).
- Java: lowered minimum Java version to 11 ([#249](https://github.com/CategoricalData/hydra/issues/249)).
- Java: `Pair` replaces `Tuple2` ([#252](https://github.com/CategoricalData/hydra/issues/252)); `Comparable` implemented for generated classes ([#131](https://github.com/CategoricalData/hydra/issues/131)).

### New features

- Hydra-Scala ([#273](https://github.com/CategoricalData/hydra/issues/273)): complete implementation, sbt/Scala 3, 3043 tests.
- Hydra-Lisp: Clojure ([#278](https://github.com/CategoricalData/hydra/issues/278)), Common Lisp, Emacs Lisp, Scheme — four dialects,
  one coder. CI workflows for Clojure, Common Lisp, and Scheme.
- Avro bidirectional coder ([#301](https://github.com/CategoricalData/hydra/issues/301)) with demo.
- Eval primitives ([#281](https://github.com/CategoricalData/hydra/issues/281)): Logic, Equality, Math, collections, and Groups.
- Generated DSL modules ([#180](https://github.com/CategoricalData/hydra/issues/180)): `hydra.dsls` generates DSL helpers from type modules.
- New demos: GraphQL+JSON ([#279](https://github.com/CategoricalData/hydra/issues/279)), PG validation ([#284](https://github.com/CategoricalData/hydra/issues/284)), SHACL ([#294](https://github.com/CategoricalData/hydra/issues/294)), Avro+PG.
- Packaging module ([#290](https://github.com/CategoricalData/hydra/issues/290)): `hydra.packaging` with `Package` type and validation.
- New primitives: `lists.foldr` ([#280](https://github.com/CategoricalData/hydra/issues/280)), `maybes.toList`, float rounding ([#264](https://github.com/CategoricalData/hydra/issues/264), [#285](https://github.com/CategoricalData/hydra/issues/285)).
- Cross-language benchmarking suite ([#234](https://github.com/CategoricalData/hydra/issues/234)).
- Limited typeclass inference ([#164](https://github.com/CategoricalData/hydra/issues/164)).
- Standardized validation patterns across modules ([#291](https://github.com/CategoricalData/hydra/issues/291)).

### Improvements

- Promoted all staging modules to DSL sources ([#267](https://github.com/CategoricalData/hydra/issues/267)).
- Removed legacy adapters, JSON/YAML coders, grammar framework ([#236](https://github.com/CategoricalData/hydra/issues/236), [#295](https://github.com/CategoricalData/hydra/issues/295)).
- Java: efficient immutable data structures ([#193](https://github.com/CategoricalData/hydra/issues/193)); flattened term naming.
- Java: hidden specialized collection classes in type-level files ([#313](https://github.com/CategoricalData/hydra/issues/313)).
- Inference error messages improved ([#231](https://github.com/CategoricalData/hydra/issues/231)).
- Combined nested let bindings in the Haskell coder ([#248](https://github.com/CategoricalData/hydra/issues/248)).
- Simplified `hydra.adapt.simple` ([#255](https://github.com/CategoricalData/hydra/issues/255)).
- Removed Haskell operators dependency from tests ([#288](https://github.com/CategoricalData/hydra/issues/288)).
- Regression tests for non-Haskell/Java coders ([#85](https://github.com/CategoricalData/hydra/issues/85)).
- Regex support added ([#293](https://github.com/CategoricalData/hydra/issues/293)).
- `hydra.annotations.isNativeType` revisited ([#214](https://github.com/CategoricalData/hydra/issues/214)).
- Migrated grammar-generated models ([#295](https://github.com/CategoricalData/hydra/issues/295)).
- `<<= -shouldBe-> <<~` operator change ([#276](https://github.com/CategoricalData/hydra/issues/276)).
- Minimize Generation.hs ([#225](https://github.com/CategoricalData/hydra/issues/225)).
- Implemented missing Flows primitives ([#183](https://github.com/CategoricalData/hydra/issues/183)).
- Removed JavaDocs from the repository ([#262](https://github.com/CategoricalData/hydra/issues/262)).
- Floating-point test portability fixes for Linux CI ([#264](https://github.com/CategoricalData/hydra/issues/264), [#285](https://github.com/CategoricalData/hydra/issues/285)).
- Moved YAML coder to hydra-ext ([#224](https://github.com/CategoricalData/hydra/issues/224)).
- Minimized native Python and Java primitives in favor of DSL implementations ([#244](https://github.com/CategoricalData/hydra/issues/244)).
- Removed the `disabledForPython` test tag ([#250](https://github.com/CategoricalData/hydra/issues/250)).

### Release tooling

- 0.14 release tracking ([#304](https://github.com/CategoricalData/hydra/issues/304)).

### Documentation

- Thorough cleanup of user documentation ([#302](https://github.com/CategoricalData/hydra/issues/302), [#303](https://github.com/CategoricalData/hydra/issues/303)).
- Coding style guide added to wiki.
- Updated 'new implementation' recipe with learnings from Clojure head ([#278](https://github.com/CategoricalData/hydra/issues/278)).

---

## [0.13.0] - 2026-02-27

Major release completing Hydra-Python ([#66](https://github.com/CategoricalData/hydra/issues/66)) and Hydra-Java ([#166](https://github.com/CategoricalData/hydra/issues/166)) as self-hosting Hydra implementations
and demonstrating mutual self-hosting across all three languages.
Significant improvements to type inference, type checking, rewriting, and adaptation.
New language features include first-class Either types, typeclass inference, binary data support,
and a native JSON parser/writer.
Comprehensive tooling for cross-implementation bootstrapping
and provisional support for Go, Rust, and JavaScript targets.

### Highlights

- **Mutual self-hosting across three implementations**: Hydra is now fully self-hosting
  in Haskell ([#179](https://github.com/CategoricalData/hydra/issues/179)), Java, and Python, and can cross-generate between every combination
  of host and target language (9 paths total).
- **Hydra-Java is complete** ([#166](https://github.com/CategoricalData/hydra/issues/166)): all kernel and generation tests pass.
- **Hydra-Python is complete** ([#66](https://github.com/CategoricalData/hydra/issues/66)): 100% test parity with Haskell.
- **Language coders promoted into the Hydra kernel** ([#176](https://github.com/CategoricalData/hydra/issues/176)): Haskell, Java, and Python
  coders are now defined as Hydra DSL modules, making them self-hosting.
- **Either type support** ([#210](https://github.com/CategoricalData/hydra/issues/210)) with full inference, checking, and library support.
- **Native JSON parser and writer** ([#188](https://github.com/CategoricalData/hydra/issues/188), [#243](https://github.com/CategoricalData/hydra/issues/243), [#253](https://github.com/CategoricalData/hydra/issues/253)): Hydra's own JSON parser and writer
  replace the Aeson dependency; bootstrap-from-JSON architecture for cross-implementation
  code generation.

### Breaking changes

- Renamed `Optional` to `Maybe` throughout the codebase ([#204](https://github.com/CategoricalData/hydra/issues/204)):
  `hydra.lib.optionals` → `hydra.lib.maybes`; all `optional` variants renamed to `maybe`.
- Removed unlabeled product and sum types; replaced with pair types ([#212](https://github.com/CategoricalData/hydra/issues/212)).
- Renamed `hydra.core.TypedTerm` to `hydra.core.TypeApplicationTerm`.
- Renamed `hydra.json` to `hydra.json.model`.
- Renamed `hydra.lib.maps.remove` to `hydra.lib.maps.delete`.
- Removed deprecated `hydra.decoding` module.
- Removed old `hydra.mantle.Either` type (replaced by core `Either`).
- Removed `hydra.lib.tuples` library.
- Removed C# coder stub (C# syntax model remains).
- DSL syntax migration: removed `OverloadedStrings` for term expressions ([#238](https://github.com/CategoricalData/hydra/issues/238)).
- Removed `Hydra.Dsl.ShorthandTypes` ([#222](https://github.com/CategoricalData/hydra/issues/222)).

### New features

- Self-hosting in Haskell ([#179](https://github.com/CategoricalData/hydra/issues/179)) and full mutual cross-generation (Haskell ↔ Java ↔ Python).
- New bootstrapping demo validating all 9 paths across 249 modules.
- Promoted Haskell, Java, and Python coders from staging code into Hydra DSL sources ([#176](https://github.com/CategoricalData/hydra/issues/176)).
- JSON-as-source-of-truth bootstrapping architecture ([#243](https://github.com/CategoricalData/hydra/issues/243), [#253](https://github.com/CategoricalData/hydra/issues/253)):
  new executables and scripts enabling `bootstrap-from-json` for cross-implementation
  code generation.
- Generated term encoders and decoders replace legacy hand-coded modules ([#47](https://github.com/CategoricalData/hydra/issues/47)).
- Hydra-Python completion ([#66](https://github.com/CategoricalData/hydra/issues/66)): restructured project layout with `src/main` and
  `src/gen-main` ([#191](https://github.com/CategoricalData/hydra/issues/191)); full library implementations including `hydra.lib.flows`;
  `@lru_cache` optimization for nullary bindings; PyPy compatibility.
- Hydra-Java completion ([#166](https://github.com/CategoricalData/hydra/issues/166)): all kernel and generation tests pass; deep changes
  to Java coder; `Lazy` utility class for delayed evaluation; array-type support
  in Java serde; tail-call optimization in the Java coder; `Tuple` implements `Comparable`.
- Either type ([#210](https://github.com/CategoricalData/hydra/issues/210)): `EitherType`, `either` term constructor, `hydra.lib.eithers` library
  with `either`, `map`, `mapList`, `mapMaybe`, `bimap`, `bind`, `fromLeft`, `fromRight`,
  `isLeft`, `isRight`, `lefts`, `rights`, `partitionEithers`.
- Pair type as a core construct ([#211](https://github.com/CategoricalData/hydra/issues/211)).
- Void type ([#237](https://github.com/CategoricalData/hydra/issues/237)): uninhabited `void` type as the dual of `unit`; type-level only.
- Native JSON parser and writer ([#188](https://github.com/CategoricalData/hydra/issues/188), [#242](https://github.com/CategoricalData/hydra/issues/242)):
  bidirectional JSON encoder/decoder; replaces the Aeson dependency;
  cross-checked via a special test runner.
- Typeclass inference ([#164](https://github.com/CategoricalData/hydra/issues/164)):
  type schemes with typeclass constraints via `TypeVariableMetadata`;
  typeclass metadata on primitive definitions; Haskell coder uses typeclass info.
- Binary/`ByteString` support ([#172](https://github.com/CategoricalData/hydra/issues/172)): binary data via `ByteString` instead of `String`;
  Haskell coder uses `Data.ByteString`; new `binaryToBytes` primitive.
- Parser combinators: new `hydra.parsing` module with combinator types and DSL.
- Higher-order primitive interpreter ([#198](https://github.com/CategoricalData/hydra/issues/198)): all primitives are fully interpretable
  across all three implementations; legacy `requiresInterp` tag removed.
- Let hoisting and flattening: hoisting polymorphic let terms;
  refined hoisting for monomorphic bindings inside polymorphic ones;
  more efficient `liftLambdaAboveLet` ([#202](https://github.com/CategoricalData/hydra/issues/202));
  case-statement hoisting ([#241](https://github.com/CategoricalData/hydra/issues/241)); subterm hoisting helpers.
- Provisional language targets: Go ([#65](https://github.com/CategoricalData/hydra/issues/65)), Rust (with experimental type-level coder),
  JavaScript (syntax model, serde, DSL, generated sources), and Java/Python syntax DSLs.
- New adapter framework ([#236](https://github.com/CategoricalData/hydra/issues/236)): all external coders refactored
  (Haskell, YAML, Scala, JSON Schema, C++, PDL, Protobuf, GraphQL).
- Compact labeled records and variants ([#122](https://github.com/CategoricalData/hydra/issues/122)).
- New primitives:
  `hydra.lib.lists.find`, `hydra.lib.lists.partition`,
  `hydra.lib.flows.withDefault`, `hydra.lib.flows.foldl`,
  `hydra.lib.math.{max,min,abs,pred,signum,succ,even,odd}`,
  `hydra.lib.pairs.bimap`, `hydra.lib.eithers.bind`,
  `hydra.lib.literals.binaryToBytes`, complete `readXxx`/`showXxx` families,
  `hydra.lexical.chooseUniqueName`, `neg` renamed to `negate`,
  full floating-point math primitives in Python ([#208](https://github.com/CategoricalData/hydra/issues/208)).
- DeepCore DSL: a layer one level deeper than the Meta DSLs,
  for programs that construct programs that construct terms.
- `typeOf` implementation ([#168](https://github.com/CategoricalData/hydra/issues/168)).
- Implement `Comparable` for generated Java classes ([#131](https://github.com/CategoricalData/hydra/issues/131)); update of Hydra-Java ([#166](https://github.com/CategoricalData/hydra/issues/166)).
- Compact labeled records exploration ([#122](https://github.com/CategoricalData/hydra/issues/122)).
- Comparison primitives without typeclasses ([#187](https://github.com/CategoricalData/hydra/issues/187)).
- Investigated core support for Either and Flow monads ([#200](https://github.com/CategoricalData/hydra/issues/200)).

### Improvements

- Type system:
  - Refactored `hydra.inference` to create new module `hydra.checking`.
  - Inference checks after unification to prevent schema names from being unified
    with inferred type variables.
  - Type application terms preserved when preparing application terms for Python.
  - Sanity-check tuple projection index against arity during inference.
  - Bind lost type variables in term annotations.
  - Made `extendTypeContextForLet` tolerant of untyped bindings.
- Code generation:
  - Python: support for deeply-nested match statements; more complete `let` support;
    Pythonic syntax for polymorphic function definitions; refinements for complex
    case-hoisting scenarios; performance improvements ([#209](https://github.com/CategoricalData/hydra/issues/209), [#239](https://github.com/CategoricalData/hydra/issues/239), [#240](https://github.com/CategoricalData/hydra/issues/240)); inline
    let/case rewriting for Python targets ([#203](https://github.com/CategoricalData/hydra/issues/203)).
  - Java: method declaration style consistent with calling style.
  - Haskell: standardized typeclass names.
  - Increased maximum trace depth to support more complex sources.
- Common test suite promotion: all tests promoted into a shared, implementation-independent
  test kernel ([#213](https://github.com/CategoricalData/hydra/issues/213)).
- Statically-compiled test suite in Haskell ([#207](https://github.com/CategoricalData/hydra/issues/207)).
- Included all Hydra kernel types in test schema ([#205](https://github.com/CategoricalData/hydra/issues/205)).
- Reorganized Haskell DSL definitions; standardized imports.
- Added TODO comments to all unsafe primitives ([#201](https://github.com/CategoricalData/hydra/issues/201)).
- New `rewriteAndFoldTerm` utility for simultaneous rewriting and folding.
- Lexical helper for dereferencing schema types through aliases.
- Made JSON parser lazy with new `lazy` parser combinator.
- More efficient substitution helpers for empty substitutions.
- Precomputed type/inference context in kernel test runner for performance.
- Property graph encoding and decoding modules promoted into DSL.
- `hydra.tabular` and `hydra.pg.graphson` modules promoted into DSL.
- `hydra.show.*` modules generated into Java and Python.
- Aligned epsilon encoding with the LambdaGraph spec ([#89](https://github.com/CategoricalData/hydra/issues/89)).
- Fixed asymmetry of introductions and eliminations ([#86](https://github.com/CategoricalData/hydra/issues/86), [#134](https://github.com/CategoricalData/hydra/issues/134)).
- Minimized inferred type annotations ([#114](https://github.com/CategoricalData/hydra/issues/114)).
- Investigated combining products with records, sums with unions ([#196](https://github.com/CategoricalData/hydra/issues/196), [#212](https://github.com/CategoricalData/hydra/issues/212)).
- Refined type reduction in adapters ([#144](https://github.com/CategoricalData/hydra/issues/144)).
- Investigation of unification issues ([#163](https://github.com/CategoricalData/hydra/issues/163)).
- Refactored RowType ([#82](https://github.com/CategoricalData/hydra/issues/82)).
- LLM-assisted PG schemas and mappings ([#171](https://github.com/CategoricalData/hydra/issues/171)).
- Simplified unit-valued variants in Python ([#206](https://github.com/CategoricalData/hydra/issues/206)).
- Checked for inconsistencies between Term/TTerm and Type/TType DSLs ([#218](https://github.com/CategoricalData/hydra/issues/218)).
- GenPG demo: refactored to support Haskell, Python, and Java; Python runner;
  Java generation; finalized output format.
- Testing: extended test runners for let hoisting (Haskell, Python, Java);
  floating-point precision tests; ordering tests for `hydra.lib.maps`/`hydra.lib.sets`;
  inference tests for inferred System F terms; case-hoisting test cases; new JSON coder tests;
  thorough test cases for all primitives ([#199](https://github.com/CategoricalData/hydra/issues/199)).

### Bug fixes

- Fixed interpreter bugs causing test failures ([#235](https://github.com/CategoricalData/hydra/issues/235)).
- Fixed bug in type checking in connection with dead code.
- Fixed bug in `removeTypesFromTerm`.
- Fixed bug in `typeOfMap`.
- Fixed 32-bit max int value in `hydra.constants`.
- Fixed numeric precision in Python.
- Added `BigDecimal` support and fixed `uint8` (short) support in Java.
- Fixed Haskell coder with respect to imports for binary literals.
- Excluded `Prelude.encodeFloat` and `Prelude.decodeFloat` from generated Haskell
  due to name collisions.
- Fixed consistency issues in Python primitives:
  `hydra.lib.sets.toList`, `hydra.lib.maps.union` (precedence),
  `hydra.lib.strings.lines`, `hydra.lib.strings.readString` (dequoting),
  `hydra.lib.lists.apply`, `hydra.lib.maps.toList`.
- Fixed Haskell type signature of `hydra.lists.span`.
- Fixed issue with eta expansion of typed terms.
- Fixed shadowing issue in generated encoding modules.
- Added missing alternatives in `hydra.rewriting.rewriteTermM`.

### Documentation

- Updated main README with complete implementation status.
- Added Documentation sections to all implementation READMEs.
- Fixed outdated Code-organization.md (Python now uses `src/gen-main`).
- Fixed incorrect code paths in Implementation.md.
- Added Java section to Testing wiki.
- Comprehensive developer recipes in `docs/recipes/`.
- Documentation for tail-call optimization implementation.
- Added Haddock comments to Haskell primitives.
- Created wiki page on the release process ([#194](https://github.com/CategoricalData/hydra/issues/194)).

### Community

- Accepted babeloff's `isTrivialTerm` changes.

---

## [0.12.0] - 2025-08-28

A consolidation release: significant Python progress, kernel-level cleanup,
and a wave of bookkeeping closures for Hydra-Java module ports.

### Breaking changes

- Removed `hydra.decoding` module ([#190](https://github.com/CategoricalData/hydra/issues/190)).
- Flattened dependency tiers; eliminated tier-1, tier-2, tier-3 organization ([#184](https://github.com/CategoricalData/hydra/issues/184)).
- Removed `typed` term variant ([#173](https://github.com/CategoricalData/hydra/issues/173), [#162](https://github.com/CategoricalData/hydra/issues/162)).
- Module naming changes: moved tabular and relational modules into kernel ([#152](https://github.com/CategoricalData/hydra/issues/152)).
- Standardized on uncurried helper functions in term-level DSLs ([#174](https://github.com/CategoricalData/hydra/issues/174)).
- Renamed `hydra.lib.flows.traverseOptional` to `hydra.lib.flows.mapOptional`.
- Eliminated camel-cased namespace parts from the kernel ([#152](https://github.com/CategoricalData/hydra/issues/152)).
- Replaced list and optional eliminations with primitive functions ([#150](https://github.com/CategoricalData/hydra/issues/150)).
- Moved `Hydra.Ext` to hydra-ext ([#178](https://github.com/CategoricalData/hydra/issues/178)); moved 'ext' sources into hydra-ext ([#189](https://github.com/CategoricalData/hydra/issues/189)).

### New features

- Significant progress toward Hydra-Python completion:
  generated all kernel types and terms into Python;
  added `Decimal` support for bigfloat values;
  environment tracking for variable scoping;
  generated `hydra.languages` into Python;
  `__hash__` and `__eq__` on serializable generated classes ([#160](https://github.com/CategoricalData/hydra/issues/160)).
- Designated `unit` term and type variants ([#186](https://github.com/CategoricalData/hydra/issues/186)).
- `hydra.lib.flows.mapElems` and `hydra.lib.flows.mapKeys` utilities.
- Promoted JSON coder into the DSL ([#181](https://github.com/CategoricalData/hydra/issues/181)).
- Promoted JSON utilities into the DSL ([#181](https://github.com/CategoricalData/hydra/issues/181)).
- C# coder ([#139](https://github.com/CategoricalData/hydra/issues/139)).
- GQL model and parser ([#140](https://github.com/CategoricalData/hydra/issues/140)).
- Tabular adapters ([#142](https://github.com/CategoricalData/hydra/issues/142)).
- Type-level C++ coder ([#170](https://github.com/CategoricalData/hydra/issues/170)).
- Variable-types-to-Haskell-typedefs transformation ([#70](https://github.com/CategoricalData/hydra/issues/70)).
- A newline at the end of each generated file ([#154](https://github.com/CategoricalData/hydra/issues/154)).
- Refactor kernel modules and primitives by connectivity ([#177](https://github.com/CategoricalData/hydra/issues/177)).

### Improvements

- Condensed repeated elements in error traces ([#165](https://github.com/CategoricalData/hydra/issues/165)).
- Fixed transitive schema dependencies ([#185](https://github.com/CategoricalData/hydra/issues/185)).
- Improved adapter solution with respect to literals.
- Better handling of type variables in Python coder.
- Enhanced term-level Python generation with proper ordering to minimize forward references.
- Topo-sort helper function for dependency management.
- Updated all Python libraries with latest changes.
- Distinguished between deannotation and detyping of terms.
- Adapted primitives when applying language constraints to a graph.
- Use unqualified names where possible in generated code ([#153](https://github.com/CategoricalData/hydra/issues/153)).
- Eliminated `Data.Graph` (containers) dependency ([#167](https://github.com/CategoricalData/hydra/issues/167)).
- "Close the loop" demonstration ([#175](https://github.com/CategoricalData/hydra/issues/175)).
- Implemented `typeOf` ([#168](https://github.com/CategoricalData/hydra/issues/168)).

### Bug fixes

- Fixed System F terms for records and case statements ([#168](https://github.com/CategoricalData/hydra/issues/168)).
- Fixed issue with transitive type-level module dependencies ([#185](https://github.com/CategoricalData/hydra/issues/185)).
- Corrected handling of variable references in Python application terms.
- Fixed nullary functions in Python (added empty parens).
- Added missing alternatives in `hydra.rewriting.rewriteTermM`.

### Bookkeeping

- Closed long-standing Hydra-Java module-port issues
  ([#9](https://github.com/CategoricalData/hydra/issues/9), [#11](https://github.com/CategoricalData/hydra/issues/11), [#15](https://github.com/CategoricalData/hydra/issues/15), [#16](https://github.com/CategoricalData/hydra/issues/16), [#18](https://github.com/CategoricalData/hydra/issues/18), [#19](https://github.com/CategoricalData/hydra/issues/19), [#20](https://github.com/CategoricalData/hydra/issues/20), [#21](https://github.com/CategoricalData/hydra/issues/21), [#22](https://github.com/CategoricalData/hydra/issues/22), [#23](https://github.com/CategoricalData/hydra/issues/23), [#25](https://github.com/CategoricalData/hydra/issues/25), [#44](https://github.com/CategoricalData/hydra/issues/44), [#45](https://github.com/CategoricalData/hydra/issues/45));
  most of the underlying work shipped in earlier releases.
- Closed Hydra-Java DSL-port issues ([#24](https://github.com/CategoricalData/hydra/issues/24), [#26](https://github.com/CategoricalData/hydra/issues/26), [#27](https://github.com/CategoricalData/hydra/issues/27), [#28](https://github.com/CategoricalData/hydra/issues/28), [#29](https://github.com/CategoricalData/hydra/issues/29)) and
  the Scala/Avro tracking issues ([#77](https://github.com/CategoricalData/hydra/issues/77), [#81](https://github.com/CategoricalData/hydra/issues/81)); these had been resolved
  by earlier releases (Scala in 0.14.0, Avro bidi in 0.14.0).

### Documentation

- Updated Hydra-Haskell README.
- Updated Hydra-Java README with corrected links.
- Updated JavaDocs.

---

## [0.11.0] - 2025-03-16

Untagged in-repository version.
A type-inference rebase release: major restructuring of inference internals
to align with Algorithm W, plus a sweeping removal of explicit type annotations
across the kernel.

### Highlights

- **Inference rebased on Algorithm W** ([#118](https://github.com/CategoricalData/hydra/issues/118)): unify-early strategy ([#146](https://github.com/CategoricalData/hydra/issues/146)),
  infinite-type checks restored ([#116](https://github.com/CategoricalData/hydra/issues/116)), recursive-element inference ([#90](https://github.com/CategoricalData/hydra/issues/90)),
  unified handling of elements and let bindings ([#112](https://github.com/CategoricalData/hydra/issues/112)), minimized manual
  type annotations ([#119](https://github.com/CategoricalData/hydra/issues/119)).
- **`hydra.inference` module** introduced for inference type definitions;
  substitution and unification moved up a level.

### Breaking changes

- Argument order of `Logic.ifElse` changed ([#147](https://github.com/CategoricalData/hydra/issues/147)).

### New features

- Inference test cases promoted into the common test suite ([#148](https://github.com/CategoricalData/hydra/issues/148));
  added "kernel examples" inference tests; more recursion / mutual recursion cases.

### Improvements

- Removed type annotations across all kernel sources ([#119](https://github.com/CategoricalData/hydra/issues/119)).
- Migrated to fully-applied primitive library DSLs ([#157](https://github.com/CategoricalData/hydra/issues/157)).
- Aligned `Graph` and `Element` with `LetBinding` ([#159](https://github.com/CategoricalData/hydra/issues/159)).
- `hydra.core.Unit` recognized by the Haskell coder.
- Refactored inference tests.

### Bug fixes

- Fix for underdetermined type in `hydra.decode`.

---

## [0.10.0] - 2025-02-19

Untagged in-repository version.
Adds Hydra-Python (initial completion), a GraphSON coder,
provisional Hydra-Go support, and dot-separated namespace conventions.

### Highlights

- **Hydra-Python initial completion** ([#80](https://github.com/CategoricalData/hydra/issues/80), [#66](https://github.com/CategoricalData/hydra/issues/66)): Python coder, generated kernel
  modules in Python, and full library implementations across kernel namespaces.
- **GraphSON coder** ([#79](https://github.com/CategoricalData/hydra/issues/79)).
- **Provisional Hydra-Go** ([#65](https://github.com/CategoricalData/hydra/issues/65)).
- **Namespace formatting** standardized to dot-separated form ([#151](https://github.com/CategoricalData/hydra/issues/151)).

### Breaking changes

- All namespaces use dot-separated form ([#151](https://github.com/CategoricalData/hydra/issues/151)).

### New features

- Hydra-Python: Python coder; generated `hydra.coreEncoding`, `hydra.strip`,
  `hydra.literals` and other kernel modules in Python; tuple-expression support;
  updated `hydra.constants` in Python.
- GraphSON coder ([#79](https://github.com/CategoricalData/hydra/issues/79)).
- Provisional Hydra-Go ([#65](https://github.com/CategoricalData/hydra/issues/65)).
- `string-to-char-list` and `char-list-to-string` primitives ([#149](https://github.com/CategoricalData/hydra/issues/149)).
- Restored normalization for generated term variables ([#145](https://github.com/CategoricalData/hydra/issues/145)).

### Improvements

- Re-leveled dependency tiers ([#135](https://github.com/CategoricalData/hydra/issues/135)).
- Updated all Java, Haskell, hydra-ext, and Python primitives to current sources.

---

## [0.9.0] - 2025-01-06

Untagged in-repository version.
Bootstraps Hydra-Python and the JSON Schema coder; introduces a fluent Java DSL for flows.

### Highlights

- **JSON Schema coder** ([#141](https://github.com/CategoricalData/hydra/issues/141)).
- **Python coder scaffold**: serde, language constraints, and generated Haskell
  sources for Python.
- **Fluent-style Java DSL for flows** ([#143](https://github.com/CategoricalData/hydra/issues/143)).

### New features

- JSON Schema coder ([#141](https://github.com/CategoricalData/hydra/issues/141)).
- Python coder scaffold and serde.
- Provisional Python language constraints module.
- Fluent-style Java DSL for flows ([#143](https://github.com/CategoricalData/hydra/issues/143)); moved Flows DSL into `hydra.dsl`.
- New `hydra.coders` DSL.
- New DSL functions for core variants.

### Improvements

- Generalized `Namespaces` so it can be used for languages other than Haskell.
- Local-name-only Python type aliases (the directory tree provides the namespace).
- Coders DSL used to simplify Java language-constraint sources.
- Removed redundant productions in the Python grammar.
- Added unit tests for fluent flows.

### Documentation

- Updated JavaDocs for 0.9.0.

---

## [0.8.1] - 2024-09-24

Patch release.

### Improvements

- Generalized the property graph merging utility to accept type systems other than Hydra Core.

---

## [0.8.0] - 2024-09-09

C# support ([#139](https://github.com/CategoricalData/hydra/issues/139)), Graphviz DOT coder, term accessors, and a small breaking change in Java
to support Spark.

### Breaking changes

- Made `FlowException` serializable for Spark support (may affect existing error handling).

### New features

- C# syntax module based on the Microsoft ANTLR grammar ([#139](https://github.com/CategoricalData/hydra/issues/139)).
- Graphviz DOT coder ([#136](https://github.com/CategoricalData/hydra/issues/136)):
  full support for lambdas and recursive `let` statements;
  compact 'accessor graph' visualization option;
  customizable label styles;
  highlighted let-bound terms; edge labels.
- Term accessor type to facilitate lenses and path-aware transformations.
- OpenGQL grammar and generated Haskell for the OpenGQL model ([#140](https://github.com/CategoricalData/hydra/issues/140)).

### Improvements

- Added `</>` as alternative to `@@` application operator in Haskell DSLs.
- Utilities for working with term accessors.
- More specific exception class for JSON decoding.
- Additional convenience methods on `JsonDecoding.java`.
- Used transitive dependencies in hydra-java and hydra-ext.
- Upgraded ANTLR to address a vulnerability.
- Moved TinkerPop utilities from `hydra/ext/org/apache/tinkerpop` into `hydra/pg`.

---

## [0.7.0] - 2024-08-21

Major refactoring of module organization and namespace management.
Establishes the DNS-style namespace convention in hydra-ext
and lifts property-graph models into a top-level `hydra/pg` namespace.

### Breaking changes

- Namespace reorganization: migrated to DNS-based module naming in hydra-ext ([#138](https://github.com/CategoricalData/hydra/issues/138)):
  `hydra/ext/avro` → `hydra/ext/org/apache/avro`,
  `hydra/ext/graphql` → `hydra/ext/org/graphql`,
  `hydra/ext/yaml` → `hydra/ext/org/yaml`,
  `hydra/ext/json/decoding` → `hydra/ext/org/json/decoding`,
  `hydra/ext/rdf` → `hydra/ext/org/w3/rdf`,
  `hydra/ext/shacl` → `hydra/ext/org/w3/shacl`,
  `hydra/ext/tinkerpop` → `hydra/ext/org/apache/tinkerpop`.
- Property graphs: promoted property graph modules from
  `hydra/ext/org/apache/tinkerpop` to `hydra/pg`.
- Project structure: renamed `hydra-extensions` to `hydra-ext`;
  renamed `hydra/langs` to `hydra/ext` ([#138](https://github.com/CategoricalData/hydra/issues/138));
  made hydra-ext into a Gradle subproject alongside hydra-java;
  added top-level Gradle build.

### Improvements

- Moved TinkerPop modules from hydra-haskell into hydra-ext for better separation.
- Moved miscellaneous models to `Hydra.Ext.Other` ([#138](https://github.com/CategoricalData/hydra/issues/138)).
- Moved XML Schema, SQL, ShEx, and OWL models to hydra-ext.
- Moved KQL, Parquet, and Python modules to hydra-ext.
- Separated JavaDocs for hydra-java and hydra-ext.
- Updated publishing configuration in `build.gradle`.

---

## [0.6.0] - 2024-08-19

Type-system improvements (System F type abstraction/application; eliminated polymorphic
types from Hydra Core), expanded language support (Graphviz DOT model, generated Java
field-name constants), and revamped annotation handling.

### Breaking changes

- Eliminated `InferenceContext` helper type ([#103](https://github.com/CategoricalData/hydra/issues/103)).
- Changed typing environment from `Map Name Type` to `Map Name TypeScheme` in graphs ([#76](https://github.com/CategoricalData/hydra/issues/76)).
- Updated annotations and flows to use `map<Name, Term>` instead of `map<string, Term>` ([#133](https://github.com/CategoricalData/hydra/issues/133)).
- Unified `Name` and `FieldName`; aliased to `string` ([#121](https://github.com/CategoricalData/hydra/issues/121)).
- Renamed `hydra/core.UnitType` to `hydra/core.Unit` ([#123](https://github.com/CategoricalData/hydra/issues/123)).
- Eliminated annotation classes; Hydra has a single built-in notion of annotations ([#113](https://github.com/CategoricalData/hydra/issues/113)).
- Unified the `Nominal` type with `RowType` ([#115](https://github.com/CategoricalData/hydra/issues/115)).
- Removed the `extends` parameter for row types ([#132](https://github.com/CategoricalData/hydra/issues/132)).
- Replaced `hydra/Kv` with `hydra/Annotations` (rename revisited).

### New features

- System F support: `typeAbstraction` and `typeApplication` term constructors.
- Python3 syntax model based on the official Python BNF ([#80](https://github.com/CategoricalData/hydra/issues/80)).
- Graphviz DOT model and initial support ([#136](https://github.com/CategoricalData/hydra/issues/136)).
- Field-name constants generated in Java code generation ([#137](https://github.com/CategoricalData/hydra/issues/137)).
- Provisional Algorithm W implementation in Haskell (originally from @wisnesky), kept for reference.

### Improvements

- Primitive organization: Hydra primitives organized into libraries for namespace management.
- Code generation:
  - Escaped field name constants and `with_` methods in Java coder.
  - Generated field name constants in Java ([#137](https://github.com/CategoricalData/hydra/issues/137)).
  - Avoided duplicated comments in wrapper classes in generated Java.
  - Removed superfluous newtype comments in Haskell coder.
- Updated Delta Parquet model to follow the Java API more closely.
- Enriched OpenCypher features module with the complete list of standard Cypher functions.
- Added convenience methods to `JsonEncoding.java`.
- Restored `Hydra.Inference` subdirectory.
- Allowed arbitrary case for element names ([#7](https://github.com/CategoricalData/hydra/issues/7)).
- Corrected `uint8` representation in Java to `Short` ([#120](https://github.com/CategoricalData/hydra/issues/120)).

### Bug fixes

- Fixed handling of type annotations in term adapters.
- Fixed decoding of encoded terms annotated with a type.
- Corrected encoding of universal types in `showTerm` ([#117](https://github.com/CategoricalData/hydra/issues/117)).

---

## [0.5.3] - 2024-08-06

Patch release.
Preserves order of map key/value pairs and set elements during JSON serialization.

### Bug fixes

- Preserved ordering of key/value pairs and set elements in JSON output.

### New features

- Polymorphic `equal` primitive in Haskell and Java.
- Generated Hydra type definitions together with native instantiations of Hydra types
  in Haskell (a stepping stone toward generated coders, [#47](https://github.com/CategoricalData/hydra/issues/47)).

---

## [0.5.1] - 2024-08-01

Patch release.
Dependency updates and minor improvements following the 0.5.0 Hydra Core overhaul.

### Improvements

- Updated dependencies.

---

## [0.5.0] - 2024-07-26

Untagged in-repository version.
Major Hydra Core overhaul: eliminates polymorphic types in favor of explicit
TypeScheme; consolidates the annotation system; revamps `Let` term encoding.

### Breaking changes

- Eliminated polymorphic types from Hydra Core in Haskell ([#125](https://github.com/CategoricalData/hydra/issues/125)):
  removed type parameters from `hydra/core` types in Hydra-Java; replaced type schemes
  with forall types ([#76](https://github.com/CategoricalData/hydra/issues/76)).
- Revamped core encoding and `Let`: bindings are now a list of
  `(name, term, optional type scheme)` triplets instead of a map.
- Unified typed-term types and moved `TypeScheme` into Hydra Core.
- Eliminated `AnnotationClass`; Hydra has a single built-in notion of annotations now ([#113](https://github.com/CategoricalData/hydra/issues/113)).
- Renamed and refactored phantom-type wrappers ([#128](https://github.com/CategoricalData/hydra/issues/128)); removed deprecated `Reference`
  type from `hydra/phantoms`.
- Removed incomplete support for stream types and stream terms ([#88](https://github.com/CategoricalData/hydra/issues/88)).

### New features

- `LiteralTypes` DSL module so literals can be built independently of terms.
- `Hydra.Minimal` module to facilitate collaboration on Hydra application prototypes.
- `TypeConstraint` type added to the kernel.
- `foldl` primitive in Haskell and Java; DSL uses `foldl` instead of the built-in
  list elimination term by default.

### Improvements

- Improvements to Java and JSON coders; improved untyped JSON coder.
- Pre-order and post-order term-traversal test cases added.
- Refactored type inference tests.
- Restored generated Java (Core through Tier 3) with only a few manual tweaks.
- Element names allow arbitrary case ([#7](https://github.com/CategoricalData/hydra/issues/7)).

---

## [0.4.0] - 2024-07-10

Untagged in-repository version.
Adds null checks to generated Java (breaking, but justified — Hydra-Java disallows nulls),
the Gremlin model, and Protobuf annotation refinements.

### Breaking changes

- Null checks added to constructors and `withXXX()` methods in generated Java;
  null values are no longer permitted in Hydra-Java.
- Removed Java 8 restriction (raised minimum Java version).

### New features

- Gremlin model ([#127](https://github.com/CategoricalData/hydra/issues/127)); generated Haskell for Gremlin.
- `hydra/lib/lists.safeHead` primitive in Haskell (necessary in Java due to eager evaluation).
- Support for Protobuf `deprecated=true` annotation; non-string Protobuf options.
- Java options in generated Protobuf.

### Improvements

- Used `java.util.Objects.requireNonNull` instead of a custom null check in generated Java.
- Added 'automatically generated file' disclaimer to generated Java files.
- Added autogen comments and null checks to (most) generated Java.
- Added necessary schema-level dependencies for built-in modules.
- Added null checks to the Flows DSL in Java.

---

## [0.3.0] - 2024-06-05

Untagged in-repository version.
Adds an OpenCypher parser based on an ANTLR grammar ([#124](https://github.com/CategoricalData/hydra/issues/124)),
a KQL (Kusto Query Language) model and serializer,
a Delta Parquet model,
and an early property graph queries model in the style of Cypher.

### New features

- OpenCypher parser based on the OpenCypher M23 ANTLR grammar ([#124](https://github.com/CategoricalData/hydra/issues/124));
  ANTLR added as a build dependency;
  large Cypher test suite drawn from the Cypher Manual.
- Cypher-to-PG-query transformer (Java; partially implemented).
- Property graph queries DSL and generated property graph query classes in Java.
- Property graph queries model (Cypher / future GQL style).
- KQL (Kusto Query Language) initial model and basic serializer.
- Delta Parquet model with generated sources.

### Improvements

- Java options and `deprecated=true` support in generated Protobuf.
- Convenience methods in Java.

---

## [0.2.0] - 2024-01-10

Hydra-Java 0.2.0 release.
Significant Java tooling and DSL build-out, Protobuf bidirectional coder,
Python3 syntax model ([#80](https://github.com/CategoricalData/hydra/issues/80)), property graph validation ([#100](https://github.com/CategoricalData/hydra/issues/100)),
JSON bidirectional support in Java ([#104](https://github.com/CategoricalData/hydra/issues/104)),
OpenCypher initial model ([#108](https://github.com/CategoricalData/hydra/issues/108)),
Cypher unification, and the start of the typed-DSL story in Haskell.

### New features

- Property graph validation: validator type, optionality on property types,
  customizable id/property handling in the merging adapter, fine-tuned validation,
  comprehensive unit tests in Java ([#100](https://github.com/CategoricalData/hydra/issues/100)).
- Bidirectional JSON serialization/deserialization in Java ([#104](https://github.com/CategoricalData/hydra/issues/104)).
- Checkstyle configuration based on Google style guide ([#111](https://github.com/CategoricalData/hydra/issues/111)).
- Python3 syntax model based on the official Python BNF ([#80](https://github.com/CategoricalData/hydra/issues/80)).
- Initial OpenCypher model and parser scaffold ([#108](https://github.com/CategoricalData/hydra/issues/108)).
- Protobuf coder ([#99](https://github.com/CategoricalData/hydra/issues/99)): type encoder, field numbering, formatting, deprecated annotation,
  Java options, non-string options.
- Adapter framework tolerance of recursive types ([#58](https://github.com/CategoricalData/hydra/issues/58)); default branch for case
  statements ([#60](https://github.com/CategoricalData/hydra/issues/60)).
- Topological sort in type inference ([#67](https://github.com/CategoricalData/hydra/issues/67)).
- `hydra/query` model ([#73](https://github.com/CategoricalData/hydra/issues/73)).
- Records-to-TinkerPop-elements coder ([#64](https://github.com/CategoricalData/hydra/issues/64)).
- Equality primitives for all literal types ([#92](https://github.com/CategoricalData/hydra/issues/92)); polymorphic logic primitives ([#95](https://github.com/CategoricalData/hydra/issues/95)).
- `mapKeys` primitive ([#93](https://github.com/CategoricalData/hydra/issues/93)).
- Tuple support in Java ([#94](https://github.com/CategoricalData/hydra/issues/94)).
- Java 8 as an optional target ([#96](https://github.com/CategoricalData/hydra/issues/96)); optionally generate Java classes as `Serializable` ([#97](https://github.com/CategoricalData/hydra/issues/97)).
- Bidirectional "merged vertex" and "merged edge" coders ([#106](https://github.com/CategoricalData/hydra/issues/106)).
- Nullability and parameterization in the tabular model ([#107](https://github.com/CategoricalData/hydra/issues/107)).
- Term-level / type-level dependency distinction for modules ([#109](https://github.com/CategoricalData/hydra/issues/109)).
- Flatten nested `let` terms for transformation into Java ([#110](https://github.com/CategoricalData/hydra/issues/110)).
- Various `Flow` utilities in Java: `bind3`; convenience methods for consuming results;
  `fromFlow` variants including one that throws.

### Improvements

- Hydra-Java module ports ([#10](https://github.com/CategoricalData/hydra/issues/10), [#12](https://github.com/CategoricalData/hydra/issues/12), [#13](https://github.com/CategoricalData/hydra/issues/13), [#14](https://github.com/CategoricalData/hydra/issues/14), [#17](https://github.com/CategoricalData/hydra/issues/17), [#30](https://github.com/CategoricalData/hydra/issues/30), [#31](https://github.com/CategoricalData/hydra/issues/31), [#32](https://github.com/CategoricalData/hydra/issues/32), [#33](https://github.com/CategoricalData/hydra/issues/33), [#34](https://github.com/CategoricalData/hydra/issues/34), [#35](https://github.com/CategoricalData/hydra/issues/35),
  [#38](https://github.com/CategoricalData/hydra/issues/38), [#39](https://github.com/CategoricalData/hydra/issues/39), [#41](https://github.com/CategoricalData/hydra/issues/41), [#43](https://github.com/CategoricalData/hydra/issues/43), [#48](https://github.com/CategoricalData/hydra/issues/48), [#71](https://github.com/CategoricalData/hydra/issues/71), [#72](https://github.com/CategoricalData/hydra/issues/72), [#75](https://github.com/CategoricalData/hydra/issues/75), [#83](https://github.com/CategoricalData/hydra/issues/83)):
  `Common`, `CoreEncoding`, `CoreLanguage`, `Kernel`, `Flows`, `Lists`, `Literals`,
  `Math`, `Sets`, `Strings`, `Optionals`, `Maps`, `Flows` primitives, `Sets` primitives.
- Common DSLs in Haskell: Flow support ([#68](https://github.com/CategoricalData/hydra/issues/68)), Let support ([#69](https://github.com/CategoricalData/hydra/issues/69)).
- Renamed annotation type parameter `m` to `a` ([#41](https://github.com/CategoricalData/hydra/issues/41)).
- Updated wrapper, element, and variable types ([#75](https://github.com/CategoricalData/hydra/issues/75)).
- Removed `schema` field from `Element` ([#83](https://github.com/CategoricalData/hydra/issues/83)).
- GraphQL coder ([#78](https://github.com/CategoricalData/hydra/issues/78)).
- Code quality:
  - Updated main and test sources to conform to Checkstyle configuration ([#111](https://github.com/CategoricalData/hydra/issues/111)).
  - Extended line-length limit from 100 to 120 characters.
  - Disabled overly restrictive indentation and import-order rules.
  - Disabled `RightCurlyAlone` for compact inline map definitions.
- Streamlined property-graph element merging to unify properties with identical
  keys and types ([#106](https://github.com/CategoricalData/hydra/issues/106)).
- Convenience functions for printing literals and literal types in the Java DSL.
- Minor addition to JSON decoding.
- DSL convenience: alphabetic-case flexibility for element names ([#7](https://github.com/CategoricalData/hydra/issues/7)).

### Bug fixes

- Fixed type annotations for the Sets Java port ([#48](https://github.com/CategoricalData/hydra/issues/48)).
- Various minor fixes during the Java module ports.

---

## [0.1.1] - 2022-12-04

Patch release the same day as 0.1.0.
README polish only.

---

## [0.1.0] - 2022-12-04

First packaged release of Hydra (Hackage).
This release contains the complete foundation of Hydra.

### Core language

- Hydra's core type and data languages (`hydra.core`).
- Core models for graphs and modules.
- Computation model with the `Flow` monad.
- BNF grammars support.
- Phantom types.
- Basic operations on types and terms.

### Type system

- Hindley–Milner-style type inference.
- Type schemes with polymorphism.
- Type/term validation.

### Transformations

- Adapter system: type-to-type rewriting and transformation.
- Coders:
  Haskell coder (types and terms),
  Java coder (types and terms),
  partial Scala coder (terms only),
  Avro coder,
  JSON coder,
  PDL (Pegasus Data Language) coder,
  RDF + SHACL coder,
  YAML coder.

### Language support

- Models for GraphQL, OWL (Web Ontology Language), ShEx (Shape Expressions),
  and TinkerPop-style property graphs.

### Developer tools

- Type-construction DSL and term-construction DSL.
- QuickCheck property-based tests.

### Implementations

- Hydra-Haskell: bootstrapping implementation with full kernel.
- Hydra-Java: Java implementation with mature tooling.

### Community

- Set up the LambdaGraph Discord server ([#2](https://github.com/CategoricalData/hydra/issues/2)).

---

## Contributing

We welcome contributions! Please see:

- [Developer recipes](https://github.com/CategoricalData/hydra/tree/main/docs/recipes)
- [LambdaGraph Discord](https://bit.ly/lg-discord)

## Release process

See the [Release policy](https://github.com/CategoricalData/hydra/wiki/Release-policy)
wiki page and [docs/release-workflow.md](docs/release-workflow.md)
for information on how Hydra releases are versioned, built, and published.
