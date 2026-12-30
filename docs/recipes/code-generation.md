# Generating code with Hydra

A guide to generating source code in target languages from Hydra module definitions.

## Prerequisites

- Familiarity with Hydra's module system (see [Concepts](https://github.com/CategoricalData/hydra/wiki/Concepts))
- A working build environment for at least one host language (see the per-package READMEs under `packages/`)

## Overview

Hydra modules can be defined in any host language's DSL and generated
into any target language (Haskell, Java, Python, Scala, TypeScript, Lisp dialects,
plus schema-only targets like Rocq, Rust, GraphQL, etc.).
There are two source representations for modules:

- **DSL modules** are human-authored source code, designed for readability
  and maintainability. They live under `packages/<pkg>/src/main/<lang>/`
  and are consumed directly by the corresponding host's `writeXxx` /
  self-host driver.
- **JSON modules** are a language-neutral interchange format, exported
  from DSL modules. They live under `dist/json/<pkg>/src/main/json/`
  and allow any host language to load modules and generate code
  without depending on the original authoring language. The
  `bootstrap-from-json` CLI consumes these.

The typical workflow is:

```
DSL modules  ---(Phase 1)--->  JSON modules  ---(Phase 2)--->  generated code
(packages/)                    (dist/json/)                    (dist/<lang>/)
```

The authoring host language varies per package:

| Package | Source of truth (Phase 1) | Self-host script |
|---------|---------------------------|------------------|
| hydra-kernel | Haskell (`src/main/haskell/Hydra/Sources/Kernel/`) | `heads/haskell/bin/sync-haskell.sh` (Phase 1 of) |
| hydra-haskell | Haskell (`src/main/haskell/Hydra/Sources/Haskell/`) | (same as above) |
| **hydra-jvm** | **Java (`src/main/java/hydra/sources/jvm/`)** | (Phase 5 via `bin/generate-hydra-java-from-java.sh`) |
| **hydra-java** | **Java (`src/main/java/hydra/sources/java/`)** | `bin/generate-hydra-java-from-java.sh` |
| **hydra-python** | **Python (`src/main/python/hydra/sources/python/`)** | `bin/generate-hydra-python-from-python.sh` |
| **hydra-scala** | **Scala (`src/main/scala/hydra/sources/scala/`)** | `bin/generate-hydra-scala-from-scala.sh` |
| hydra-lisp, hydra-pg, hydra-rdf, hydra-ext, ... | Haskell (`src/main/haskell/...`) | (Haskell Phase 1) |

> **hydra-jvm, hydra-java, hydra-python, and hydra-scala are host-native, sole source of truth
> (#346/#370/#505/#509):** their coder sources are authored in Java, Python, and Scala under
> `packages/hydra-{jvm,java,python,scala}/src/main/{java,python,scala}/hydra/sources/`. The legacy
> Haskell DSL copies have been **deleted** — there is no fallback. The native
> drivers (`bin/generate-hydra-{java,python,scala}-from-{java,python,scala}.sh`, run by `bin/sync.sh`
> Phase 5) are the sole writers of `dist/json/hydra-{jvm,java,python,scala}/`. `hydra-jvm` is
> generated in the same Phase 5 pass as `hydra-java` (it contains shared JVM helpers
> depended on by both `hydra-java` and `hydra-scala`). Java and Python default to
> the **published host** (Maven `hydra-java` / PyPI `hydra-python`, version from
> `hydra.json` `hostVersion`); Scala currently runs only against the local sbt build (no
> published-host probe yet). `update-json-main` still *loads* the resulting
> `hydra.{jvm,java,python,scala}.*` JSON into its inference universe so cross-package
> references resolve, but no longer *generates* it. See
> [The build system § Consuming published hosts](../build-system.md#consuming-published-hosts)
> and [Migration shims](migration-shims.md).

## Per-package layout

Generated code is partitioned across per-package `dist/<lang>/<pkg>/`
trees rather than a single flat `dist/<lang>/` directory. Each package
(hydra-kernel, hydra-haskell, hydra-jvm, hydra-java, hydra-python, hydra-scala,
hydra-lisp, hydra-pg, hydra-rdf, hydra-rocq, hydra-typescript, hydra-wasm,
hydra-ext) owns a range of module names, and the generated output for
those module names lands under that package's directory.

Each package's `package.json` may declare a `targetLanguages` field
restricting which target languages the package is regenerated to. For
example, `hydra-rocq` and `hydra-typescript` are coder libraries
implemented only against the Haskell runtime, so their
`targetLanguages` is `["haskell"]`.

`dist/json/` is the tracked source of truth; every `dist/<lang>/` tree is gitignored and regenerated
from it on each sync. On a cold clone, `dist/haskell/` is seeded by a published-host driver (see
[build-system.md § Bootstrapping dist/haskell/ from the published host](../build-system.md#bootstrapping-disthaskell-from-the-published-host)).

## The writeXxx functions

All code generation functions follow the same signature pattern:

```
writeXxx(outputDir, universeModules, modulesToGenerate) -> filesWritten
```

- **outputDir**: The base directory where generated files are written.
- **universeModules**: All modules needed for type and term resolution.
  This is the dependency context -- it must include all transitive
  dependencies of the modules being generated, even if those dependencies
  are not themselves being generated.
- **modulesToGenerate**: The subset of modules that actually get written
  to files.

The universe and generate lists are often the same, but they differ
when you generate a subset of modules that depend on others. If the
universe is missing a transitive dependency, generation may fail with
unresolved type references or produce incomplete output.

### Available targets

Full implementations (types + terms):

| Function | Target | Notes |
|----------|--------|-------|
| `writeHaskell` | Haskell | |
| `writeJava` | Java | Hoists polymorphic let bindings to class fields |
| `writePython` | Python | Hoists case statements to let bindings |
| `writeScala` | Scala 3 | |
| `writeClojure` | Clojure | |
| `writeScheme` | Scheme | |
| `writeCommonLisp` | Common Lisp | |
| `writeEmacsLisp` | Emacs Lisp | |

Schema-only (types, no terms):

| Function | Target |
|----------|--------|
| `writeCpp` | C++ headers |
| `writeGraphql` | GraphQL schema |
| `writeJsonSchema` | JSON Schema (2020-12) |
| `writeProtobuf` | Protocol Buffers (Proto3) |
| `writePdl` | Pegasus Data Language |
| `writeRust` | Rust |

### Output conventions

Generated files follow language-specific naming conventions:

| Language | Path pattern | Example for `hydra.core.model` |
|----------|-------------|--------------------------------|
| Haskell | `Prefix/Module.hs` | `Hydra/Core/Model.hs` |
| Java | `namespace/module/Type.java` (one class per type) | `hydra/core/model/Term.java` |
| Python | `namespace/module.py` | `hydra/core/model.py` |
| Scala | `namespace/module.scala` | `hydra/core/model.scala` |

## The sync scripts

For regenerating Hydra's own implementations, sync scripts automate the
full pipeline. These are the standard developer entry point.

### The three-layer script stack

The sync infrastructure is organized as three layers, with a small set
of orchestrators above them:

| Layer | Script | Role |
|-------|--------|------|
| 1 (transform) | `heads/haskell/bin/transform-haskell-dsl-to-json.sh` | DSL → JSON for one package or `--all` packages |
| 1 (transform) | `heads/haskell/bin/transform-json-to-target.sh <lang>` | JSON → target language for one package |
| 2 (assemble) | `heads/<lang>/bin/assemble-distribution.sh <pkg>` | Produce `dist/<lang>/<pkg>/` (calls Layer 1 + post-processing) |
| 2 (assemble) | `heads/<lang>/bin/assemble-all.sh` | Batch: produce every `dist/<lang>/<pkg>/` in one universe load |
| 2.5 (test) | `heads/<lang>/bin/test-distribution.sh` | Run the target's test suite |
| 3 (orchestrate) | `bin/sync-packages.sh` | Phase 1 → Phase 2 → Phase 3 for one or more packages |
| 3 (orchestrate) | `bin/sync.sh` | Matrix tool (`--hosts H,...`, `--targets T,...`); Phase 1 + 2 only, **no tests** |
| 3 (orchestrate) | `bin/sync-all.sh` | Exhaustive run (every package × every target); runs tests via `sync-packages.sh` |

Every-day tasks:

```bash
# Full regen with tests (every target language × every package, fails fast)
bin/sync-all.sh

# Matrix prep before a bootstrapping-demo run
bin/sync.sh --hosts haskell,java,python --targets haskell,java,python

# Bootstrapping triad shorthand (host == target == {haskell, java, python})
bin/sync-default.sh

# Single-language wrappers (host == target)
bin/sync-java.sh
bin/sync-python.sh
bin/sync-scala.sh
bin/sync-clojure.sh        # or common-lisp, emacs-lisp, scheme

# Just one package, any target
bin/sync-packages.sh hydra-pg --targets java

# Skip target-language tests (Phase 3)
bin/sync-all.sh --no-tests
```

> **Note on `--hosts` semantics.**
> `bin/sync.sh` and `run-bootstrapping-demo.sh` both accept
> `--hosts` and `--targets` as comma-separated language lists, and
> the flag names line up so the two commands compose — but they
> mean opposite things.
> In `sync.sh`, `--hosts L` names a language whose host capability
> is to be *built*: Phase 4 emits each target's coder into L's
> language, so that after the run L can drive code generation.
> L is an *output* of the script.
> In `run-bootstrapping-demo.sh`, `--hosts L` names an existing
> host to *use* as a generator during the demo. L must already be
> built; it is an *input*.
> The same inversion applies to `--targets`: an emission output
> in `sync.sh`, an expectation about pre-existing dist/ state in
> `bootstrap`.

### Phases and cache model

`bin/sync.sh` runs three phases (Phase 1: DSL → JSON; Phase 2: per-target
assemble; Phase 3: tests). Each phase has its own freshness cache, and a
warm-cache run completes in a few seconds.

For the full model — phase contents, per-phase cache locations, skip
conditions, what invalidates what, and per-target generator stamps —
see [The Hydra build system](../build-system.md#phases-of-binsyncsh) and
[The cache model](../build-system.md#the-cache-model).

The procedural how-to for running sync continues below.

## Host-native self-host scripts

`hydra-java` and `hydra-python` are authored in their own host languages
(Java and Python respectively), and are now the sole source of truth: the
legacy Haskell DSL copies have been deleted (#346/#509; see
[Overview](#overview)). The two corresponding scripts run Phase 1 directly
from the host-native sources, no Haskell required:

```bash
# Regenerate dist/json/hydra-java/ from the Java DSL sources
bin/generate-hydra-java-from-java.sh
bin/generate-hydra-java-from-java.sh --compare        # byte-compare to canonical
bin/generate-hydra-java-from-java.sh --force-rebuild  # rebuild Java host first

# Regenerate dist/json/hydra-python/ from the Python DSL sources
bin/generate-hydra-python-from-python.sh
bin/generate-hydra-python-from-python.sh --pypy       # ~4x faster than CPython
bin/generate-hydra-python-from-python.sh --compare
bin/generate-hydra-python-from-python.sh --force-rebuild
```

Both scripts:
1. Run a prerequisite sync to ensure the `dist/` trees they read from
   are current: `bin/sync.sh` (full) for the Java generator, because the
   gradle rollup imports cross-language `dist/java/hydra-{python,haskell,
   lisp,scala}/`; `bin/sync-python.sh` (scoped) for the Python generator,
   which only reads `dist/python/hydra-{kernel,python}/`. The sync call
   is gated by the `HYDRA_IN_SYNC` env var so that `bin/sync.sh` Phase 5
   invoking these wrappers doesn't recurse. Warm-cache sync is fast
   (~3 minutes for full, less for scoped); cold-cache is self-healing.
   See [the sync skill's pitfalls](../../.agents/skills/sync/references/pitfalls.md) under "Wrapper
   scripts auto-sync; testers don't" for the full convention.
2. Run the native DSL → JSON driver (`hydra.UpdateJavaJson` via
   `bin/update-java-json.sh` / `bin/update-python-json.py` / `hydra.UpdateScalaJson` via
   `bin/generate-hydra-scala-from-scala.sh`), which loads the kernel universe from
   `dist/json/hydra-kernel/`, imports/reflects on the package's DSL source modules,
   infers types, and writes the resulting JSON.
3. Optionally byte-compare the new output to the existing
   `dist/json/hydra-{java,python,scala}/` to verify byte-identical reproduction
   of canonical.

Use these when you have edited the Java, Python, or Scala DSL sources and need to
refresh `dist/json/` from them.
A Python coder edit needs further syncs to reach `dist/python/`; see
[Propagating a Python coder change](syncing-python.md#propagating-a-python-coder-change-to-distpython).

> See [bin/update-java-json.md](../../bin/update-java-json.md) and
> [bin/update-python-json.md](../../bin/update-python-json.md) for
> background on how each driver works internally, including the
> pre-computed type-scheme workaround used for `hydra.java.coder`.

> **Sync integration:** the main sync (`bin/sync.sh`) regenerates
> `dist/json/hydra-{java,python,scala}/` via the native drivers in Phase 5 (and heals
> Java/Python in Phase 1.5 when the kernel changed) — automatically, no explicit
> run needed. The Java and Python drivers default to the **published host**; pass
> `--local-host` (or set `hostOverrides["<host>"]="local"` in `hydra.json`) to build
> the coder from local `dist/` for a backward-incompatible kernel change. Scala
> currently runs only against the local sbt build. The
> `generate-hydra-{java,python,scala}-from-{java,python,scala}.sh` scripts run the
> same path standalone.

## Generating from DSL modules directly

When you have direct access to DSL-defined modules (e.g., in a GHCi
session or a Java program), call the `writeXxx` functions directly.

### Haskell example

```bash
cd heads/haskell
stack ghci --ghci-options='+RTS -K256M -A32M -RTS'
```

```haskell
import Hydra.Generation

-- Generate Java for all main modules
writeJava "../../dist/java/hydra-kernel/src/main/java" mainModules mainModules

-- Generate Python for kernel only
writePython "../../dist/python/hydra-kernel/src/main/python" kernelModules kernelModules

-- Generate GraphQL schema for specific modules
writeGraphql "/tmp/graphql" mainModules [myCustomModule]
```

Module lists are Haskell values from `Hydra.Sources.All`:

| Constant | Contents |
|----------|----------|
| `kernelModules` | Core kernel types and terms |
| `mainModules` | Kernel + standard libraries (encoders, decoders, DSLs) |
| `testModules` | Hydra-kernel test suite modules |
| `hydraExtModules` | All ext modules (coders, domain models) |

### Adding DSL wrapper generation for a new package

`update-json-main` and `update-json-manifest` produce per-package
`hydra.<root>.dsl.*` JSON wrappers from a list of "DSL input modules". By
default the list covers `hydra-kernel` and `hydra-haskell`. To enable
wrappers for an additional package (e.g., enabling `hydra-python` so
its source-DSL modules can resolve fully-qualified DSL accessors):

1. Add the package's module list to `dslTypeMods` in
   `heads/haskell/src/exec/update-json-main/Main.hs` and
   `heads/haskell/src/exec/update-json-manifest/Main.hs`.
2. Extend the `packageDslInputModules` dispatch in
   `heads/haskell/src/exec/transform-haskell-dsl-to-json/Main.hs` so
   the per-package split routes the package's modules into
   `dist/json/<pkg>/src/main/json/hydra/<root>/dsl/...`.
3. Bust caches once: delete `heads/haskell/.cache/phase1-input-cache.txt`
   and `dist/json/build/digest.json` before the next sync, since these
   exec edits don't otherwise invalidate Phase 1 (see "Phase 1 cache
   doesn't hash `src/exec`" below).

### Constructed and derived modules

A *constructed* module is one a program builds, rather than one a human authors.
The general concept has two cases, which differ in what the program takes as input and in whether the result carries its types:

- A *derived* module is a constructed module whose input is a source type module (see below).
  The synthesizer supplies its final types, so inference never runs on it.
- A package may also declare *constructed* modules whose input is only a program, with no source module
  (`constructedModules` in `package.json`, #958; hydra-bench's walker modules are the first use).
  Each entry names an ordinary `.hydra` term definition of type `Module` (or `list Module`), such as `linearChain800 = linearChain 800`,
  and the build evaluates it with the kernel reducer; parameters live in the program and are type-checked normally.
  Its definitions carry no signatures, so **the no-re-inference invariant below does not apply to them**: they go through
  inference like authored modules, and `Hydra.Generation.isDerivedModule` does not recognize them (it matches only the dsl, encode and decode namespaces).

A derived family could in future be declared as a generator taking the source module as an argument; nothing in the
`constructedModules` model prevents that, but the existing synthesizer machinery is unchanged.

### Derived modules carry their types — never re-infer them

A *derived* module is one the synthesizer produces from a source type module, rather than one a
human authors. There are three current categories, all generated per package from the same type
inputs and best thought of as a set:

- `hydra.<root>.dsl.*` — DSL wrapper builders/accessors (e.g. `atomTrue`, `bindingName`)
- `hydra.<root>.encode.*` — term encoders
- `hydra.<root>.decode.*` — term decoders

The category segment is inserted after the two-segment package root, so the derived modules for
`hydra.core.model` are `hydra.core.dsl.model`, `hydra.core.encode.model`, and `hydra.core.decode.model`,
and those for `hydra.pg.model` are `hydra.pg.dsl.model`, and so on.

Unlike hand-authored kernel modules — which start *untyped* and have their types *added* by
inference — derived modules are constructed with their final types built in. The invariant:
**inference must never run on a derived module, of any category.** The synthesizer already knows
each binding's type and emits it directly; re-inference can only lose that information, never
recover it.

The clearest failure is a DSL wrapper. Each builder is constructed with its phantom type attached
(e.g. `atomTrue : TypedTerm Atom`), and inference cannot reconstruct that phantom: a nullary
builder like `atomTrue` (body `inject Atom.true ()`) has nothing constraining its result to
`Atom`, so re-inference generalizes it to `∀t. TypedTerm t`. That polymorphic wrapper renders as a
thunked/`typeLambda` nullary, which the target coders mishandle (the Python coder emits an
`@lru_cache` thunk that downstream value-consumers can't call). This was the root cause of
[#466](https://github.com/CategoricalData/hydra/issues/466). Encoders and decoders are the same in
principle — the synthesizer fully populates their in-term annotations (lambda domains,
type-applications, and result-type signatures) at construction, so they too are written as-is
rather than re-inferred (see [#475](https://github.com/CategoricalData/hydra/issues/475) and
[#476](https://github.com/CategoricalData/hydra/issues/476)). Two consequences distinguish the
synthesizer's output from what inference would produce, and both are *correct* — re-inferring would
change them for the worse:

- **Type aliases stay nominal.** A decoder for `type Vertex = int32` yields `Vertex`, not the
  dereferenced `int32`. Inference expands transparent aliases (it has no way to *re-produce* an
  alias once expanded), but the synthesizer preserves the source name, which is the preferred form.
- **Polymorphic signatures keep source variable names and stay connected.** A decoder for
  `forall a. ParseResult a` yields `ParseResult @ a` (source name `a`), where inference would
  normalize to `t0` and, worse, *cannot reconstruct* the saturated nominal self-application at all
  — its occurs-check rejects `ParseResult ~ ParseResult @ a`. This is precisely why these modules
  must be written without inference rather than merely *can* be (#476).

`writeDerivedJsonPackageSplit` (`Hydra.Generation`) writes all three categories without inference.
Relatedly, the per-package main write pass (`inferAndWriteByPackage`) **skips the native-owned
packages** `hydra-jvm`/`hydra-java`/`hydra-python` entirely (`inferTargets = []`): their already-derived
`hydra.{java,python}.dsl.*` wrappers must not be re-inferred (it recorrupts them, as in #466), and
inferring their whole native universe fails on by-name kernel refs; their schemes are harvested
from the JSON signatures for free.

If you see `typeLambda`/`forall t0` in a generated derived module whose source type is monomorphic,
a derived module is being inferred when it shouldn't be.

**`writeJava`/`writePython` ([above](#generating-from-dsl-modules-directly)) do not enforce this
invariant.** Both hardcode `doInfer=True` unconditionally (`Hydra.ExtGeneration`) with no check for
derived-module namespaces. Hydra's own usage never passes them derived content —
`mainModules`/`kernelModules` are hand-authored only — so the invariant holds in practice today,
but nothing *enforces* it. Passing a `hydra.<root>.{dsl,encode,decode}.*` module to either function
will re-infer it and can hit the spurious occurs-check failure described in
[#758](https://github.com/CategoricalData/hydra/issues/758) for a polymorphic-recursive derived
coder group, or a silently-wrong generalized signature otherwise. If you assemble your own module
list for `writeJava`/`writePython`, keep derived categories out of it, the same way `mainModules`
does.

### Rocq

Rocq output is generated via dedicated executables rather than GHCi.
`dist/rocq/` is **not checked into git** — it is fully recreatable:

```bash
cd heads/haskell
stack exec generate-rocq         # kernel .v files + lib stubs + _CoqProject
stack exec generate-rocq-tests   # hydra-kernel test suite .v files
```

`generate-rocq` writes to `dist/rocq/hydra-kernel/src/main/rocq/` and
`generate-rocq-tests` writes to `dist/rocq/hydra-kernel/src/test/rocq/`.
Hand-written primitive library implementations (axiom stubs with
`Definition`/`Fixpoint` bodies) live under `heads/haskell/src/main/rocq/hydra/lib/`
and are copied into `dist/rocq/` by `generate-rocq`.

## Generating from JSON modules

When you don't have the DSL source (or prefer a language-independent
workflow), load modules from their JSON representation. This is how the
bootstrapping demo works and how non-Haskell hosts generate code.

### JSON directory layout

JSON modules are exported per package under `dist/json/`:

| Directory | Contents |
|-----------|----------|
| `dist/json/hydra-kernel/src/main/json/` | Kernel and main modules |
| `dist/json/hydra-kernel/src/test/json/` | Test modules |
| `dist/json/hydra-haskell/src/main/json/` | Haskell coder modules |
| `dist/json/hydra-java/src/main/json/` | Java coder modules |
| `dist/json/hydra-python/src/main/json/` | Python coder modules |
| `dist/json/hydra-scala/src/main/json/` | Scala coder modules |
| `dist/json/hydra-lisp/src/main/json/` | Lisp coder modules |
| `dist/json/hydra-pg/src/main/json/` | Property graph, TinkerPop, Cypher, GraphSON |
| `dist/json/hydra-rdf/src/main/json/` | RDF, OWL, SHACL, ShEx, XML Schema |
| `dist/json/hydra-rocq/src/main/json/` | Rocq coder modules |
| `dist/json/hydra-typescript/src/main/json/` | TypeScript coder modules |
| `dist/json/hydra-wasm/src/main/json/` | WebAssembly coder modules |
| `dist/json/hydra-ext/src/main/json/` | Avro, Protobuf, GraphQL, Pegasus, etc. |

Each package directory contains a `manifest.json` listing its modules.
Content-hash freshness state lives separately in the gitignored
`dist/json/<pkg>/build/<set>/digest.json` cache (see [build-system.md](../build-system.md)
"Cache files are not tracked").

### The bootstrap-from-json CLI

The Haskell bootstrap CLI generates code for a target language,
consuming the JSON modules under `dist/json/`. It has three modes:

```bash
cd heads/haskell
stack build hydra:exe:bootstrap-from-json

# Scoped: generate just one package's modules
stack exec bootstrap-from-json -- \
    --target java \
    --package hydra-pg \
    --include-coders \
    --output ../../dist/java

# Batch: generate every package, routed per-package via namespaceToPackage
stack exec bootstrap-from-json -- \
    --target java \
    --all-packages \
    --include-coders --include-dsls \
    --output ../../dist/java

# Flat (demo): every module to a single src/main/<target>/ tree
# (Used by the bootstrapping demo; integration-style layout.)
stack exec bootstrap-from-json -- \
    --target python \
    --include-coders --include-dsls --include-tests \
    --output /tmp/hydra-bootstrap-out
```

Key options:

| Option | Description |
|--------|-------------|
| `--target` | Target language: `haskell`, `java`, `python`, `scala`, `clojure`, `scheme`, `common-lisp`, `emacs-lisp` |
| `--package <pkg>` | Scope to one package's modules (per-package dist layout) |
| `--all-packages` | Batch: iterate every package (per-package dist layout, one universe load) |
| (neither) | Flat layout: everything to `<output>/src/main/<target>/` |
| `--output` | Output base directory |
| `--include-coders` | Also load coder packages (hydra-java/python/scala/lisp) |
| `--include-dsls` | Also load DSL wrapper modules |
| `--include-ext` | Also load long-tail ext packages |
| `--include-tests` | Also generate test modules |
| `--kernel-only` | Only generate kernel modules |
| `--types-only` | Only generate modules that define at least one type. A module that also defines terms is generated whole, terms included. |
| `--ext-only` | Only generate ext demo modules from hydra-pg / hydra-rdf |
| `--synthesize-sources` | Also synthesize decoder/encoder DSL source modules (`Hydra.Sources.Decode.*`, `Hydra.Sources.Encode.*`) from the loaded kernel type modules |
| `--dist-json-root <dir>` | JSON root (default: `../../dist/json`) |

For non-Haskell hosts, each implementation has its own bootstrap
driver (e.g. `hydra.bootstrap` in Python, `hydra.Bootstrap` in Java).
These are invoked by `demos/bootstrapping/bin/invoke-<host>-host.sh`.

### Phase 2 batch generation

Full-universe regeneration for a single target language is most
efficient via the batch assembler:

```bash
# Batch-regenerate every Haskell dist, with hydra-kernel TestGraph patch
heads/haskell/bin/assemble-all.sh

# Same for java / python / scala
heads/java/bin/assemble-all.sh
heads/python/bin/assemble-all.sh
heads/scala/bin/assemble-all.sh
```

These do one `stack exec bootstrap-from-json --all-packages` per
target and then apply per-package post-processing (hydra-kernel's
`TestGraph` patch, hydra-lisp's `Coder.java` fix, etc.).
`sync-packages.sh` dispatches to them automatically when every
package is in scope.

Lisp dialects don't have a batch assembler yet; their Phase 2 loops
per-package.

## Troubleshooting

### Stack overflow during generation

Large module sets require extra memory:

```bash
stack ghci --ghci-options='+RTS -K256M -A32M -RTS'
```

The sync scripts and execs handle this automatically.

### Unresolved type references

The universe modules are missing a transitive dependency. Ensure the
universe includes all modules that the generated modules depend on,
even indirectly. DSL-source-declared `moduleDependencies` must list
every cross-module reference; missing a dep here can cause
`untyped term variable` or `no such element` failures during generation.

### "file not found" for JSON modules

Check that `--dist-json-root` points to the correct directory. The path
is relative to `heads/haskell/`:

```bash
# Default: ../../dist/json (resolves to <worktree>/dist/json/ from heads/haskell/)
stack exec bootstrap-from-json -- --target java --all-packages --output /tmp/out

# Explicit override
stack exec bootstrap-from-json -- --target java --all-packages \
    --dist-json-root /other/path/dist/json --output /tmp/out
```

These reuse the `stack build hydra:exe:bootstrap-from-json` from the
[Phase 2 generation](#phase-2-batch-generation) section above — `stack exec`
never rebuilds on its own, so build first if you've changed the generator
source. The `assemble-all.sh` / `sync-<lang>.sh` scripts handle this for you.

### Generated files don't compile

Ensure the universe is complete. If generating hydra-ext modules, the
universe must include main modules as dependencies. If generating
tests, the universe must include both main and test dependencies.
Also check that `--include-coders` / `--include-ext` / `--include-dsls`
flags match what the target generation actually references.

### Editing the synthesizer itself (Dsls.hs, the Haskell coder, etc.)

When a kernel source change alters the *behavior of a synthesizer that
produces JSON output* — e.g., editing
`Hydra/Sources/Kernel/Terms/Dsls.hs` (the DSL-wrapper synthesizer) or
`Hydra/Sources/Haskell/Coder.hs` — one `/sync-haskell` is not enough.
Phase 1 builds a new binary with your change, but Phase 2 runs that
binary against the existing JSON inputs to regenerate downstream JSON.
Outputs that depend on the *new* synthesizer behavior (the DSL-wrapper
JSONs, dist Haskell, etc.) need a *second* sync to fully propagate:
the first sync rebuilds the binary, the second runs the new binary
against the now-updated source state.

If you edit a synthesizer and only see partial propagation, run
`/sync-haskell` a second time before debugging.

This is a known limitation of the Phase-1 cache key, which hashes the
*input source* but not the *transform binary* at this stage.
[#347 (Merkle trees for cache invalidation)](https://github.com/CategoricalData/hydra/issues/347)
addresses the transform side for **Layer 2** via the per-target generator
stamp — `hash(kernel-id, coder-id, runtime-id)`, where each component's
identity is the published host version when the host is published
(`hydra.json:hostVersion`) or a content hash otherwise. See
[build-system.md](../build-system.md). The Phase-1 synthesizer double-sync
above is the narrower remaining case; until it is covered, run
`/sync-haskell` twice when editing a synthesizer.

#### The decoder/encoder generator is an instance of this class (#760)

`Hydra/Sources/Kernel/Terms/Decoding.hs` and `.../Terms/Encoding.hs` define
`hydra.decoding`/`hydra.encoding` — the term-level functions (`decodeType`,
etc.) that the kernel itself references. They are also, confusingly, inputs
to a *second*, unrelated synthesizer: `Hydra.Generation`
(`heads/haskell/src/main/haskell/Hydra/Generation.hs`, hand-written) imports
the **generated** `Hydra.Core.Decoding`/`Hydra.Core.Encoding` compiled from these DSL
sources, and calls into them to synthesize the `hydra.*.decode.*`/
`hydra.*.encode.*` JSON for every type in the kernel. So an edit to
`Terms/Decoding.hs` can change the *compiled* `Hydra.Core.Decoding` module that
`Hydra.Generation` is built against — but only after `/sync-haskell`'s Step 4
(`bootstrap-from-json`) regenerates `dist/haskell/hydra-kernel/.../Hydra/Core/Decoding.hs`
from the new JSON, and only once the exec binaries that link `Hydra.Generation`
(`update-json-main`, `update-json-kernel`) are *rebuilt* against it. A single
sync pass runs Steps 1–3 (build execs, export JSON, verify/reconcile) against
the *previous* `Decoding.hs`/`Encoding.hs` before Step 4 ever regenerates them
— so the direct kernel-JSON delta comes out correctly, but any
`hydra.*.decode.*`/`hydra.*.encode.*` JSON that depends on the new synthesizer
behavior does not. This cost four landing attempts on
[#740](https://github.com/CategoricalData/hydra/issues/740) to diagnose: the
partial N-of-M delta looked like a clean sync locally but failed CI's
`git diff --quiet dist/json` consistency check.

As of #760, `sync-haskell.sh` guards against this automatically: it hashes
`dist/haskell/hydra-kernel/.../Hydra/Core/{Decoding,Encoding}.hs` before Step 1 and
again after Step 4, and `die`s with a message beginning
"Decoder/encoder generator changed ... re-run sync to reach the fixpoint" if
they differ (it also fails loudly if either file is missing after Step 4, so a
future module rename cannot silently disable the check).
If you see that message, just run the sync command again — the
second pass builds against the now-current generator and picks up the full
delta. (The guard fails loudly rather than auto-retrying; see
[#760](https://github.com/CategoricalData/hydra/issues/760) if that bar is ever worth
revisiting.)

#### Derived modules are synthesizer-authoritative — never re-infer them

A related trap for anyone writing a *new* driver that writes
`hydra.*.dsl.*`/`hydra.*.encode.*`/`hydra.*.decode.*` JSON (any module
`Hydra.Generation.isDerivedModule` recognizes): these modules' in-term
annotations (lambda domains, type applications, result-type signatures) are
fully populated by the synthesizer at construction, not by HM inference.
Running inference over them anyway is not merely redundant — for
polymorphic decoders it is incorrect (HM's occurs-check rejects the
synthesizer's saturated nominal self-application, e.g.
`hydra.core.decode.parsing.parseResult : ParseResult @ a`), and inference
cannot reproduce the synthesizer's deliberate alias expansion either. Always
write derived modules via `Hydra.Generation.writeDerivedJsonPackageSplit`
(`doInfer=False`), never via `writeModulesJsonPackageSplit` with
`doInfer=True` — the latter's incremental-inference cache treats any module
with no discoverable DSL source file as unconditionally "clean" and will
silently serve stale on-disk JSON for exactly these modules instead of the
freshly synthesized content. This was the root cause of a 25-file
`dist/json` drift between `sync.sh` (correct — uses
`update-json-main`/`writeDerivedJsonPackageSplit`) and
`sync-packages.sh`/`sync-all.sh` (`transform-haskell-dsl-to-json`, which
mis-routed derived modules through the `doInfer=True` path before #760 fixed
it). `update-json-main/Main.hs` is the reference implementation of the
correct split between the two write passes.

### Phase 1 cache doesn't hash `src/exec`

`bin/lib/check-phase1-fresh.py` hashes the contents of
`heads/haskell/src/main/haskell` and `heads/haskell/src/test/haskell`,
but not `heads/haskell/src/exec`. Edits to executables under `src/exec/`
(e.g., `update-json-main/Main.hs`, `transform-haskell-dsl-to-json/Main.hs`,
`update-json-manifest/Main.hs`) do not invalidate Phase 1, so a sync
after such an edit will reuse cached JSON outputs even though the
producer has changed.

To force a Phase 1 rebuild, delete `heads/haskell/.cache/phase1-input-cache.txt`
before running sync. The Stack build itself will pick up the exec
changes; only the freshness gate is fooled. Likewise, when the change
adds new JSON outputs (e.g., new `hydra.<root>.dsl.*` wrappers for a newly
enabled package), wipe the build-cache subtree (`rm -rf dist/json/build
dist/json/*/build`) to force downstream regeneration. The whole
`dist/**/build/` tree is gitignored cache state.

### Renaming a generated module name leaves orphan files in `dist/`

Sync writes new generated files but does not delete files that no
longer correspond to any source. If a DSL module's module name changes
from `hydra.foo.x` to `hydra.bar.x`, the next sync will write
`dist/json/.../hydra/bar/x.json` and `dist/haskell/.../Hydra/Bar/X.hs`
but the old `hydra/foo/x.json` and `Hydra/Foo/X.hs` will remain on
disk and stay tracked in git. The "Checking for new files..." block at
the end of sync only flags additions, never removals.

After any module-name rename, manually `git rm` the orphaned dist files
and verify with `git status` before committing. A regen commit that
ships both the new and the old files inflates the diff and leaves the
old modules as "phantom" code that still gets compiled by Stack but is
never referenced.

### Hand-written test adapters that import generated modules

`heads/<lang>/src/test/...` files that import a generated module
(e.g., `Hydra.Core.Lib.<Sub>` after a rename) cannot be built by `stack test`
until the generated modules exist on disk. After renaming the module
name of such a module, the build sequence is:

1. `stack build` -- verifies the library and execs compile against
   the renamed source. The test target is *not* configured at this
   step, so it cannot fail on the missing generated module.
2. `/sync-haskell` -- regenerates the dist files under the new
   module name, then runs `stack test` itself as part of its final
   verification phase.

Running `stack test` between steps 1 and 2 will fail at the test
adapter with `Could not find module 'Hydra.Core.Lib.<Sub>'`. This is
expected; defer the test run until after sync.

## Related documentation

- [Exporting modules to JSON](json-kernel.md) -- JSON format, export scripts, verification
- [Creating a new implementation](new-implementation.md) -- Using code generation for a new target language
