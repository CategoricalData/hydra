# The Hydra build system

This document is the canonical entry point for Hydra's build, sync, and code-generation
pipeline. It covers the conceptual model — what gets generated, what gets cached, and
what invalidates what — and links out to operational recipes for day-to-day workflows.

The build of a Hydra-based project in general — descriptors, modules, `dist/`, freshness, the code-generation contract —
is specified in the [build specification](specification/build/index.md).
This document keeps what is specific to building Hydra itself (the kernel bootstrap, the sync phases, the cache hierarchy,
CI, and the migration machinery) and links to the specification for the rest.

For step-by-step "how do I regenerate X" instructions, see
[recipes/code-generation.md](recipes/code-generation.md).
For the broader architectural context, see [implementation.md](implementation.md).
For known gotchas, see [troubleshooting.md](troubleshooting.md)
and [claude/pitfalls.md](../claude/pitfalls.md).

## Design philosophy: translingual source packages → complete target distributions

The organizing principle of Hydra's build is a clean separation between **source** and
**distribution**:

- **Source packages** (`packages/<pkg>/`) are *translingual*: each is authored once, in a
  host DSL, and describes Hydra modules independently of any target language. `hydra-kernel`,
  `hydra-rdf`, `hydra-pg`, and the coder packages are all source packages in this sense.
- **Distribution packages** (`dist/<lang>/<pkg>/`) are the result of *mapping* a source
  package into a specific target language. The goal for every distribution package is that
  it be **complete and deployment-ready**: a self-contained, idiomatic package in its target
  ecosystem (a Maven artifact, a PyPI/conda package, a Hackage sdist, …) that a downstream
  consumer can depend on **without any knowledge of Hydra's repository layout**. It carries
  its own build descriptor (`build.gradle`, `pyproject.toml`, `package.yaml`/`.cabal`), its
  generated source, and any hand-written runtime it needs — with no references back into
  `heads/` or sibling trees.
- **Overlay sources** (`overlay/<lang>/<pkg>/`) are the hand-written, language-specific
  source that a distribution package needs but that is *not* generated — e.g. the Haskell
  kernel runtime (`Hydra.Core.Overlay.Haskell.Lib.*`, the DSL term helpers, `Hydra.Settings`,
  `Hydra.Kernel`) and the `hydra` umbrella module. The overlay tree is a top-level sibling of
  `packages/`, `dist/`, and `heads/`, mirroring the `dist/<lang>/<pkg>/` shape.
  Overlay sources are authored, not generated, and are never compiled in place — only after
  being copied into `dist/`.

The governing equation is:

> **`dist/<lang>/<pkg>/`  =  transform(`packages/<pkg>/`)  +  copy(`overlay/<lang>/<pkg>/`)**

A distribution package is the *combination* of two inputs: modules **transformed** from the
translingual source package into the target language, plus hand-written files **copied** from
the overlay tree. Two invariants follow:

1. **Only the copy step reads `overlay/`.** Nothing else — no head build, no test config, no
   IDE project — may reference the `overlay/` tree directly. Its sole purpose is to feed
   `dist/`.
2. **Heads depend on `dist/`, never on `overlay/` or on `heads/` for shipped runtime.** A head
   that historically compiled or loaded its runtime in place from `heads/<lang>/src` consumes
   the `dist/` copy instead once that runtime moves to `overlay/`. (Generation *drivers* —
   `Bootstrap.*`, `Generation.*`, coder drivers, and a head's own test-runner specs — are not
   shipped and legitimately stay under `heads/`, compiled by the head itself.)

### What goes in `packages/` vs `overlay/`

The boundary follows the translingual line: **`packages/<pkg>/`** holds code that describes Hydra
modules *independently of any target language* (DSL definitions + the host-authored helpers that write
them), while **`overlay/<lang>/<pkg>/`** holds host-native source that must ship but cannot be
translingual — primitive implementations, runtime data structures (`cons_list.py`,
`PersistentMap.java`), test bridges, and third-party library integrations (rdf4j, TinkerPop, the
Cypher/GQL parsers — formerly the `bindings/` tree, folded into overlays as of #511).

Heuristic: if the code *could* be generated into every target it belongs in `packages/`; if it is
inherently host-specific it belongs in `overlay/`. Overlay files use the `hydra.core.overlay.<lang>.*`
namespace (kernel) or `hydra.<pkg>.overlay.<lang>.*` (other packages, e.g. `hydra.pg.overlay.java`),
keeping the rest of `hydra.*` exclusively translingual and the overlay namespaces exclusively host-native.

**For the full overlay reference** — the governing equation, namespace rules, folding host-specific
integrations, the `build.json` → generated `build.gradle`/`pyproject.toml` flow, prune protection, and
how to route a new native module — see **[overlays.md](overlays.md)**.

The `bootstrap-from-json` redirect mechanism rewrites generated consumer call-sites from
`hydra.core.lib.<sub>.<fn>` → `hydra.core.overlay.<lang>.lib.<sub>.<fn>` at assemble time, so generated
code that calls a primitive ends up calling the native implementation, not a non-existent
translingual module. Primitive *name strings* embedded in term data (the canonical graph
registry keys, e.g. `"hydra.core.lib.chars.isAlphaNum"`) are protected from this rewrite.

So one translingual source package fans out into one complete distribution package per
selected target language, and each distribution stands on its own. "Complete" is the bar:
if a `dist/<lang>/<pkg>/` would need a `../../` reference to build, it is not yet a proper
distribution package. (The hand-written runtime that `hydra-kernel` needs is *copied into*
the distribution from the overlay to satisfy this — see
[Hand-written runtime in hydra-kernel](#hand-written-runtime-in-hydra-kernel).)

Per #434 every head is being moved onto this uniform overlay/copy model. `overlay/haskell/`,
`overlay/java/`, `overlay/python/`, `overlay/typescript/`, `overlay/scala/`, `overlay/go/`,
and the four Lisp-dialect overlays (`overlay/clojure/`, `overlay/scheme/`,
`overlay/common-lisp/`, `overlay/emacs-lisp/`) are all populated for `hydra-kernel`. The
downstream packages `hydra-pg` and `hydra-rdf` currently have overlays only for the hosts
where their host-specific integrations live (`hydra-pg`: Java and Python; `hydra-rdf`: Java);
extending overlay coverage to the other hosts is deferred.

A consequence worth stating: while `heads/<lang>/` currently both *produces* distributions
and *consumes* them (the Haskell head, for instance, compiles the `dist/haskell/*` trees
directly as part of its own build), the end state is for each head to depend on the
**published, versioned** distribution packages — at which point any remaining direct
references to `dist/` are migration shims, not the intended coupling.

## The pipeline at a glance

Hydra is self-hosting: every implementation is generated from a single set of source
modules. The pipeline has three observable stages, each living under a different
directory tree:

```
DSL sources                        JSON modules                        target distributions
packages/<pkg>/src/main/<lang>/  → dist/json/<pkg>/src/<set>/json/  →  dist/<lang>/<pkg>/src/<set>/<lang>/
       (authored)                    (interchange format)                 (generated code)
```

- **DSL sources** are human-authored modules in a host language (Haskell for most
  packages; Java for `hydra-java` and `hydra-jvm`; Python for `hydra-python`).
- **JSON modules** are the language-neutral interchange representation. `dist/json/` is
  tracked in git as the source of truth for non-Haskell hosts.
- **Target distributions** are generated source trees, one per (target language × package). Every
  `dist/<lang>/` tree is gitignored and regenerated on demand from `dist/json/`, not checked in.
  On a cold clone, `dist/haskell/` is seeded by a published-host driver — see below.

This factoring serves Hydra's core premise: there is a single language for
representing data, schemas, and code, with encodings in many other languages.
JSON provides a neutral encoding which every host can read. DSL sources
express the same language in the host of their choice — Haskell today for
`hydra-kernel`, Java for `hydra-java` and `hydra-jvm`, Python for `hydra-python`,
with more diversification expected over time.

Alongside the authored modules, the JSON write pass emits **derived modules** for each package:
generated DSL wrappers (`hydra.core.dsl.<x>` in the kernel, `hydra.<pkg>.dsl.<x>` elsewhere — type
constructors/accessors, primitive-library wrappers `hydra.core.dsl.lib.<x>`, and term-definition references; see the
[DSL guide](dsl-guide.md#5-generated-dsl-modules)) plus term encoders and decoders
(`hydra.core.encode.<x>` / `hydra.core.decode.<x>`, and likewise `hydra.<pkg>.encode.<x>` elsewhere).
Which source modules project a DSL is curated per package by the `dsl` family of its `package.json` generation profile
(see [Package modules and generation profiles](#package-modules-and-generation-profiles)).
Term-definition references need inferred signatures, which the compiled in-memory modules lack;
the DSL pass reads them back from the main pass's just-written JSON rather than re-running
inference (#467).

A complete sync of the matrix walks these in five phases (see
[Phases](#phases-of-binsyncsh) below).

### Textual sources for hydra-kernel (#837)

The diagram above is the general case; `hydra-kernel` is a documented exception. As of 0.18.1,
every `hydra-kernel` module (the whole kernel, including the `hydra.core.lib.*` primitive libraries)
is sourced from `.hydra` text under `packages/hydra-kernel/src/main/hydra/**/*.hydra`,
not from its Haskell DSL module under `Hydra/Sources/`:

```
.hydra sources                                  JSON modules
packages/hydra-kernel/src/main/hydra/**/*.hydra  →  dist/json/hydra-kernel/src/main/json/
      (source of truth)                              (interchange format, unchanged)
```

A package opts into this via its `package.json`'s `"textualSources"` field (`"all"`, `"main"`
— like `"all"` but excluding `hydra.core.test.*` — or an explicit module-name list) and an
optional `"textualSourcesExclude"` list of name prefixes that stay DSL-sourced regardless
(`hydra-kernel` has none: it is `"all"`). `Hydra.TextualSources.substituteTextualSources` (in
`heads/haskell/src/main/haskell/`) reads these fields and replaces the DSL-compiled module with
the one parsed from its `.hydra` file before inference/routing/JSON-writing run — those
downstream steps are unaware of the swap, so a correctly flipped module yields byte-identical
JSON to what the DSL alone would have produced.

**The dual-edit rule (#837): any change to a textually-sourced kernel
module must be made in its `.hydra` file AND in the matching Haskell DSL source under
`Hydra/Sources/` (still present until the DSL copies are eventually deleted — see
[extending-hydra-core.md](recipes/extending-hydra-core.md)), in the SAME commit. The two must
stay byte-identical.** The rule covers `hydra.core.lib.*` (primitives) too: primitive signatures are written
in the textual syntax with named parameters (`primitive isAlpha (char: int32) : boolean`, with `@param` and
`@return` doc lines).

Two tools enforce and support the dual-edit rule, one per direction:

- **`bin/verify-hydra-sources.sh`** — the identity GUARD (parse `.hydra` → infer → compare
  against the checked-in `dist/json`). It requires `--package <name>` while more than one package is `.hydra`-sourced,
  and prints that package in its final OK line. A file that exists only in the committed `dist/json` and is not module JSON
  (no `definitions` key, such as the Haskell-written `coder-baseline.json`) is listed as "ignored (not module JSON)" and
  does not fail the byte comparison. Not run by CI; run it manually (or via the land process) before
  landing a change. It catches drift between the two sides after the fact.
  It runs `update-json-main` and `update-json-test` with `stack exec`, which never rebuilds, so after editing the
  Haskell head build them first (`stack build hydra:update-json-main hydra:update-json-test` in `heads/haskell`;
  [#894](https://github.com/CategoricalData/hydra/issues/894)).
- **`heads/haskell/bin/print-hydra-sources.sh [module-name...]`** — the PRINT tool: regenerates
  a `.hydra` file from its DSL source, so you never have to hand-write the text side of the
  dual edit. Prints every textually-sourced module by default (respecting the same
  `textualSources`/`textualSourcesExclude` fields the guard checks against), or only the named
  modules when given. Prints from the DSL, parses the result back, and re-prints the parsed
  module — only writes the file if that second print is identical to the first (a genuine
  print → parse → print fixpoint), so a printer/parser mismatch is reported and left unwritten
  rather than silently corrupting the committed `.hydra` corpus. Run it after any DSL-side edit,
  before syncing and before committing, and include its output in the same commit.
  The order matters for syncing: `sync-haskell.sh` exports the kernel from the `.hydra` files, not the DSL.
  A stale `.hydra` therefore rewrites the module's JSON from the old code, and verify-json-kernel then
  reports drift against the DSL and falls back to a full-kernel reconcile:
  ```sh
  heads/haskell/bin/print-hydra-sources.sh hydra.core.parse.packaging
  ```
  Does not yet respect a hand-added `#` comment in the target `.hydra` file (the comment-
  preservation safe-write guard, #842 card 83, is planned but not yet implemented) — don't run it
  against a file you know carries hand-added comments until that guard lands.

**`.hydra`-only code and the print tool.** New kernel code is written in `.hydra` only, with no DSL twin. Because the
print tool regenerates each `.hydra` from its DSL, two safeguards (`bin/guard-hydra-print.py`, wrapped around
`print-hydra-sources.sh` and so `bin/reprint-hydra-sources.sh`) keep it from deleting such code:

- **Refusal.** After the print, a module whose previous `.hydra` defined `term`/`type`/`primitive` names that the DSL
  lacks is restored, and the tool exits non-zero naming the module and the definitions. Pass `--force` (to either
  script) to overwrite anyway; the loss is then only a warning. Definitions the DSL adds are fine.
- **`hydraAuthored`.** A package's `package.json` may list module names under `"hydraAuthored"` (next to
  `"textualSources"`). The print and reprint tools skip those modules entirely (the file is restored untouched).
  `hydra-kernel` seeds it with `hydra.core.query` and `hydra.core.test.query`.

**Adding a `.hydra`-only main module** (a module with no DSL definitions at all, such as `hydra.core.testdoc`, #891):

1. Write `packages/<pkg>/src/main/hydra/<path>.hydra`.
   List the module under `"hydraAuthored"` in the package's `package.json`.
2. Register the module in the Haskell universe with an empty placeholder, as in
   `Kernel/Terms/Testdoc.hs`, added to `Terms/All.hs`: the package owns a module only if it is in that universe,
   and `update-json-main` fails with "modules the package does not own" otherwise.
3. Nothing else is needed for `verify-json-kernel` and `update-json-kernel` (#867).
   Like `update-json-main`, they replace each module a package lists in `"textualSources"` with the module
   parsed from its `.hydra` file before comparing or writing.
   The placeholder is therefore never compared, and its JSON is written from the `.hydra`.
   `update-json-manifest` substitutes too, before it evaluates the generation profiles, so a `"types"` selection
   sees the module's type definitions and its dsl/encode/decode modules reach `mainDslModules` and
   `mainEncodingModules` (#888); a module that is a type module only in its `.hydra` file needs no `exclude`.

Two traps follow from the digests, which record a module's hash rather than its source files:
if any run has already seen the placeholder with no definitions, the kernel JSON digest
(`dist/json/<pkg>/build/main/digest.json`) and each target's output digest
(for example `dist/java/<pkg>/build/main/digest.json`) hold the empty module as clean.
Later syncs then report "Cache hit ... skipping writes" and keep emitting nothing for it.
Remove that module's entries from both digests (or delete the output digest) and re-export the JSON with
`heads/haskell/bin/sync-haskell.sh`.
A Java-only sync takes the Haskell-free fast path (#773) and never re-exports JSON.
Also, a Java head driver that references the new module's generated class cannot compile until that class exists,
yet generating the class needs the head to compile: break the cycle once with a local, uncommitted edit of the driver.

On the verify side, `bin/verify-hydra-sources.sh --dsl` lists `.hydra`-only definitions as `hydra-only: N definitions`
instead of failing, while still failing when a shared definition differs or only the DSL defines something
(`bin/compare-dist-json-dsl.py`). Fixture tests: `bin/test-guard-hydra-print.sh`, `bin/test-compare-dist-json-dsl.sh`.

## Layers and scripts

The sync infrastructure is layered. Each layer is content-hash gated, so a warm run
short-circuits in seconds.

| Layer | Where | What it does |
|-------|-------|--------------|
| 1. Transform | `heads/haskell/bin/transform-haskell-dsl-to-json.sh`, `transform-json-to-target.sh <lang>` | One-shot conversion, one direction, one package or `--all` |
| 2. Assemble | `heads/<lang>/bin/assemble-distribution.sh <pkg>` (one package), `assemble-all.sh` (batch) | Run Layer 1 + per-target post-processing (TestGraph patches, line-wrap, etc.). For Java/Python/TypeScript `hydra-kernel`, also copies hand-written runtime support — see [Hand-written runtime in hydra-kernel](#hand-written-runtime-in-hydra-kernel) below. |
| 2.5. Test | `heads/<lang>/bin/test-distribution.sh` | Compile and run the target's test suite |
| 3. Orchestrate | `bin/sync.sh`, `bin/sync-packages.sh`, `bin/sync-all.sh`, per-lang `bin/sync-<lang>.sh` | Walk the matrix; gate each step on its cache |

Day-to-day, you invoke a Layer 3 script. The lower layers are useful when debugging or
iterating on a single package.

The module-list logic that the generation drivers share (which modules are kernel modules, and which are primitive
library modules to be redirected in the lib pass) lives in the translingual `hydra.build.modules` module of the
[hydra-build](../packages/hydra-build/README.md) package, not in each driver (#788).
Its `partitionLibModules`, `isLibModule`, and `filterKernelModules` functions are consumed by the Java and Scala
`Bootstrap` drivers and the Haskell `bootstrap-from-json` driver.

Each layer boundary is **fail-loud**: it either succeeds with a verified-consistent artifact
or aborts with an error naming the layer and the mismatch — no step exits 0 on a swallowed
failure (#414). Concretely, the Layer 2 digest helpers in `bin/lib/assemble-common.sh`
distinguish their two roles: `assemble_check_fresh` is a *predicate* (a missing input or
output digest means "not fresh — rebuild", returned quietly), while `assemble_refresh_digest`
*writes* the output digest after a regen and treats a missing input digest there as a hard
error naming the path — generation just consumed that input, so its absence is a genuine
upstream inconsistency, not a routine condition. (Before #414 the latter was an
`[ -f X ] && (…)` guard that, under `set -e`, silently killed the assembler and skipped every
remaining package — the "Phase 2 silent exit" failure.)

For the full script inventory and per-script semantics, see
[implementation.md §Sync system](implementation.md) and
[recipes/code-generation.md §The sync scripts](recipes/code-generation.md#the-sync-scripts).

## Hand-written runtime in hydra-kernel

Not every file under `dist/` is generated. For Haskell, Java, Python, and
TypeScript, `hydra-kernel` ships with a hand-written runtime tree alongside the
generated kernel types so the published package is self-contained — downstream
Stack/cabal / Gradle / pip / npm consumers do not need to know about Hydra's
`overlay/` or `heads/` layout.

The mechanism: a per-language **overlay** step copies the hand-written runtime
into `dist/<lang>/hydra-kernel/src/main/<lang>/` during sync. The canonical source
is always the top-level `overlay/<lang>/hydra-kernel/` tree — populated for every
head (#434). For Java/Python it runs as **Step 0** of
`heads/<lang>/bin/assemble-distribution.sh hydra-kernel`, which invokes
`heads/<lang>/bin/copy-overlay.sh` (the #511 generalization of
`copy-kernel-runtime.sh` to any package with an overlay tree;
`copy-kernel-runtime.sh` remains the batch path used by `assemble-all.sh`).
For TypeScript, Step 0 of assemble invokes `copy-kernel-runtime.sh` directly;
for Haskell the overlay runs as a step of `sync-haskell.sh`.

The copy is a *merge* into the generated tree, not a wholesale overwrite —
some directories contain both generated and hand-written files and would clobber the generator's output if replaced.
For example, `hydra/core/` holds the generated kernel modules alongside the overlay's
`hydra/core/overlay/<lang>/` subtree (and, for Python, the hand-written `hydra/core/py.typed`).
(For Java/Python, the script appends every copied path to a manifest consumed by
`bootstrap-from-json --keep-paths-from`, which protects hand-copied files
from the `--prune-stale` deletion pass. This is one of two valid copy/prune orderings;
see [overlays.md § How overlays survive regeneration](overlays.md#how-overlays-survive-regeneration-prune-protection)
for the other (copy strictly after the prune, used by Go/Scala and Haskell's batch path) and
why a host must use exactly one.)

Because the `overlay/<lang>/hydra-kernel/` tree holds *only* runtime (nothing
else), the Java/Python/Haskell copy scripts are dumb full-tree merges — no selective
file lists or per-file exclusions. (TypeScript's `copy-kernel-runtime.sh` is the one
exception: it copies a named set of files, because its `dist/.../hydra/core/` directory
interleaves generated kernel modules — e.g. `model.ts` — with hand-written runtime
— `runtime.ts`, `primitives.ts`, `bootstrap.ts` — at the same path, so a blind merge
would risk clobbering generated output.) Files that are NOT kernel runtime
(multi-coder drivers, test bases, json-io stubs, each language's own coder, and a
head's own `*.test`/Spec runners) stay in `heads/<lang>/src` and are compiled by the
developer rollup, not copied.

Each copy step uses one of two valid copy/prune orderings (Strategy A: copy before prune,
protected by a keep-paths manifest; Strategy B: copy strictly after prune) — see
[overlays.md § How overlays survive regeneration](overlays.md#how-overlays-survive-regeneration-prune-protection)
for the full explanation. The table's "Strategy" column states which each host uses.

| Language | Canonical runtime home | Overlaid by | Strategy | Approx. file count |
|----------|------------------------|-------------|----------|--------------------|
| Haskell | `overlay/haskell/hydra-kernel/` (+ `overlay/haskell/hydra/` umbrella): `Hydra.Settings`, `Hydra.Kernel`, `Hydra.Core.Overlay.Haskell.{Lib.*,Dsl.*,Libraries,Bootstrap,AsTerm,AsType}` (#501 namespace) | `sync-haskell.sh` (head compiles from the dist copy, not the overlay; copies gitignored) | A (per-package `assemble-distribution.sh`, derived manifest) and B (`sync-haskell.sh`'s all-packages batch path, no manifest + post-prune re-overlay) | ~45 |
| Java | `overlay/java/hydra-kernel/`: `hydra/core/overlay/java/`: `Adapters.java`, `Coders.java`, full `{util,lib,dsl,tools}/`, `json/{JsonEncoding,JsonDecoding}.java` | `copy-kernel-runtime.sh` (Step 0 of assemble) | A | ~282 |
| Python | `overlay/python/hydra-kernel/`: `hydra/core/overlay/python/{lib,dsl,sources,util}/` + `tools.py`, `hydra/core/py.typed` (main, no `hydra/__init__.py` — PEP 420); `hydra/core/overlay/python/test_env.py` (test bridge). All overlay Python modules use the `hydra.core.overlay.python.*` namespace (#501). | `copy-kernel-runtime.sh` (Step 0 of assemble; copies overlay main + test) | A | ~41+3 |
| TypeScript | `overlay/typescript/hydra-kernel/`: `hydra/core/{bootstrap,primitives,runtime}.ts`, `hydra/core/overlay/typescript/lib/*.ts` (main); `hydra/core/test/{testEnv,jsonBindings}.ts` (test) | `copy-kernel-runtime.sh` (Step 0 of assemble) | A | ~19 |
| Go (head bud) | `overlay/go/hydra-kernel/`: `hydra/core/overlay/go/lib/<name>/` primitive impls plus `util/` and `libraries/` runtime helpers. Generated code is rooted at the dist-local Go module `hydra.dev`; the Go coder (`packages/hydra-go/.../Go/Coder.hs`) and the overlay's own imports use `hydra.dev/hydra/core/overlay/go/{util,lib/<name>}`, matching the overlay's on-disk `hydra/core/overlay/go/` location (#289 fixed the post-#729 stale-path regression) | `apply-assembly-plan.sh go hydra-kernel` (Step 3 of assemble, post-prune) | B | ~25 |
| Lisp dialects (clojure, scheme, common-lisp, emacs-lisp) | `overlay/<dialect>/hydra-kernel/`: the loader/prims/lazy/prelude/json-reader runtime + the `hydra/core/overlay/<dialect>/` library registry and `lib/*` native impls (Scheme: `hydra/overlay/scheme/`; + Scheme's `scheme/`/`srfi/` externals) + the test bridge. Copied by common.sh's `lisp_copy_overlay` (Step 3, kernel-only). Each dialect's test runner loads the runtime from `dist/`. Common Lisp's `struct-compat.lisp` is generated into dist by gen-compat.sh (not overlay). | A | ~17 (clojure) – ~42 (scheme) |
| Scala | `overlay/scala/hydra-kernel/`: `hydra/core/overlay/scala/{Libraries.scala,lib/*.scala,dsl/*.scala}` (#501 namespace, main); `hydra/core/{TestSuiteRunner,test/testEnv}.scala` (test). build.sbt lists the dist copy on `unmanagedSourceDirectories`. | `copy-kernel-runtime.sh` | B | ~25 |

The canonical edit point is the `overlay/<lang>/` tree (Haskell/Java/Python/TypeScript) or,
for the not-yet-migrated heads, `heads/<lang>/src`. Editing the copy in `dist/` is wrong for
the same reason editing any other `dist/` file is wrong: the next sync/assemble overwrites it.
(See CLAUDE.md hard rule 3.) And per the invariants above, the head's own build/test must read
the runtime from `dist/`, never from `overlay/` directly.

These files **do not carry** the "automatically generated — do not edit" header
that generated files carry — they aren't generated. A grep that scans `dist/` for
files missing the header will surface this set as false positives; cross-reference
against the `overlay/<lang>/` trees (and the `copy-kernel-runtime.sh` manifests)
when triaging.

The bootstrap demo's per-target setup scripts
(`demos/bootstrapping/bin/setup-<lang>-target.sh`) overlay the same
`overlay/<lang>/hydra-kernel/` trees into their flat bootstrap output, so the
bootstrapped sources stay consistent with the published distributions.

## Textual (`.hydra`) sources

The `hydra-kernel` modules are sourced from textual `.hydra` files under `packages/hydra-kernel/src/main/hydra/`
(one file per module, path derived from the module name), not from the Haskell DSL definitions.
Phase 1 (`update-json-main`, `update-json-test`) parses each `.hydra` file and substitutes the result for the
compiled DSL module in the inference universe, so validation, inference, routing and JSON writing are unchanged.
The scope is a property of the package, in its `package.json`:

- `"textualSources"`: `"all"` (every module that has a `.hydra` file), `"main"` (like `"all"` but excluding
  `hydra.core.test.*`), or `{"only": [...]}` with an explicit list of module names.
- `"textualSourcesExclude"`: module-name prefixes that stay DSL-sourced.
  `hydra-kernel` has no exclusions (it was `["hydra.core.lib."]` until primitive parameter names and descriptions
  gained a textual form).

So the whole kernel, including `hydra.core.lib.*`, is `.hydra`-sourced.

**Constructed modules (#958).** A package may declare modules which a program builds rather than a human writes, in the
`"constructedModules"` field of its `package.json`: a list of names of term definitions of type `Module` (or `list Module`).
`hydra-bench` is the first use. Its three workload modules (`hydra.bench.linearChain`, `hydra.bench.fanOut` and
`hydra.bench.polymorphicChain`, 800, 400 and 400 definitions) are each one template instantiated at every index,
which static text cannot express without hundreds of near-identical definitions.
Their generators are ordinary `.hydra` modules (`hydra.bench.gen.*`: a template, `walker : int32 -> Definition`, and
`linearChain : int32 -> Module`) and the package lists the instances, such as `hydra.bench.gen.linearChain.linearChain800`.
The JSON step evaluates each listed definition with the kernel reducer on the untyped parsed modules, decodes the result
as `Module`(s), and adds them to the package's main modules; from there they go through inference, `dist/json` and every
target like any other module. The module's own name is authoritative, and a result that is not a module, or that
collides with a parsed module, fails the build.
Because only the kernel's evaluator is involved, the step runs on any host: the Java driver (`bin/update-json.sh`) does it today,
with no GHC, and `hydra.build.modules.evaluateConstructedModules` is the host-neutral definition the other drivers will call.
See [Constructed and derived modules](recipes/code-generation.md#constructed-and-derived-modules) for how they relate to the
synthesized dsl, encode and decode modules, and for why the no-re-inference invariant does not apply to them.
`hydra-bench` is opt-in (excluded from the default sync scope) and not on any critical path; regenerate it with `bin/sync-bench.sh`.
Every package with textual sources logs a line such as
`textual sources: hydra-kernel: <N> modules from .hydra (0 excluded) under ../../packages`,
and a package that declares textual sources but substitutes no module fails the sync.
Parse failures and a listed module without a `.hydra` file are fatal; there is no fallback to the DSL.
A package's selection is restricted to the modules it owns (its routing-map entry), a `textualSources` list
may not name a module the package does not own, and any `.hydra` file in the package's tree for a module it does
not own is an error, so a stray file cannot substitute another package's module.
The `.hydra` files are part of the Phase 1 input digest (`hydraSource:<module>` keys),
so editing one regenerates its module.

**Dual-edit rule until the DSL copies are deleted.**
The Haskell DSL definitions of the `.hydra`-sourced modules still exist (the other generators and some tests
still consume them), so a change to such a module must be made in both places, and the two must stay equal.
`bin/verify-hydra-sources.sh` checks this: it regenerates `dist/json` from the `.hydra` files into a scratch root and
fails on any byte difference from the committed `dist/json` (main and test modules).
Re-print a `.hydra` file from the DSL when only the DSL side was edited.
`bin/verify-hydra-sources.sh --dsl` is the reverse check: it removes `textualSources` for the run, regenerates
from the DSL modules into a scratch root and diffs against the committed `dist/json`; a difference means a DSL copy
has drifted from its `.hydra` file.
`hydra.core.lib.*` follows the same rule.

### Adding a new kernel type or definition

The parser resolves the names in a `.hydra` file against the universe of the **compiled DSL modules**
(`universeNamesOf` over the DSL universe, before substitution), and the Phase 1 executables are themselves compiled
from the DSL sources and the generated `dist/haskell/hydra-kernel`.
So a new definition must exist in the DSL as well as in the `.hydra` file, and the usual two-pass rule still applies
to anything that *uses* the new definition's generated Haskell:

1. Add the type to the DSL module (`.../Hydra/Sources/Kernel/Types/<Module>.hs`) **and** to the matching `.hydra` file
   (`packages/hydra-kernel/src/main/hydra/hydra/core/.../<module>.hydra`), in the printer's form
   and in alphabetical order, so that the two agree.
   Do not yet add terms that use the new type's generated accessors (`Hydra.Dsl.<Module>`), encoders or decoders.
2. Pass 1: `bin/sync.sh --hosts haskell --targets haskell` (Haskell is needed here because the DSL changed).
   Phase 1 substitutes the `.hydra` module for the DSL one and regenerates `dist/json` and `dist/haskell`,
   which now contain the new type and its generated DSL, encode and decode modules.
3. Run `bin/verify-hydra-sources.sh --package hydra-kernel` to confirm that the `.hydra` and DSL paths agree byte for byte.
4. Pass 2: add the terms (DSL and `.hydra`) that use the new type, then sync again.
   A new term definition in a module that `Hydra.Kernel` re-exports may also need a `hiding` entry on that second pass.

If the new type is referenced from *another* `.hydra` file in the same change, the DSL module must declare it first,
or the parse fails with an unresolved bare name.
No separate bootstrap of the parser is needed unless the change is to the parser, printer or loader modules themselves;
those are `.hydra`-sourced too, so break the loop with a regeneration from the DSL
(remove the `textualSources` field from `packages/hydra-kernel/package.json` for that one sync;
an empty list would trip the zero-substitution failure), then rebuild, then restore it.

### Editing a DSL twin in a cold worktree

`print-hydra-sources.sh` builds its executable with `stack build`, so it needs a built head, and a cold worktree
(no `dist/haskell`) must be seeded first with `bin/sync.sh --hosts haskell --targets haskell`.
If the seed runs while the DSL edit is in place, `sync-haskell.sh`'s `verify-json-kernel` sees the edit as drift and
reconciles the whole kernel with `update-json-kernel`, which runs with a 10 GB heap cap.
It also writes the test JSON from the not-yet-reprinted test `.hydra` files.
To avoid both, seed with the DSL temporarily matching `main`:

```sh
git commit -m "WIP: DSL edits" -- <edited DSL files>    # keep the edits safe
git checkout origin/main -- <edited DSL files>          # DSL now matches main's .hydra twins
bin/sync.sh --hosts haskell --targets haskell            # cold seed, no drift
git checkout HEAD -- <edited DSL files>                 # restore the edits
heads/haskell/bin/print-hydra-sources.sh <module-name>...
heads/haskell/bin/update-json-test.sh                    # test JSON from the reprinted .hydra
bin/sync.sh --hosts haskell --targets haskell            # regenerate main JSON from the edits
```

Whatever the order, run `update-json-test.sh` after the print: test JSON written before it comes from the stale test
`.hydra`, and `bin/verify-hydra-sources.sh --flip` then fails on that test module.

### Head changes that use new kernel symbols

The Haskell head (`heads/haskell/src/main/haskell/`, for example `Hydra/TextualSources.hs`) compiles against the
generated `dist/haskell/hydra-kernel`.
A head change that calls a kernel definition added in the same change therefore needs two passes:

1. Add the kernel definition (`.hydra` file and DSL twin), keep the head files at their `main` versions, and sync,
   so that `dist/json` and `dist/haskell` gain the new symbol.
2. Restore the head changes, rebuild, and sync again.

Commit the regenerated `dist/json` with the change.
A cold seed builds `dist/haskell` from the committed `dist/json`
([seeding](#the-genuinely-cold-case-seeding-disthaskellhydra-kernel-with-no-host-built-anywhere-yet)), so a head that
uses a symbol missing from it fails to compile in CI's cold jobs and the land chain's cold step, even when a warm
worktree builds.

### Totality exemptions (#908)

`update-json-main` checks the totality rule (`hydra.core.validate.totality`) over every package
before it generates anything.
A recursive group of term definitions must be structural or bounded by a decreasing fuel parameter,
or its definition must be listed in the package's `packages/<package>/totality-exemptions.txt`
(one definition name per line, `#` for comments).
The lists are transitional and ratchet-only: the build fails if a definition violates the rule and is not listed,
and also if a listed definition that exists in the package no longer violates it.
Delete a definition's line in the commit that fixes it.

To print the current census instead of checking it, set `HYDRA_TOTALITY_REPORT=<file>`:

```sh
cd heads/haskell && HYDRA_TOTALITY_REPORT=/tmp/totality.tsv stack exec update-json-main
```

The check runs before the export, so the census file appears within minutes,
and the run can be stopped once it is written.
It writes one `<package><TAB><definition>` line per violating definition, without failing.
The check uses the *previously generated* checker: after you change `hydra.core.validate.totality`,
the census reflects the new rule only after a sync that regenerates `dist/haskell`.
`verify-hydra-sources --dsl` sees only the Haskell DSL sources, so exemptions that name `.hydra`-only definitions
are ignored there.
A profile can switch the rule off with `withoutTotalityChecks` (see the wiki's Validation page).

## Package modules and generation profiles

The descriptor fields (`modules`, `generation` and its families, filter patterns, the selection rule
`(base ∪ include) − exclude`) are specified in the build specification:
[packages](specification/build/packages.md#3-module-selection) and
[generation profiles](specification/build/packages.md#5-generation-profiles) (#851).
The rest of this section is the state of Hydra's own drivers.
`bin/lib/generation_profile.py` is the Python reference reader.

**Current state (P1).** The Haskell drivers (`update-json-main`, `update-json-manifest`, `update-json-kernel`,
`transform-haskell-dsl-to-json`, `verify-hydra-sources`) take each package's derived-module lists from its profile
(`Hydra.PackageProfiles`, which evaluates it with the generated `hydra.build.profiles`), so the `mainDslModules` and
`mainEncodingModules` fields of `manifest.json` are now derived from the descriptors.
The Python driver (`bin/update-python-json.py`) reads `hydra-python`'s profile through the reference reader.
Two things still come from elsewhere:
- Module membership still comes from the `Manifest.hs` `mainModules`/`testModules` lists for packages authored in
  Haskell; a descriptor's main modules must each be defined by one of them.
  Every driver that evaluates a profile, `update-json-manifest` included, first substitutes the `.hydra`-sourced
  modules (and appends the `hydraAuthored` ones), so a `"types"` selection counts the types a `.hydra`-only
  module defines, not its empty placeholder (#888).
- The Java and Scala drivers still hardcode `hydra-java`'s, `hydra-jvm`'s and `hydra-scala`'s selections.
`manifest.json` holds a single `mainEncodingModules` list, so a profile's `encode` and `decode` families must still
select the same modules.
`bin/check-generation-profiles.py` (run in CI) fails if a descriptor and its package's generated `manifest.json`
disagree, which also checks the Python reference reader against the generated evaluator.

## Phases of `bin/sync.sh`

A full `bin/sync.sh` run executes five phases. Each phase has its own cache; phases run
strictly in order, but any phase can short-circuit independently.

| Phase | Driver | Output |
|-------|--------|--------|
| 0. Stack build | `stack build` of every Haskell exec | Bootstraps `update-json-main`, `update-json-test`, `update-json-manifest`, `update-json-kernel`, `verify-json-kernel`, `bootstrap-from-json`, `digest-check` |
| 1. DSL → JSON + Haskell kernel | `heads/haskell/bin/sync-haskell.sh` | `dist/json/**` and `dist/haskell/{hydra-kernel,hydra-haskell}/` |
| 1.5. Java/Python/JVM coder-JSON auto-heal | `bin/lib/check-java-python-json-fresh.py` | On a staleness miss, re-exports `dist/json/hydra-{java,python,jvm}/` via `update-json-main --include-java-python` before Phase 2 reads it (also seeds the `hydra-scala` input digest) |
| 2. Coder Haskell dists | per-language assemblers | `dist/haskell/hydra-<lang>/` for every L in (hosts ∪ targets) |
| 3. Kernel/pg/rdf into each target | per-target assemblers | `dist/<lang>/{hydra-kernel,hydra-pg,hydra-rdf}/` |
| 4. Cross-host coders | per-host assemblers | `dist/<host>/hydra-<target>/` for every (host, target) with host ≠ haskell |
| 5. Native DSL → JSON for hydra-java, hydra-python, hydra-scala | `bin/generate-hydra-<lang>-from-<lang>.sh` | Overwrites `dist/json/hydra-{java,python,scala}/` from host-native sources |

Phase 1 also runs package and module validation (`update-json-main`'s pre-inference structural/
semantic checks, plus the undeclared-cross-module-dependency gate) before the JSON it produces feeds
later phases; a validation failure is fatal and stops the sync. See the
[Validation wiki page](https://github.com/CategoricalData/hydra/wiki/Validation) for the full
constraint catalog and the profiles that decide which findings are hard errors.

**Scope gotcha — `sync-haskell.sh` and scoped `--targets haskell` do not regenerate ext packages.**
Phase 1 (`sync-haskell.sh`) regenerates only `dist/haskell/{hydra-kernel, hydra-haskell}/`; the ext packages
(`hydra-rdf`, `hydra-ext`) are produced later — by Phase 3 of a *full* `bin/sync.sh`, not by `sync-haskell.sh`
on its own. Two consequences that bite a local dev/agent loop:
- Running `sync-haskell.sh` alone leaves `dist/haskell/hydra-rdf/` at its cold-seeded (published-derived)
  content. A build or byte-parity check against a freshly-promoted ext module then fails with
  "Could not find module `Hydra.Rdf.…`" until the package is regenerated. Fix: run
  `bin/sync-packages.sh hydra-rdf --targets haskell` (with `GENERATOR_HOST=haskell` exported, to avoid the
  from-source Gradle path).
- `bin/sync.sh --hosts H --targets T` does **not** automatically sweep every ext package into target `T` — it
  maps the coder packages. Regenerate an ext package into a specific target explicitly with
  `bin/sync-packages.sh <pkg> --targets <T>`.

Phase 1.5 closes a warm/cold asymmetry from #344 that
[#406](https://github.com/CategoricalData/hydra/issues/406) made deterministic.
`dist/json/hydra-{java,python}/coder.json` feeds Phase 2's
`dist/haskell/hydra-{java,python}/Coder.hs`, which compiles into the core `hydra` library.
A kernel rename that ripples into the coders therefore leaves that JSON stale against the
freshly regenerated kernel, and Phase 2 would emit a `Coder.hs` referencing a renamed-away
field — breaking the next `stack build`. So Phase 1.5 heals the coder JSON in place, keyed on
the just-regenerated kernel JSON (the rename signal).

As of #346/#370 both heals run via the **native drivers against the published hosts**
(`bin/generate-hydra-{java,python}-from-{java,python}.sh`), which need only
`dist/json/hydra-kernel/` — not a built local host — so they sidestep the chicken-and-egg
(the native generator no longer has to wait for Phase 4). The legacy
`update-json-main --include-java-python` heal is gone: the Haskell DSL copies under
`packages/hydra-{java,python}/src/main/haskell/` have been **deleted**, so `hydraJavaModules`
and `hydraPythonModules` are empty and `update-json-main` no longer writes those namespaces.
It does still *load* the `hydra.{java,python}.*` JSON into its inference universe so
cross-package references resolve.

**Scala parallels this** (#509): `packages/hydra-scala/src/main/haskell/` has been deleted,
`hydraScalaModules` is empty, and Phase 5 invokes `bin/generate-hydra-scala-from-scala.sh`
which runs the native Scala driver (`hydra.UpdateScalaJson` under `heads/scala/`) to write
`dist/json/hydra-scala/`. The driver currently runs only against the local host (no
published-host probe yet); a future revision will add that with the same `--local-host`
bootstrap shim as Java/Python.

The general invariant: **when a package is inferred, the typed output of every package it
depends on must already be in its inference universe** — that is just the dependency DAG, and it
holds for any inter-package edge. The default model is that packages may be written in *different*
source languages and depend on each other through their generated JSON: a package's types are read
from its `dist/json`, regardless of what language authored it.

The one current exception is the package whose source language is compiled directly into the
generator. Today that is `hydra-kernel`, written in the Haskell DSL — its modules are in the
inference universe automatically without reading any JSON. This is not a property of Haskell *per
se*; Haskell just happens to be the kernel's source language and the bootstrap host right now.
That is provisional: [#459](https://github.com/CategoricalData/hydra/issues/459) tracks moving the
build's default host off Haskell (the Haskell host must be built from Hackage sources, while the
Java host ships as Maven bytecode), and the kernel's source language could itself change. Treat
"compiled into the generator" as the special, shrinking case — not the rule.

Everything else is loaded from JSON. `hydra-java` and `hydra-python` are simply the packages
already operating this way (their DSL sources were removed in #346, so `dist/json` is their only
typed representation); the driver loads them via `Hydra.Generation.loadNativePackageModules`. As
more packages move off the compiled-in path, the same on-disk loading applies to them. Every
JSON-writing driver that runs per-package inference must satisfy the invariant — not just
`update-json-main`. The concrete bug this prevents: `transform-haskell-dsl-to-json` (the on-demand
sync, `bin/sync-packages.sh hydra-pg/rdf/ext`) once skipped that load, so inferring `hydra-scala`
— which references `hydra.java.serde.escapeJavaString` — failed with `no such binding`. That
on-demand path is CI-exercised but a plain `bin/sync.sh` does not run it (see the local-vs-CI gap
note in [claude/pitfalls.md](../claude/pitfalls.md)).

Phase 5 completed the migration for [#344](https://github.com/CategoricalData/hydra/issues/344):
`hydra-java` and `hydra-python` are authored in their own host languages, and as of #346 those
host-native sources are the **sole** source of truth — the Haskell DSL copies are deleted. The
native drivers also synthesize the `hydra.{java,python}.dsl.*` wrapper modules that the Haskell
DSL pass used to write, making each package a clean single-writer.

Because Phase 5 is last but its output (`dist/json/hydra-{java,python}/`) is an *input* to
Phases 2–4, a change to a native coder would otherwise take two sync passes to fully land —
Phases 2–4 in pass *n* still see the pre-Phase-5 JSON. To keep a single pass self-consistent,
when the native output differs from the prior snapshot Phase 5 re-assembles
`dist/haskell/hydra-<lang>/` from the new JSON and re-runs `stack build` so
`bootstrap-from-json` embeds the updated coder. This re-assemble flows through the normal
freshness gate: Phase 1's input digest now folds in the native `hydra.<lang>.*` source
hashes (see [the cache model](#the-cache-model) and
[#400](https://github.com/CategoricalData/hydra/issues/400)), so the assembler correctly
detects the change without any output-digest force-drop. The downstream `dist/<target>/`
trees are gitignored and regenerated on the next run, so they are intentionally not
re-emitted here.

Now that the legacy Haskell DSL copies for hydra-java/hydra-python are removed (#346), the
native generators are the sole writers of `dist/json/hydra-{java,python}/`. Phase 1.5 already
seeds them via the native drivers (above), so the Phase-5 re-assemble block is a single-pass
safety net rather than the producer of record. A further simplification — folding Phase 5's
write into Phase 1.5 entirely — is possible but not yet done.

`bin/sync.sh` runs Phases 0–5 over the matrix the caller specifies via `--hosts` and
`--targets`. `bin/sync.sh` does NOT run target-language tests; only Haskell `stack test`
is invoked (via `sync-haskell.sh`'s Step 6). To validate a target's runtime, run
**`bin/test.sh`** (or `/test` from a Claude session — same scoping vocabulary as `/sync`),
which pre-syncs and then invokes each requested target's `heads/<lang>/bin/test-distribution.sh`.
You can also run a single per-target tester directly (e.g.
`heads/python/bin/test-distribution.sh hydra-kernel`) or use `bin/sync-packages.sh`,
which adds a Phase 3 test gate.

### Phase 1's memory envelope

Phase 1 ran a single universe-wide inference until [#381](https://github.com/CategoricalData/hydra/issues/381):
`inferModules` loaded every binding from every module into one giant `let` and unified
the whole thing. At ~10 packages and ~280 modules, peak Haskell heap exceeded 7 GB —
larger than GitHub Actions' `ubuntu-latest` (7 GB), so the cold-CI path silently
overflowed the heap.

Phase 1 now iterates **packages** instead. The driver
(`Hydra.Generation.inferAndWriteByPackage` / `inferAndWriteByPackageSeeded`)
topologically sorts the package dep graph from each `packages/<pkg>/package.json`'s
`dependencies` field, then for each package in order runs the Generation-side wrapper
`inferModulesGivenSchemes` over only that package's own modules, merging the typed-so-far
universe in as `(Name, TypeScheme)` maps rather than full `Module` values (see
[`modulesToGraph` realloc per Phase 1 iteration](#3-modulestograph-realloc-per-phase-1-iteration)
below — that realloc problem is fixed; this section covers the memory-envelope motivation
only). Each iteration writes the focus package's JSON to disk immediately, which forces
the inferred TypeSchemes through serialization and breaks any lazy thunk chain across
iterations.

Peak memory per iteration is bounded by ≈ *type-schemes of transitive deps + bindings of
the focus package*, not by the universe-wide
*bindings of every module + full substitution map + constraint set*. On `ubuntu-latest`
the old all-at-once path doesn't fit at all, so this is the only path that runs there.

[#592](https://github.com/CategoricalData/hydra/issues/592) found a separate,
genuinely superlinear cost on a cold (fully-dirty) universe: `Hydra.Inference.generalize`
called `isUnbound` once per candidate free type variable, and `isUnbound` internally
rescanned every bound type scheme in the context from scratch
(`freeVariablesInContext`) — with no caching, and with `generalize` invoked once per
binding in a let-group that all share the same context. Since the per-package driver's
typed-so-far accumulator grows with every package processed, this made the whole cold
pass O(N²) in the total binding count, not O(N). Fixed by hoisting the context scan out
of `generalize`'s per-variable filter so it runs once per let-group instead of once per
binding.

The committed CI heap cap is `RTS_FLAGS=-M6G`. Local syncs are free to raise it; CI
must surface a heap-overflow diagnostic if the per-package cap is ever exceeded, not
silently cancel.

Phase 1 has two paths into per-package iteration: the cold-cache fallback (above) and
the warm-cache **incremental** path that fires when a digest already exists. The
incremental path also routes through the same driver via `inferAndWriteByPackageSeeded`,
which takes the JSON-loaded clean modules as a pre-typed seed for the accumulator —
they participate in cross-package type resolution but are not re-grouped or re-inferred.
A change that dirties most of the universe (e.g. a kernel-wide rename) thus stays
within the per-package memory envelope on the incremental path too, instead of falling
back to a single mega-inference over the full dirty set.

The incremental path is what makes day-to-day development affordable: a typical
edit dirties a handful of modules, and reusing the already-inferred type schemes
for the rest skips both the inference work and the disk write for every clean
package. The per-package iteration keeps the dirty-set work bounded; the
warm-cache seed keeps the clean-set work near-zero. The result is that a
single-package edit is a single-package re-inference, not a universe-wide one.

## The cache model

Every layer of the pipeline caches its work. All caches are content-hash based
(SHA-256 of file bytes), not mtime — editing a file with no byte-level change does not
invalidate, and changing one byte invalidates. Caches stamp only after a fully-green
run; a failed step does not poison the cache.

The caches form a hierarchy: a hit at a coarser layer skips a finer one.

### Cache inventory

| Cache | Location | Granularity | What it gates |
|-------|----------|-------------|---------------|
| Phase 1 input cache | `heads/haskell/.stack-work/phase1-input-cache.txt` | Universe-wide | Skips all of Phase 1 (no stack startup, no JSON regen) |
| Universe digest | `dist/json/build/digest.json` | Per-module-name | Drives `check-dsl-fresh.py`; per-module skip inside `bootstrap-from-json` |
| Per-package input digest | `dist/json/<pkg>/build/<set>/digest.json` | Per-module-name, scoped to one package | Source-of-truth for Layer 2 freshness comparison |
| Per-package output digest | `dist/<lang>/<pkg>/build/<set>/digest.json` | Per-module-name + per-target generator stamp | Compared against input digest to skip Layer 1 + Layer 2 for one package |
| Step caches | `heads/haskell/.stack-work/{verify-json-kernel,bootstrap-from-json,haskell-test}-cache.txt` | Universe-wide hash of inputs + exec source | Skips `verify-json-kernel`, `bootstrap-from-json`, or `stack test` |
| Per-target test cache | `dist/<lang>/test-cache.json` | Universe of generated sources + test infra + runner | Skips the target's `test-distribution.sh` |

### Why `digest.json` is separate from `manifest.json`

The two files are specified in [distribution](specification/build/distribution.md#3-manifests) and
[freshness](specification/build/freshness.md#3-package-level-hashes-and-the-input-digest).

The two files serve different purposes — manifest describes the source
package, digest describes generated artifacts:

- `manifest.json` is a **source-side** description of a package. It lists
  the modules the package owns, grouped by category and lexicographically
  sorted. It is part of the authoritative source of truth, tracked in git,
  and changes when modules are added, renamed, or moved between categories.
- `digest.json` is a **build-side** freshness fingerprint, recording the
  content hash of each module's DSL source as observed by the last
  successful build of this package. It is gitignored, rebuilt on demand,
  and changes whenever a source file's bytes change.

Their invalidation domains also differ as a consequence: a manifest edit
that only touches metadata (e.g. category re-grouping) would invalidate a
combined file's freshness check even though no source changed, and every
source edit would write back metadata it didn't touch. Keeping the
artifacts separate keeps each one's lifecycle clean.

### Build-format schemas as Hydra types

The build system's JSON formats are the types of the `hydra.build.format` module (#512), and are specified in the
[build specification](specification/build/packages.md#1-normative-sources).
The scripts and drivers listed in this document still parse the files by hand; replacing
those hand parsers with the generated `hydra.build.decode.format` decoders is deferred
until a published host carries the module (#416).
Overlay build configuration (`overlay/<lang>/<pkg>/build.json`) is specified separately by
`hydra.java.gradle` and `hydra.python.pyproject` (see [docs/overlays.md](overlays.md)).

### Cache files are not tracked

Every `dist/<lang>/<pkg>/build/` directory holds derived freshness state: input digests,
output digests, generator stamps. The entire `dist/**/build/` subtree is gitignored.
The same applies to `dist/json/build/` (the universe digest). See
[#379](https://github.com/CategoricalData/hydra/issues/379) for the rationale —
in short, hashes diverge on every branch by construction, so committing them produced
merge conflicts on every multi-branch merge while providing no value (the post-merge
hashes are stale anyway, so the next build re-derives them).

A missing or stale digest is always a cache miss, never a correctness problem. The
first build after a fresh clone or after a merge runs without cache hits and rebuilds
the digests as it goes; subsequent runs hit the cache normally.
Each miss that `bin/digest.sh fresh` reports names its cause (#841): the input or dependency keys that changed,
appeared or disappeared, the recorded revision plus the components of the current generator stamp, or the path of
the missing or modified output file.

The self-hosted coders used to have an incomplete input digest: it hashed only the
`hydra.dsl.<lang>.*` modules, not the native-generator-owned `hydra.<lang>.*` modules
(including `hydra.<lang>.coder`), so a change confined to the native coder was *invisible*
to the freshness gate ([#400](https://github.com/CategoricalData/hydra/issues/400)). Fixed:
`Hydra.Digest.discoverModuleNameFiles` now also scans the native `.java`/`.py` sources, and
the per-package input digest hashes the unfiltered universe, so
`dist/json/hydra-{java,python}/build/main/digest.json` includes every native module. A
native coder edit now invalidates that digest like any other source change — Phase 5's
re-assemble relies on the honest gate instead of force-dropping the output digest.

### What invalidates what

The crucial design property: **every cache hashes the inputs that produced its output
and is keyed off them**. Editing a DSL source invalidates the universe digest →
invalidates the per-package input digest for whichever package owns the module name →
invalidates the per-package output digest for each target that consumes the package →
invalidates the per-target test cache.

There are four notable exceptions where the cause-and-effect chain is incomplete today.
All four are tracked under [#347](https://github.com/CategoricalData/hydra/issues/347).
See [Remaining gaps](#remaining-gaps).

A distinct failure mode, worth separating from the four cascade gaps above, is an
**incomplete input set**: a real input that feeds a package's generation is missing from
the input digest *entirely*, so no edit to it can ever invalidate the cache — unlike a
*stale* hash, which content-hashing catches on the next run. #400 was an instance: the
self-hosted coders' input digest omitted the native `hydra.<lang>.*` modules, so a
`Coder.java` edit produced a green sync with no effect (fixed — see above). The general
guard: the input digest for a package must hash *every* source module that feeds its
generation, including ones whose JSON output is written by a different producer.

### Per-module Merkle hashing (#701)

The rule is specified in [freshness](specification/build/freshness.md#2-per-module-hashes)
(`HYDRA-BUILD-FRESHNESS-REFERENCE-CLOSURE`, `HYDRA-BUILD-FRESHNESS-MERKLE`); this section is the history and rationale.

Cross-package invalidation (`ppDeps`/`selfHash`, #347) has always been transitive: a package's
recorded digest carries each declared dependency package's `selfHash`, so editing package B
invalidates dependent package A even if A's own modules are untouched (see [Why
`digest.json` is separate from `manifest.json`](#why-digestjson-is-separate-from-manifestjson)
and the cache inventory table above). Until #701, the same principle did **not** apply one
level in, at the *module* granularity within a package: each module name's entry in
`moduleHashes` was the SHA-256 of that module's own DSL source content only, with no edge to
the modules it depends on.

**Why this was sound before type classes, and unsound after.** Before type classes, a term's
inferred type signature could only change if its own source changed — any upstream change
large enough to alter a dependent term's *type* would have forced the dependent's own source
to change too, or it would not type-check. So "unchanged source ⟹ unchanged output" held, and
own-content-hash was a sound freshness key on its own. Type classes broke that invariant: a
primitive's *class constraints* can change and propagate a new constraint into a dependent
term's inferred scheme through inference alone, with the dependent's untyped source staying
byte-identical. A `hydra.lib.eithers.mapSet` constraint change silently left
`hydra.extract.core`'s cached `setOf` signature stale, because `Core.hs` itself never changed —
the classic instance (0.17 breaking batch, #508), worked around at the time with a full digest
wipe.

**The graph problem underneath**: even a Merkle fold is only as good as the dependency edges
it folds over. The obvious source — each module's hand-declared `moduleDependencies` field —
turned out to be structurally incomplete: `hydra.extract.core` calls `Eithers.mapSet` via a
generated `Hydra.Dsl.Lib.Eithers` wrapper import (an ordinary Haskell import, invisible to the
DSL-level dependency system) but never lists `hydra.lib.eithers` in its declared deps. A
hand-maintained graph can't be kept exhaustive by construction — a DSL author adding a
primitive call has no structural reason to also edit a separate dependency list. So the fix
has two parts:

1. **Derive the edges, don't trust the declaration.** `Hydra.Generation.moduleReferenceEdges`
   unions each module's declared `moduleDependencies` with the modules actually referenced by
   its term bodies, computed via the kernel's own `termDependencyNames` (which walks a term's
   AST for every name it references, including primitive and nominal-type references that a
   plain free-variable walk would miss) and resolved back to owning modules via `moduleNameOf`.
2. **Fold the (derived) closure into the persisted hash itself.**
   `Hydra.Digest.computeMerkleHashes` replaces each module's own-content hash with
   `merkleHash(X) = H(ownContentHash(X), merkleHash(dep1), ..., merkleHash(depN))`, processing
   strongly-connected components in topological order (via the kernel's
   `topologicalSortComponents`) so a mutually-recursive module group collapses to one shared
   Merkle value instead of looping. This step matters independently of (1): the in-process
   dirty-set closure (`closeDirtySet`, used during a single `update-json-main` run to decide
   which modules need re-inference) only runs inside one Haskell process invocation — it can't
   make the *persisted*, cross-invocation freshness key (compared by `digest-check`/Layer 2
   without ever re-invoking Haskell) sound on its own. Folding dependency hashes into the
   stored key makes Layer 2 correct by construction, not just correct when `closeDirtySet`
   happens to run first.

Both parts land together: (2) alone, folded over the pre-existing incomplete
`moduleDependencies` graph, would still miss the `setOf`/`hydra.lib.eithers` edge; (1) alone
fixes `closeDirtySet`'s in-process completeness but leaves the persisted key structurally
unsound in principle.

### The per-target generator stamp

The property a generator identity must have is specified in
[freshness](specification/build/freshness.md#5-generator-identity); the composition below is how Hydra computes it.

The Layer 2 cache is keyed on (a) per-module-name input hashes and (b) a per-target
**generator stamp** — a fingerprint of the transform that produced the output. Without
the stamp, edits to the transform (the per-target coder, the kernel orchestrator code,
the generation driver, the assembler script) would change downstream emission without
changing any tracked input, and the cache would erroneously hit.

The stamp is computed by `compute_generator_stamp <lang>` in `bin/lib/assemble-common.sh`
and exported as `HYDRA_GENERATOR_STAMP` before each Layer 2 freshness check. `digest-check
fresh` reads it and compares against the recorded stamp in the per-target output digest;
mismatches force a cache miss.

The stamp is **compositional**, mirroring the actual structure of a host transform:

```
stamp(L) = hash(
    kernel-id  = component_identity hydra-kernel,
    coder-id   = component_identity hydra-L,
    runtime-id = runtime_identity L,
    driver-id  = driver_identity        -- target-independent; see below
)
```

`coder-copy-id` is also mixed in (#831): a hash of the generator host's *compiled* copy of the coder
(`dist/<generator-host>/<coder-pkg>/src/main`; `absent` in published-host mode).
The coder's authoring source (`coder-id`) is not what runs: for example the Java copy of the Python coder generates `dist/python`.
A python-only sync after a `coder.py` edit regenerates with the stale Java copy; refreshing that copy later changes the stamp,
so the next sync regenerates `dist/python` without manual digest deletion.
`warn_if_generator_coder_stale` also warns when the copy is older than the coder's source.

Each component is independent. A `hydra-kernel` change invalidates every target's stamp;
a Java-coder change invalidates only Java; an edit to `heads/python/src/main/` invalidates
only Python. This is the desired precision: the dependency graph determines the
invalidation graph.

`driver-id` (`driver_identity`) is the **target-independent** leaf: a hash of the Haskell
generation driver — `heads/haskell/src/exec/bootstrap-from-json/` plus the orchestrator
modules `Hydra.Generation`, `Hydra.ExtGeneration`, `Hydra.PackageRouting`. That single binary
emits *every* target, so a change to its emission logic must invalidate *all* targets. It is
mixed into every target's stamp for exactly that reason. This leaf was added for
[#473](https://github.com/CategoricalData/hydra/issues/473): the lib-pass / `hydra.core.lib.* →
hydra.core.overlay.<lang>.lib.*` redirect logic lives in that driver, and a Step-0-class emission change
there left the per-package *input* JSON hashes unchanged — so without `driver-id`, warm
builds (surviving gitignored output digests) cache-skipped regeneration and shipped stale
output. The lesson generalizes: **if a change alters generated bytes without altering any
tracked input or any `component_identity`/`runtime_identity` source, it must be reachable from
`driver_identity`, or the cache will silently serve stale output.**

`component_identity` is the swappable layer, and it now has two modes:

- **Published-host mode.** When `<pkg>` resolves to a published-host version via
  `hydra.json` — the global `hostVersion`, or a per-host `hostOverrides` entry —
  the identity is the version string `host:<pkg>:<ver>`. In this mode the build is
  conceptually depending on the published artifact, so **local source edits to that
  package do not change its identity**: the Layer 2 cache stays warm until the pinned
  version bumps. Tweaking a comment in `hydra.core.graph` no longer forces a rebuild of every
  downstream target. The resolution lives in `bin/lib/hydra-packages.py` (`host-version`),
  keyed off the `PUBLISHED_HOSTS` allowlist there.
- **Local-source mode (the migration shim).** When `<pkg>` is not a consumed published
  host, the identity is a content hash of `packages/<pkg>/src/main/haskell/**`, exactly as
  before — a source edit invalidates the stamp. This preserves correct invalidation while
  iterating on a host that isn't yet (or shouldn't be) consumed from a release.

The version basis is the right Merkle key for a published host: bumping `hostVersion`
(via `bin/bump-host-version.sh`) changes the kernel-id leaf, which ripples through every
target's stamp; a single bad host can be pinned back via `hostOverrides`, which
invalidates only that host's stamp. This is the cache half of
[#370](https://github.com/CategoricalData/hydra/issues/370) (external versioned hosts):
#347 wires the cache to key off published versions; #370 makes the build actually consume
those published artifacts.
Since the published-host migration (#370, 0.16) the **Java and Python DSL→JSON steps consume the
published host by default**, and the **Haskell host links the published `hydra-kernel` +
`hydra-haskell` from Hackage** for its own compile — see
[Consuming published hosts](#consuming-published-hosts) below.

Note a cross-host asymmetry that #370 must navigate but #347 does not: the Maven Central
(Java) and PyPI (Python) artifacts are directly runnable (bytecode JARs / importable
wheels), whereas the Hackage `hydra-kernel`/`hydra-haskell` packages are library-only (the
codegen executables live in `heads/haskell/` and are unpublished). `component_identity`
sidesteps this — it only needs a version *string*, which all three ecosystems expose.

#### Retired: `encoderId`

Pre-#347 universe digests carried a top-level `encoderId` field — a SHA-256 over four
hardcoded JSON-coder DSL source files (`Hydra/Sources/Json/{Encode,Decode,Model,Writer}.hs`).
It was introduced for [#343](https://github.com/CategoricalData/hydra/issues/343) as a
prototype transform fingerprint and triggered a universal cache miss when any of those
files changed.

`encoderId` is retired by the compositional stamp above. The four files it fingerprinted
are module names in the kernel package, so they're covered by `component_identity
hydra-kernel`. Their effect on output bytes now invalidates the cache through the standard
per-module-name path (in Phase 1) plus the kernel-id leaf of every target's stamp
(in Layer 2).

Legacy on-disk digests carrying `encoderId` are tolerated: `parseDigest` silently ignores
the field. They'll naturally fade out the next time any source change triggers a digest
refresh.

If you ever need to manually invalidate a per-target cache without editing real source,
delete `dist/<lang>/<pkg>/build/<set>/digest.json` — the next assemble will report a missing
output digest and regenerate. The entire `dist/**/build/` subtree is gitignored (see
[#379](https://github.com/CategoricalData/hydra/issues/379)); each `build/` directory holds
only derived freshness state, so deleting it is always safe and never affects shared history.

## What the cache currently keys on

For each generated file `dist/<lang>/<pkg>/.../foo.<ext>`:

- ✅ Content hash of the DSL source `packages/<pkg>/.../Foo.hs` (or `.java` / `.py`).
- ✅ Content hash of upstream DSL modules reachable from `Foo` (per-package input
  digest includes every module name owned by `<pkg>`).
- ✅ Per-target generator stamp covering the kernel + per-target coder + host runtime
  (see [The per-target generator stamp](#the-per-target-generator-stamp) above). A
  change to any of these three components invalidates the cache for that target.
- ✅ For Phase 1 step caches: the source of the relevant exec (`verify-json-kernel`,
  `bootstrap-from-json`) plus, for `bootstrap-from-json`'s BFJ step, every file under
  `heads/haskell/src/main/haskell/**.hs`.
- ⚠️ Coarse-grained on the source side. A change to one source file invalidates only
  its own per-module-name hash, but the *consumers* of that module name aren't automatically
  invalidated unless they themselves changed. The current design treats the per-package
  digest as the unit of invalidation, not the file-level dependency DAG. See [Remaining
  gaps](#remaining-gaps).
- ✅ Version-pin path for published hosts. `component_identity` returns
  `host:<pkg>:<ver>` for any host that resolves to a published version via `hydra.json`
  (`hostVersion` / `hostOverrides`), falling back to a local content hash for
  hosts built from source (the migration shim). The generator stamp therefore keys off
  the published host version for published hosts — a kernel-version bump invalidates
  every target; a per-host override invalidates only that host. See
  [The per-target generator stamp](#the-per-target-generator-stamp). This is the cache
  half of [#370](https://github.com/CategoricalData/hydra/issues/370); for the consume
  half (Java/Python DSL→JSON now run against the published host), see
  [Consuming published hosts](#consuming-published-hosts).

## Consuming published hosts

[#370](https://github.com/CategoricalData/hydra/issues/370) (external versioned hosts) has
two halves: the *cache* half (#347, above — key invalidation off published versions) and the
*consume* half (run the build against published artifacts instead of a locally-built host).
Since #370 (0.16) the consume half is implemented for **all three big hosts**:

- **Java and Python** consume their published coder runtime in the DSL→JSON step that regenerates
  `dist/json/hydra-{java,python}/` (Maven `hydra-java` / PyPI `hydra-python`) — see below.
- **Haskell** compiles the kernel from the co-generated `dist/haskell/hydra-kernel` (always compiled
  as a target); secondary coders may be consumed from Hackage once published —
  see [The Haskell host: runtime vs. sources](#the-haskell-host-runtime-vs-sources) below.

All three resolve the version from `hydra.json` `hostVersion` (with per-host `hostOverrides`),
default to the published artifact, and offer a `--local-host` shim. The output is byte-identical to a
local-host build (the forward-compatibility no-op proven for each).

**Why consume instead of build local.** The output is identical either way, so the payoff is purely
about *build invalidation scope*. A local host **is** your local source: any edit under
`packages/hydra-kernel/`, `packages/hydra-haskell/`, etc. changes the host's own inputs, so the host
is recompiled on the next sync — kernel iteration cascades into a host rebuild every time. A published
host is a fixed, content-addressed artifact pinned by `hostVersion`, so it sits *outside* the
kernel-source invalidation domain: it is resolved (Java/Python) or compiled into `.stack-work`
(Haskell) **once per worktree**, then stays a cache hit no matter how much you edit `packages/`.
Subsequent kernel edits re-run only generation (Phase 1's DSL→JSON and the downstream target
emission), never a host recompile. That decouples *the compiler you run* from *the code you edit*,
which is the point: fast inner-loop kernel iteration. The host rebuilds only when you deliberately bump
`hostVersion` (or flip a host back to `"local"` via `hostOverrides` for a backward-incompatible kernel
change — the migration-shim path).

**Language vs. host vs. coder package.** `hostOverrides` is keyed by **host** — a language name like
`java`, `python`, `haskell` — *not* by the coder package (`hydra-java`). These are three distinct
things with a 1:1 correspondence today, but they diverge once hosts become independently-versioned
artifacts (a future `hydra-java-host`, post-0.17): the *language* is the stable identity (`java`), the
*coder package* is the translingual DSL that emits that language (`hydra-java`, versioned with the
kernel), and the *host* is the runtime that executes generation (today `heads/java/`, unversioned).
`hostOverrides` answers a question about the **host** ("consume the published Java host, or build it
local?"), so it keys on the host's stable identity. The build-cache / `component_identity` path stays
**package**-keyed (it is genuinely about packages); `bin/lib/hydra-packages.py` bridges host → package
internally (`hostOverrides["java"]` applies to `hydra-java`). Lisp dialects (`clojure`, `scheme`,
`common-lisp`, `emacs-lisp`) are distinct hosts sharing the one `hydra-lisp` coder, so an override can
target a single dialect or `lisp` for all four. Value space: a version string (pin to that published
version) or `"local"` (build that host from source); an absent key means published at the global
`hostVersion`. Setting one host to `"local"` while the rest stay published is the per-host migration
knob — e.g. `hostOverrides: { "python": "local" }` builds the Python host from source while Java and
Haskell continue consuming their published artifacts.

**How it works.** The Java, Python, and Scala coder packages are authored host-natively
(`packages/hydra-{java,python,scala}/src/main/{java,python,scala}/hydra/sources/`) and regenerated to
`dist/json/hydra-{java,python,scala}` by a thin driver (`hydra.UpdateJavaJson` /
`bin/update-python-json.py` / `hydra.UpdateScalaJson`). The driver reads the kernel universe from
`dist/json/hydra-kernel/` (data) and the DSL sources from `packages/` (local), and applies a
**coder runtime**. That coder runtime is the only piece that needs to be a *host*: for Java it
is the `hydra-java` jar; for Python the `hydra-python` wheel; for Scala the locally-built `hydra-scala`
sbt build (no published-host probe yet — Scala always runs in `--local-host` mode).

- **Published-host mode (default).** The driver resolves
  `net.fortytwo.hydra.java:hydra-java:<hostVersion>` from Maven Central (a standalone Gradle
  project at `heads/java/json-driver/`) or `hydra-python==<hostVersion>` from PyPI (a managed
  venv at `heads/python/.venv-published-host/`, prepared by `bin/lib/python-published-host.sh`).
  `<hostVersion>` is resolved from `hydra.json` (`hostVersion` / `hostOverrides`) via
  `bin/lib/hydra-packages.py host-version <pkg>`. No local Java/Python host build is required —
  edits to the DSL sources flow straight through, and even a kernel rename that breaks the
  local host build does not block JSON regeneration. This is the default for
  `bin/update-java-json.sh` and `bin/generate-hydra-python-from-python.sh`, and therefore for
  Phase 5 of `bin/sync.sh`.
- **Local-host mode (`--local-host`, the bootstrap shim).** Builds the coder runtime from the
  local source tree (the Java rollup's `headsExtras` source set / `dist/python/hydra-*`).
  Use this only for a backward-incompatible kernel change the last published host cannot handle
  yet: build a local interim host, publish it (to `mavenLocal` / the default pip index, or bump
  `hydra.json`), then the default published-host path picks it up. See
  [hostOverrides](#consuming-published-hosts).

**The output is identical.** The published host (the `hostVersion` in `hydra.json`) and a freshly-built local host produce
byte-for-byte identical `dist/json/hydra-{java,python}` from the same DSL sources — this is the
forward-compatibility contract (#369) that makes consuming a *previous* release's host safe.
See [Self-bootstrapping and forward-compatibility](https://github.com/CategoricalData/hydra/wiki/Packaging#self-bootstrapping-and-forward-compatibility)
on the Packaging wiki page for the principle.

### The Haskell host: runtime vs. sources

The Haskell case is shaped by a host/target split. The
Haskell DSL *sources* are Haskell code compiled into the head (`Hydra.Sources.*`; `mainModules ::
[Module]` is built by running compiled Haskell), and they stay local — they are the source of truth and
must be recompiled to pick up edits. But the *kernel runtime* the head links to **run** the build
(`Hydra.Core.Codegen`, `Hydra.Core.Inference`, `Hydra.Core.Lib.*`, …) comes from the co-generated
`dist/haskell/hydra-kernel` source tree. The kernel is always compiled from this dist copy — consuming
it from the published Hackage release would link generated coder packages (`hydra-pg`, `hydra-rdf`, etc.)
against a potentially stale kernel, breaking them when the kernel term-level API changes (#500). The
published Hackage packages are not consumed for the kernel; only secondary, fully self-contained coders
(hydra-rocq, hydra-typescript, etc.) become Hackage candidates once published. The host-vs-target
distinction still matters: `dist/haskell/hydra-kernel` is *generated* as a target (other Haskell targets
depend on that freshly-generated current-version kernel) and is also the kernel the head compiles from.

`heads/haskell/bin/sync-haskell.sh` defaults to `--published-host`; `bin/lib/generate-head-haskell-build.py`
rewrites `package.yaml`/`stack.yaml` for the mode (the committed form is the hand-maintained local-mode
source of truth, restored after a published sync). Which coder packages are consumed is *derived by
probing* actual Hackage availability of `hydra-<pkg>-<hostVersion>` (`hydra-packages.py haskell-hackage`)
— `hydra-kernel` and `hydra-haskell` are excluded (the kernel must always be compiled from the
co-generated dist; see #500); a secondary coder published in a future cycle is consumed automatically
with no config change. `--local-host` (build the whole host from source) and
`hostOverrides["<host>"] = "local"` (one package local, the rest from Hackage) are the shims.
Consuming the published kernel is a no-op for codegen: the host generates byte-identical output whether
its kernel came from Hackage or a local compile.

`bin/sync.sh` carries the same `--published-host` (default) / `--local-host` flags and applies the mode
to both Phase 0 (the exec build) and Phase 1 (`sync-haskell.sh`), so the host is built once in a single
mode. The Phase-1 freshness gate (`check-phase1-fresh.py`) hashes the *committed* (mode-invariant) build
files, so a published-mode sync never poisons the warm-tree cache.

### The published host is oil and water with the working tree

One principle governs every published-host decision, and breaking it is the root of a class of confusing
build failures:

> **The published host is a separate, frozen entity used only for generation and validation.
> Its runtime code must never be linked into a build of the current Git revision of Hydra.**

The published host (the *last released* Hydra) and the working tree (the *latest* revision) are two
distinct programs. The published host is a complete, self-contained translator: it reads `dist/json/`
and *emits* target code, and it does this without any reference to the working tree's generated output.
The working tree's own host is compiled fresh from the current sources. These two never share a compile:
you use the published host to **produce** artifacts, you never **link against** it as a library
dependency of HEAD. Mixing the two — e.g. linking a published `hydra-haskell` coder (built against the
*released* kernel) into a HEAD build whose kernel has moved on — is the category error that surfaces as
version-skew compile failures. They are oil and water.

This is *why* the Haskell host compiles its coders from the co-generated `dist/haskell/` rather than from
Hackage (above): the co-generated tree is the current revision's output, so linking it is self-consistent;
linking the published coders would mix the two entities. `--local-host` is not a workaround to avoid the
published host — it is the **correct** tool whenever no published coder package exists for a required
target (see the next subsection).

The rule covers **every** build that compiles current-revision source — including cold-seed and bootstrap
tools that run *before* `dist/haskell/` exists. Such a tool feels like an exception because it predates
the co-generated tree, but it is not: if it source-dirs HEAD's authoring modules, it must generate the
local kernel first and compile against *that* — it must never list a published `hydra-*` package as a
library (extra-dep) dependency while source-dir'ing the matching local `packages/<pkg>` tree. That
combination is the violation, however "cold" the tool is. (The retired `#376` Haskell cold-seeder violated
exactly this — see [Bootstrapping dist/haskell/ from the published
host](#bootstrapping-disthaskell-from-the-published-host) below for the #703 replacement, which sidesteps
the violation structurally rather than by convention: it never compiles against a Hydra type at all.)

The sharpest symptom is a **bootstrap circularity on new kernel types.** A DSL authoring source is often
phantom-annotated with the *generated* type it helps define — e.g.
`missingCaseBranchesError :: TypedTermDefinition (MissingCaseBranchesError -> String)`. When that source is
compiled against a *published* kernel that predates the new type, the annotation resolves to a kernel that
lacks the symbol and fails with `Not in scope: MissingCaseBranchesError` — on **every** new-kernel-type PR
until the type is published. This is not a fact of life to tolerate: it is the oil-and-water violation
surfacing, and the fix is always to compile the authoring sources against the locally-generated kernel,
never the published one. A regression guard (no published `hydra-*` extra-dep alongside a source-dir of the
matching local `packages/<pkg>`) keeps this invariant executable rather than prose-only.

#### Refinement: oil-and-water is a *runtime* rule; DSL authoring sources depend on the *published* host

The principle above is precise about the *runtime* dependency graph, but two build-time facts about the
**DSL authoring sources** (`packages/<pkg>/src/main/.../sources/...`) deserve to be named explicitly, because
they look like violations and are not:

1. **Oil-and-water governs runtime, not build-time.** The rule forbids linking published *runtime* code into
   a HEAD build. It does **not** forbid the DSL authoring sources from *depending on the published host as a
   toolchain*. The authoring sources are neither shipped runtime code nor host-native overlay — they are the
   **generator's input**, and to compile them the driver needs a host. By the `#370` consume-published-host
   default, that host is the **last-published (version N−1)** host, resolved from Maven/PyPI/Hackage. A
   version-(N−1) *build-time* dependency in the authoring layer is **inherent to self-hosting** — it is not an
   oil-and-water violation. The violation is specifically the *runtime* category error (linking a published
   coder into HEAD); the authoring→published-host build dependency is the sanctioned mechanism.

2. **Companion principle: DSL authoring sources should depend *only* on the last published packages — never on
   `dist/`.** The generator's inputs are compiled against a frozen, released toolchain, not against the current
   revision's own generated output. If an authoring source genuinely needs a feature absent from the last
   release *and cannot wait for the next one*, that is the **exception** and it requires a shim — but note this
   may be a *different* shim from `--local-host`. When the "new" feature is only a **rename or relocation** of
   something the published host already provides, prefer a lighter fix: keep the authoring call-sites on the
   old published name (or add an authoring-layer compatibility wrapper delegating the new name to the old) so
   the sources still compile against the published host, and switch to the new name only once a host containing
   it is published. Reserve the heavier local-host shim (`hostOverrides: {"<host>": "local"}`) for genuinely
   *new capability* the published host cannot express at all.

   *Worked example (#417).* The R20/R21 primitive finalization split `hydra.lib.equality`'s comparison ops
   into a new `hydra.lib.ordering` module, and the Java/Python authoring sources switched from `Equality.gt`
   to `Ordering.gt`. Because published 0.17.1's host JAR has no `hydra.dsl.lib.Ordering` class, the published
   consume path failed with `cannot find symbol class Ordering` — even though `Ordering.gt/gte/lte` are a
   *pure rename* of `Equality.gt/gte/lte` (13 call-sites) with **nothing** semantically new. It was landed
   with a local-host shim (`hostOverrides: {"java":"local","python":"local"}`), which is *correct* but was
   *avoidable*: the module split (necessary) was coupled with switching the authoring call-sites to the
   not-yet-published name (which forced the shim and could have waited for the republish, or used a
   delegate-to-`Equality` compatibility wrapper). The general lesson: **do not couple a kernel rename/move
   with switching authoring call-sites to the new name in the same wave** unless the new capability is truly
   unavailable from the last published host.

### Bootstrapping `dist/haskell/` from the published host

`dist/haskell/` is **not** tracked in source control — it is a local build artifact that never enters the
repository (`dist/json/` is the tracked source of truth). A fresh sync bootstraps it in three steps, and
the oil-and-water principle holds throughout:

1. **`dist/haskell/` does not exist in the repository.** It is built locally on each sync (gitignored;
   `dist/json/` remains the tracked source of truth).

2. **A fresh sync uses the *last published host* to generate the bootstrap `dist/haskell/`.** The
   published host (run as a separate generation step, *not* linked into HEAD) reads the tracked
   `dist/json/` and emits:
   - `dist/haskell/hydra-kernel`, and
   - `dist/haskell/hydra-<langxxx>` for **every** language target `langxxx` that (a) is built *with the
     Haskell host* and (b) has **no published coder package** on Hackage.

   `hydra-java` does **not** qualify — Java is generated by the **Java host**, not the Haskell host, so the
   Haskell build never needs `dist/haskell/hydra-java`. `hydra-scala` is the canonical case that *does*
   qualify: there is no `hydra-scala` package on Hackage, so Scala can only be generated by a locally-built
   Scala coder, which means `dist/haskell/hydra-scala` and its runtime dependencies must be built locally.
   **If every required target had a published coder package, we would not need to build Hydra Haskell
   locally at all** — the published host alone could generate every target.

3. **Having built Hydra Haskell locally, we use *it* to generate the target code.** The locally-built host
   (compiled from the current revision's sources plus the bootstrap `dist/haskell/` from step 2) is what
   actually emits the shipped targets. The bootstrap `dist/haskell/` is the local "shim": it exists on
   disk during the build but **at no point enters the repository**.

There is no deadlock here for a **warm** tree, where some host has already been built at least once this
session: step 2's generator can be *any* already-built host, published or local, and step 3 proceeds
straight through.

#### The genuinely cold case: seeding `dist/haskell/hydra-kernel` with no host built anywhere yet

The three steps above still leave one gap: on a genuinely cold checkout, `dist/haskell/hydra-kernel`
itself does not exist, and step 2 as described needs *some* Haskell host to run the generation — but no
Haskell host, published or local, has been built yet in this environment. Something has to seed
`dist/haskell/hydra-kernel` before *any* Haskell process can run at all.

**Retired approach (#376, deleted by #703):** a standalone `ColdSeedMain.hs` executable
(`heads/haskell/json-driver/`, since deleted) compiled against the *published* `hydra-kernel` package from Hackage, using
that published host's compiled types to decode `dist/json` and emit `dist/haskell`. This worked as long as
the published kernel's compiled Haskell types matched the shape the JSON decoder expected — but a kernel
**shape** change (e.g. #683's `TypeScheme.constraints` becoming a bare map instead of `Maybe`-wrapped) is
exactly the case where they diverge: `ColdSeedMain.hs`'s own DSL-authoring-source copy (`typesmods/`,
a Terms-free mirror of the kernel Types) was refreshed from *current* HEAD source on every run, so it
described the *new* shape, but it still had to **type-check against the *published*, old-shape kernel**
it linked — a genuine oil-and-water violation baked into the seeder's own design (see the principle above:
authoring sources may depend on the published host as a *toolchain*, but never in a way that requires the
published host's *compiled types* to already match HEAD's shape). Every kernel-shape-changing batch broke
this seeder, a recurring class of red CI (#500, #608, #617, and the #703 investigation itself).

**Current approach (#703): seed via the JAVA host instead, as a pure schema-walking JSON→text decoder.**
`heads/java/bin/seed-dist-haskell.sh` drives `hydra.TransformJsonToTarget`
(`heads/java/target-driver/`) with `--target haskell`, once per package. This driver:

- Resolves the **published** Java host (`net.fortytwo.hydra.java:hydra-java` and its published
  target-coder siblings, incl. `hydra-build`) from Maven — no local Java or Haskell build required.
- Reads `dist/json`'s term-AST directly and walks it to produce Haskell source **text**. It
  never compiles or type-checks against any Haskell type at all — Haskell is purely the *output
  language*, a string it writes, not something the Java process links against. A kernel shape change
  changes the *shape of the JSON*, which the Java-side decoder transcribes faithfully regardless — there
  is no compiled-type boundary for the shape to break against.

This closes the #376-era gap for good: **no cold-seed generator in this pipeline compiles against a
published Hydra type whose shape might have moved on.** The published Java host's own compiled *coder
logic* (which imports to emit, which primitive names to reference) can still be stale relative to
not-yet-published kernel/coder changes — see the bootstrap patch below for the one such gap known today.

**Staleness and incompleteness, not just absence (#825, #846).** `bin/sync.sh` checks every package before the head is
built, with `bin/lib/check-haskell-seed.py`, and reseeds only the packages that need it. A package needs reseeding when
`dist/haskell/<pkg>` is missing, when a module listed in its manifest has no generated `.hs` file (for example a deleted
`dist/haskell/hydra-java/.../Coder.hs`, which the head imports and so could never regenerate itself), or when its stamp
`dist/haskell/<pkg>/build/seed-input.sha256` is missing or differs from a hash of `dist/json/<pkg>` (typically after a
rebase past a JSON change). The reseed always goes through the Java host, never through the Haskell host being rebuilt
(the #459 circular-seed guard). The seeder and `heads/haskell`'s assemblers write the stamp, and Phase 1 refreshes the
kernel stamp after it regenerates the kernel, so no redundant reseed follows. No manual `rm -rf dist/haskell/<pkg>` is
needed.
Phase 2 applies the same check to the native coder packages (`hydra-{jvm,java,python,scala}`) and re-assembles any whose
`dist/haskell` copy no longer matches its `dist/json`. A coder that Phase 1.5 just re-exported therefore reaches
`dist/haskell` in the same run, whatever the sync's hosts and targets.

**A buggy installed coder cannot block its own replacement (#846).** The native coder drivers (Phase 1.5 and Phase 5)
compile a coder's native source against `dist/<lang>/` trees that the *installed* coder emitted. If that coder is a
broken intermediate version, those trees can fail to compile, and the corrected coder would never be exported. When a
native coder step fails, `bin/sync.sh` runs `bin/lib/restore-committed-coders.sh`, which restores the committed
`dist/json/hydra-{jvm,java,python,scala}` of each coder package that differs from `HEAD` and drops the Phase 1.5 and
Phase 5 freshness records. The sync then re-runs once. The seed check above reseeds the restored coders through the
Java host, the generator stamps invalidate whatever the buggy coder emitted, and the native drivers re-export each coder
from its current source. A failure with nothing to restore, or on the re-run, is reported as a real failure.

**Seeding `hydra-build` (#459, #672).** `hydra-build` is the one self-referential package: the Java generator's local
build compiles `dist/java/hydra-build`, so it cannot generate that package without already having it.
`run_layer1_transform` (`bin/lib/assemble-common.sh`) therefore routes `hydra-build` through a seed generator named in
`hydra.json`: `generators.bootstrapSeedHostByTarget[<target>]` if present, else `generators.bootstrapSeedHost`.
Hydra's config seeds through `java-published` (`heads/java/bin/transform-json-to-target-published.sh`). That runs the
published Java target-driver at `hostVersion`, which takes `hydra.build.*` from the published `hydra-build` jar, even
when `hostOverrides.java` is `local`, and it never falls back to the local build. The Haskell target keeps the Haskell
generator, since its sync builds the Haskell head anyway. At 0.18.1 the published seed's output is byte-identical to the
former Haskell seed for Java and Python, in both source sets.

**Known limitation ([#768](https://github.com/CategoricalData/hydra/issues/768)): the claim above is
about the *data path* only — the driver itself has its own compiled-type boundary.** The "no
compiled-type boundary" property holds for how `TransformJsonToTarget` turns a JSON term-AST into
Haskell text. It does not hold for the driver's own code: `TransformJsonToTarget.java`,
`Bootstrap.java`, and `GenerationTargets.java` (`heads/java/src/main/java/hydra/`) directly
`import hydra.core.*` Java types (`hydra.core.Codegen`, `hydra.core.packaging.{Definition,Module,
ModuleName,TermDefinition}`, etc.) to drive their own control flow. Before any schema-walking can
happen, the driver itself must compile against *some* Java host jar — published or locally built —
whose compiled package/class shape matches HEAD's. That is a genuine compiled-type boundary, just
one level up from the JSON-decode step this section otherwise describes.

For an additive or field-shape kernel change this boundary never breaks, because the driver's own
imports are stable across such changes. It breaks when a change moves the *package or class shape*
`hydra.core.*` itself — e.g. #729's repo-wide `hydra.*` → `hydra.core.*`/`hydra.<pkg>.*` rename,
which the driver's `import` lines directly depend on. On a rename like that, every already-published
Java host jar predates the new shape, so the fast "published host, no local build" path in the first
bullet above cannot even compile the driver, let alone run it. The two resolutions used during the
#729 incident ([details](https://github.com/CategoricalData/hydra/issues/768)):

- **Publish a post-rename host first**, then cold-seed against it — the clean close, but a
  chicken-and-egg: it needs a release cut before CI's cold-seed path goes green again. This is what
  actually resolved #729 (0.18.0 published, `hostVersion` bumped, `hostOverrides` cleared).
- **Force a local build** (`hostOverrides[java]=local` or equivalent) instead of the published jar —
  works on a *warm* tree (some Java host already built this session), but is itself circular on a
  genuinely cold checkout: the local build needs `dist/java/hydra-kernel`, which is downstream of the
  seed step this driver performs.

Neither resolution is available purely from configuration on a cold tree mid-rename (so CI's cold-seed jobs are expected red until
the post-rename host is published; see [release workflow](release-workflow.md#migration-shims-retire-after-publishing-never-before)); see
[Migration shims](recipes/migration-shims.md) for the shim lifecycle this falls under. This is a
dormant gap — it does not affect additive or field-shape changes, only a future repo-wide rename of
`hydra.core.*`'s own package/class structure — tracked for a real fix (e.g. decoupling the driver
classes from `hydra.core.*` compiled types) rather than fixed here.

**Known gap and its bootstrap patch: coder-emission logic vs. kernel data.** The distinction that matters
is DATA (the JSON term-AST, which any coder version transcribes correctly) vs. LOGIC (the coder's own
compiled emission rules — which imports to always add, which primitive name to print for a given
namespace). A kernel *shape* change is DATA and survives Option 2 (above) untouched. A change to the
**coder's own emission logic** — e.g. #684 adding `hydra.lib.functions.absurd`, which requires the
Haskell coder to *always* emit `import Data.Void` — is a LOGIC change, and the published Java host's
compiled `hydra.haskell.Coder` predates it. Until a host carrying the fix is published, the seed step
alone cannot produce a `dist/haskell/hydra-kernel` that compiles.

`heads/java/bin/patch-void-import.sh` is the sanctioned Step-8 bootstrap patch (see
[Extending hydra-core § Step 8](recipes/extending-hydra-core.md)) for this one known gap: it adds the
missing `import Data.Void` line to the one seeded file that needs it, unblocking a *local* Haskell host
build. It is idempotent (no-ops if the import is already present) and strictly ephemeral: the very next
`GENERATOR_HOST=haskell` regeneration — run by the local host this patch enabled — emits that file fresh
from the *current* (locally-built, non-stale) coder, overwriting the patch with generator-produced content
that already contains the import. A patch that survives a subsequent regeneration unchanged would indicate
the coder still lacks the fix; one that gets cleanly overwritten (as verified during #703's own landing) is
the correct, expected outcome.

`heads/java/bin/patch-parameter-shape.sh` is a second patch of the same kind, for #857's change to
`hydra.core.typing.Parameter` (an optional `name`) and `Parameter`/`Result` (new `annotations` fields).
The published coder emits primitive signatures in the old shape. The patch wraps each bare parameter name
in `Just` and adds `annotations = Nothing` where a record lacks it, across every seeded package.
It goes away once a published host carries the new shape (0.18.2).
So does its companion shim, `hostOverrides["python"] = "local"` in `hydra.json`: the published 0.18.1 `hydra-python`
cannot encode an optional `Parameter.name`, so the Phase 1.5 native coder heal runs on the local Python host.

**Sequencing, seed to fully-native:**

1. `heads/java/bin/seed-dist-haskell.sh` — Java-host, schema-walking seed of all 16 `dist/haskell/<pkg>/`
   trees from tracked `dist/json/`, published Java host only, no local build required.
2. `heads/java/bin/patch-void-import.sh` and `heads/java/bin/patch-parameter-shape.sh` — the known bootstrap
   patches (see above); each is a no-op once unneeded.
3. `heads/haskell/bin/overlay-kernel-runtime.sh` — restores hand-written overlay source (including the
   `Hydra.Core.Test.{TestEnv,DefaultImplGraph}` test bridge files) that step 1's `--prune-stale` removed, since
   those files are copied, not generated. **Must run after step 1**, not before.
4. `stack build` / `stack test` in `heads/haskell` — now succeeds against a fully Java-seeded,
   patch-bridged `dist/haskell/`.
5. From here on, a **locally-built, fully current** Haskell host exists. `GENERATOR_HOST=haskell`
   regeneration (the normal, warm-tree path from step 2/3 of the section above) now runs against that
   local host — which has neither the shape gap nor the coder-logic gap, since it was compiled from
   current source — and its output is the authoritative `dist/haskell`/`dist/json`, superseding anything
   the cold seed or bootstrap patch produced.

## Operational entry points

For workflows, follow the recipes:

- [Generating code with Hydra](recipes/code-generation.md) — full end-to-end pipeline
  walkthrough, including the bootstrap-from-json CLI and Phase 2 batch mode.
- [Repository maintenance](recipes/maintenance.md) — stale-file detection, design
  violations, dist consistency, digest hygiene.
- [Syncing Python](recipes/syncing-python.md) — Python-specific workflow.
- [Exporting modules to JSON](recipes/json-kernel.md) — JSON format and verification.
- [Troubleshooting](troubleshooting.md) — general cross-cutting issues.

For slash-command shortcuts: `/sync`, `/sync-default`, `/sync-haskell`, `/sync-java`,
`/sync-python`, `/sync-scala`, `/sync-clojure`, `/sync-common-lisp`,
`/sync-emacs-lisp`, `/sync-scheme`, `/sync-go`, `/sync-bench`. Each is a thin wrapper
around the corresponding `bin/` script; see [CLAUDE.md §Shorthand commands](../CLAUDE.md#shorthand-commands).

### Haskell is opt-in for ordinary local dev, not a default step

`/bootstrap`, `/sync-default`, and `/test`'s no-argument scope default to a **Java ×
Python matrix**, not the historical `haskell,java,python` triad — `demos/bootstrapping/
bin/bootstrap-all.sh`'s `HOSTS`/`TARGETS` defaults, `bin/sync-default.sh`'s wrapped
`sync.sh` call, and `bin/test.sh`'s no-arg target set are all `java,python`. The
pre-push bootstrap gate (`bin/pre-push-bootstrap-gate.sh`) correspondingly requires
only `{java, python}` coverage as its minimum bar, not the full triad (a run that also
covers Haskell still satisfies it, since `{java,python}` is a subset).

Haskell stays opt-in — pass it explicitly (`--hosts haskell,...` / `--targets
haskell,...`, or `heads/haskell/bin/sync-haskell.sh`) for a change that specifically concerns
Haskell-authoring source (`packages/*/src/main/haskell/`, `heads/haskell/`). CI's own
"Haskell tests" job keeps running on every push regardless of this policy — it's
centralized and doesn't multiply per developer, unlike a local sync/test/bootstrap
invocation, which every worktree pays independently. The goal is to stop the shared
`~/.hydra-stack-slot.lock`-gated Haskell build from serializing the whole fleet on
every ordinary iteration, not to relax CI.

This narrows, rather than contradicts, [hard rule #2 in CLAUDE.md](../CLAUDE.md)
("Haskell must pass first") — that rule still applies in full whenever a change
actually touches Haskell source; it no longer means every sync/test/bootstrap
invocation should include Haskell "just in case." See #773 (`bin/sync.sh`'s own
Haskell-free fast path) for the deeper mechanism that lets a Java/Python-only sync
skip the Haskell kernel build entirely, and #747 for a real ordering
bug this exact area produced when a `hostOverrides["java"]="local"` pin interacted
with the `#703` cold-seed path's own Haskell dependency.

The fast path skips Phase 1 (module sources to `dist/json`), so it is taken only when `dist/json` is current with
the sources under `packages/` (`.hydra` files, Haskell DSL sources, `package.json`).
`bin/lib/check-sources-fresh.py` decides this per package (#672): on a warm tree it compares against a stamp
recorded after Phase 1, and on a cold tree it requires the sources to be unchanged since the merge-base with
`origin/main`.
When the stamp no longer matches, as after a pull or rebase, it still accepts a package whose sources and tracked
`dist/json` are both unchanged since that merge-base, because CI keeps the committed pair consistent.
It also accepts a package whose sources and `dist/json` are as committed at `HEAD`, with the `dist/json` committed
no earlier than the sources, because then the pair arrived together from git.
A sync that finds the tree fresh records the stamp again.
When sources did change, the Java driver (`bin/update-json.sh`) regenerates the changed packages' `dist/json`
instead of GHC, if it can (`bin/lib/java-phase1.sh`, #672).
The driver runs on the local host when the local `dist/java` is current with `dist/json`, so it parses with this
tree's kernel, and on the published host otherwise, whose parser may not read `.hydra` printed since its release.
It can for a package authored in `.hydra` (`"textualSources": "all"`), reading its dependencies from their
`dist/json`; packages switch over as they are converted.
The regeneration itself is one pure function, `hydra.build.updatejson.updatePackage` (#672), so every host can run it:
the driver reads `package.json`, the dependencies' modules and manifests, the `.hydra` sources and the existing `.json`
files, calls it, and writes the files it returns and deletes the ones it lists.
A host without that function (the published 0.18.2 host) falls back to the driver's own Java pipeline.
`HYDRA_UPDATE_JSON_DRIVER=kernel` or `=java` forces one path, for comparing them.
`bin/update-json.sh --host python` calls the same function on the Python host (`heads/python/.../hydra/update_json.py`),
from the local `dist/python/hydra-{kernel,build}`; `--mem-cap 6g` bounds its memory with `ulimit -v`.
`bin/update-json.sh --host haskell` does the same on the Haskell host (`update-json-package`, built from
`dist/haskell`, so it runs under the build slot); `sync-haskell.sh` uses it for its JSON export.
The default package set, the same on every host, is every textually-sourced package except the opt-in `hydra-bench`.
The function also runs the module validations (#574, #575: undeclared dependencies, each package's packaging profile,
and the core checks before and after inference), so every host enforces them.
Because the driver regenerates only the changed package, the sync stays Haskell-free only when the edit left that
package's interface unchanged (its types and its term and primitive signatures, `bin/lib/json-interface.py`), so no
dependent's `dist/json` can go stale.
Otherwise, a source edit sends a non-Haskell sync down the full path, and `sync.sh` prints why.
The same check runs on the full path too, as when Haskell is in scope.
When it leaves `dist/json` current, Phase 1 passes `--json-current` to `sync-haskell.sh`, which then skips GHC's
DSL-to-JSON export, the kernel verification and the manifest writer, and only builds the Haskell target from
`dist/json`.
It no longer also requires a fresh `dist/<lang>/hydra-build` (#797): `hydra-build` seeds through the published Java
target-driver rather than Haskell (see "Seeding `hydra-build`" under [the genuinely cold case](#the-genuinely-cold-case-seeding-disthaskellhydra-kernel-with-no-host-built-anywhere-yet)), so the
fast path regenerates it like any other package.
A sync that includes Go also takes the full path, because Go is generated only by the Haskell host
(`heads/go/bin/assemble-distribution.sh`).
One more case takes the full path: while the Java host is built locally (`hostOverrides["java"]` is
`"local"`), the fast path requires every `dist/java` kernel and coder tree that build compiles to exist and to be
current with its `dist/json` (`bin/lib/check-local-java-host-fresh.sh`, the read-only digest probe).
The local build compiles those trees itself, so it cannot regenerate them from nothing, and a tree generated before a
kernel type change builds a host that emits the old constructors; the Haskell host seeds them instead.
`sync.sh` prints the first missing or stale tree when it declines the fast path for this reason.
Likewise, `bin/test.sh` and `demos/bootstrapping/bin/bootstrap-all.sh` take the build slot only when Haskell is
in scope; other work reaches GHC only through `bin/sync.sh`, which decides for itself.

## Build & sync scripts: live entry points vs. orchestration

Some scripts under `bin/` and `heads/*/bin/` have **no automated callers** yet are
**not dead code** — they are documented manual entry points or thin presets. A periodic
"dead script" audit (see #714) will re-flag these unless their role is recorded, so this
table is the canonical context. Rule of thumb: **"no grep hits" ≠ dead** — check here and
the script's own header before proposing a deletion.

| Script | Callers | Why it's retained |
|--------|---------|-------------------|
| `heads/haskell/bin/update-json-main.sh` | none (manual) | Documented hand-regen of `dist/json` main modules — [json-kernel.md](recipes/json-kernel.md). Distinct from `/sync`, which invokes the *executable*. |
| `heads/haskell/bin/update-json-test.sh` | none (manual) | Test-module companion to the above. |
| `heads/haskell/bin/verify-json-kernel.sh` | none (manual) | The documented "verify JSON round-trips" tool; referenced by 8 docs. |
| `bin/sync-all.sh` | none (manual) | Release-workflow Phase 2: exhaustive package × target regen **with tests** — a *different orchestration layer* than `bin/sync.sh` (the bootstrap matrix). No single `sync.sh` flag reproduces it. |
| `bin/sync-<lang>.sh`, `bin/sync-default.sh` | slash commands | Thin `exec sync.sh --hosts X --targets X "$@"` presets. Argument-presets of the sync driver (per #416), not separately-maintained logic. |

## Remaining gaps

### 1. Definition-level source-dependency Merkle (A-side) — module-level resolved by #701

**Module-level resolved.** Each module name's per-package input-digest entry is now a Merkle
hash over its transitive intra-package (and cross-package-reachable, since a module's real
references aren't bounded by package edges) dependency closure, not its own source content
alone — see [Per-module Merkle hashing](#per-module-merkle-hashing-701) below. A change at the
root propagates to every dependent's recorded hash, regardless of how many hops away.

**What's still coarse, and left to #329**: the closure is at MODULE granularity, not
per-definition. A module with 50 definitions, only one of which actually depends on a changed
upstream definition, still gets its whole module-level hash perturbed — correct (never
under-invalidates), but not maximally precise (may over-invalidate: a downstream module regens
even when the one definition it actually uses from the changed module is unaffected).
[#329 (definition-level change detection)](https://github.com/CategoricalData/hydra/issues/329)
is the natural next refinement — same Merkle principle, one level finer. Not required for
correctness (module-level Merkle already restores the "unchanged source ⟹ unchanged output"
invariant type classes broke; see below), only for build-time precision.

### 2. Consuming published hosts in the build (T-side) — cache half done

The cache half of this is **resolved**: `component_identity` returns the published host
version (`host:<pkg>:<ver>`) for any host pinned in `hydra.json`, with a local-content-hash
fallback for the shim case (see
[The per-target generator stamp](#the-per-target-generator-stamp)). The generator stamp
now correctly keys off published versions, so a build that depends on a published host
cache-hits across syncs until the pin bumps.

What remains is [#370](https://github.com/CategoricalData/hydra/issues/370) proper: making
the build *actually consume* the published artifacts instead of compiling the host from
local source. That means host-dependency coordinates that do not exist yet — Stack
`extra-deps` for the Hackage libraries, Gradle/pip deps for the Maven/PyPI artifacts —
plus a local-override escape hatch for the migration-shim case. Note the cross-host
asymmetry: Maven (Java) and PyPI (Python) artifacts are directly runnable, while the
Hackage packages are library-only (the codegen executables are unpublished), so the
Haskell path needs the published library plus locally-compiled exe wrappers (or a future
published tools package). `bin/bump-host-version.sh` already owns `hydra.json:hostVersion`
and will gain the coordinate rewrites when those sites exist.

### 3. `modulesToGraph` realloc per Phase 1 iteration

The per-package iteration originally called `inferModulesGiven` (kernel) per package,
which rebuilds `modulesToGraph` over its `universeMods` argument every time. Across
~13 packages that meant ~13 graph builds, each over a `[Module]` accumulator that grew
linearly — retaining every prior package's full term bodies, annotations, and
dependencies. Acceptable for small dirty sets but OOM at -M6G on a kernel-wide rename
(#369-style) that dirtied ~250 modules in one shot.

`inferAndWriteByPackageSeeded` now threads a `Map Name TypeScheme` accumulator instead
of `[Module]`. After each package writes its JSON, only the inferred bindings'
`(Name, TypeScheme)` pairs are folded into the accumulator; the inferred Module values
themselves are dropped, so GC reclaims their term bodies. A Generation-side wrapper
`inferModulesGivenSchemes` augments `Graph.graphBoundTypes` and `graphSchemaTypes`
with the seed Map directly, bypassing the per-iteration `[Module]` reload. The
JSON-write `schemaMap` is built ONCE up front from the full input universe (including
the JSON-loaded clean modules in the warm-incremental path) so the encoder has
`hydra.core.packaging.Module` and other cross-package schema types available — without this,
`Maybe String` fields mis-serialize as single-element arrays.

### 4. Java and Python self-host pipelines

Phase 5 (native DSL → JSON for hydra-java and hydra-python) now routes through a
per-package iterative driver that mirrors the Haskell-side
`inferAndWriteByPackage`: `Generation.inferAndWriteByPackage` in
`overlay/java/hydra-build/src/main/java/hydra/build/overlay/java/Generation.java` and `infer_and_write_by_package`
in `heads/python/src/main/python/hydra/generation.py`. Both drivers
(`bin/update-python-json.py` and `UpdateJavaJson`) call this routine after
loading the kernel universe and the package's source modules. Today's runs
collapse to a one-iteration loop (only hydra-java or hydra-python is being
re-inferred); the structure is in place for multi-package native-coder updates
once additional packages are owned by these native pipelines.

## The end-state design

Two pieces, one per side:

**A-side: file-level Merkle over the source DAG.**
Per-module-name cache key = `hash(source content, dep1 cache key, dep2 cache key, ...)`.
A change at the root propagates exactly to dependents. Combines naturally with #329's
definition-level checksums.

**T-side: compositional transform identity.**
Per-target generator stamp = `hash(kernel-id, coder-id, runtime-id)`. Each component
is a published-version pin (`host:<pkg>:<ver>` from `hydra.json`) when the host is
published, a content hash when built from local source. Both forms shipped under #347;
#370 remains for making the build *consume* the published artifact rather than just
keying the cache off its version.

Both pieces are independent and can land separately. The T-side is closer to done.

## See also

- [#347 Merkle trees for cache invalidation](https://github.com/CategoricalData/hydra/issues/347) — this issue.
- [#329 Definition-level change detection](https://github.com/CategoricalData/hydra/issues/329) — finer-grained
  source-side invalidation; orthogonal to #347 but composable.
- [#343 Finalize JSON format](https://github.com/CategoricalData/hydra/issues/343) — `encoderId` was introduced here;
  closed.
- [#344 Native DSL sources for hydra-java and hydra-python](https://github.com/CategoricalData/hydra/issues/344) —
  drives Phase 5.
- [#233 Per-package DSL wrappers](https://github.com/CategoricalData/hydra/issues/233) — cross-referenced from #347
  because of the `dslTypeModules` ↔ `writeDslHaskell` gap.
- [Validation wiki](https://github.com/CategoricalData/hydra/wiki/Validation) — the package/module/term/type validation
  framework enforced during Phase 1.
