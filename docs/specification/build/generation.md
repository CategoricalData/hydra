# Code generation

**Status: Draft** · Part of the [build specification](index.md)

This chapter specifies the code-generation contract: what a target coder receives and produces, the steps from sources to
distribution that a host drives, and how a project consumes a published Hydra host.
The load and update steps are now Hydra definitions (#711, #672, #958); the limits of what has landed are stated where they apply.
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Provisions follow the [provisions convention](../index.md#provisions).

## 1. The steps from sources to distribution

For each package, in dependency order ([packages](packages.md#2-packages-and-dependencies)), a build performs:

1. **Load**: turn the package's sources into modules ([packages](packages.md#3-module-selection)).
2. **Infer and derive**: infer types for the modules that need it, and build the constructed and derived modules
   ([modules](modules.md)).
3. **Write JSON**: encode the modules into the module tree with their manifest
   ([distribution](distribution.md#2-distjson-as-canonical-interchange)).
4. **Generate**: for each target, run the target's coder over the module tree, producing the target's source files.
5. **Assemble**: copy overlay files onto the generated output and prune orphans
   ([distribution](distribution.md#4-assembly-generated-output-plus-overlay)).

Steps 1–3 (and the decision of which steps to skip, [freshness](freshness.md)) are host-independent
(**HYDRA-BUILD-HOST-NEUTRALITY**, [index](index.md#host-neutrality)); step 4 runs the coder, itself a Hydra module compiled
to the host; a host driver supplies file input and output around them (the orchestration around the steps is the subject of
[platform neutrality](index.md#platform-neutrality), not of host neutrality).

The pure core of steps 1–3 is Hydra definitions in `hydra.build`: `hydra.build.load.loadPackage` for step 1, and
`hydra.build.updatejson.updatePackage` for steps 1–3 of a `.hydra`-sourced package (§4), each taking the contents of the
files it needs and returning the contents to write, so that a host does only file input and output.
What has landed covers `.hydra`-sourced packages only; a package with DSL-authored modules still has a host-specific
step 1 ([packages](packages.md#4-source-format)).

## 2. The coder contract

A **target coder** is the translation, for one target language, from modules to source text.

**HYDRA-BUILD-GENERATION-CODER-CONTRACT** (requirement).
Given the language's description, a graph that includes the universe of modules in scope, and the modules to generate, the
generation function (`hydra.core.codegen.generateSourceFiles`) MUST return either an error or a list of
`(file path, file content)` pairs; it MUST NOT return partial output together with a failure.
It MUST fail, rather than emit, if two modules produce different content for the same output path.
Emission transformations that depend on the target (such as eta expansion, case-statement hoisting, and hoisting of
polymorphic let-bindings) are determined by the language features the language description declares unsupported, not by
the host.
*Checked by:* `hydra.core.codegen.generateSourceFiles`; the per-target generation tests, which run the kernel suite as a
generation target ([conformance](../index.md#3-conformance)).

**HYDRA-BUILD-GENERATION-DETERMINISTIC** (requirement).
Generation MUST be a function of the modules and the generator: the same module tree and the same `generatorId`
([freshness](freshness.md#5-generator-identity)) MUST give byte-identical files, on every host, on every run.
Output MUST NOT depend on the host language, the platform, the time, the order of directory listing, or the
build's location in the file system.
*Checked by:* the cross-host `dist/json` identity check for step 3, and the same check applied to each target's
files for step 4 (for Hydra, the bootstrap matrix, [docs/bootstrap-matrix.md](../../bootstrap-matrix.md)).

**HYDRA-BUILD-GENERATION-NO-POST-PATCH** (requirement).
Nothing may modify generated output between generation and the end of assembly except the overlay copy and the pruning
specified in [distribution](distribution.md#4-assembly-generated-output-plus-overlay).
*Checked by:* the same provision as `hydra.build.distribution.overlayDisjoint`.

## 3. Consuming a published host

<a id="consuming-a-published-host"></a>
A project builds with a **host**: a Hydra implementation in some host language that provides the steps of §1.
A project SHOULD consume a *published* host version rather than build a host from the project's own tree,
so that the transform that produces a project's output is a fixed, citable artifact.

The repository descriptor has two fields for this (`hydra.build.format.RepositoryDescriptor`):

- `hostVersion`: the published host version consumed by default;
- `hostOverrides`: per host language, a `HostOverride`: `local` (build the host from source) or `version <v>` (pin a
  different published version).

**HYDRA-BUILD-GENERATION-PUBLISHED-HOST** (recommendation).
A build SHOULD run the host version `hostVersion` names, or the override for the host language in use, and SHOULD
record whether the output was produced by a published host or a local one (`Generation.mode`).
A project MAY use `local` hosts, and the output of a local host is then stamped as such.
Because the generator identity is host-independent ([freshness](freshness.md#5-generator-identity)), switching
between a published and a local host that produce identical output does not make the output stale.
*Checked by:* `hydra.json` against `hydra.build.format.RepositoryDescriptor`;
`Generation.mode` in the output digest.

Which published artifacts exist, how a published host is fetched and cached, and the shims that let a build proceed while a
backward-incompatible change is not yet published are implementation matters, and for Hydra itself are described in
[build-system.md](../../build-system.md#consuming-published-hosts) and
[migration-shims.md](../../recipes/migration-shims.md).

## 4. The host-neutral update step

**HYDRA-BUILD-GENERATION-UPDATE-PURE** (requirement).
`hydra.build.updatejson.updatePackage` is a pure Hydra definition that regenerates a `.hydra`-sourced package's `dist/json`:

```
updatePackage bootstrap descriptorText depModules depManifestTexts sources existing
  bootstrap        -- the bootstrap graph and primitive signatures the host supplies
  descriptorText   -- the contents of the package's package.json
  depModules       -- the dependency packages' modules, as read from their dist/json
  depManifestTexts -- the contents of the dependency packages' manifest.json files
  sources          -- the package's sources: (path under src/main/hydra, text)
  existing         -- the output paths that exist now, relative to dist/json/<pkg>
  result           -- either an error, or (writes, deletes):
                      writes  = (path, text) pairs, the manifest and data files included
                      deletes = the existing paths that are not written
```

It performs no input or output: the host lists and reads the files, calls it, writes each file (a host MAY skip a file whose
contents are unchanged), and deletes.
It parses the sources with `loadPackage`'s rules, evaluates the descriptor's constructed modules
(`hydra.build.modules.evaluateConstructedModules`) after the sources are parsed, synthesizes encoders, decoders and DSL
wrappers per the generation profile, infers the terms of the authored modules, encodes everything, and builds the manifest.
Two hosts given the same inputs MUST return byte-equal results.
It MUST fail, not guess, on a descriptor it does not support: it requires `"textualSources": "all"`, and a `generation`
object naming only the `dsl`, `encode` and `decode` families, and `encode` and `decode` selecting the same modules
([packages](packages.md#5-generation-profiles)).
*Checked by:* `hydra.build.updatejson.updatePackage` itself and the hosts that call it (the Java host, `UpdateJson.java`);
byte-equality with the committed `dist/json` is the cross-host check.
*Not covered by `updatePackage`:* the input digest.
The function neither reads nor produces a digest, and does not skip unchanged modules; digests are written by the host
([freshness](freshness.md)).
It does not yet cover DSL-authored packages.

**HYDRA-BUILD-GENERATION-LOAD** (requirement).
`hydra.build.load.loadPackage universeModules sources` parses every `(path, text)` source of a package in one call, against
the given universe modules, which the caller MUST already have filtered to what the sources may depend on.
Paths are relative to the package's `src/main/hydra`.
It MUST fail, with the offending path as the prefix of the message, on a source that does not parse, on a module name that
occurs more than once among the sources, on a module whose name clashes with a universe module, and on a module whose
declared name is not the name its path gives (separators become dots, the extension is dropped).
*Checked by:* the kernel's `parseModules` test group (`hydra.core.test.syntax`) for the duplicate and clash cases;
`hydra.build.load.expectedModuleName` and the path check by the definition itself (*gap:* no test case names the path
check).

`hydra.build.load.printModule universeModules module` prints a module as `.hydra` text against the same universe, and MUST
fail unless the text parses back to the same module and reprints identically, in compact and full-field form, so a printed
file is always a fixpoint.

## 5. What this chapter does not cover

- Which languages are targets, and each coder's output conventions: those are the coder's own specification
  ([conformance](../index.md#3-conformance) for the kernel; per-language README files).
- The sync driver's phases, the cross-host matrix, and CI: specific to building Hydra,
  in [build-system.md](../../build-system.md).
- The current entry points for a downstream project that does not yet have the host-neutral update step:
  [downstream-codegen.md](../../recipes/downstream-codegen.md).
