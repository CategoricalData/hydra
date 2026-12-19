# Distribution layout

**Status: Draft** · Part of the [build specification](index.md)

This chapter specifies the `dist/` tree a build produces: its layout, `dist/json` as the canonical interchange, the
per-package manifests, and how generated output and overlay files combine into a distribution package.
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Provisions follow the [provisions convention](../index.md#provisions).

## 1. Layout

A build writes under the project's `dist/` directory, one subtree per target:

```
dist/<lang>/<pkg>/src/<set>/<lang>/…        generated modules of package <pkg> in target <lang>, source set <set>
dist/<lang>/<pkg>/src/<set>/<lang>/manifest.json
dist/<lang>/<pkg>/build/<set>/digest.json   build-side freshness record (see freshness.md)
```

`<set>` is `main` or `test`.
The target `json` is an ordinary instance of the layout: `dist/json/<pkg>/src/<set>/json/` holds one
[JSON-encoded](../json-format.md) module per file, named by module (`hydra/core/lib/lists.json`) — the *module tree* —
beside its `manifest.json`.
Where a target's build tooling needs files that are not generated (a build file, a runtime library), they are overlay
files (§4) copied into the same tree.

Which `dist/` subtrees a project keeps under version control is the project's choice and not specified here.
Digests are build-side state and MUST NOT be needed to interpret a distribution: a missing or stale digest is a cache
miss, never an error ([freshness](freshness.md)).

## 2. `dist/json` as canonical interchange

**HYDRA-BUILD-DISTRIBUTION-JSON-CANONICAL** (requirement).
For every package and source set, a build MUST produce the JSON module tree from the project's sources, and every
target generator MUST take that tree, not the sources, as its input.
The tree is the canonical form of the project's modules: two conforming builds of the same sources MUST produce
byte-identical module trees, including each module file ([JSON format](../json-format.md#stability-of-byte-order)), the
manifest, and the set of files.
*Checked by:* the cross-host `dist/json` identity check — each host builds the project's JSON from its sources and the
results are compared byte for byte (see [index.md](index.md#conformance); for Hydra itself, #974).

The module files carry post-inference modules: each term definition has its inferred type scheme, except for the
definitions of constructed modules, which are untyped at this point ([modules](modules.md)).

## 3. Manifests

<a id="manifests"></a>
A package's `manifest.json` lists the modules the package's distribution contains for one target and source set.
Its schema is `hydra.build.format.PackageManifest`, which is its normative source; the fields are

| Field | Meaning |
|-------|---------|
| `manifestFormatVersion` | the schema version of the manifest (currently 1) |
| `moduleFormatVersion` | the version of the JSON encoding of the sibling module files (currently 1) |
| `package` | the package name |
| `mainModules` | every main module of the package |
| `testModules` | every test module of the package |
| `mainDslModules` | the main modules for which DSL wrapper modules are generated |
| `mainEncodingModules` | the main modules for which encoder and decoder modules are generated |

Each list holds module names sorted lexicographically, without duplicates.
The manifest is canonical JSON with the key order, indentation and line endings of the
[JSON format](../json-format.md#stability-of-byte-order).

**HYDRA-BUILD-DISTRIBUTION-MANIFEST** (requirement).
A manifest MUST list exactly the modules the build derived for that package and source set: `mainModules` and
`testModules` from the package's module selection, and `mainDslModules` and `mainEncodingModules` from its generation
profile ([packages](packages.md#3-module-selection)).
A reader MUST fail on a `moduleFormatVersion` it does not support rather than attempt to read the module files.
*Checked by:* `hydra.build.manifests` (`packageManifestJson`);
`bin/check-generation-profiles.py` (descriptor against manifest).

*Drift to resolve:* the "Sidecar and metadata files" section of [json-format.md](../json-format.md) describes an older
manifest (`dslModules`) and a different digest layout.
It is superseded by this chapter and by `hydra.build.format`, and is to be reduced to a pointer here.

## 4. Assembly: generated output plus overlay

A distribution package is its generated modules plus the files copied in from an **overlay** — hand-written, host-native
source that cannot be expressed as Hydra modules (primitive implementations, runtime data structures, build files):

> `dist/<lang>/<pkg>/` = transform(`packages/<pkg>/`) + copy(`overlay/<lang>/<pkg>/`)

**HYDRA-BUILD-DISTRIBUTION-ASSEMBLY-PLAN** (requirement).
The assembly of a package's distribution for a target is determined by an *assembly plan*, computed from the package,
the language and the overlay trees that exist: the ordered list of (source tree, destination tree) copies, with each
overlay source set `overlay/<lang>/<pkg>/<subdir>` copied onto `dist/<lang>/<pkg>/<subdir>` with merge semantics,
and the set of destination paths that are overlay files.
The plan is a pure function of its inputs; a host only performs the copies.
*Checked by:* `hydra.build.assemblyplan` (`deriveAssemblyPlan`, `overlayEntries`, `keepPathsFor`). *Gap:* `hydra.build.assemblyplan` has no test module yet (only `reconcile`, `routing`, `profiles`,
`modules` and `libraries` do); one is needed for this provision to be checked.

**HYDRA-BUILD-DISTRIBUTION-OVERLAY-DISJOINT** (requirement).
An overlay file MUST NOT have the path of a file the generator produces, and the build MUST NOT edit a generated file
after generation — in particular by patching it in place.
If generated output is wrong, the generator is wrong and is fixed there.
Only the assembly step reads the overlay tree; nothing generated or built may refer to it.
*Checked by:* the design-violation checks of the maintenance procedure
([maintenance.md](../../recipes/maintenance.md#checking-for-design-violations)); the pruning provision below
(an overlay path colliding with a generated one would be both kept and regenerated).

## 5. Pruning

Regeneration rewrites the module tree; files from modules that no longer exist, or are no longer generated, would
otherwise remain.
The build therefore removes orphans.

**HYDRA-BUILD-DISTRIBUTION-ORPHAN-PRUNE** (requirement).
After a package is regenerated, a build MUST delete from the package's generated tree every file that is (a) of a kind
the generation step owns, and (b) neither written by this generation nor protected.
Protected paths are the overlay files of the assembly plan and any path a descriptor or the build declares protected.
A build MUST NOT delete a file it does not own.
The decision is the pure function `reconcilePlan(keepSet, protectSet, restrictExts, restrictPrefixes, observed)`,
which returns the observed paths to delete; the host supplies `observed` and performs the deletions.
*Checked by:* `hydra.build.reconcile` (`reconcilePlan`) and its `hydra.build.test.reconcile` cases.

## 6. What this chapter does not cover

- The tracked/untracked policy for `dist/` subtrees, and the cold-start seed of the module tree from committed
  `dist/json`: specific to how Hydra is built; see [build-system.md](../../build-system.md).
- The overlay namespaces and the `build.json` flow that produces Gradle and pyproject files:
  [overlays.md](../../overlays.md) (an implementation guide; the equation above is its normative core).
- Freshness of the output: [freshness](freshness.md).
