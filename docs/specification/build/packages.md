# The package model

**Status: Draft** · Part of the [build specification](index.md)

This chapter specifies the descriptors a Hydra-based project declares: the project (repository) descriptor, the package
descriptors, module selection, dependencies, and generation profiles.
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Provisions follow the [provisions convention](../index.md#provisions).

## 1. Normative sources

The on-disk descriptors are the canonical JSON encodings of types in the module `hydra.build.format`
(`packages/hydra-build/src/main/hydra/hydra/build/format.hydra`).
**That module is the normative source for every field name, field type and default stated here**;
this chapter adds only the constraints that types cannot express.
Where this chapter and the module disagree, the module governs and the chapter is in error.

| File | Type | Role |
|------|------|------|
| `hydra.json` (project root) | `RepositoryDescriptor` | project-wide: versions, host consumption, publication metadata, the list of packages |
| `packages/<pkg>/package.json` | `PackageDescriptor` | one package: name, source language, dependencies, module selection, generation profile |

**HYDRA-BUILD-PACKAGES-FORMAT-TYPES** (requirement).
A descriptor MUST be the canonical JSON encoding ([JSON format](../json-format.md)) of a value of its type in
`hydra.build.format`.
A reader MUST reject a descriptor that does not decode, and MUST NOT supply values for absent required fields.
Optional fields are interpreted as their type's description states (for example, an absent `targetLanguages` means the
default target set; an absent `generation` means no derived modules).
*Checked by:* `hydra.build.format` (type-checked); `bin/check-generation-profiles.py` (descriptor against generated manifest).

`hydra.json` also carries driver configuration (`generators`, `languages`) that is not part of `RepositoryDescriptor`.
Those fields are specific to how Hydra itself is built, are not specified here, and a conforming reader MUST ignore
members of a descriptor it does not know.

## 2. Packages and dependencies

A **package** is a named, versioned unit of Hydra modules with its own descriptor.
`RepositoryDescriptor.packages` lists the project's packages; each has a directory `packages/<name>/` holding its
`package.json`, whose `name` MUST equal the directory name.

**HYDRA-BUILD-PACKAGES-DEPENDENCIES** (requirement).
`PackageDescriptor.dependencies` MUST name only packages that exist (in the project, or among the packages the project
consumes), and the dependency relation MUST be acyclic.
Every project package other than `hydra-kernel` MUST depend, directly or transitively, on `hydra-kernel`.
Dependency order determines build order: a package is built only after every package it depends on.
*Checked by:* `hydra.build.publishsets` (dependency closure and leaves-first order; to be generalized, §5);
the package validation rules of [validation](../validation.md#4-core-representation-rules-hydracorevalidatemodel).

`sourceLanguage` names the host language in which the package's sources are authored;
`targetLanguages` the languages for which distributions are generated (see [distribution](distribution.md));
`publishable` and `registries` concern publication and are not otherwise interpreted by the build.

## 3. Module selection

A package's source modules are given by `PackageDescriptor.modules`, a `ModuleSource`:

- **`scan`**: every `.hydra` file under the package's `src/main/hydra/` tree is a module, named by its path
  (`hydra/core/lib/lists.hydra` is `hydra.core.lib.lists`).
  Modules matched by the `test` filter are test modules; the rest are main modules.
- **`list`**: explicit `main` and `test` lists of module names, for packages authored in a host-language DSL.
  Derived modules (encoders, decoders, DSL wrappers) MUST NOT be listed.

A filter pattern is an exact module name or `prefix.*`.

**HYDRA-BUILD-PACKAGES-MODULE-OWNERSHIP** (requirement).
Every module belongs to exactly one package, and the owner of a module namespace is determined by what the packages
*declare* (the scanned or listed modules, plus the derived modules those determine), never by a prefix of the
module's name.
A module with no declared owner is an error, reported by name; it MUST NOT be assigned to a default package.
The derived modules of a source module belong to the package of that source module.
*Checked by:* `hydra.build.routing` (`buildRoutingMap`, `namespaceToPackageIn`, which fails on an unrouted module);
the `hydra.build.test.routing` cases.

Prefix patterns do appear in descriptors, but they *select among declared modules*; they do not assign ownership:
filter and family patterns (`include`, `exclude`) pick modules the package already declares, and
`textualSourcesExclude` picks modules whose source format is the host-language DSL (§4).
A pattern that selects a module the package does not declare is not an assignment; for `include` patterns it is an error
(§5).

## 4. Source format

A module is *authored* in one of two source forms:

- **textual**: a `.hydra` file ([syntax](../syntax.md));
- **DSL-authored**: a module written in a supported host-language DSL (Haskell, Java, Python, Scala, or any other host that
  provides one), whose host program builds the `Module` value. `PackageDescriptor.sourceLanguage` names the DSL's language.

Both are valid and specified: a developer may prefer to work in one language's ecosystem and still have the code be
translingual.
This specification recognizes DSL-authored modules as a source form; it does not define the DSLs themselves (their APIs
are documented in the DSL guides, [dsl-guide.md](../../dsl-guide.md)).
Constructed modules are a third way to obtain a module, built by a program ([modules](modules.md)).

`textualSources` (`all`, `main`, or `only <list>`) selects the modules authored as `.hydra` files; the others of the package
are DSL-authored in `sourceLanguage`.
`textualSourcesExclude` lists module-name *prefixes* that stay DSL-authored even when `textualSources` selects them.
When `textualSources` is absent, no module is textual.

**HYDRA-BUILD-PACKAGES-SOURCE-FORMAT** (requirement).
Each authored module of a package has exactly one authoritative source, textual or DSL, determined by the rules above.
A build MUST NOT read a module from a source other than its authoritative one.
*Checked by:* no general check exists yet (gap: a check that a package's descriptor selects each of its modules to exactly
one existing source, and that the build read only that one).

*Provisional (#711):* the load step that turns a package's textual sources into modules, `hydra.build.load.loadPackage`,
states the textual half of these rules as a Hydra definition ([generation](generation.md#4-provisional-the-host-neutral-update-step)).
A module that exists in both forms (a *DSL twin* of a `.hydra` module, and the byte-identity check
`bin/verify-hydra-sources.sh` between them) is part of Hydra's migration of its own sources to `.hydra`, specific to
building Hydra, and is described in [build-system.md](../../build-system.md#textual-hydra-sources), not here.

## 5. Generation profiles

`PackageDescriptor.generation` is a `GenerationProfile`: for each family of derived modules
(`dsl`, `encode`, `decode`) a `FamilySelection` of the package's main modules for which that family is generated.
The selected set is `(base ∪ include) − exclude`, sorted and distinct, where `base` is `none`, `types` (main modules
with at least one type definition) or `all`.
An absent family selects no module, so every family is opt-in.

**HYDRA-BUILD-PACKAGES-PROFILE-SELECTION** (requirement).
A family's selected set MUST be computed exactly as above.
An `include` pattern that matches no main module of the package MUST be an error.
*Checked by:* `hydra.build.profiles` (the evaluator), `hydra.build.test.profiles`; `bin/check-generation-profiles.py`.

**HYDRA-BUILD-PACKAGES-PROFILE-ENCODE-DECODE** (requirement).
In the current manifest format, encoders and decoders are recorded in the single list `mainEncodingModules`
([distribution](distribution.md#manifests)), so a profile's `encode` and `decode` families MUST select the same modules.
*Checked by:* `bin/check-generation-profiles.py`.

## 6. Package validation profiles

`PackageDescriptor.validation` opts a package into validation rules at a stated severity; its structure is
`PackageValidationConfiguration`, and the rules and their defaults are those of [validation](../validation.md).

**HYDRA-BUILD-PACKAGES-VALIDATION-PROFILE** (requirement).
A build MUST apply the validation rules its descriptor configures at the configured severity, MUST treat an `error`
finding as a build failure, and MUST apply the validation engine's defaults to a rule the descriptor leaves absent.
*Checked by:* `hydra.build.packaging` (strict and doc-relaxed profiles).

## 7. What this chapter does not cover

- Consuming a published Hydra host (`hostVersion`, `hostOverrides`): [generation](generation.md#consuming-a-published-host).
- Release and publication machinery (publish sets, version consistency, registries, the release procedure): specific to
  releasing Hydra for now, and in [release-workflow.md](../../release-workflow.md).
  *Open:* publishing a project's packages for other projects to consume may become a general part of this chapter
  (#956, package locating); `hydra.build.publishsets` is cited in §2 for its dependency-order logic only.
