# Freshness

**Status: Draft** · Part of the [build specification](index.md)

This chapter specifies how a build decides that generated output is still valid and need not be regenerated:
the per-module hashes, the digest files, and when a module or a package MUST be regenerated.
Sections marked *provisional* depend on work not yet in the hosts (#958).
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Provisions follow the [provisions convention](../index.md#provisions).

## 1. Principle

**HYDRA-BUILD-FRESHNESS-SOUNDNESS** (requirement).
A build MAY skip regenerating an output only if the result would be byte-identical to the existing output.
A freshness check that cannot establish this MUST report the output stale.
A missing, unreadable or malformed digest MUST be treated as stale (a cache miss), never as an error and never as fresh;
a digest is never needed to interpret a distribution.
Hashes are SHA-256 of file *content*, in lowercase hexadecimal (`hydra.build.format.Sha256Hash`); modification times are
not consulted.
*Checked by:* the cross-host identity check run against a warm cache and a cold one (the results MUST be identical);
`hydra.build.format` for the hash representation.

Soundness is the requirement; precision is not. A build MAY regenerate more than necessary.

## 2. Per-module hashes

Each module of a package has a hash, recorded in the package's **input digest** under `moduleHashes`, keyed by module name.

**HYDRA-BUILD-FRESHNESS-REFERENCE-CLOSURE** (requirement).
The dependency edges used for freshness are the union of the module's *declared* dependencies and the modules its
definitions *actually reference*, found by walking its terms for every name they mention (including primitive and nominal
type references) and resolving each name to its owning module.
A module's declared dependency list MUST NOT be trusted as complete.
*Why:* a primitive's class constraints can change a dependent term's inferred type through inference alone, with the
dependent's source unchanged, and a dependency can be introduced without ever being declared (#508, #701).
*Checked by:* the reference-edge computation `moduleReferenceEdges` (using the kernel's `termDependencyNames`) and its tests
in the Haskell host's suite (#701).
*Gap:* the host-neutral definition `hydra.build.merkle.moduleReferenceEdges` (#958) has landed, but the hosts' digest code
still uses the Haskell implementation, and no test in `hydra.build.test` covers the definition; the provision is checked by
the Haskell implementation only until a host adopts it.

**HYDRA-BUILD-FRESHNESS-MERKLE** (requirement).
A module's hash is `hash(X) = H(own(X), hash(d₁), …, hash(dₙ))`, where `own(X)` is the SHA-256 of the module's
authoritative source ([packages](packages.md#4-source-format)), `d₁…dₙ` are the modules `X` references (the closure of the
previous provision), and the `dᵢ` are taken in a fixed order (sorted by name).
Strongly connected components of the reference graph are processed in topological order, and the members of a
component share one value, so a mutually recursive group does not loop.
The own-hash function is a parameter of the computation (`Module -> either Error Hash`), so a caller may hash a module's
interface only; the digest recorded in `InputDigest.moduleHashes` uses the authoritative source.
*Checked by:* `computeMerkleHashes` and its tests (#701).
*Gap:* as above, the host-neutral definition is `hydra.build.merkle` (`merkleHashes`, `merkleHashesWith`, which seeds the
hashes of modules outside the package), not yet adopted by the hosts.

A change to a module therefore changes the hash of every module that transitively references it, and nothing else.

## 3. Package-level hashes and the input digest

The input digest of a package and source set is `hydra.build.format.InputDigest`
(`dist/json/<pkg>/build/<set>/digest.json`):

| Field | Meaning |
|-------|---------|
| `digestFormatVersion` | schema version of the digest file |
| `moduleFormatVersion` | version of the JSON encoding of the sibling module files |
| `moduleHashes` | module name → module hash (§2) |
| `selfHash` | a deterministic hash over all of the package's module hashes |
| `dependencyHashes` | for each declared dependency package, its `selfHash` as recorded at write time |

**HYDRA-BUILD-FRESHNESS-PACKAGE-TRANSITIVE** (requirement).
A package's recorded `dependencyHashes` MUST be compared with its dependencies' current `selfHash`; a difference makes the
package stale even when none of its own modules changed.
*Checked by:* `hydra.build.format.InputDigest` (the fields); the per-package freshness comparison (`bin/digest.sh fresh`,
`digest-check`).

## 4. The output digest

For each target, the output digest `hydra.build.format.OutputDigest`
(`dist/<lang>/<pkg>/build/<set>/digest.json`) records the generation step's inputs and outputs:
the input package's `selfHash` and `dependencyHashes`; `inputs` and `outputs`, each mapping a path to a `DigestEntry`
(a `kind` and a content hash); and the identity of the generator.

**HYDRA-BUILD-FRESHNESS-OUTPUT-FRESH** (requirement).
A generation step is fresh exactly when *all* of the following match the current state: every recorded input hash, every
recorded output hash (so a deleted or hand-edited output is stale), the generator identity, and the recorded package and
dependency hashes.
Anything else — including a changed input, a missing output, or a different generator identity — MUST be treated as stale.
*Checked by:* `hydra.build.format.OutputDigest` (normative statement of the condition, in its description);
`bin/digest.sh fresh` and `digest-check` (the comparison).

## 5. Generator identity

The identity of the generator is recorded as `OutputDigest.generation.generatorId` (duplicated as `generator`), a
`hydra.build.format.Generation` record whose other fields (`mode`, `host`, `hydraVersion`, `revision`, `timestamp`) are
informational.

**HYDRA-BUILD-FRESHNESS-GENERATOR-IDENTITY** (requirement).
Only `generatorId` gates freshness, and it MUST be independent of the host that produced the output: every conforming host
produces byte-identical output ([distribution](distribution.md#2-distjson-as-canonical-interchange)), so regenerating with
a different host MUST NOT by itself make output stale.
An informational field MUST NOT gate freshness.
A change to the transform — the target's coder, the generation logic, or anything else that can alter generated bytes
without altering a tracked input — MUST change `generatorId`.
*Checked by:* `hydra.build.format.Generation` (the gating/informational split);
the cross-host identity check (host independence).

How a project computes `generatorId` is not specified, except that the last requirement above is the property it must
have. *Provisional (#958, #672):* Hydra currently computes it in shell (`compute_generator_stamp`, `bin/lib/assemble-common.sh`),
from a composition of identities for the kernel, the coder, the runtime and the driver; that composition is specific to
building Hydra and is described in [build-system.md](../../build-system.md#the-per-target-generator-stamp).
When the computation is a Hydra definition, it is cited here.

## 6. Constructed modules and the shared digest

The definitions exist (#958); the hosts have not yet adopted them for the digests they write, so the provisions below are
provisional in that sense only.

**HYDRA-BUILD-FRESHNESS-CONSTRUCTED-INPUTS** (requirement, provisional).
The hash of a [constructed module](modules.md) is its input hash: the Merkle closure (declared dependencies plus actual
references) of the builder's module and of the evaluator's modules, plus each dependency package's `selfHash`.
It is recorded in `InputDigest.moduleHashes` under the constructed module's name, with no change to the digest schema; a
change to the evaluator makes every module it constructs stale.
*Checked by:* `hydra.build.merkle.constructedModuleInputHash`, which fails if a root has no hash.

**HYDRA-BUILD-FRESHNESS-SHARED-DIGEST** (requirement, provisional).
The module hashes are computed by a single definition shared by all hosts, `hydra.build.merkle` (a `.hydra`-only module of
hydra-build), so that every host computes the same hash for the same sources and a digest written by one host is valid
for another.
*Checked by:* none yet: no host calls `hydra.build.merkle` for its digests (the Haskell host uses its own), and the cross-host
check does not compare digests.

## 7. What this chapter does not cover

Hydra's own cache hierarchy (the phase caches, step caches, test caches, the universe digest and the layered skip logic),
the published-host version pin as a component of the stamp, and the operational commands to inspect or clear caches are
specific to building Hydra; see [build-system.md](../../build-system.md#the-cache-model).
Digests are gitignored in Hydra ([#379](https://github.com/CategoricalData/hydra/issues/379)); whether a project tracks them
is its own choice, since a digest is never required for correctness (§1).
