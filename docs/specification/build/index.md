# The build specification

**Status: Draft** · Part of the [Hydra specification](../index.md)

This part specifies how a **Hydra-based project** is built: how its packages and modules are declared, how they are
turned into the canonical `dist/json` interchange and into target-language distributions, and how a build decides what
is stale.
It is for the project that has its own modules depending on `hydra-kernel` — and Hydra itself is one such project.
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Provisions follow the [provisions convention](../index.md#provisions) and are named under `hydra.build`.
The load, update and constructed-module steps ([#711](https://github.com/CategoricalData/hydra/issues/711),
[#672](https://github.com/CategoricalData/hydra/issues/672), [#958](https://github.com/CategoricalData/hydra/issues/958))
have landed as Hydra definitions; provisions whose hosts have not yet adopted them are marked *provisional*.

## Scope

The test for inclusion: **would a downstream project, with its own modules depending on `hydra-kernel`, run into it?**
If so, it is specified here.
Anything specific to building Hydra itself stays in the implementation documentation
([build-system.md](../../build-system.md) and the [recipes](../../recipes/index.md)):
the kernel bootstrap and the cold seed from committed `dist/json`, the cross-host bootstrap matrix, the phases of
`sync.sh`, CI, and the migration machinery (DSL twins, migration shims, `hostOverrides` as used while a change is not yet
published).
Hydra then conforms to this part like any project, plus its own documented bootstrap steps.

Publishing a project's packages for other projects to consume is not specified here.
It may become general later ([#956](https://github.com/CategoricalData/hydra/issues/956), package locating).

| Page | Subject |
|------|---------|
| [packages](packages.md) | the project and package descriptors, module selection, dependencies, generation profiles |
| [modules](modules.md) | authored, constructed and derived modules; when inference runs |
| [distribution](distribution.md) | the `dist/` layout, `dist/json` as canonical interchange, manifests, assembly, pruning |
| [freshness](freshness.md) | per-module hashes, digests, when output must be regenerated |
| [generation](generation.md) | the steps from sources to distribution, the coder contract, consuming a published host |

## Conformance

<a id="conformance"></a>
**HYDRA-BUILD-CONFORMANCE** (requirement).
A **conforming build host**, given a project's sources, MUST produce the `dist/json` this part specifies *byte for
byte*, and MUST generate each target it supports from that `dist/json` ([generation](generation.md)).
A build is conformant when its results equal those of every other conforming build host.
*Checked by:* the cross-host `dist/json` identity check: each host builds the project, and the module trees (and
manifests) are compared for equality, and then each target's generated files likewise.
Hydra's own instance of the check is its bootstrap matrix ([docs/bootstrap-matrix.md](../../bootstrap-matrix.md)),
the largest instance of the test; the project-general check is the one this provision names.

This is a conformance class separate from the language's ([§3 of the specification](../index.md#3-conformance)):
a Hydra implementation conforms by passing the hydra-kernel test suite; a build host conforms by passing this check.
An implementation MAY be one and not the other.

## Host neutrality

<a id="host-neutrality"></a>
**HYDRA-BUILD-HOST-NEUTRALITY** (requirement).
The transformation steps of a project's build MUST NOT require a particular host:
loading the sources, inference, deriving and constructing modules, writing `dist/json`, generating each target, and
deciding what is stale are Hydra definitions, and any conforming self-hosting host that runs them produces identical output.
Consequently a developer MAY build a project with any self-hosting host, and doing so with one host is as straightforward
as with any other.
This provision concerns the transformation steps only. It says nothing about the orchestration around them (walking the
file system, caching scripts, CI), which is the subject of platform neutrality, below.
*Checked by:* the cross-host `dist/json` identity check (above) over hosts in at least two host languages.
Hydra's instance of this check, and the claim that Hydra itself meets the provision, is tracked in
[#974](https://github.com/CategoricalData/hydra/issues/974).

*Partly met:* loading, update and constructed-module evaluation for `.hydra`-sourced packages are Hydra definitions
(`hydra.build.load`, `hydra.build.updatejson`, `hydra.build.modules`), but change detection and the generator identity are
still host-specific code, and DSL-authored packages are still loaded by their host (see the gaps noted on each page), so a
project built with Hydra today does not yet meet this provision in full.
This part states the target the pages above are written to.

A step that is allowed to be specific to one host is a *first step* only: a bootstrap that produces the first build host
(for example, seeding a host from committed `dist/json`) MAY use any host, but MUST NOT be needed again once a build host
exists.

## Platform neutrality

<a id="platform-neutrality"></a>
**HYDRA-BUILD-PLATFORM-NEUTRALITY** (requirement, *provisional*).
A project's build MUST NOT require a particular operating system or a platform-specific toolchain.
Windows, macOS and Linux are the target platforms.
The provision does **not** require all build logic to be Hydra definitions: orchestration MAY be written in any
cross-platform tool (Python, for instance), whereas Bash is the clear example of code that requires a particular platform
or toolchain.
*Checked by:* a build of a project on each target platform producing the output of the
[conformance check](#conformance) (not yet run; no such check exists today).

Hydra's own build does not meet this provision yet: it has 85 Bash scripts under `bin/`.
[#416](https://github.com/CategoricalData/hydra/issues/416) (promoting all of the build logic into Hydra) is one path that
satisfies both this provision and host neutrality, and it goes further than either requires.
Platform neutrality can also be met by other means, such as replacing the Bash scripts with cross-platform tooling.
The provision is provisional, rather than a recommendation, because the specification calls a recommendation something Hydra
observes strictly in its own codebase, and Hydra does not yet observe this one.

## Provision index

| Provision | Page |
|-----------|------|
| HYDRA-BUILD-CONFORMANCE, HYDRA-BUILD-HOST-NEUTRALITY, HYDRA-BUILD-PLATFORM-NEUTRALITY | this page |
| HYDRA-BUILD-PACKAGES-\* | [packages](packages.md) |
| HYDRA-BUILD-MODULES-\* | [modules](modules.md) |
| HYDRA-BUILD-DISTRIBUTION-\* | [distribution](distribution.md) |
| HYDRA-BUILD-FRESHNESS-\* | [freshness](freshness.md) |
| HYDRA-BUILD-GENERATION-\* | [generation](generation.md) |
