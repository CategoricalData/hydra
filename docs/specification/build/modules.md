# Authored, constructed and derived modules

**Status: Draft** · Part of the [build specification](index.md)

A package's modules come in three kinds, by how their content is produced.
The kind determines whether type inference runs on the module and what its hash covers ([freshness](freshness.md)).
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Provisions follow the [provisions convention](../index.md#provisions).

| Kind | Content comes from | Inference runs | Listed in the descriptor |
|------|--------------------|----------------|--------------------------|
| authored | a `.hydra` file or a host-language DSL module (§1) | yes | yes (selected by `modules`) |
| constructed | a program that builds the module (§2) | yes | yes, by name |
| derived | a program applied to a source type module (§3) | **no** | no (selected by `generation`) |

## 1. Authored modules

An **authored** module is written by the project's author, in one of two source forms: a textual `.hydra` file, or a
module in a supported host-language DSL ([packages](packages.md#4-source-format)).
Constructed modules (§2) are a third way to obtain a module, built by a program.
Whatever the source form, an authored module's definitions start untyped and are typed by inference (§4).
This specification recognizes DSL-authored modules as a source form and does not define the DSLs themselves.

## 2. Constructed modules

A **constructed module** is one whose definitions are produced by running a program, rather than written out.
The program is a Hydra term definition, the module's **builder**, and the constructed module is listed in the package
descriptor by the *name* of its builder, so the build runs the builder to obtain the module rather than look for a source.
The descriptor lists them in `constructedModules: optional (list Name)` of `hydra.build.format.PackageDescriptor`, and
`hydra.build.modules.evaluateConstructedModules` evaluates them, by eager reduction with the kernel reducer on the untyped
parsed modules, so evaluation runs before inference.
(`hydra-bench` is the first package to use it.)

**HYDRA-BUILD-MODULES-CONSTRUCTED-LISTED** (requirement).
A constructed module MUST be listed by name in its package's descriptor (`constructedModules`) by its builder's name; the name of a module it produces MUST be unique among
the package's modules and MUST route to the package like any declared module
([packages](packages.md#3-module-selection)).
A constructed module is a `.hydra` term definition named in the descriptor, of type `Module` or `list Module`; its
parameters live in the program itself, not in the descriptor.
A builder either reduces to a module (or list of modules) or the build fails with an error; it MUST NOT yield a default.
Evaluating it MUST NOT depend on anything but the modules it is given.
The module's own name is authoritative; there is no separate declared name.
*Checked by:* `hydra.build.format.PackageDescriptor.constructedModules` and `hydra.build.modules.evaluateConstructedModules`.
*Gap:* no test in `hydra.build.test` covers constructed modules.

**HYDRA-BUILD-MODULES-CONSTRUCTED-DETERMINISTIC** (requirement).
Evaluating a builder twice on equal inputs MUST give equal modules, on every host: the constructed module is part of the
canonical `dist/json` ([distribution](distribution.md#2-distjson-as-canonical-interchange)).
*Checked by:* the cross-host `dist/json` identity check.

The definitions of a constructed module come out of the builder untyped, as an authored module's do (§4).

## 3. Derived modules

A **derived module** is the special case of a constructed module built from a *source type module*, by a fixed
synthesizer.
Derived modules are not listed in `constructedModules`: they stay synthesizer-driven through the package's `generation`
profile, and `evaluateConstructedModules` covers only builder-listed modules (#958; unifying the two is not planned).
There are three categories, produced per package for the modules its generation profile selects
([packages](packages.md#5-generation-profiles)):

| Category | Namespace | Contents |
|----------|-----------|----------|
| `dsl` | `hydra.<root>.dsl.<m>` | DSL wrappers: builders and accessors for the types of `<m>` |
| `encode` | `hydra.<root>.encode.<m>` | term encoders for the types of `<m>` |
| `decode` | `hydra.<root>.decode.<m>` | term decoders for the types of `<m>` |

The category segment is inserted after the two-segment package root: the derived modules of `hydra.core.model` are
`hydra.core.dsl.model`, `hydra.core.encode.model` and `hydra.core.decode.model`.

**HYDRA-BUILD-MODULES-DERIVED-NAMING** (requirement).
The names of the derived modules of a source module are the function of its name given above, and a derived module
belongs to the package of its source module.
*Checked by:* `hydra.build.routing` (`derivedNames`, `buildRoutingMap`) and its `hydra.build.test.routing` cases.

**HYDRA-BUILD-MODULES-DERIVED-DETERMINISTIC** (requirement).
A derived module is a function of its source type module alone (and the synthesizer): the same source gives the same
derived module, on every host.
*Checked by:* the cross-host `dist/json` identity check.

## 4. When inference runs

**HYDRA-BUILD-MODULES-INFERENCE-STAGE** (requirement).
Inference MUST run on every authored module and every constructed module, exactly once, before the module is written to
`dist/json`; the definitions of the written module carry their inferred type schemes.
(A constructed module's definitions come out of its builder untyped, as an authored module's do.)
*Checked by:* the kernel inference tests ([type system](../type-system.md)); the JSON module tree
([distribution](distribution.md#2-distjson-as-canonical-interchange)), which must contain no untyped definition of these kinds.

**HYDRA-BUILD-MODULES-DERIVED-NOT-INFERRED** (requirement).
Inference MUST NOT run on a derived module, of any category.
A derived module is constructed with its final types built in, and inference can only lose that information: it
generalizes a nullary DSL builder from `TypedTerm Atom` to `∀t. TypedTerm t` (#466); it replaces a nominal alias by its
expansion; it renames polymorphic variables and rejects the saturated self-application of a polymorphic recursive
encoder or decoder group (#476, #758).
A build MUST write derived modules as the synthesizer produced them.
*Checked by:* the generated modules themselves (a derived module with `forall t0` where its source type is monomorphic
shows a violation); *gap:* nothing enforces the provision — the write functions of the Haskell host infer unconditionally
and rely on never being passed a derived module.

When a project's modules are inferred together (`inferModulesGiven`), derived modules MUST NOT be among the modules passed
in as the universe to infer or the modules to infer; they are added to the graph afterwards, with their types.

## 5. What this chapter does not cover

How a derived module's content is synthesized (the synthesizers are Hydra definitions, `hydra.core.dsls`,
`hydra.core.encoding` and `hydra.core.decoding`, specified with the [encodings](../encodings.md)) and the invalidation
of derived and constructed modules ([freshness](freshness.md)).
