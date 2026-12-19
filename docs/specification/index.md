# The Hydra specification

**Status: Draft** · Version: tracks the repository release (see §5)

**Formal chapters.** The specification is also the formal treatment of Hydra's calculus.
Of its formal chapters, the [data model](data-model.md) (Part A: grammars and well-formedness)
and the [type system](type-system.md) are the first drafts intended to become normative;
the [reduction semantics](reduction.md) is a draft of the reference evaluation relation;
and the [encodings](encodings.md) chapter is an outline.
Until a chapter is marked Canonical (§3), treat it as a draft: the rules are transcribed from the kernel
and may be corrected against it.

This is the specification of Hydra: a functional programming language based on the
LambdaGraph data model, in which programs are graphs and graphs are programs.
It is the normative, implementer-facing reference for the language —
the data model, the textual syntax, the type system, validation, the standard primitive
library, and the interchange formats.
It is distinct from Hydra's explanatory documentation:
the [wiki](https://github.com/CategoricalData/hydra/wiki) explains concepts and design
rationale, the `docs/` tree documents the implementation and its build system,
and this specification states what a conforming implementation MUST do.

The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.

## 1. Scope

This specification defines:

- the core data model (`hydra.core.model`): the complete grammar of Hydra terms and types, and the
  well-formedness judgments over them;
- the textual syntax for terms, types, and their dependencies;
- the constraint classes and the canonical equality and ordering of values;
- the type system: inference, elaboration, checking, and unification;
- the reduction semantics: the reference evaluation relation for terms;
- the encodings of terms and types into graph models (property graphs, RDF and SHACL);
- validation: the well-formedness constraints on terms, types, modules, and packages;
- the standard primitive library (`hydra.core.lib.*`);
- the JSON interchange format;
- the build of a Hydra-based project: its packages and modules, `dist/json`, freshness, and code generation
  (the [build specification](build/index.md), with its own conformance class).

It does not define: the host-language authoring DSLs, the specifics of how Hydra itself is built
(bootstrapping, the cross-host matrix, CI, migration shims), or the internal architecture of any implementation.
This specification is also the formal treatment of the underlying calculus, LambdaGraph;
the type-inference rules are in the [type system](type-system.md) chapter.
For the conceptual account see the wiki's [Concepts](https://github.com/CategoricalData/hydra/wiki/Concepts) page;
for how Hydra relates to ontology languages, see
[Knowledge representation in Hydra](https://github.com/CategoricalData/hydra/wiki/Knowledge-representation-in-Hydra) *(informative)*.

## 2. Conventions

- **Notation**: terms and types appear in the Hydra textual syntax ([syntax.md](syntax.md)).
  Inference rules use the judgment forms defined in the [type-system chapter](type-system.md#1-judgment-forms):
`Γ ⊢ e ⇝ e′ : τ` (inference with elaboration) and `Γ ⊢ᶠ e : τ` (checking).
Grammars and well-formedness judgments are in [data-model.md](data-model.md#part-a--the-formal-data-model),
and the evaluation relation in [reduction.md](reduction.md).
- **Names**: fully qualified, dotted (`hydra.core.model.Term`).
- **Generated and hand-written pages**: catalog pages (per-module reference
  documentation, including the primitive catalog) are generated from the package's
  post-inference module content; chapters like this one are hand-written and
  cross-link into them. Generated pages carry a generated-file notice.

### Verb categories

A type `T` with a canonical textual form has `print<T> : T → string` (total — printing does
not fail) and `parse<T> : string → <result>` in the `hydra.core.print.*` / `hydra.core.parse.*`
namespaces. The pair satisfies the round-trip law `parse (print x) = x`, verified by tests.
`<result>` is `optional T` for scalar literals (a value either is or is not a well-formed
literal; there is nothing more to report on failure); structured textual syntax (the eventual
`printable` type class, and the general parser of #497) uses `either ParseError T` to report
where and why parsing failed. Helper parsers that do not follow this shape (parser
combinators, doc-string parsers, and other bespoke `hydra.core.parse.*` modules) are documented as
such in their own module description and are exempt from the convention.

### Provisions

A **provision** is a named normative statement: a single, falsifiable condition a conforming
implementation is measured against. Provisions come in two **kinds**:

- a **requirement** — no deviation is permitted if conformance is to be claimed (the MUST class);
- a **recommendation** — Hydra observes it strictly in its own kernel and codebase, but a downstream
  project may opt out (the SHOULD class).

(The word *rule* is not used for these; it is reserved for *inference rules* and *validation rules*,
which are distinct, narrower concepts.)

Every provision has a **name**, which is an ordinary Hydra name (`hydra.core.model.Name`): the name of the
definition it concerns, extended by one further segment for the provision. So a provision `emptyLists`
concerning `hydra.core.lib.lists.concat` has the name `hydra.core.lib.lists.concat.emptyLists`. This mirrors how
a definition's name extends its enclosing module's name — the containment hierarchy is
module ⊃ definition ⊃ provision, each named by extending its container. A provision authored directly
in a specification chapter, rather than concerning a definition, is named under the chapter's namespace
by the same convention.

Provision names are written in prose in **UPPER-DASHED** form: `hydra.core.lib.lists.concat.emptyLists` is
written **HYDRA-CORE-LIB-LISTS-CONCAT-EMPTY-LISTS**, shown in bold at the head of the provision. This is a
rendering of the canonical Hydra name, not a separate identifier — the name-part dots become dashes and
each part is upper-cased (a compound part like `emptyLists` renders `EMPTY-LISTS`). The leading segment
(`HYDRA`) is the issuing authority, taken from the module name; a definition in an external module
`ourapp.lib.geo` yields provisions such as **OURAPP-LIB-GEO-DISTANCE-GREAT-CIRCLE** with no
coordination, so extensions to Hydra and Hydra-based applications define provisions in their own
namespace.

A definition does not store its own qualified name; the provision name is composed from the enclosing
definition's name in context, exactly as a definition's name is composed from its module's. Moving or
renaming a definition therefore changes the names of its provisions — a breaking change for citations
and for tests, and an intended one.

Tests reference the provisions they confirm; a provision is authoritative independent of any test.
Facts that are mechanically derivable from a definition (its signature, arity, or the members of a
union) are stated in the specification without a provision name — naming them would add nothing.

## 3. Conformance

**A conforming Hydra implementation passes the hydra-kernel test suite**
(`hydra.core.test.testSuite`) — the translingual test suite that accompanies Hydra's kernel.
Other packages carry their own test suites; hydra-kernel is the definitive package for a
Hydra implementation, and its suite is the conformance criterion.
The suite exercises primitive semantics, formatting and serialization (including the
canonical textual rendering), type-inference results, expected inference failures, and
effectful cases.

- Two conformance modes correspond to the suite's two derivations:
  **kernel (interpreter) conformance** — the implementation evaluates translated kernel
  terms directly — and **generation (compiler) conformance** — the implementation
  compiles Hydra modules to native code which then passes the same tests.
- The parity guarantee is normative: the same tests, the same primitive semantics, and
  the same reduction behavior apply to every implementation.
- An implementation MAY be target-only (no self-hosting); self-hosting is not a
  conformance requirement.
- **Status vocabulary** (used by chapters and by per-primitive badges):
  - **Draft** — MAY change without notice; implement at your own risk.
  - **Canonical** — MUST be implemented as specified; changes only by specification
    revision (renames are add-new + deprecate-old, never in-place).
  - **Deprecated** — MUST remain available until the stated removal version;
    new code SHOULD NOT depend on it.

### Normative sources

The specification's pages are generated from, or checked against, a fixed set of sources, so that the text and the
sources cannot drift. The sources are normative; the generated pages say which source they come from.

- **Kernel type modules**: the type definitions of the `hydra.core.*` modules ([types](types/)).
- **Primitive signatures**: the `hydra.core.lib.*` primitive definitions ([primitives](primitives/index.md)).
- **Kernel test cases**: the `.hydra` test modules under `packages/hydra-kernel/src/main/hydra/hydra/core/test/`,
  rendered as one page per test module ([tests](tests/index.md)). Every case is normative.
- **Public term definitions**: the public definitions of public modules *(forthcoming: #889 defines public and internal
  definitions, and #890 generates their pages)*.

The pages under `tests/` are generated by `bin/regenerate-spec.sh --tests`.
CI fails if they are out of date with the test modules.

## 4. Design principles

Cross-cutting decisions that shape multiple chapters are collected here;
each is normative where its instances appear in the chapters, and the design rationale
behind each is recorded on the wiki
([Design](https://github.com/CategoricalData/hydra/wiki/Design)).

- **Inherit JSON syntax.** Where a Hydra surface form has a JSON counterpart
  (numbers, strings, binary payloads), Hydra inherits the JSON syntax rather than
  defining its own variant, and the corresponding kernel primitives are the JSON
  serializers.
  Instances: strings (RFC 8259; one escape production for the wire format, textual
  string literals, and quoted names), decimals (RFC 8259 number grammar in;
  representation-faithful ECMAScript/JCS layout out; the JSON coder calls
  `printDecimal`/`parseDecimal` directly), float digit strings and non-finite
  sentinels, base64 binary.

Further principles (candidates to be collected here as their chapters land include
round-trippable printing, totalized partiality, and functorial-last parameter order).

## 5. Versioning and citation

- There is exactly ONE copy of the specification, at `docs/specification/` on the
  main branch. The specification is versioned by Git tags — release tag `<X.Y.Z>`
  fixes the specification as of that release — and versioned copies are never
  stored in the source tree.
- Cite a page at a version as
  `https://github.com/CategoricalData/hydra/blob/<X.Y.Z>/docs/specification/<page>.md`.
- Every specification page carries a status header:
  hand-written chapters begin `**Status: <Draft|Canonical|Deprecated>** · …`;
  generated pages derive their header from the module's own documentation and carry
  the generated-file notice.
- <!-- PROPOSAL, discussion deferred (2026-07-19): --> at 1.0, additionally publish a
  RENDERED snapshot (built from the tag, outside the source tree — e.g. GitHub Pages)
  with a Zenodo DOI as the citation form for papers. Mechanics to be discussed;
  nothing in the tree depends on this.

## 6. Chapters

Part I — The language:

- [The core data model](data-model.md) — Part A: the formal grammars of terms and types and their
  well-formedness judgments; Part B: terms, types, names, graphs, and the construct families, the
  conformance surface for the core representation *(early draft)*. The exhaustive per-`hydra.core.model`-type
  catalog is the generated module page (#723).
- [Textual syntax](syntax.md) — the notation for terms, types, and their dependencies
- [Constraint classes](classes.md) — the five classes and their semantics
- [Regular expressions](regex.md) — the regex syntax and its design record
- [Ordering and equality](ordering-and-equality.md) — the canonical total order and
  structural equality of values

Part II — The type system:

- [The type system](type-system.md) — typing rules, inference with elaboration to System F, class constraints,
  unification, and the checking judgment *(Draft)*
- [Reduction semantics](reduction.md) — the reference evaluation relation *(Draft)*
- [Validation](validation.md) — conformance, the representation-generic framework, and the rule catalog
- [Compatibility](compatibility.md) — the compatibility policy *(Draft; applies from 1.0)*

Part III — The library:

- [Primitives](primitives/index.md) — the complete primitive catalog, by module
- Supporting kernel types, as needed by the primitive specifications:
  [files](types/files.md), [system](types/system.md), [time](types/time.md), [util](types/util.md)
- The kernel module reference *(generated pages; drafting)*
- [Kernel test cases](tests/index.md) — every kernel test case, one generated page per test module
- The lexicon ([hydra-lexicon.txt](../hydra-lexicon.txt)) — the compact kernel signature listing

Part IV — Interchange:

- [Serialization](serialization.md) — serializability of types; the encode/decode contract
- [JSON format](json-format.md) — the wire format
- [Term graphs](term-graph.md) — the subterm-graph structure consumed by graph-model encodings
- [Encodings](encodings.md) — the conformance law common to the graph encodings, and an index of them *(outline)*
- [Property-graph encodings](pg/index.md) — the chapter overview: [subterm graph](pg/subterm-graph.md) (terms),
  [subtype graph](pg/subtype-graph.md) (types), and [annotated records](pg/annotated-records.md)

Part V — The build:

- [The build specification](build/index.md) — scope and conformance of building a Hydra-based project, and host neutrality *(Draft; parts provisional)*
- [Packages](build/packages.md) · [Modules](build/modules.md) · [Distribution layout](build/distribution.md) ·
  [Freshness](build/freshness.md) · [Code generation](build/generation.md)

Planned (deferred beyond the current release): effects · graphs and modules ·
a normative RDF/SHACL encoding · appendices (conformance-suite format).
