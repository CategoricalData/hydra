# Hydra

**Translingual programming: one program, every language.**

Write a program once in Hydra, and use it as ordinary source code in numerous mainstream programming languages.
Every complete Hydra implementation passes the same test suite,
which holds the generated code to the same behavior in each language.

Hydra programs are graphs: types, terms and whole modules are values in one typed graph model.
That is what lets one program be translated into many languages,
and why Hydra's types and data map directly onto RDF, property graphs and other graph models.
Hydra also maps to data exchange formats like Protobuf, Avro, and JSON.
The [Implementations](#implementations) table lists the supported languages and the status of each.

## Where to start

| If you... | Start with |
|---|---|
| need the same logic in more than one programming language | [Getting started](docs/getting-started.md), then the [demos](docs/demos.md) |
| work with RDF, SHACL or property graphs | [Property graphs](https://github.com/CategoricalData/hydra/wiki/Property-graphs), [RDF](https://github.com/CategoricalData/hydra/wiki/RDF), and the [encodings walk-through](docs/encodings-getting-started.md) |
| care about type theory and formal foundations | the [specification](docs/specification/index.md) and [Background](#background) |
| build or port programming languages | [Mutual self-hosting](#mutual-self-hosting), the [bootstrap matrix](docs/bootstrap-matrix.md), and [Creating a new Hydra implementation](docs/recipes/new-implementation.md) |

## Use cases

* **Translingual programming**. Write a program or domain model once, in Hydra's textual syntax
  or in a DSL embedded in the host language you are most comfortable with,
  and the same logic becomes available in every other supported language.
  The Hydra kernel is the most thoroughly exercised example: a working programming language, with its
  tests, generated into every complete implementation from a single source of truth.
* **Graph construction**. Hydra supports TinkerPop-style property graphs
  as well as [RDF](https://en.wikipedia.org/wiki/Resource_Description_Framework)
  and [SHACL](https://en.wikipedia.org/wiki/SHACL),
  and has been used in combination with the ISO/IEC [GQL](https://en.wikipedia.org/wiki/Graph_Query_Language) standard.
  Hydra provides [DSLs](https://en.wikipedia.org/wiki/Domain-specific_language) for defining schemas and mappings,
  as well as tools for validating schemas and data, and moving them into and out of the graph formats.
* **Data integration**. Hydra includes "coders" (encoders+decoders) for many data and schema languages
  which you can easily compose together
  to build data transform pipelines. Some of the currently supported languages and formats include
  [Protobuf](https://en.wikipedia.org/wiki/Protocol_Buffers),
  [Avro](https://avro.apache.org),
  [JSON](https://json.org) and [JSON Schema](https://json-schema.org/),
  [YAML](https://en.wikipedia.org/wiki/YAML),
  [RDF](https://www.w3.org/RDF) formats including N-Triples,
  [GraphQL](https://graphql.org/),
  and simple tabular data (CSV/TSV).
* **Computational graphs**. As an ontology language, Hydra has deep support for [parametric polymorphism](https://en.wikipedia.org/wiki/Parametric_polymorphism),
  as well as embedding of computational elements within a graph
  (sometimes called *computational knowledge graphs*).
  This follows naturally from the programs-are-graphs framing.
  See the KGC 2024 presentation [Graphs, logics, and lambda calculus](https://bit.ly/lg-kgc2024) for examples.

## Quick start

Hydra is published for Java, Scala, Python, Haskell, and TypeScript (see [Releases](#releases)),
so you can try it without building anything.
From Python 3.12 or newer:

```bash
pip install hydra-kernel
```

```python
from hydra.core.overlay.python.dsl import literal_types, literals
from hydra.core.validate.model import check_literal

print(check_literal(literal_types.string(), literals.string("hello")))  # None_: no error
print(check_literal(literal_types.string(), literals.int32(42)))        # Given(...): a typed type-mismatch error
```

The same kernel function exists, with the same behavior, on every host:
`checkLiteral` in Java, Haskell, and TypeScript, and `check_literal` in Python.
[Getting started](docs/getting-started.md) has dependency coordinates for each language
and a complete example that builds a property-graph schema and validates a graph against it.
To build Hydra itself from source, start with [Contributing](CONTRIBUTING.md).

## How translingual programming works

Hydra is a single programming language kernel that runs natively in multiple host languages.
It translates any valid Hydra program, including its own kernel, into any supported language,
which distinguishes it from conventional polyglot tooling.
(A *host* language is one in which Hydra runs natively;
a *target* language is one into which Hydra generates code. Every host is also a target.)

You write Hydra modules in Hydra's own textual syntax (`.hydra` files)
or in a DSL embedded in a host language.
Java, Python, Scala, and Haskell are *authoring* hosts with such a DSL today;
the other implementations host code generation but do not yet author Hydra sources in their own language.

The [hydra-kernel test suite](https://github.com/CategoricalData/hydra/wiki/Testing) is what makes
translingual programming real rather than aspirational:
it is generated into each language along with the kernel, and every complete implementation must pass it.
This matters in heterogeneous environments where the same logic must behave identically
in more than one programming language.
Examples are Gremlin language variants in Apache TinkerPop,
where the same queries must produce identical results against the same data in different runtime environments,
database clients which expose the same API and validation logic in different languages,
and heterogeneous distributed systems.

### Writing Hydra with coding agents

Much of today's Hydra code is written by coding agents.
An agent writes the Hydra, and the generated code lands in the languages a project already uses,
held to the same behavior by the shared test suite.
The community projects under [Projects using Hydra](#projects-using-hydra) were built this way.
Hydra's own development is largely agent-driven too.
[CLAUDE.md](CLAUDE.md) orients an agent to the codebase,
the [specification](docs/specification/index.md) defines the language it writes,
and [CONTRIBUTING.md](CONTRIBUTING.md#working-with-an-ai-agent) covers contributing with an agent.

### Mutual self-hosting

Hydra is *mutually self-hosting*: its kernel is written in Hydra, and starting from one implementation,
the kernel can be regenerated into another host language, and that regenerated
implementation can in turn regenerate the first, without dependency on the original source language.
The complete Hydra implementations today are Java, Python, Scala, TypeScript,
Haskell (Hydra's original bootstrapping language), and four dialects of Lisp
(Clojure, Common Lisp, Scheme, and Emacs Lisp); all of them pass the hydra-kernel test suite.
The Java, Python, and Haskell implementations regenerate one another in every direction,
and the Java and Python implementations each generate every complete implementation
with the full test suite passing;
the [bootstrap matrix](docs/bootstrap-matrix.md) records the verified status of every host/target pair.
As far as we know, no other language has demonstrated this.
Additional ports are in active development; see the [Implementations](#implementations) table below
for the full set.

## Specification

Hydra has an independent, implementation-agnostic specification: the normative,
implementer-facing reference for the language — the data model, textual syntax, type
system, validation, the standard primitive library, and the interchange formats. It
states what a conforming implementation MUST do, and is the reference against which all
of the heads below are measured (no single implementation is "the reference"). It is
distinct from the explanatory [wiki](https://github.com/CategoricalData/hydra/wiki) and
the implementation-facing [`docs/`](docs/) tree.

The specification is a work in progress (currently **Draft**):

- [Specification index](docs/specification/index.md) — scope, conformance, versioning,
  and table of contents
- [Textual syntax](docs/specification/syntax.md) — the syntax of terms, types, and their
  dependencies

## Background

Hydra's design follows the LambdaGraph approach,
which extends the Curry-Howard correspondence to labeled [hypergraphs](https://en.wikipedia.org/wiki/Hypergraph):
[typed lambda terms](https://en.wikipedia.org/wiki/Typed_lambda_calculus) and graphs are two views of one structure.
The current specification is the normative definition of the language;
the [LambdaGraph presentation](https://bit.ly/lg-kgc2024) (KGC 2024) and
[The LambdaGraph isomorphism](https://github.com/CategoricalData/hydra/wiki/Concepts#the-lambdagraph-isomorphism)
on the wiki give the background.

## Releases

Hydra publishes to Hackage (Haskell), Maven Central (Java and Scala), PyPI and conda-forge
(Python), and npm (TypeScript). All Hydra packages share a single version number.

The **[Releases wiki page](https://github.com/CategoricalData/hydra/wiki/Releases)** is the
authoritative, always-current list of published packages and their registry locations for the
latest release. See the [CHANGELOG](CHANGELOG.md) for release history and the
[release policy](https://github.com/CategoricalData/hydra/wiki/Release-policy) for how releases
are versioned and published.

## Status

Hydra is preparing for its 1.0 release, with the intention of becoming an
[Apache Incubator](https://incubator.apache.org) project and integrating more directly with
[Apache TinkerPop](https://tinkerpop.apache.org) and other projects in the Apache ecosystem.
The last few releases have focused on production-hardening and forward compatibility.

### Implementations

A Hydra **head** is the mapping of the Hydra kernel into a host language, together
with the primitive functions and bootstrapping infrastructure required to make Hydra
a complete programming language on that host. Each head is an independent point of
entry to Hydra: you can pick the head you're most comfortable with and ignore the others.

This table is the authoritative list of supported languages; other pages link here instead of repeating it.
For how each language is classified (generation and authoring capability, self-hosting,
conformance, and published artifacts), see
[Language support](https://github.com/CategoricalData/hydra/wiki/Language-support) on the wiki.

| Head | Status | Description |
|---|---|---|
| [Java](packages/hydra-java/README.md) | Complete | Complete implementation and a build host: self-hosts and its native coder generates Hydra into the JVM. Published to Maven Central. |
| [Scala](packages/hydra-scala/README.md) | Complete | Complete implementation and a build host: self-hosts on the JVM and its native coder participates in the build. Published to Maven Central. |
| [Python](packages/hydra-python/README.md) | Complete | Complete implementation: self-hosts and passes the hydra-kernel test suite. Published to PyPI and conda-forge. |
| [TypeScript](packages/hydra-typescript/README.md) | Complete | Complete implementation: self-hosts and passes the hydra-kernel test suite. Published to npm. |
| [Haskell](packages/hydra-haskell/README.md) | Complete | Complete implementation and a build host: the kernel is authored as textual `.hydra` sources (with Haskell DSL twins kept in lock-step) and Hydra code-generates itself from them, so Haskell both self-hosts and drives the build. Published to Hackage. |
| [Clojure](packages/hydra-lisp/hydra-clojure/README.md) | Complete | Complete implementation: self-hosts on the JVM and passes the hydra-kernel test suite. Shares the Lisp-family coder. |
| [Common Lisp](packages/hydra-lisp/hydra-common-lisp/README.md) | Complete | Complete implementation: self-hosts and passes the hydra-kernel test suite. Shares the Lisp-family coder. |
| [Scheme](packages/hydra-lisp/hydra-scheme/README.md) | Complete | Complete implementation: self-hosts and passes the hydra-kernel test suite. Shares the Lisp-family coder. |
| [Emacs Lisp](packages/hydra-lisp/hydra-emacs-lisp/README.md) | Complete | Passes the hydra-kernel test suite as a target; still maturing as a self-hosting host. Shares the Lisp-family coder. |
| [Go](packages/hydra-go/README.md) | In progress | A "head bud": kernel code generation works, but the hand-written Go runtime is still stubbed out and Go does not yet host the test suite. |
| [Rust](packages/hydra-rust/README.md) | In progress | Generation target only; the coder lives in the `hydra-rust` package. |
| [C++](packages/hydra-ext/src/main/haskell/Hydra/Sources/Cpp) | In progress | Generation target; the coder lives in `hydra-ext` and has not yet been split into its own head package. |
| [Rocq](packages/hydra-rocq/README.md) | In progress | Generation-only target: Hydra emits Rocq, but there is no Rocq-side runtime. |
| [WebAssembly](packages/hydra-wasm/README.md) | In progress | Generation-only target: an experimental WebAssembly coder, with an early runtime harness under `heads/wasm/`. |

### Packages

A Hydra **package** is a unit of source code organized around a coherent area
of functionality, written in Hydra's textual syntax (`.hydra` files) or in a host-language DSL;
all of Hydra's own packages use the textual syntax.
Most packages are language-independent (generated into every supported host);
a few are domain models that build on the kernel.

| Package | Purpose |
|---|---|
| [hydra-kernel](packages/hydra-kernel/README.md) | Core types, terms, type inference, validation, primitives, and the coder framework. Every other package depends on this. |
| [hydra-ext](packages/hydra-ext/README.md) | Extension coders: Avro, Protobuf, GraphQL, Pegasus/PDL, JSON Schema, YAML, SQL, C++, Csharp, plus domain models. |
| [hydra-build](packages/hydra-build/README.md) | Hydra's own build system as translingual modules: routing, manifests, assembly plans, lib-pass partitioning. |
| [hydra-jvm](packages/hydra-jvm/README.md) | JVM utilities shared by the Java and Scala coders. |
| [hydra-rust](packages/hydra-rust/README.md) | Rust coder (generation target only). |
| [hydra-pg](packages/hydra-pg/README.md) | Property-graph model and coders (GraphSON, Cypher, GQL, TinkerPop, Graphviz, RDF mappings); the PG validator; a Neo4j model with client-side validation and a property-graph mapping. |
| [hydra-rdf](packages/hydra-rdf/README.md) | RDF 1.1, SHACL, OWL 2, ShEx, and XML Schema syntax models; N-Triples serialization. |
| [hydra-lsp](packages/hydra-lsp/README.md) | The Hydra language server, written in Hydra. In progress; not yet published. |
| [hydra-bench](packages/hydra-bench/README.md) | Synthetic inference benchmark workloads. Opt-in: not part of default sync. |
| [hydra-java](packages/hydra-java/README.md), [hydra-python](packages/hydra-python/README.md), [hydra-scala](packages/hydra-scala/README.md), [hydra-typescript](packages/hydra-typescript/README.md), [hydra-haskell](packages/hydra-haskell/README.md), [hydra-lisp](packages/hydra-lisp/README.md), [hydra-go](packages/hydra-go/README.md), [hydra-rocq](packages/hydra-rocq/README.md), [hydra-wasm](packages/hydra-wasm/README.md) | Per-language coder packages (DSL sources for translating Hydra modules to each target). See the [Implementations](#implementations) table for head status. |

#### Host-native overlays

Host-specific integrations that connect a Hydra package to an external system — and other hand-written,
language-specific source — live under `overlay/<lang>/<pkg>/` and are copied onto the generated
distribution package. (These were formerly a separate `bindings/` tree; folded into overlays in #511.)
See [docs/overlays.md](docs/overlays.md) for how the overlay system works.

| Integration | Where | Purpose |
|---|---|---|
| Eclipse rdf4j | `overlay/java/hydra-rdf` ([README](packages/hydra-rdf/README.md)) | RDF serialization via rdf4j Rio for `hydra-rdf`. |
| Cypher / GQL parsers | `overlay/java/hydra-pg` ([README](packages/hydra-pg/README.md)) | ANTLR-based openCypher/GQL parsers, converting to `hydra.pg.query.*`. |
| TinkerPop / Gremlin | `overlay/{java,python}/hydra-pg` ([README](packages/hydra-pg/README.md)) | Hydra ↔ Gremlin bytecode + pg ↔ TinkerGraph bridge. |
| PG DSL builders | `overlay/java/hydra-pg` ([README](packages/hydra-pg/README.md)) | Java fluent builders (`Graphs`, `Queries`, `Merging`) for `hydra-pg`. |

## Getting help

Questions, ideas, or something not working?
Join the [Hydra Discord server](https://bit.ly/lg-discord)
or [open a GitHub issue](https://github.com/CategoricalData/hydra/issues).

## Resources

### Getting started and using Hydra

- **[Getting started](docs/getting-started.md)** — using Hydra as a library from your own project.
- **[DSL guide](docs/dsl-guide.md)** — writing Hydra programs and domain models using the embedded DSLs.
  See also the [Java](docs/dsl-guide-java.md), [Python](docs/dsl-guide-python.md), and
  [Scala](docs/dsl-guide-scala.md) variants.
- **[Demos](docs/demos.md)** — runnable demos illustrating Hydra's capabilities, with input data and expected output.
- **[Troubleshooting](docs/troubleshooting.md)** — common failure modes and how to diagnose them.

### Concepts and design

- **[Concepts](https://github.com/CategoricalData/hydra/wiki/Concepts)** — core type system, terms, modules, and design principles.
- **[Property graphs](https://github.com/CategoricalData/hydra/wiki/Property-graphs)** — Hydra's property graph model and its relationship to TinkerPop-style property graphs.
- **[RDF support](https://github.com/CategoricalData/hydra/wiki/RDF)** — modeling, validation, and emission for RDF, SHACL, and related semantic-web formats.
- **[JSON format](docs/specification/json-format.md)** — the language-neutral interchange format for kernel modules.
- **[Language support](https://github.com/CategoricalData/hydra/wiki/Language-support)** — how each supported language is classified.

### For contributors

- **[Contributing](CONTRIBUTING.md)** — starting point for contributors: setup, expectations,
  testing, and PR guidance.
- **[Contributor setup](docs/contributor-setup.md)** — toolchain prerequisites, tiered by scope (kernel only / triad / full matrix).
- **[Implementation guide](docs/implementation.md)** — architectural deep dive into kernel modules, DSLs, primitives, and coders.
- **[Code organization](https://github.com/CategoricalData/hydra/wiki/Code-Organization)** — the `packages/`, `heads/`, `overlay/`, and `dist/` layout.
- **[Coding style](https://github.com/CategoricalData/hydra/wiki/Coding-style)** — guiding principles, ordering conventions, common mistakes.
- **[Developer recipes](docs/recipes/index.md)** — step-by-step guides for adding primitives, extending core types, refactoring, and similar tasks.
- **[Build system](docs/build-system.md)** — pipeline phases, caching layers, and what triggers regeneration.
- **Editor support (not yet published)** — [`editors/vscode`](editors/vscode/README.md) provides syntax highlighting for `.hydra` files.

### Projects using Hydra

A few projects built with Hydra (a sample, not a complete or maintained list).

From the community:

- **[Grace Commons](https://github.com/scottromack/grace-commons)** — Intent-Driven Design: business concepts
  written in structured English and model-checked, with Hydra generating the derived code.
- **[SOV](https://tangled.org/nalenz.org/sov)** — sovereign infrastructure from one typed specification
  (a server, its websites, DNS, git, backups and recovery), written as `.hydra` modules and compiled with Hydra.

From the Hydra project:

- **[hydra-lean-kernel](https://github.com/CategoricalData/hydra-lean-kernel)** — a Lean 4 kernel checker,
  written once in Hydra and run in many languages.
- **[hydra-agents](https://github.com/CategoricalData/hydra-agents)** — an agentic development framework for
  projects built with Hydra.

### Talks, demos, and community

- **[Hydra Discord](https://bit.ly/lg-discord)** — the Hydra community server.
- **[Introductory blog post](https://gdotv.com/blog/introducing-hydra/)** by G.V (Amber Lennox).
- **[Knowledge Graph Technology Showcase: Hydra](https://www.linkedin.com/posts/ashleighnfaith_not-sponsored-the-next-in-the-knowledge-share-7538586605679284224-s25y/)**
  (Winter 2026, episode 5) — an independent video review by Ashleigh N. Faith.
- Earlier presentations: [Transpilers Gone Wild](https://www.slideshare.net/joshsh/transpilers-gone-wild-introducing-hydra), and a [longer technical deck](https://docs.google.com/presentation/d/1PF0K3KtopV0tMVa0sGBW2hDA7nw-cSwQm6h1AED1VSA).
- The original 2021 [design document](https://bit.ly/hydra-design-doc).
- **LinkedIn demo series** (oldest to newest):
  - **[Hydra property graph demo](https://www.linkedin.com/posts/joshuashinavier_in-case-you-were-wondering-what-i-have-been-activity-7358601538463830017-U5YE)** ([Part 2](https://www.linkedin.com/posts/joshuashinavier_here-is-part-2-of-the-hydra-property-graph-activity-7358601988755910657-HnCh)).
  - **[Translingual programming demo](https://www.linkedin.com/posts/joshuashinavier_hydra-goes-translingual-the-hydra-graph-activity-7418695357901111296-injH)** from Data Day Texas.
  - **[Bootstrapping demo](https://www.linkedin.com/posts/joshuashinavier_graph-programming-in-any-language-hydra-activity-7436798538312851456-kvN0)** — mutual self-hosting across three languages.
  - **[Graph validation in any language](https://www.linkedin.com/posts/joshuashinavier_graph-validation-in-any-language-bringing-activity-7446966175328116736-H3iV)** — applying Hydra's validation logic identically across host languages.

## License

Hydra is open-source software licensed under the [Apache License 2.0](LICENSE).

