<!-- NOTE: hand-authored spec chapter (not a generated module page). Outline draft under #886: it fixes the
     structure and the common conformance law of the graph encodings, and links the pages that exist.
     The RDF/SHACL section is a placeholder for a normative encoding, tracked as a follow-up. -->

# Encodings

**Status: Draft** (outline) · Part of the [Hydra specification](index.md)

An **encoding** maps Hydra terms and types into another data model: a property graph, an RDF graph, a SHACL
shapes graph. This chapter states what all the encodings have in common and indexes the encodings that exist.
It is the fourth of the formal chapters, after the [data model](data-model.md), the
[type system](type-system.md) and the [reduction semantics](reduction.md).

The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Named provisions use the `HYDRA-ENC-…` namespace ([index.md](index.md#provisions)).

## 1. Two graphs of a program

A Hydra graph can be viewed in two ways, one for each side of the typing relation `a : t`:

| View | Built from | Built by | Nodes | Specified in |
|---|---|---|---|---|
| **Term graph** | a typed graph of terms | `hydra.core.subterms.graphToTermGraph` | subterms, with sharing explicit | [term-graph.md](term-graph.md) |
| **Type graph** | a schema | `hydra.core.subterms.schemaToTypeGraph` | the subtypes of each named type | *(see §3)* |

Both are views of the *abstract syntax* of [data-model.md](data-model.md) (Part A): each node is a subterm
(or subtype), each link is a step of the grammar, and each reference link resolves a name.
They are not new data models; the grammar is the single source of the structure.

## 2. The conformance law

**[HYDRA-ENC-PRESERVES-CONFORMANCE]** An encoding `E` of terms together with an encoding `E′` of the types that
classify them MUST satisfy, for every graph `a` and schema `t` with `a : t`:

> `E(a)` conforms to `E′(t)` in the target model.

This is the [HYDRA-VAL-PRESERVATION](validation.md#0-conformance-and-its-preservation) law, specialized to the
graph encodings: the target model supplies its own conformance relation (a property graph against a
property-graph schema; RDF data against SHACL shapes), and the encodings are *paired*, one for data and one for its schema.
The law, together with a total encoding of every constructor in the grammar of A.2, is what makes an encoding
checkable: validate the source, encode both sides, validate the target ([validation.md](validation.md)).

## 3. The encodings

### 3.1 Property graphs

- **Terms:** [Subterm graph: property-graph encoding](pg/subterm-graph.md) (`hydra.pg.subtermGraph`).
- **Types:** [Subtype graph: property-graph schema](pg/subtype-graph.md) (`hydra.pg.subtypeGraph`), the schema-side
  twin of the term encoding, designed so that the conformance law above holds for the pair.
- **Overview:** [Property-graph encodings](pg/index.md) is the chapter entry: it adds the annotation-directed encoding of
  records, the GraphSON serialization and the data-value system, and states which hosts the encodings are tested on.

### 3.2 RDF and SHACL

Hydra has an RDF syntax model, a SHACL syntax model, and a coder that maps Hydra types to SHACL shapes and Hydra
terms to RDF triples (`hydra.shacl.coder`, in the hydra-rdf package).
The mapping is informally described on the [RDF wiki page](https://github.com/CategoricalData/hydra/wiki/RDF),
including the constructs without a SHACL counterpart (function types, polymorphism: type parameters are erased).

A *normative* specification of this encoding, in the style of the property-graph pages — inputs, a rule per
constructor of the grammar, named provisions, and the conformance law of §2 — is **not yet written**.
It is the largest remaining item of this chapter.

### 3.3 Other targets

The remaining coders (Avro, Protobuf, GraphQL, PDL, JSON Schema, and the host programming languages)
are specified by their own packages and are outside this chapter; each is subject to
[HYDRA-VAL-PRESERVATION](validation.md#0-conformance-and-its-preservation).
A mapping to and from OWL is being designed ([#946](https://github.com/CategoricalData/hydra/issues/946)); no OWL encoding is specified yet.

## 4. Open items

- Normative RDF/SHACL encoding (§3.2).
- A statement of which grammar constructors each encoding is total on, and which it erases (functions, quantifiers),
  collected into one table across encodings.
- The `hydra.core.paths` types and their alignment with the term and type grammars (#716, closed).
- The property-graph schema derivation from the type graph is tracked in
  [#864](https://github.com/CategoricalData/hydra/issues/864) and the broader property-graph work in
  [#298](https://github.com/CategoricalData/hydra/issues/298).
