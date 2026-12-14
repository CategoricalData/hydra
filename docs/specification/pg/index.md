# Property-graph encodings

**Status: Draft** · Part of the [Hydra specification](../index.md)

This chapter specifies how Hydra types and terms are encoded as property graphs (PGs), for the `hydra-pg` package
(`packages/hydra-pg/`).
It is the property-graph part of the encodings described in the Encodings chapter drafted under
[#886](https://github.com/CategoricalData/hydra/issues/886), and is tracked by [#939](https://github.com/CategoricalData/hydra/issues/939).
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.

## What is encoded

Hydra has two PG encodings, which differ in what they take as input and in how much they preserve.

| Encoding | Input | Output | Specification |
|----------|-------|--------|---------------|
| Subterm graph | a [term graph](../term-graph.md) | `Graph Term` | [subterm-graph.md](subterm-graph.md) |
| Subtype graph | a type graph | `GraphSchema Type` | [subtype-graph.md](subtype-graph.md) |
| Annotated records | a record type with PG annotations, and terms of it | `Element`s | [annotated-records.md](annotated-records.md) |
| Data values | the outputs above | `Graph DataValue`, `GraphSchema DataType` | [data.md](data.md) (provisional, #899) |
| GraphSON | PG elements | GraphSON JSON | [graphson.md](graphson.md) (provisional, #900) |

The first two are *structural*: they encode any Hydra term or type, with no annotation, and are related by a conformance law
(`encodeTermGraph(a)` conforms to the schema derived from the type of `a`; see [subtype-graph.md](subtype-graph.md#conformance-law)).
The third is *user-directed*: the author of a record type chooses, by annotation, which fields are vertex ids, properties and edges.
The two families share the model `hydra.pg.model` and nothing else; neither is defined in terms of the other.

## Entry points

| Module | Definition | Role |
|--------|-----------|------|
| `hydra.pg.subtermGraph` | `encodeTermGraph` | terms to PG data (structural) |
| `hydra.pg.subtypeGraph` | `encodeTypeGraph`, `encodeTypeGraphChecked` | types to PG schema (structural); the checked form fails on unsupported positions |
| `hydra.pg.utils` | `typeApplicationTermToPropertyGraph` | terms to PG elements (annotated records) |
| `hydra.pg.coder` | `elementCoder` | the adapter behind the annotated-record encoding |
| `hydra.pg.termsToElements` | `parseValueSpec`, `parsePattern` | value specifications and `${path}` patterns |
| `hydra.pg.graphson.*` | `pgElementsToGraphson` | PG data to GraphSON JSON (a serialization of the output, not an encoding of Hydra) |

## Hosts

`hydra-pg` is authored once, as Haskell DSL sources (`packages/hydra-pg/src/main/haskell/`), and generated into
Haskell, Java, Python and TypeScript (`targetLanguages` in `packages/hydra-pg/package.json`).
Host-specific code (the Java builders and the TinkerPop, Cypher and GQL readers; the Python TinkerPop coder) is
overlay code and is not part of any encoding specified here.

**Conformance evidence.**
The tests of the structural encodings, `hydra.pg.test.testSuite`, and the tests of the annotated-record and GraphSON
encoders (`PgCoderSpec`, `GraphsonCoderSpec`) are run only against the Haskell host (`stack test` in `heads/haskell`).
The generated Java, Python and TypeScript code is not yet exercised by these tests, and the CI job that regenerates
`hydra-pg` does so for Java and Python only.
A claim that a non-Haskell host conforms to this chapter is therefore currently unverified by tests.

## Reading order

1. [Subterm graph](subterm-graph.md): vertices, edges and properties of a term graph.
2. [Subtype graph](subtype-graph.md): the derived schema, the conformance law, and the checked derivation.
3. [Annotated records](annotated-records.md): the annotation-directed encoding.
4. [Data values](data.md) and [GraphSON](graphson.md): the value system and the serialization (provisional).

The `hydra.pg.data` value system ([#899](https://github.com/CategoricalData/hydra/issues/899)) and structured GraphSON
values ([#900](https://github.com/CategoricalData/hydra/issues/900)) are in progress; their pages are provisional until they land.
Until then the structural encodings use Hydra types and terms as the property types and values
(`GraphSchema Type`, `Graph Term`).
