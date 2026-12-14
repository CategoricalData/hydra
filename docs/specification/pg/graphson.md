# GraphSON: serialization of property-graph data

**Status: Draft, provisional** · Part of the [Hydra specification](../index.md) · See also the [chapter overview](index.md)

This document specifies how property-graph elements are written as GraphSON.
It is a serialization of the output of the [encodings](index.md), not an encoding of Hydra terms,
and is implemented by `hydra.pg.graphson.{utils,construct,coder}` over the model `hydra.pg.graphson.syntax`
(`packages/hydra-pg/src/main/haskell/Hydra/Sources/Pg/Graphson/`).
The encoding of structured term values (lists, maps, pairs and so on) is being designed under
[#900](https://github.com/CategoricalData/hydra/issues/900) and is not yet part of this document:
the provisions on [term values](#term-values) describe the design agreed there.
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Provision names are rooted at `hydra.pg.graphson`.

## Inputs and output

**HYDRA-PG-GRAPHSON-UTILS-PG-ELEMENTS-TO-GRAPHSON** (requirement).
`pgElementsToGraphson` takes a value encoder (`v → Either Error Value`) and a list of elements, and returns one JSON value
for each vertex, in increasing order of vertex id (the order of the keys of a map of ids, not the order of the input).
It MUST fail with the first error returned by the value encoder.

**HYDRA-PG-GRAPHSON-UTILS-ADJACENT-EDGES** (requirement).
The edges of the input MUST be attached to their endpoints: an edge is listed in the `outE` of its out vertex, with `inV`
the id of its in vertex, and in the `inE` of its in vertex, with `outV` the id of its out vertex.
An edge one of whose endpoints is not a vertex of the input MUST NOT be listed at that endpoint, and no error is
reported for it (see [limits](#limits)).

## Vertices

**HYDRA-PG-GRAPHSON-CODER-VERTEX-TO-JSON** (requirement).
A vertex MUST be written as a JSON object with the keys `id`, `label`, `inE`, `outE` and `properties`.
The keys `inE`, `outE` and `properties` MUST be omitted if their maps are empty.
`inE` and `outE` map each edge label to an array of adjacent edges, each an object with `id`, `inV` (for `outE`) or
`outV` (for `inE`), and `properties` (omitted if empty).
`properties` maps each property key to an array of objects with the key `value`, and `id` if the property has an id
(the encoding of a property graph never sets one).

## Values

A GraphSON value is typed JSON: `{"@type": <name>, "@value": <json>}`, except for strings, booleans and null, which are
written bare.

**HYDRA-PG-GRAPHSON-UTILS-ENCODE-LITERAL-VALUE** (requirement).
`encodeLiteralValue` MUST map literals as follows.

| Hydra literal | GraphSON value | Written as |
|---------------|----------------|------------|
| string | string | bare string |
| boolean | boolean | bare boolean |
| binary | binary | `gx:ByteBuffer`, base64 |
| `int8` | short | `gx:Int16` |
| `int16` | short | `gx:Int16` |
| `int32` | integer | `g:Int32` |
| `int64` | long | `g:Int64` |
| `uint8` | byte | `gx:Byte` |
| `uint16` | char | `gx:Char` |
| `uint32` | char | `gx:Char` |
| `uint64` | bigInteger | `gx:BigInteger` |
| `bigint` | bigInteger | `gx:BigInteger` |
| `float32` | float | `g:Float` |
| `float64` | double | `g:Double` |
| `decimal` | bigDecimal | `gx:BigDecimal`, as printed text |

`float32` and `float64` values MUST be written as a number when finite, and as the string `Infinity`, `-Infinity` or `NaN`
(inside the typed wrapper) otherwise.

### Term values

The text below is **provisional**: it states the design agreed under [#900](https://github.com/CategoricalData/hydra/issues/900),
which is written but not yet built or tested, and the names and behaviour may shift when it lands.
`main` today encodes only literals and the unit term, and fails on every other term.

**HYDRA-PG-GRAPHSON-UTILS-ENCODE-TERM-VALUE** (requirement).
`encodeTermValue` MUST accept exactly literals (as above), the unit term (as `null`), lists, sets and maps,
after removing annotations from the term.
For any other term it MUST fail with "unsupported term variant for GraphSON encoding: <variant>", naming the term variant,
and MUST stop at the first such value.
(The message does not yet give the position of the value; this is a gap.)

**HYDRA-PG-GRAPHSON-UTILS-ENCODE-ADAPTED-TERM-VALUE** (requirement).
`encodeAdaptedTermValue` MUST adapt the term with the kernel's `adaptTermForLanguage` for `graphsonLanguage`
(`hydra.pg.graphson.language`), and then apply `encodeTermValue`.
The adaptation MUST substitute: a pair by a list of its two elements; an optional by a list of zero or one element;
an either by a map from the strings `"left"` and `"right"` to lists of zero or one element; and a record by a map from
field names (strings) to values.
Injections are not adapted and fail.
The adaptation is lossy: a pair cannot be told from a two-element list, and the name of a record type is dropped.
`graphsonLanguage` allows the literal variants binary, boolean, decimal, float, integer and string, and the term and type
variants list, literal, map, set and unit.

The value encoder is a parameter of `pgElementsToGraphson`, so the encoding of the values of a graph is the choice of the caller;
`encodeAdaptedTermValue` is the encoder for a `Graph Term`, as produced by the [subterm graph](subterm-graph.md).

## Limits

These are findings of the review under [#939](https://github.com/CategoricalData/hydra/issues/939).

- **Unsigned integers.** `uint16` and `uint32` are written as `gx:Char`, which is a character, not a number, and
  a `uint32` above the Unicode range, or a `uint16` in the surrogate range, has no valid character.
  `uint8` is written as `gx:Byte`, which is signed in TinkerPop, so values from 128 to 255 are out of range.
  The widths `int8` and `int16` share the `gx:Int16` slot, so they are not distinguishable after reading.
- **Dropped edges.** An edge whose endpoint is not among the vertices is silently omitted from that endpoint's adjacency.
- **Structured values.** Pairs, optionals, eithers and records are written through a lossy adaptation, and injections cannot be
  written, so a subterm graph with a property of those kinds does not round-trip. See #900.
- **No reading.** There is no GraphSON reader; `hydra.pg.graphson.construct` states that decoding is not supported.
- **Host coverage.** `GraphsonCoderSpec` runs on the Haskell host only.
