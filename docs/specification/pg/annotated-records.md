# Annotated records: annotation-directed property-graph encoding

**Status: Draft** · Part of the [Hydra specification](../index.md) · See also the [chapter overview](index.md)

This document specifies how terms of an annotated Hydra record type are turned into property-graph elements.
It describes the behaviour of `hydra.pg.utils.typeApplicationTermToPropertyGraph` and the adapter behind it,
`hydra.pg.coder.elementCoder`
(`packages/hydra-pg/src/main/haskell/Hydra/Sources/Pg/{Utils,Coder,TermsToElements,Mapping}.hs`).
Unlike the [subterm graph](subterm-graph.md), this encoding is directed by annotations on the type, and it
encodes only record types.
It is specified here as it behaves today; the [limits](#limits) list where that behaviour is surprising.
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Provision names are rooted at `hydra.pg.coder`.

## Inputs and output

The caller supplies a `hydra.pg.mapping.Schema` (below), a Hydra type, an id type for vertices and one for edges
(values of the schema's target type system), an inference context, and a graph.
The result is a function from a term to a list of `hydra.pg.model.Element`.

**HYDRA-PG-CODER-ELEMENT-TREE** (requirement).
Encoding a term MUST produce an element tree: the element for the term itself, and the trees of the elements that
depend on it (see [Edges from fields](#edges-from-fields)).
`typeApplicationTermToPropertyGraph` MUST return the tree flattened in pre-order: each element is followed by the
flattened trees of its dependencies.

### The mapping schema

`hydra.pg.mapping.Schema` is a record of: the coders for vertex id types, vertex ids, edge id types, edge ids,
property types and property values; an `AnnotationSchema`; and a default vertex id and a default edge id (terms).
The `AnnotationSchema` names the annotation keys that the encoding looks up on field and record types:
`vertexLabel`, `edgeLabel`, `vertexId`, `edgeId`, `propertyKey`, `propertyValue`, `outVertex`, `outVertexLabel`,
`inVertex`, `inVertexLabel`, `outEdge`, `outEdgeLabel`, `inEdge`, `inEdgeLabel` and `ignore`.
`hydra.pg.utils.defaultTinkerpopAnnotations` is the default annotation schema.
**HYDRA-PG-UTILS-DEFAULT-TINKERPOP-ANNOTATIONS** (requirement).
Its keys MUST be the field names themselves, except for the property key and value:
`vertexLabel`, `edgeLabel`, `vertexId`, `edgeId`, `key` (the property key), `value` (the property value), `outVertex`, `outVertexLabel`,
`inVertex`, `inVertexLabel`, `outEdge`, `outEdgeLabel`, `inEdge`, `inEdgeLabel` and `ignore`.
The names `@label`, `@id` and `@key` used in the Property graphs wiki page are not keys of any schema in the code.
The keys `outEdge` and `inEdge` are not read by the encoding (only `outEdgeLabel` and `inEdgeLabel` are).
A *type annotation* below means an annotation on a type, read with `hydra.core.annotations.getTypeAnnotation`.

**HYDRA-PG-UTILS-EXAMPLE-PG-SCHEMA** (requirement).
`hydra.pg.utils.examplePgSchema` MUST be a schema in which every id and property value is a string:
each coder accepts only a string literal term (anything else fails, for example "expected=string, actual=30:int32"),
the id and property types are unit, the annotations are the default Tinkerpop annotations, and the default vertex and edge ids are the strings
`defaultVertexId` and `defaultEdgeId`.
The code provides no schema for typed values: a caller who wants typed property values and a typed schema MUST supply a
`hydra.pg.mapping.Schema` of their own.

### Supported types

**HYDRA-PG-CODER-ELEMENT-CODER-RECORD** (requirement).
`elementCoder` MUST accept a record type, or an optional type whose element type is acceptable, after removing
annotations from the type.
Any other type MUST fail with the error "Expected record type, found: other type".
A term MUST be a record term, optionally wrapped in `optional`; the `optional` wrapper is removed (an empty optional
is not accepted).

## Vertex or edge

**HYDRA-PG-CODER-ELEMENT-KIND** (requirement).
A record type MUST be encoded as an edge if it has the incident-vertex specifications required by its direction, and as a
vertex otherwise.
An *out specification* is a field of the record type with the `outVertex` annotation, and an *in specification* one
with the `inVertex` annotation.
At the top level (direction *both*) the record is an edge if it has both specifications.
When reached through a field annotated `outEdgeLabel` (direction *out*) it is an edge if it has an in specification,
and when reached through a field annotated `inEdgeLabel` (direction *in*) if it has an out specification.
At most one field MAY carry each annotation key; otherwise encoding MUST fail with
"Multiple fields marked as '<key>' in record type <name>".

## Labels, ids and properties

**HYDRA-PG-CODER-LABEL** (requirement).
The label of a vertex or edge MUST be the string given by the `vertexLabel` (respectively `edgeLabel`) annotation
on the record type, and otherwise the name of the record type.
See the [limit on record names](#limits).

**HYDRA-PG-CODER-VERTEX-ID** (requirement).
A vertex MUST have exactly one field annotated `vertexId`; if it has none, encoding MUST fail.
The id MUST be the result of evaluating that field's [value specification](#value-specifications) on the record
(which MUST yield exactly one term, else encoding fails with "... did not resolve to a term" or
"... resolved to multiple terms"), encoded by the schema's vertex-id coder.

**HYDRA-PG-CODER-EDGE-ID** (requirement).
An edge MAY have a field annotated `edgeId`.
Its id MUST be that field's value, encoded as for vertex ids by the schema's edge-id coder, and otherwise the schema's default edge id.

**HYDRA-PG-CODER-EDGE-ENDPOINTS** (requirement).
The out vertex id of an edge MUST be the value of its `outVertex` field, and the in vertex id that of its `inVertex`
field, each evaluated as a value specification and encoded by the schema's vertex-id coder.
When the edge was reached from a vertex through an `outEdgeLabel` or `inEdgeLabel` field, the endpoint on the
parent's side MUST NOT be read from the record: it MUST be set to the id of the parent vertex.
The label of an endpoint's vertex type MUST be the alias given by the `outVertexLabel` (respectively `inVertexLabel`)
annotation on that field; if there is a specification and no alias, encoding fails with "no out-vertex label"
(or "no in-vertex label"); if there is no specification, the label is that of the parent.

**HYDRA-PG-CODER-PROPERTIES** (requirement).
Every field of the record type MUST yield a property, except:

- a field annotated `ignore`;
- for a vertex, a field annotated `vertexId`, `outEdgeLabel` or `inEdgeLabel`, and one *named* `vertexId`, `outEdgeLabel` or `inEdgeLabel`
  (the annotation key names, not the annotation);
- for an edge, a field annotated `edgeId`, `outVertex` or `inVertex`, and one named by those keys.

The key of a property MUST be the string given by the `propertyKey` annotation on the field, and otherwise the field name.
Its value MUST be the field's value, or the result of the field's `propertyValue` value specification on it if present
(which MUST yield exactly one term), encoded by the schema's property-value coder.
A property type MUST have the type produced by the schema's property-type coder from the field's type, and MUST be
required unless the field's type is `optional`.
An optional field whose value is absent or `nothing` MUST yield no property; a required field absent from the record MUST
fail with "expected field not found in record: <field>".

## Edges from fields

**HYDRA-PG-CODER-EDGE-FIELDS** (requirement).
A vertex record's field annotated `outEdgeLabel` or `inEdgeLabel` MUST be encoded with `elementCoder`, with the vertex's
direction and label as parent; the value of the annotation is the label of the resulting edge type.
For the term of that field, the resulting element tree MUST be handled as follows:

- if its element is a vertex, an edge MUST be added whose label is the field's edge label, whose id is the schema's default
  edge id, with no properties, and whose out (direction *out*) or in (direction *in*) id is the parent's and whose other id
  is the child's; the child's tree MUST be a dependency of that edge's tree;
- if its element is an edge, its out id (direction *out*) or in id (direction *in*) MUST be replaced by the parent's
  id, and the edge's own dependencies are kept.

A field that is absent from the term contributes nothing.

## Value specifications

A value specification is `hydra.pg.mapping.ValueSpec`: either `value`, which passes the field's value unchanged, or a
`pattern`, a string.
A pattern is a literal prefix followed by any number of `${path}` expressions, each followed by literal text.
A `path` is a `/`-separated list of steps, each of which is evaluated on every term produced by the step before it:

| Term | Step |
|------|------|
| list | the step is applied to each element, and the results are concatenated |
| optional | applied to the element, or no result if empty |
| record | the field of that name; it is an error if there is none |
| union value | the step is applied to the content if it is the case of that name, and gives no result otherwise |
| wrapped term | applied to the wrapped term |
| any other | an error: "Can't traverse through term for step <step>" |

An empty step passes the term through.
Each path result is turned into a string by `termToString`: the string itself for a string literal, `true` or `false` for
a boolean, the decimal text for an `int32` or `float64`, `none` for an empty optional, and `hydra.core.print.core.term`
for any other term.
A pattern yields one string for each combination of its path results, in order, so a pattern with no expression yields its
literal alone.

**HYDRA-PG-CODER-PATTERN** (requirement).
The result of a pattern MUST be as described above, and the encodings that need a single term MUST fail if the result
has none or several.

## Decoding

**HYDRA-PG-CODER-NO-DECODING** (requirement).
No element, property, or id adapter supports decoding.
Each MUST fail with an error saying that decoding is not yet supported (`vertex`, `edge`, `property`, or `edge '<key>'`).
A decoding from property graphs to Hydra is tracked by [#941](https://github.com/CategoricalData/hydra/issues/941).

## Limits

These are properties of the current implementation that a user may not expect.
They are findings of the review under [#939](https://github.com/CategoricalData/hydra/issues/939), listed here until each is fixed.

- **Record names.** `elementCoder` is applied to a type, not to a named type, and uses the name `placeholder` throughout.
  So the record-name check of an edge coder (`checkRecordName`) is skipped, and a record type with no
  `vertexLabel` or `edgeLabel` annotation is labelled `placeholder`.
- **Only records.** Unions, wrapped types, lists and the other Hydra types are rejected as element types, so the encoding
  cannot be applied to a whole graph of mixed types as the [subterm graph](subterm-graph.md) can.
- **Shared default edge ids.** Every edge synthesized from a vertex-valued field has the same id, the schema's default edge id.
  A consumer that keys edges by id will merge them.
- **Special field names.** A field is dropped from the properties if its name equals an annotation *key name* (for example a
  field named `vertexId` in a vertex type), even without the annotation.
- **Pattern strings.** `termToString` renders only strings, booleans, `int32`, `float64` and empty optionals as plain text;
  other numeric types are rendered as Hydra terms, so a pattern over an `int64` field does not yield its decimal text.
- **Multiple results.** A pattern used as a property value or id that matches several terms (for example through a list) fails.
- **Documentation.** The Property graphs wiki page names the annotations `@label`, `@id` and `@key` and says the label defaults to the type name;
  the code uses `vertexLabel`, `vertexId` and `key`, and defaults to `placeholder`.
- **Untyped schema.** With `examplePgSchema` the derived property types carry no value types, and an `int32` property cannot be encoded.
  There is no documented route from a typed record to a typed property-graph schema.
- **Unused keys.** The annotation keys `outEdge` and `inEdge` are in the schema but are never read.
- **Host coverage.** Only `PgCoderSpec` tests this path, on the Haskell host, and it covers only property adapters.
