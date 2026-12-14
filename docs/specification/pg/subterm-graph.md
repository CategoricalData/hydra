# Subterm graph: property-graph encoding

**Status: Draft** · Part of the [Hydra specification](../index.md)

This document specifies how a Hydra [term graph](../term-graph.md) is encoded as a property graph.
The encoding is implemented by `hydra.pg.subtermGraph.encodeTermGraph`
(`packages/hydra-pg/src/main/haskell/Hydra/Sources/Pg/SubtermGraph.hs`).
It is a building block of the property-graph work tracked in
[#298](https://github.com/CategoricalData/hydra/issues/298) and may be revised as that work proceeds.
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Named provisions follow the convention in [index.md](../index.md#provisions);
their names are rooted at `hydra.pg.subtermGraph`.

## Status

This document describes the encoding as first implemented in #738, revised in #864 to erase paths from labels and keys so that a finite schema can describe its output (#298).
It is tested by `hydra.pg.test.subtermGraph`, part of the `hydra.pg.test.testSuite` suite of the hydra-pg package.
A conforming implementation MUST produce, for every input term graph, a property graph equal to that
produced by the rules below.

## Inputs and output

The input is a `TermGraph`, as built by `graphToTermGraph` from a typed Hydra graph.
Its structure (nodes, `subterm`, `attribute` and `reference` links, node ids, and leaves)
is defined in [term-graph.md](../term-graph.md); this document does not repeat it.

The output is a `hydra.pg.model.Graph Term`: vertices and edges are keyed by id, and ids and property values are Hydra terms.

**HYDRA-PG-SUBTERM-GRAPH-ENCODE-TERM-GRAPH-TOTAL** (requirement).
`encodeTermGraph` MUST be total and pure.
Failures belong to the preceding `graphToTermGraph` step (infer, then `graphToTermGraph`, then `encodeTermGraph`).

**HYDRA-PG-SUBTERM-GRAPH-ENCODE-TERM-GRAPH-ROOTS** (requirement).
The output MUST be the union of the encodings of every root node in the input, each rooted at its binding name.

## Node ids

A node is identified by a `TermNodeId`: a root binding name and a subterm path from that root.
The *path text* of a path is its printing by `hydra.core.print.paths.subtermPath`.

**HYDRA-PG-SUBTERM-GRAPH-TERM-NODE-ID-TERM** (requirement).
The id of a node MUST be the string literal `<root>` if the path is empty, and `<root>#<path text>` otherwise.
Distinct nodes therefore have distinct ids, provided that no root name contains `#`; the encoding does not escape it, and this is a precondition on root names.

## Vertices

A term is *data-like* if it is built only from literals, unit,
and the collection constructors (list, set, map, pair, optional, either) over data-like terms.
A *leaf* is a node whose term is data-like.
Variables and primitives are never nodes (see [term-graph.md](../term-graph.md#leaves)), so a term containing one is not data-like.

**HYDRA-PG-SUBTERM-GRAPH-VERTEX-PER-NODE** (requirement).
The encoding MUST contain one vertex for each root node, and one for each non-leaf node reachable by `subterm` links.
It MUST also contain a vertex for a leaf node reached by a step that carries an index
(a list element, set element or map entry), so that every element of a collection stays addressable.
It MUST NOT contain a vertex for any other leaf node that is not a root.

**HYDRA-PG-SUBTERM-GRAPH-VERTEX-FIELDS** (requirement).
A vertex's id MUST be the node id.
Its label MUST be the name of the node's nominal type if its term is a record, a wrap or an injection
(the name given by its `recordTypeName`, `wrapTypeName` or `injectTypeName` attribute), and otherwise the node's type
printed by `hydra.core.print.core.type`.
The nominal name is used because the type that is synthesized for a record node is the structural record type,
which would otherwise make the label depend on the shape of the type and not on its name,
and so not match the label of the vertex type in the [derived schema](subtype-graph.md).
Its properties MUST be exactly those given in [Properties](#properties).

## Path erasure

Edge labels and property keys use *erased* steps, so that the set of labels and keys depends on the
types of the graph and not on the sizes of its collections.
The erased text of a step is: `listElement`, `setElement` or `mapEntry` for a collection step (the index dropped),
`optionalElement` for `optionalGiven`, the field or case name for `recordField` and `injectField`,
and the printed step (`hydra.core.print.paths.subtermStep`) for every other step.

**HYDRA-PG-SUBTERM-GRAPH-ERASED-STEP** (requirement).
`erasedStepText` MUST be as above.
The index of a collection step MUST be carried as the `index` edge property (an int32 literal) of the edge for that step.

## Properties

Let `<step>` be the erased text of the step reaching a child.

**HYDRA-PG-SUBTERM-GRAPH-PROPERTY-SOURCES** (requirement).
A vertex's properties MUST be exactly the following, and no others:

| Source                                                       | Key              | Value |
|--------------------------------------------------------------|------------------|-------|
| each `attribute` link of the node                            | `@<tag>`         | the [attribute value](#attributes) |
| each leaf child reached by a step without an index           | `<step>`         | the child's term, whole |
| each primitive `reference` link                              | `<step>`         | the primitive's name, as a string literal |

A primitive reference reached by a step with an index uses the key `<step>:<index>`, so that several
primitives below one collection stay distinct.
Property keys are scoped to the vertex's type, so they are not qualified.

**HYDRA-PG-SUBTERM-GRAPH-PROPERTY-KEY-UNIQUE** (requirement).
Attribute keys MUST carry the `@<tag>` prefix, because several attributes can attach at one node,
and they must not collide with the keys of children.

## Attributes

**HYDRA-PG-SUBTERM-GRAPH-ATTRIBUTE-VALUE** (requirement).
The tag and value of each attribute variant MUST be as follows.
"String" means a string literal; "printed type" means the output of `hydra.core.print.core.type`.

| Variant                      | Tag                         | Value |
|------------------------------|-----------------------------|-------|
| `casesTypeName`              | `casesTypeName`             | the name, as a string |
| `injectTypeName`             | `injectTypeName`            | the name, as a string |
| `lambdaDomainGiven`          | `lambdaDomainGiven`         | the given domain type, printed |
| `lambdaParameter`            | `lambdaParameter`           | the parameter name, as a string |
| `letBindingTypeSchemeGiven`  | `letBindingTypeSchemeGiven` | `<name>: <type scheme>`, the type scheme printed by `hydra.core.print.core.typeScheme` |
| `literal`                    | `literal`                   | the literal itself |
| `projectFieldName`           | `projectFieldName`          | the name, as a string |
| `projectTypeName`            | `projectTypeName`           | the name, as a string |
| `recordTypeName`             | `recordTypeName`            | the name, as a string |
| `typeApplicationType`        | `typeApplicationType`       | the type argument, printed |
| `typeLambdaParameter`        | `typeLambdaParameter`       | the parameter name, as a string |
| `unwrapTypeName`             | `unwrapTypeName`            | the name, as a string |
| `wrapTypeName`               | `wrapTypeName`              | the name, as a string |

## Edges

An edge exists for each non-folded `subterm` link (a *containment edge*) and for each `reference` link
that resolves to a lambda binder or a let binding.
Containment edges are required because the schema derived from the type graph
(see #298) has an edge type for every entity-valued position, and the instance must have the edges that those types describe.

**HYDRA-PG-SUBTERM-GRAPH-EDGE-PER-LINK** (requirement).
The encoding MUST contain one edge for each `subterm` link whose child has a vertex,
and one for each `reference` link that resolves to a lambda binder or a let binding, and no edge for any other link.

**HYDRA-PG-SUBTERM-GRAPH-EDGE-FIELDS** (requirement).
An edge's `out` MUST be the id of the referencing node.
Its `in` MUST be the id of the child node (containment edge) or of the binder node (reference edge).
Its label MUST be `<owner>.<step>`, where `<owner>` is the label of the out-node's vertex and `<step>` the erased step text.
Its id MUST be the string `<root>#<path text of the link>`, where `<root>` is the root of the referencing node
and the path text keeps the indexes, so that ids stay unique.
Its properties MUST be `index` if the step carries an index, and empty otherwise.

**HYDRA-PG-SUBTERM-GRAPH-EDGE-ID-UNIQUE** (requirement).
Edge ids MUST be unique within the output.
Because the id includes the root and a full path from it, two links never share an id.

## Example

Consider a graph with root bindings `x = 42`, `y = [x]` and `z = [x]`.

- `x` is a root whose only link is a literal attribute.
  It yields a vertex with id `x` and the literal `42` as its `@literal` property.
- `y` has one subterm child, the variable `x`, which is a reference rather than a node.
  It yields a vertex with id `y` and one edge from `y` to `x`, with id `y#<path>`,
  label `list int32.listElement` and the property `index = 0`.
- `z` is encoded the same way, with edge id `z#<path>`.
  The two edges have the same label but distinct ids.

The output has three vertices and two edges.
The variable is wrapped in a list on purpose; see the bare-variable-root limitation in [term-graph.md](../term-graph.md#limitations).

## Limitations

- **Bare-variable roots.** See [term-graph.md](../term-graph.md#limitations): no edge is produced for a root binding whose entire term is a variable.
- **Primitive references.** A reference to a primitive has no target node, so it is recorded as a property, not an edge.
  Queries that follow edges will not see primitive uses.

## Conformance

`hydra.pg.test.subtermGraph` (`packages/hydra-pg/src/main/haskell/Hydra/Sources/Pg/Test/SubtermGraph.hs`)
tests the node-id and tag helpers, and the vertex and edge counts of end-to-end encodings.
It covers the provisions on node ids, erased steps, vertices, edges (including qualified labels) and edge-id uniqueness, the
property keys of leaf fields and of `@recordTypeName` attributes, and the tag and value of the attribute variants it tests (type names,
lambda domain, let-binding type scheme, literal).
The keys of primitive references (`<step>` and `<step>:<index>`) and the remaining attribute values are not yet covered.
These tests run on the Haskell host only (see [the overview](index.md#hosts)).
