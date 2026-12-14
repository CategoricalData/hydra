# Subtype graph: property-graph schema

**Status: Draft** · Part of the [Hydra specification](../index.md)

This document specifies how a Hydra type graph is turned into a property-graph schema.
It is the schema-side counterpart of the [subterm-graph encoding](subterm-graph.md), and is implemented by
`hydra.pg.subtypeGraph.encodeTypeGraph`
(`packages/hydra-pg/src/main/haskell/Hydra/Sources/Pg/SubtypeGraph.hs`).
It is part of the property-graph work tracked in [#298](https://github.com/CategoricalData/hydra/issues/298)
and implemented in #864, and may be revised as that work proceeds.
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.
Named provisions follow the convention in [index.md](../index.md#provisions);
their names are rooted at `hydra.pg.subtypeGraph`.

## Conformance law

The schema is derived from a `TypeGraph` (`hydra.core.subterms.schemaToTypeGraph`), and the data from a `TermGraph`.
The two encodings are designed so that, if `a : t` in Hydra, then `encodeTermGraph(a)` conforms to the schema derived from `t`:
every vertex has a vertex type with its label, every edge has an edge type with its label and endpoint labels,
and every property key is a property type of the owning vertex type.
No converse is claimed: the schema admits graphs that no Hydra term produces.

## Inputs and output

**HYDRA-PG-SUBTYPE-GRAPH-ENCODE-TYPE-GRAPH-TOTAL** (requirement).
`encodeTypeGraph` MUST be pure and total over a `TypeGraph`.
The output is a `hydra.pg.model.GraphSchema Type`: property types and id types are Hydra types, and every id type is `string`.

**HYDRA-PG-SUBTYPE-GRAPH-TYPE-GRAPH-CLOSED** (requirement).
Every nominal reference in the input `TypeGraph` MUST name a root.
This is guaranteed by `hydra.core.subterms.schemaToTypeGraph`, which fails with "free type variable in type graph: <name>" for a name
that is neither declared in the schema nor bound by an enclosing forall, so no edge type of the derived schema has an endpoint
without a vertex type.
A `TypeGraph` built any other way MUST satisfy the same condition; `encodeTypeGraph` does not check it.

## Vertex types

**HYDRA-PG-SUBTYPE-GRAPH-VERTEX-TYPE-PER-NODE** (requirement).
The schema MUST contain one vertex type for each root (a named type), labelled by its name,
and one for each inline child that is not data-like, or that is reached by an indexed step (list or set element).
Such a child's label is its type printed by `hydra.core.print.core.type`, which is the label that
`encodeTermGraph` gives the vertex of a term of that type.
Vertex types with equal labels are the same vertex type.

A type is *data-like* if it is built only from literal types, unit, and the collection constructors
(list, set, map, pair, optional, either) over data-like types.
This mirrors data-like terms in the subterm-graph encoding.

## Property types

**HYDRA-PG-SUBTYPE-GRAPH-PROPERTY-TYPE** (requirement).
A data-like child reached by an unindexed step MUST yield a property type of the owning vertex type,
with the erased step text as its key and the child type as its value.
A reference to a named type whose type is data-like MUST yield the same, with the type variable as its value.
A literal type attribute of a node MUST yield the property type `@literal` with that literal type.

**HYDRA-PG-SUBTYPE-GRAPH-PROPERTY-REQUIRED** (requirement).
A property type MUST be required, except that the properties of a union type's vertex type MUST NOT be,
since an instance carries exactly one case.

## Edge types

**HYDRA-PG-SUBTYPE-GRAPH-EDGE-TYPE** (requirement).
Every other inline child, and every reference to a named type that is not data-like, MUST yield an edge type
labelled `<owner>.<step>` (the owner's label and the erased step text, as in
[path erasure](subterm-graph.md#path-erasure)), from the owner's label to the child's label or the referenced name.
If the step is indexed, the edge type MUST have the property type `index` of type `int32`.

**HYDRA-PG-SUBTYPE-GRAPH-MAP-ENTRY** (requirement).
A map type MUST have the edge type `<map>.mapEntry`, with an `index` property, to the vertex type of
its entry pair `(K, V)`; the keys and values of the map are the `pairFirst` and `pairSecond` children of that pair,
as in the term graph.

## Checked derivation

**HYDRA-PG-SUBTYPE-GRAPH-ENCODE-TYPE-GRAPH-CHECKED** (requirement).
`encodeTypeGraphChecked` MUST return the same schema as `encodeTypeGraph` when the type graph has no unsupported position,
and otherwise MUST fail with an error that lists each such position, so that a position is never dropped silently.
An unsupported position is a function type or a universally quantified type,
whether it is the type of a root (reported by the root's name) or an inline subtype (reported by its printed path),
and an occurrence of a forall-bound variable.

## Limits

- **Computation fragment.** Function types, universally quantified types and forall-bound variable references
  produce no schema elements in `encodeTypeGraph`; `encodeTypeGraphChecked` rejects them instead.
- **Unions.** The schema does not say that exactly one case of a union is present.
- **Edges.** `EdgeType` has no multiplicity, so a required entity-valued field is not distinguishable from an optional one.
- **Annotations.** Schema-level annotations have no home in `hydra.pg.model` and are dropped.
- **Kind change.** Adding a payload case to a union whose cases were all unit-typed changes which of its positions are
  vertex types, since enumeration values are vertices with a unit-typed property per case.
