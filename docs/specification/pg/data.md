# Data values: the `hydra.pg.data` value system

**Status: Draft, provisional** · Part of the [Hydra specification](../index.md) · See also the [chapter overview](index.md)

This document specifies `hydra.pg.data`, a value system for the property types and values of a property graph, and the encoders that
produce it from the [subterm graph](subterm-graph.md) and [subtype graph](subtype-graph.md).
It is being implemented under [#899](https://github.com/CategoricalData/hydra/issues/899) and is not on `main`.
Everything below is the design on that branch, which is not yet built or tested, and module names and behaviour may change;
the open points are marked.
The key words MUST, MUST NOT, SHOULD, and MAY are to be interpreted as described in RFC 2119.

## Motivation

The structural encodings are parameterized: they produce `Graph Term` and `GraphSchema Type`, with Hydra terms as property values
and Hydra types as property types.
A downstream consumer that wants a smaller, closed value system (for a graph database that stores data values, not terms) needs
the data-like fragment of terms and types made explicit, with a boundary beyond which values are held opaquely.

## Types

`hydra.pg.data.DataType` is a union of: `annotated`, `either`, `enumeration` (a name), `list`, `literal`, `map`, `optional`, `pair`,
`quoted` (a Hydra type), `set` and `unit`.
`hydra.pg.data.DataValue` is the corresponding union of values: the same cases, with `enumeration` a bare case name
(the type name comes from the schema) and `quoted` a Hydra term.
`annotated` carries an annotation, a map from names to terms (as in `AnnotatedTerm`), around a data type or value.

**HYDRA-PG-DATA-QUOTED** (requirement).
`quoted` is the quotation boundary: it holds a type or term outside the data-like fragment, as a Hydra type or term.
It is a boundary, not a representation: a writer MAY print it, and a validator MUST NOT look inside it.

## Encoders

Provisional names in `hydra.pg.encoding`: `termToDataValue`, `typeToDataType` (which takes the schema's map from names to types),
`encodeGraphData` (`Graph Term` to `Graph DataValue`) and `encodeSchemaData` (`GraphSchema Type` to `GraphSchema DataType`).
They map the outputs of `encodeTermGraph` and `encodeTypeGraph`, so those encodings are unchanged.

**HYDRA-PG-DATA-ENCODING-TOTAL** (requirement).
The mappings MUST be total.
A term or type outside the data-like fragment MUST become `quoted`.

**HYDRA-PG-DATA-ENCODING-ENUMERATION** (requirement).
An injection of unit MUST become an `enumeration` value holding the case name.
A reference to a union whose cases are all unit-typed MUST become `enumeration <name>`.

**HYDRA-PG-DATA-ENCODING-NAMED** (requirement).
A reference to a wrapper type MUST be transparent, mapping its body.
Any other named reference MUST be `quoted`.

## Validation

Provisional (not yet written; the module is `hydra.validate.pg.data` or `hydra.pg.validate.data`, which is open).

**HYDRA-PG-DATA-VALIDATE** (requirement).
The validator MUST check that a `DataValue` has a `DataType`: a literal against its literal type, and the elements of collections
elementwise.
`annotated` MUST be transparent; `enumeration` MUST check only that the value is a name; `quoted` MUST check nothing.
Validation MUST fail on the first mismatch, with the path to it.

## Limits

- The checking of `enumeration` and `quoted` is declared weak by design: a misspelled case name is not detected, and a quoted
  value is never checked.
- Not yet tested; the tests (`hydra.pg.test.encoding`) land with the next successful build of the branch.
- Like the other tests of this chapter, they run on the Haskell host only unless a runner for the others is added
  (see [the overview](index.md#hosts)).
