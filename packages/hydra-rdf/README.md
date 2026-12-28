# Hydra-RDF

`hydra-rdf` is the translingual RDF support package for Hydra. It depends only on `hydra-kernel`.

For background on how Hydra relates to RDF and SHACL, see the
[RDF wiki page](https://github.com/CategoricalData/hydra/wiki/RDF).

For a hands-on walk-through (Hydra types to SHACL shapes, Hydra data to RDF) with Java and Python programs,
see [Property-graph and RDF/SHACL encodings: getting started](../../docs/encodings-getting-started.md).

## What it provides

- **RDF 1.1 syntax model** — IRIs, literals, blank nodes, triples, graphs, datasets.
- **SHACL syntax model and coder** — maps Hydra types to SHACL shapes and Hydra terms to
  RDF descriptions (the data triples that conform to those shapes).
  Details of the encoding that matter when validating:
  - A union is an `sh:xone` over one-property shapes, so a variant is recognised by the presence of its property.
    The term encoder therefore always emits that property: a unit payload, a none, or an empty set becomes a
    typed marker node (`hydra.core.model.Unit`).
    For the same reason a union branch requires its property (`minCount 1`) even when the payload is
    `optional` or a `set`, whose payload value is then left unconstrained.
  - Each union branch also carries a presence-only guard (same path, `minCount 1`, no `sh:node`) beside the full
    property shape.
    Validators such as pyshacl skip a self-recursive property shape and count it as conforming, so without the
    guard a branch like `Type.set` (which recurses into `Type`) would match every node and break the `sh:xone`.
  - SHACL is not polymorphic: a `forall` is encoded with its bound variable as an unconstrained value, and an
    applied type `F x` is encoded as `F`.
- **OWL 2 syntax model** — full coverage of OWL 2 classes, properties, individuals, and axioms.
  Syntax only; there is no OWL coder yet.
- **ShEx syntax model.**
- **XML Schema syntax model.**
- **N-Triples serializer** (`rdfGraphToNtriples`) — the only output format currently supported.
  Reading (parsing) of any RDF format is not yet supported.
- **Eclipse RDF4j overlay** (`hydra.rdf.overlay.java.SerdeNative`) — a host-native Java integration that
  serializes Hydra RDF graphs (`hydra.rdf.syntax.*`) to N-Triples via RDF4j's Rio writer. There is no reverse direction.
  Hand-written, host-specific code: it lives under `overlay/java/hydra-rdf/` and is copied onto the
  generated distribution at assembly time (#511; formerly the separate `bindings/java/hydra-rdf4j`
  artifact). Its third-party dependency (`org.eclipse.rdf4j:rdf4j-rio-ntriples`) is declared in
  `overlay/java/hydra-rdf/build.json`.

## Demos

Three demos exercise this package end-to-end:

- [demos/shacl](https://github.com/CategoricalData/hydra/tree/main/demos/shacl) — generates SHACL shapes from the Hydra kernel types,
  encodes kernel modules as N-Triples, and validates the data against the shapes.
- [demos/avro](https://github.com/CategoricalData/hydra/tree/main/demos/avro) — bidirectional Avro coder; the included
  AvroWorkflows tool transforms Avro-schema'd JSON data into SHACL RDF.
- [demos/genpg](https://github.com/CategoricalData/hydra/tree/main/demos/genpg) — generates a property graph from relational CSV data
  and emits it as either GraphSON or RDF/SHACL N-Triples.

## N-Triples output

The serializer follows the [N-Triples 1.1 specification](https://www.w3.org/TR/n-triples/).
Literals preserve all Unicode verbatim and escape only `"`, `\`, LF, and CR.
IRIs write any character that the IRIREF production forbids (controls, space, and the characters `<`, `>`, `"`, `{`, `}`, `|`, `^`, `` ` `` and `\`)
as a `\uXXXX` UCHAR escape, which a parser decodes back to the same IRI; all other code points pass through.
Percent-encoding would change the IRI itself, so the serializer never does it.
The RDF4j overlay (`SerdeNative`) cannot write UCHAR escapes (RDF4j percent-encodes), so it rejects such an IRI with an `IllegalArgumentException`.
Earlier versions replaced any non-ASCII character with
`?`; that bug was fixed in [#363](https://github.com/CategoricalData/hydra/issues/363).

## Literal encoding

Hydra literals map to XSD datatypes as follows (`hydra.rdf.utils.encodeLiteral`):
`boolean` to `xsd:boolean`, `string` to `xsd:string`, `binary` to `xsd:base64Binary`, `decimal` to `xsd:decimal`,
`float32` and `float64` to `xsd:float` and `xsd:double`, and the integer types to
`xsd:byte`, `short`, `int`, `long`, `unsignedByte`, `unsignedShort`, `unsignedInt`, `unsignedLong`, and `integer` (for `bigint`).
Lexical forms follow XSD 1.1:
infinities are written `INF` and `-INF`, not-a-number is `NaN`, and a decimal is always written positionally,
never with an exponent (`0.0000001`, not `1.0e-7`).
A finite float keeps the host's shortest round-trip form, which may use an exponent (`1.0e-2`); XSD allows that for `xsd:float` and `xsd:double`.

## Known limitations

- **Language tags.** The serializer writes `"text"@tag` whenever a tag is present, ignoring the datatype,
  which should be `rdf:langString`.
  A `Literal` that carries a tag with any other datatype is a modelling error that the serializer does not reject.
  `encodeLiteral` never produces one.
- **Collections.** `encodeList` puts each element's node in an `rdf:first` triple.
  An element that is `none`, or a set of several values, has no single node, and yields a malformed collection.
- **Blank nodes.** `encodeTerm` allocates blank-node labels from the counter passed in and returns the next one.
  To merge the graphs of several calls without clashes, pass each call the counter the previous one returned.
- **Named graphs.** A `Quad`'s graph is an IRI; a blank-node graph name cannot be expressed.
