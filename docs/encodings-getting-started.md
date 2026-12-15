# Property-graph and RDF/SHACL encodings: getting started

This guide walks through Hydra's two graph encodings with a minimal program per host (Java and Python) and the real
output of each:

1. [Property graphs](#1-property-graphs): Hydra types to a property-graph schema, and Hydra data to property-graph
   vertices and edges.
2. [RDF and SHACL](#2-rdf-and-shacl): Hydra types to SHACL shapes, and Hydra data to RDF.

For installing the packages, see [getting-started.md](getting-started.md).
For the concepts, see the [Property graphs](https://github.com/CategoricalData/hydra/wiki/Property-graphs) and
[RDF](https://github.com/CategoricalData/hydra/wiki/RDF) wiki pages and the package READMEs
([hydra-pg](../packages/hydra-pg/README.md), [hydra-rdf](../packages/hydra-rdf/README.md)).

> **Status of the examples.**
> Every program below was run against the published **0.18.2** artifacts (Java 11, Python 3.12), and the output shown
> is what it printed.
> The same programs printed the same output on 0.18.1, except that the Python shapes program failed there.

## Setup

Java needs `hydra-kernel`, `hydra-pg` and `hydra-rdf` (group `net.fortytwo.hydra.java`):

```gradle
dependencies {
    implementation 'net.fortytwo.hydra.java:hydra-kernel:0.18.2'
    implementation 'net.fortytwo.hydra.java:hydra-pg:0.18.2'
    implementation 'net.fortytwo.hydra.java:hydra-rdf:0.18.2'
}
```

Python needs Python 3.12 or newer:

```bash
pip install hydra-kernel hydra-pg hydra-rdf
```

Both encodings start from a Hydra type and from Hydra terms of that type.
The examples build them with the DSL helpers in `hydra.core.overlay.java.dsl` and `hydra.core.overlay.python.dsl`.

## 1. Property graphs

The property-graph coder reads **annotations** on Hydra record types to decide what becomes a vertex, an edge, an id,
or a property.
The default annotation keys (`defaultTinkerpopAnnotations` in `hydra.pg.utils`) are `vertexLabel`, `vertexId`,
`edgeLabel`, `edgeId`, `outVertex`, `inVertex`, `outVertexLabel`, `inVertexLabel`, and so on.
An id annotation holds a pattern: `${}` means "the value of this field", and `${id}` means "the `id` field of this
record".
Fields without an annotation become properties, and an `optional` field becomes a property that is not required.

The program defines two types:

- `Person`, a **vertex** type.
- `knows`, an **edge** type.
  A record is an edge when it has `outVertex` and `inVertex` fields, and those fields hold whole `Person` records
  rather than bare ids, so encoding one `knows` value produces the edge and both of its vertices.

It then does two things:

- `elementCoder` turns each **type** into a property-graph schema element: a vertex type or an edge type.
- `typeApplicationTermToPropertyGraph` turns a **term** of the edge type into property-graph elements.

Both take a `Schema`, which tells the coder which annotation keys to look for and how to encode ids and property
values.
`examplePgSchema` (`example_pg_schema` in Python) is a ready-made one with string ids and **string-valued properties
only**.

### Java

```java
import hydra.core.Lexical;
import hydra.core.model.Name;
import hydra.core.model.Term;
import hydra.core.model.Type;
import hydra.core.overlay.java.dsl.Terms;
import hydra.core.overlay.java.dsl.Types;
import hydra.core.overlay.java.util.Optional;
import hydra.pg.model.Element;
import hydra.pg.model.ElementType;
import hydra.pg.model.ElementTypeTree;
import hydra.pg.model.PropertyType;

import java.util.List;

public class PgExample {
    static Type annotated(String key, String value, Type type) {
        return Types.annot(new Name(key), Terms.string(value), type);
    }

    static Term person(String id, String name, String city) {
        return Terms.record("Person",
            Terms.field("id", Terms.string(id)),
            Terms.field("name", Terms.string(name)),
            Terms.field("city", city == null ? Terms.nothing() : Terms.just(Terms.string(city))));
    }

    static String describe(List<PropertyType<Void>> properties) {
        StringBuilder sb = new StringBuilder(" [");
        properties.forEach(p -> sb.append(" (").append(p.key.value).append(", required=").append(p.required).append(")"));
        return sb.append(" ]").toString();
    }

    public static void main(String[] args) {
        // A vertex type: "vertexLabel" marks the record, "vertexId" marks the id field
        // (the pattern ${} is the field's value).
        Type person = annotated("vertexLabel", "Person", Types.record(
            Types.field("id", annotated("vertexId", "${}", Types.string())),
            Types.field("name", Types.string()),
            Types.field("city", Types.optional(Types.string()))));

        // An edge type: its out- and in-vertex fields hold whole Person records,
        // and "${id}" picks the vertex id out of them.
        Type knows = annotated("edgeLabel", "knows", Types.record(
            Types.field("id", annotated("edgeId", "${}", Types.string())),
            Types.field("from", annotated("outVertex", "${id}", annotated("outVertexLabel", "Person", person))),
            Types.field("to", annotated("inVertex", "${id}", annotated("inVertexLabel", "Person", person))),
            Types.field("since", Types.optional(Types.string()))));

        // The example schema carries string ids and string property values.
        var schema = hydra.pg.Utils.<Type>examplePgSchema();
        Void none = null;

        // Hydra types to PG schema
        for (Type type : List.of(person, knows)) {
            var adapter = hydra.pg.Coder.elementCoder(
                    Optional.none(), schema, type, none, none, none, Lexical.emptyGraph())
                .getOrThrow(e -> new RuntimeException(e.toString()));
            ElementType<Void> elementType = ((ElementTypeTree<Void>) adapter.target).self;
            if (elementType instanceof ElementType.Vertex) {
                var vt = ((ElementType.Vertex<Void>) elementType).value;
                System.out.println(vt.label.value + describe(vt.properties));
            } else {
                var et = ((ElementType.Edge<Void>) elementType).value;
                System.out.println(et.label.value + ": " + et.out.value + " -> " + et.in.value + describe(et.properties));
            }
        }

        // Hydra data to PG elements
        Term edge = Terms.record("Knows",
            Terms.field("id", Terms.string("e1")),
            Terms.field("from", person("p1", "Alice", "Oslo")),
            Terms.field("to", person("p2", "Bob", null)),
            Terms.field("since", Terms.just(Terms.string("2020"))));
        var toElements = hydra.pg.Utils.typeApplicationTermToPropertyGraph(
                schema, knows, none, none, none, Lexical.emptyGraph())
            .getOrThrow(e -> new RuntimeException(e.toString()));
        for (Element<String> element : toElements.apply(edge).getOrThrow(e -> new RuntimeException(e.toString()))) {
            if (element instanceof Element.Edge) {
                System.out.println(hydra.pg.Printing.printEdge(x -> x, ((Element.Edge<String>) element).value));
            } else {
                System.out.println(hydra.pg.Printing.printVertex(x -> x, ((Element.Vertex<String>) element).value));
            }
        }
    }
}
```

### Python

```python
import hydra.core.lexical as lexical
import hydra.core.model as m
import hydra.pg.coder as pg_coder
import hydra.pg.printing as printing
import hydra.pg.utils as pg_utils
from hydra.core.overlay.python.dsl import terms, types as t
from hydra.core.overlay.python.dsl.python import NONE_
from hydra.pg.model import ElementEdge, ElementVertex

def annotated(key, value, typ):
    return t.annot({key: terms.string(value)}, typ)

# A vertex type: "vertexLabel" marks the record, "vertexId" marks the id field (the pattern ${} is the field's value).
person = annotated("vertexLabel", "Person", t.record([
    t.field("id", annotated("vertexId", "${}", t.string())),
    t.field("name", t.string()),
    t.field("city", t.optional(t.string()))]))

# An edge type: its out- and in-vertex fields hold whole Person records, and "${id}" picks the vertex id out of them.
knows = annotated("edgeLabel", "knows", t.record([
    t.field("id", annotated("edgeId", "${}", t.string())),
    t.field("from", annotated("outVertex", "${id}", annotated("outVertexLabel", "Person", person))),
    t.field("to", annotated("inVertex", "${id}", annotated("inVertexLabel", "Person", person))),
    t.field("since", t.optional(t.string()))]))

# The example schema carries string ids and string property values.
schema = pg_utils.example_pg_schema()
g = lexical.empty_graph()

# Hydra types to PG schema
vertex_type = pg_coder.element_coder(NONE_, schema, person, None, None, None, g).value.target.self.value
props = "".join(f" ({p.key.value}, required={str(p.required).lower()})" for p in vertex_type.properties)
print(f"{vertex_type.label.value} [{props} ]")
edge_type = pg_coder.element_coder(NONE_, schema, knows, None, None, None, g).value.target.self.value
props = "".join(f" ({p.key.value}, required={str(p.required).lower()})" for p in edge_type.properties)
print(f"{edge_type.label.value}: {edge_type.out.value} -> {edge_type.in_.value} [{props} ]")

# Hydra data to PG elements
def person_term(id_, name, city):
    return terms.record(m.Name("Person"), [
        terms.field("id", terms.string(id_)), terms.field("name", terms.string(name)),
        terms.field("city", terms.just(terms.string(city)) if city else terms.nothing())])

edge = terms.record(m.Name("Knows"), [
    terms.field("id", terms.string("e1")),
    terms.field("from", person_term("p1", "Alice", "Oslo")),
    terms.field("to", person_term("p2", "Bob", None)),
    terms.field("since", terms.just(terms.string("2020")))])

to_elements = pg_utils.type_application_term_to_property_graph(schema, knows, None, None, None, g).value
for element in to_elements(edge).value:
    if isinstance(element, ElementEdge):
        print(printing.print_edge(lambda x: x, element.value))
    elif isinstance(element, ElementVertex):
        print(printing.print_vertex(lambda x: x, element.value))
```

### Output

Both programs print the same five lines.
The first two are the schema: the vertex type (label, then property keys with whether each is required) and the edge
type (label, its out and in vertex labels, then its properties).
The last three are the data: the edge as `id: (out)-[:label {properties}]->(in)`, then the two vertices as
`id: (label: {properties})`.
Bob has no `city`, so the optional property is absent:

```
Person [ (name, required=true) (city, required=false) ]
knows: Person -> Person [ (since, required=false) ]
e1: (p1)-[:knows {since: 2020}]->(p2)
p1: (Person: {city: Oslo, name: Alice})
p2: (Person: {name: Bob})
```

### What you must do today

Several parts of this API are rough in 0.18.2 (each behaviour below was checked on that release).
This is what to do about each.

- **Always annotate the label.**
  Without `vertexLabel` (or `edgeLabel`) the label is the literal `placeholder`, not the type name.
- **Always annotate the edge id.**
  Without `edgeId` every edge gets the id `defaultEdgeId`, so two edges collide.
  Name both incident vertices' labels with `outVertexLabel` and `inVertexLabel`; omitting them is an error
  (`no out-vertex label`).
- **Property values are strings with `examplePgSchema`.**
  A record with, say, an `int32` field fails to encode (`expected=string, actual=30:int32`).
  For other value types you have to write your own `hydra.pg.mapping.Schema`, whose coders map Hydra types and terms
  to your id and property-value types; there is no ready-made typed schema.
- **The derived schema has no value types.**
  With `examplePgSchema` a property type carries only a key and a `required` flag (the value type is `Void` in Java
  and `None` in Python).
- **Pass placeholders for arguments you do not use.**
  `elementCoder` and `typeApplicationTermToPropertyGraph` take the vertex-id type, the edge-id type, and an inference
  context.
  With `examplePgSchema` none of them is used: pass `(Void) null` in Java and `None` in Python.
- **Optional values use host-specific wrappers.**
  The first argument of `elementCoder` is an optional parent: `Optional.none()` in Java and `NONE_`
  (from `hydra.core.overlay.python.dsl.python`) in Python; plain `None` fails with `Unsupported Direction`.
- **Java needs casts.**
  `ElementTypeTree`, `ElementType` and `Element` are unions, so you test the variant with `instanceof` and cast.
- **There is no helper for "type to schema".**
  `elementCoder` is the only route, and it returns an adapter whose `target` is the schema element.

None of these is a promise of how the API will look later; the encoding is being specified and reviewed
([#938](https://github.com/CategoricalData/hydra/issues/938)).

### Limits

- Only the annotation style shown here is covered.
  A vertex can also carry `outEdgeLabel` / `inEdgeLabel` fields that declare edges from inside the vertex record.
- The schema output lists the edge's endpoint labels but not the vertex types as dependencies; encode each vertex type
  separately, as the program does.
- GraphSON output is not covered yet.

## 2. RDF and SHACL

The SHACL coder (`hydra.rdf.shacl.coder`) does two jobs:

- `shaclCoder` turns the type definitions of a **module** into a SHACL shapes graph.
- `encodeTerm` turns a **term** into RDF descriptions that conform to those shapes.

Both results go through `hydra.rdf.serde`, which writes N-Triples (the only RDF output format; there is no parser).

The program defines a `Person` record with a required `name` and an optional `age`,
encodes its type as shapes, and encodes one value as RDF.

### Java

```java
import hydra.core.Lexical;
import hydra.core.model.Name;
import hydra.core.model.Term;
import hydra.core.model.Type;
import hydra.core.overlay.java.dsl.Terms;
import hydra.core.overlay.java.dsl.Types;
import hydra.core.overlay.java.util.Optional;
import hydra.core.packaging.Definition;
import hydra.core.packaging.Module;
import hydra.core.packaging.ModuleName;
import hydra.core.packaging.TypeDefinition;
import hydra.rdf.syntax.Iri;
import hydra.rdf.syntax.Resource;

import java.util.List;

public class RdfExample {
    public static void main(String[] args) {
        // A Person record with a required name and an optional age.
        Type person = Types.record(
            Types.field("name", Types.string()),
            Types.field("age", Types.optional(Types.int32())));
        Module module = new Module(
            new ModuleName("example.people"), Optional.none(), List.of(),
            List.of(new Definition.Type(
                new TypeDefinition(new Name("example.people.Person"), Optional.none(), Types.mono(person)))));

        // Hydra types to SHACL shapes
        var shapes = hydra.rdf.shacl.Coder.shaclCoder(module, 0, Lexical.emptyGraph())
            .getOrThrow(e -> new RuntimeException(e.toString()));
        System.out.println(hydra.rdf.ShaclRdf.shapesGraphToNtriples(shapes.first));

        // Hydra data to RDF
        Term alice = Terms.record("example.people.Person",
            Terms.field("name", Terms.string("Alice")),
            Terms.field("age", Terms.just(Terms.int32(30))));
        Resource subject = new Resource.Iri(new Iri("urn:example:alice"));
        var descriptions = hydra.rdf.shacl.Coder.encodeTerm(subject, alice, 0, Lexical.emptyGraph())
            .getOrThrow(e -> new RuntimeException(e.toString()));
        System.out.println(hydra.rdf.Serde.rdfGraphToNtriples(hydra.rdf.Utils.descriptionsToGraph(descriptions.first)));
    }
}
```

### Output (Java)

The first 16 lines are the shapes and the last 3 are the data, in the order printed.
Shapes come out as one node shape per type (`Person`) and one property shape per field:

```
<urn:example.people#personAge> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/ns/shacl#PropertyShape> .
<urn:example.people#personAge> <http://www.w3.org/ns/shacl#datatype> <http://www.w3.org/2001/XMLSchema#int> .
<urn:example.people#personAge> <http://www.w3.org/ns/shacl#maxCount> "1"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personAge> <http://www.w3.org/ns/shacl#minCount> "0"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personAge> <http://www.w3.org/ns/shacl#order> "1"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personAge> <http://www.w3.org/ns/shacl#path> <urn:example.people#personAge> .
<urn:example.people#personName> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/ns/shacl#PropertyShape> .
<urn:example.people#personName> <http://www.w3.org/ns/shacl#datatype> <http://www.w3.org/2001/XMLSchema#string> .
<urn:example.people#personName> <http://www.w3.org/ns/shacl#maxCount> "1"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personName> <http://www.w3.org/ns/shacl#minCount> "1"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personName> <http://www.w3.org/ns/shacl#order> "0"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personName> <http://www.w3.org/ns/shacl#path> <urn:example.people#personName> .
<urn:example.people.Person> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/ns/shacl#NodeShape> .
<urn:example.people.Person> <http://www.w3.org/ns/shacl#property> <urn:example.people#personAge> .
<urn:example.people.Person> <http://www.w3.org/ns/shacl#property> <urn:example.people#personName> .
<urn:example.people.Person> <http://www.w3.org/ns/shacl#targetClass> <urn:example.people.Person> .
<urn:example:alice> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <urn:example.people.Person> .
<urn:example:alice> <urn:example.people#personAge> "30"^^<http://www.w3.org/2001/XMLSchema#int> .
<urn:example:alice> <urn:example.people#personName> "Alice"^^<http://www.w3.org/2001/XMLSchema#string> .
```

How to read it:

- The shape for a type is `urn:<full type name>`, and it is also the `sh:targetClass`.
- A field's property IRI is `urn:<module>#<decapitalized type name><Capitalized field name>`
  (here `urn:example.people#personName`), and the property shape and the data triple use the same IRI.
- `name` is `minCount 1`, `maxCount 1`; the optional `age` is `minCount 0`, `maxCount 1`.
- A data node gets an `rdf:type` triple naming its type.
  Strings are typed `xsd:string` and an `int32` is `xsd:int`.

### Python (data to RDF)

This program prints the same three data triples as the Java program:

```python
import hydra.core.lexical as lexical
import hydra.core.model as m
import hydra.rdf.serde as serde
import hydra.rdf.shacl.coder as coder
import hydra.rdf.syntax as rdf
import hydra.rdf.utils as rdf_utils
from hydra.core.overlay.python.dsl import terms as terms

alice = terms.record(m.Name("example.people.Person"), [
    terms.field("name", terms.string("Alice")),
    terms.field("age", terms.just(terms.int32(30)))])
subject = rdf.ResourceIri(rdf.Iri("urn:example:alice"))
result = coder.encode_term(subject, alice, 0, lexical.empty_graph())
descriptions, _ = result.value
print(serde.rdf_graph_to_ntriples(rdf_utils.descriptions_to_graph(descriptions)))
```

```
<urn:example:alice> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <urn:example.people.Person> .
<urn:example:alice> <urn:example.people#personAge> "30"^^<http://www.w3.org/2001/XMLSchema#int> .
<urn:example:alice> <urn:example.people#personName> "Alice"^^<http://www.w3.org/2001/XMLSchema#string> .
```

### Python (types to shapes)

This program prints the same 16 lines of shapes as the Java program.
It fails on 0.18.1 (the wheel cannot order the constraints of a shape), so use 0.18.2 or later.

```python
import hydra.core.lexical as lexical
import hydra.core.model as m
import hydra.core.packaging as pk
import hydra.rdf.shacl.coder as coder
import hydra.rdf.shacl_rdf as shacl_rdf
from hydra.core.overlay.python.dsl import types as t
from hydra.core.overlay.python.dsl.python import NONE_
from hydra.core.overlay.python.util import ConsList

# A Person record with a required name and an optional age.
person = t.record([t.field("name", t.string()), t.field("age", t.optional(t.int32()))])
module = pk.Module(
    pk.ModuleName("example.people"), NONE_, ConsList.of(),
    ConsList.of(pk.DefinitionType(pk.TypeDefinition(m.Name("example.people.Person"), NONE_, t.mono(person)))))

# Hydra types to SHACL shapes
shapes, _ = coder.shacl_coder(module, 0, lexical.empty_graph()).value
print(shacl_rdf.shapes_graph_to_ntriples(shapes))
```

```
<urn:example.people#personAge> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/ns/shacl#PropertyShape> .
<urn:example.people#personAge> <http://www.w3.org/ns/shacl#datatype> <http://www.w3.org/2001/XMLSchema#int> .
<urn:example.people#personAge> <http://www.w3.org/ns/shacl#maxCount> "1"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personAge> <http://www.w3.org/ns/shacl#minCount> "0"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personAge> <http://www.w3.org/ns/shacl#order> "1"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personAge> <http://www.w3.org/ns/shacl#path> <urn:example.people#personAge> .
<urn:example.people#personName> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/ns/shacl#PropertyShape> .
<urn:example.people#personName> <http://www.w3.org/ns/shacl#datatype> <http://www.w3.org/2001/XMLSchema#string> .
<urn:example.people#personName> <http://www.w3.org/ns/shacl#maxCount> "1"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personName> <http://www.w3.org/ns/shacl#minCount> "1"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personName> <http://www.w3.org/ns/shacl#order> "0"^^<http://www.w3.org/2001/XMLSchema#integer> .
<urn:example.people#personName> <http://www.w3.org/ns/shacl#path> <urn:example.people#personName> .
<urn:example.people.Person> <http://www.w3.org/1999/02/22-rdf-syntax-ns#type> <http://www.w3.org/ns/shacl#NodeShape> .
<urn:example.people.Person> <http://www.w3.org/ns/shacl#property> <urn:example.people#personAge> .
<urn:example.people.Person> <http://www.w3.org/ns/shacl#property> <urn:example.people#personName> .
<urn:example.people.Person> <http://www.w3.org/ns/shacl#targetClass> <urn:example.people.Person> .
```

### Limits

The encoding is the one described in the RDF specification (`docs/specification/rdf-shacl-encoding.md`, in progress
under #940).
What matters when you write your first program:

- **Some terms cannot be encoded.**
  Lambdas, applications, `let`, projections, cases, variables, `either` and `pair` terms are rejected with an error,
  even though the `either` and `pair` *types* encode (as unconstrained properties).
- **Map keys must be strings**, and a key `k` becomes the predicate `urn:key:k` without IRI escaping,
  so a key containing a space or `<>` produces an invalid IRI.
- **A set has no node of its own.**
  Its elements become several objects of the field's property.
- **Unions** use `sh:xone` over one-property shapes: the node's `rdf:type` is the union type, and the variant is the
  property that is present.
  A variant with a unit payload, a `none`, or an empty set is written as a typed marker node.
- **A newtype** (wrap) is encoded as a record with one field, `value`.
- **Shapes are open** (no `sh:closed`), and they are not polymorphic: a `forall` is erased and an applied type `F x`
  is encoded as `F`.
- **Property IRIs can collide.**
  Distinct (type, field) pairs can map to the same IRI after the capitalization changes.
- **Some types make `shaclCoder` fail for the whole module:** function types, `void`, and a top-level `optional` type.

## Next steps

- The wiki [Property graphs](https://github.com/CategoricalData/hydra/wiki/Property-graphs) and
  [RDF](https://github.com/CategoricalData/hydra/wiki/RDF) pages give the design background.
- The [shacl demo](../demos/shacl/README.md) generates shapes for the whole Hydra kernel and validates the encoded
  data with pyshacl; the [genpg demo](../demos/genpg/README.md) builds a property graph from CSV tables.
- To validate a graph against a schema, see [Construct a schema and validate a graph](getting-started.md#java).
