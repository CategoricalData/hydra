# Getting started with Hydra (for library users)

This guide is for developers who want to **use Hydra as a library** from their own project.
It is not for contributors extending the Hydra kernel — for that, see
[Adding new type and term constructors to Hydra Core](recipes/extending-hydra-core.md)
and the [DSL guides](dsl-guide.md).

Hydra is a translingual data and computation framework based on the LambdaGraph data model.
For library users the common use cases are:

- **Typed property-graph construction and validation** (TinkerPop, Neo4j, Neptune)
- **Encoding Hydra types and data as property graphs or as SHACL/RDF**
  (see [Property-graph and RDF/SHACL encodings](encodings-getting-started.md))
- **Schema-driven coders** between Avro, Protobuf, JSON Schema, GraphQL, PDL, RDF, etc.
- **Code generation** of typed data structures from Hydra modules into Java / Python / Scala / TypeScript / Lisp
  dialects

The library shape is the same on every host: depend on the package, import what you need, call functions.
There is no CLI to invoke; you are integrating Hydra into your own application.

> **Reference project.** A real downstream consumer lives outside this repo and is a good place to learn from:
> [HydraPop](https://github.com/CategoricalData/HydraPop) (Java + Python, TinkerPop validation).
> It currently builds against Hydra 0.17.3, so some names in it differ from the 0.18 examples below.

---

## Java

Hydra publishes one Maven artifact per package.
Pick the ones you need; coordinates are under group `net.fortytwo.hydra.java`, all at the same version.

Host-specific integrations (the Java rdf4j binding, ANTLR-based Cypher/openGQL parsers, TinkerPop/Gremlin
bridges, and the Java PG DSL builders) are not separate artifacts — they ship inside the corresponding
package's jar via the overlay system (see [docs/overlays.md](overlays.md) and the
["Host-native overlays" section of the root README](../README.md#host-native-overlays)).

| ArtifactId | Contains |
|---|---|
| `hydra-kernel` | Core types (`Literal`, `Type`, `Term`), `hydra.core.print.*`, `hydra.core.validate.model`, `hydra.core.error.model`, library stdlib. The minimum dependency. |
| `hydra-pg` | Property-graph model (`hydra.pg.model.*`), validation (`hydra.pg.validate.model`), errors (`hydra.pg.error.model`); the Java fluent builders in `hydra.pg.overlay.java.dsl.*` (from `overlay/java/hydra-pg`); a Neo4j-aligned model (`hydra.pg.neo4j.model`) with client-side validation (`hydra.pg.validate.neo4j`) and a `hydra.pg.model` ↔ Neo4j mapping; ANTLR-based openCypher/GQL parsers producing `hydra.pg.query.*`; and the TinkerPop/Gremlin bridge. |
| `hydra-rdf` | RDF 1.1 model, SHACL, OWL 2, ShEx, and XML Schema syntax models; N-Triples serialization; the rdf4j binding (from `overlay/java/hydra-rdf`) for external I/O via Eclipse rdf4j Rio. |
| `hydra-java`, `hydra-python`, `hydra-scala`, `hydra-haskell`, `hydra-lisp`, `hydra-typescript` | Per-language coder packages. Depend on these if your code needs to generate code in that target. (Rocq, WASM, and Go coders are not currently published — Rocq and WASM are in progress; Go is a "head bud": kernel generation works, but the Go runtime is incomplete. See the [Implementations](../README.md#implementations) table.) |

### Gradle

```gradle
dependencies {
    implementation 'net.fortytwo.hydra.java:hydra-kernel:0.18.1'
    implementation 'net.fortytwo.hydra.java:hydra-pg:0.18.1'
}
```

### Maven

```xml
<dependencies>
  <dependency>
    <groupId>net.fortytwo.hydra.java</groupId>
    <artifactId>hydra-kernel</artifactId>
    <version>0.18.1</version>
  </dependency>
  <dependency>
    <groupId>net.fortytwo.hydra.java</groupId>
    <artifactId>hydra-pg</artifactId>
    <version>0.18.1</version>
  </dependency>
</dependencies>
```

The `hydra-kernel` jar bundles the kernel JSON modules as a classpath resource (#786), so Java downstream projects
can load the kernel without a separate download; see
[downstream-codegen.md](recipes/downstream-codegen.md).

> Earlier releases (0.13, 0.14) shipped a single rolled-up `hydra-ext` Java artifact.
> That bundle is no longer published for Java in 0.15+, and Java artifacts for 0.16 and earlier live under the
> older `net.fortytwo.hydra` group.
> Downstream projects on 0.14 will need to switch to the per-package artifacts when they upgrade.

### Construct a schema and validate a graph

The Java DSL helpers in `hydra.pg.overlay.java.dsl.Graphs` provide fluent builders for schemas and graphs,
and `hydra.pg.validate.Model.validateGraph` checks a graph against a schema.
This complete program needs only the `hydra-kernel` and `hydra-pg` artifacts:

```java
import hydra.core.model.Literal;
import hydra.core.model.LiteralType;
import hydra.core.overlay.java.dsl.LiteralTypes;
import hydra.core.overlay.java.dsl.Literals;
import hydra.core.overlay.java.util.Optional;
import hydra.core.validation.ValidationResult;
import hydra.pg.error.model.InvalidGraphError;
import hydra.pg.error.model.InvalidValueError;
import hydra.pg.model.Graph;
import hydra.pg.model.GraphSchema;
import hydra.pg.overlay.java.dsl.Graphs;

import java.util.Collections;
import java.util.List;

public class ValidateExample {
    public static void main(String[] args) {
        // Property types take a key, a type, and whether the property is required.
        GraphSchema<LiteralType> schema = Graphs.schema(
            List.of(
                Graphs.vertexType("Person", LiteralTypes.string())
                    .property("name", LiteralTypes.string(), true)
                    .property("age", LiteralTypes.int32(), false)
                    .build()),
            List.of(
                Graphs.edgeType("knows", LiteralTypes.string(), "Person", "Person")
                    .build()));

        Graph<Literal> graph = Graphs.graph(
            List.of(
                Graphs.<Literal>vertex("Person", Literals.string("p1"))
                    .property("name", Literals.string("Alice"))
                    .property("age", Literals.int32(30))
                    .build(),
                Graphs.<Literal>vertex("Person", Literals.string("p2"))
                    .property("name", Literals.string("Bob"))
                    .property("age", Literals.int32(28))
                    .build()),
            List.of(
                Graphs.<Literal>edge("knows", Literals.string("e1"), Literals.string("p1"), Literals.string("p2"))
                    .build()));

        // The caller supplies the value checker; this one wraps the kernel's literal type check.
        ValidationResult<InvalidGraphError<Literal>> result = hydra.pg.validate.Model.validateGraph(
            hydra.pg.validate.Model.defaultPgProfile(),
            new ValidationResult<>(Collections.emptyList(), Collections.emptyList()),
            (LiteralType type) -> (Literal value) ->
                hydra.core.validate.Model.checkLiteral(type, value).isGiven()
                    ? Optional.given(new InvalidValueError(
                        hydra.core.print.Model.literalType(type), hydra.core.print.Model.literal(value)))
                    : Optional.<InvalidValueError>none(),
            schema,
            graph);

        System.out.println(result.errors.isEmpty() ? "VALID" : "INVALID: " + result.errors.get(0));
    }
}
```

This prints `VALID`.
Change Bob's age to `Literals.string("28")` and it prints an `INVALID` result naming vertex `p2` and property `age`.
The default profile stops at the first error; `result.errors` holds the typed `InvalidGraphError` findings.

---

## Python

Hydra publishes one Python distribution per Hydra package.
`hydra-kernel`, `hydra-pg`, `hydra-rdf`, and `hydra-python` are on both PyPI and conda-forge;
`hydra-build` and `hydra-ext` are on PyPI only.
All of them require Python 3.12 or newer.

### pip

```bash
pip install hydra-kernel hydra-pg
```

### conda

```bash
conda install -c conda-forge hydra-kernel hydra-pg
```

After install, the packages expose `hydra.core.model`, `hydra.pg.model`, `hydra.core.validate.model`,
`hydra.pg.validate.model`,
`hydra.core.print.model`, `hydra.core.error.model`, `hydra.pg.error.model`, etc.

### Check a literal type

The DSL helpers in `hydra.core.overlay.python.dsl.literal_types` and `hydra.core.overlay.python.dsl.literals`
provide convenience constructors:

```python
from hydra.core.overlay.python.dsl import literal_types, literals
from hydra.core.validate.model import check_literal
from hydra.core.overlay.python.lib.optionals import is_given

# Type mismatch returns Given(InvalidLiteralError(...)) -- typed error, not a string
result = check_literal(literal_types.string(), literals.int32(42))
assert is_given(result)
```

### Construct a schema and validate a graph

There is no fluent builder DSL for property graphs in Python yet, so this example builds the `hydra.pg.model`
records directly.
It is the same schema, graph, and validation call as the Java example above:

```python
from hydra.core.overlay.python.dsl import literal_types as lt, literals as lit
from hydra.core.overlay.python.dsl.python import NONE_
from hydra.core.overlay.python.lib import maps
from hydra.core.overlay.python.lib.optionals import given, is_given
from hydra.core.overlay.python.util import ConsList
from hydra.core.validation import ValidationResult
import hydra.core.print.model as printer
import hydra.core.validate.model as core_validate
import hydra.pg.validate.model as pg_validate
from hydra.pg.error.model import InvalidValueError
from hydra.pg.model import (Edge, EdgeLabel, EdgeType, Graph, GraphSchema, PropertyKey, PropertyType,
                            Vertex, VertexLabel, VertexType)

def vertex_type(label, props):
    return VertexType(VertexLabel(label), lt.string(),
                      ConsList.of(*[PropertyType(PropertyKey(k), t, required) for k, t, required in props]))

def vertex(label, id_, props):
    return Vertex(VertexLabel(label), lit.string(id_),
                  maps.from_list([(PropertyKey(k), v) for k, v in props]))

schema = GraphSchema(
    maps.from_list([(VertexLabel("Person"),
                     vertex_type("Person", [("name", lt.string(), True), ("age", lt.int32(), False)]))]),
    maps.from_list([(EdgeLabel("knows"),
                     EdgeType(EdgeLabel("knows"), lt.string(), VertexLabel("Person"), VertexLabel("Person"),
                              ConsList.of()))]))

vertices = [vertex("Person", "p1", [("name", lit.string("Alice")), ("age", lit.int32(30))]),
            vertex("Person", "p2", [("name", lit.string("Bob")), ("age", lit.int32(28))])]
edge = Edge(EdgeLabel("knows"), lit.string("e1"), lit.string("p1"), lit.string("p2"), maps.from_list([]))
graph = Graph(maps.from_list([(v.id, v) for v in vertices]), maps.from_list([(edge.id, edge)]))

# The caller supplies the value checker; this one wraps the kernel's literal type check.
def check_value(typ, value):
    if is_given(core_validate.check_literal(typ, value)):
        return given(InvalidValueError(printer.literal_type(typ), printer.literal(value)))
    return NONE_

result = pg_validate.validate_graph(pg_validate.default_pg_profile(),
                                    ValidationResult(ConsList.of(), ConsList.of()),
                                    check_value, schema, graph)
print("VALID" if not result.errors else f"INVALID: {result.errors[0]}")
```

To derive a schema and graph from Hydra types and data instead of building them by hand, see
[Property-graph and RDF/SHACL encodings](encodings-getting-started.md).

To validate a live TinkerPop graph instead, see [HydraPop](https://github.com/CategoricalData/HydraPop),
which bridges Gremlin graphs to `hydra.pg.model` in both Java and Python.

### Local install from the repo

For active development against an unreleased version, work directly in the repo.
The generated Python sources under `dist/python/` are not checked in, so generate them first;
this needs the [contributor toolchain](contributor-setup.md):

```bash
git clone https://github.com/CategoricalData/hydra
cd hydra
bin/sync-python.sh
cd heads/python
uv sync
```

The `pyproject.toml` declares `dist/python/<pkg>/src/main/python` paths under `pytest.ini_options.pythonpath`,
so `uv run pytest` from `heads/python` can import all the kernel modules.

---

## Haskell

Hydra's Haskell packages are on [Hackage](https://hackage.haskell.org/package/hydra-kernel), one per Hydra package.
`hydra-kernel` holds the kernel modules (`Hydra.Core.*`); the `hydra` umbrella package re-exports the kernel API
from a single `Hydra` module and adds the Haskell coder.
Depend on `hydra-kernel` directly when you import kernel modules by name, as below.
Hydra's packages are not in Stackage, so a stack project lists them under `extra-deps`;
the resolver Hydra itself builds with is a known-good choice:

```yaml
# stack.yaml
resolver: lts-24.7
extra-deps:
  - hydra-kernel-0.18.1
```

```yaml
# package.yaml
dependencies:
  - base
  - hydra-kernel
```

### Check a literal type

```haskell
import qualified Hydra.Core.Model as Core
import qualified Hydra.Core.Validate.Model as Validate

main :: IO ()
main = case Validate.checkLiteral Core.LiteralTypeString (Core.LiteralString "hello") of
  Nothing  -> putStrLn "match"
  Just err -> print err  -- typed InvalidLiteralError
```

---

## TypeScript

Hydra publishes `hydra-kernel`, `hydra-build`, `hydra-typescript`, `hydra-pg`, and `hydra-rdf` to
[npm](https://www.npmjs.com/package/hydra-kernel). The packages are ESM (`"type": "module"`)
with TypeScript type declarations included.

```bash
npm install hydra-kernel
```

**All Hydra TypeScript packages are subpath-only: none has a root (`.`) export.** Each is a namespace
package spanning many modules with no single umbrella. Import specific submodules by subpath, e.g.
`import { ... } from "hydra-rdf/dist/hydra/rdf/syntax.js"`. A bare `import "hydra-rdf"` (or
`import "hydra-kernel"`) fails by design, with Node's standard "No exports main defined" error.

> **Design note (do not "fix" by adding a root export).** It is tempting to give a package a root
> export by pointing `.` at one module (e.g. hydra-kernel → `hydra/core/model`). Do not — that is a
> misleading easy fix: it privileges one arbitrary module as *the* entry point when these packages
> deliberately have no single umbrella. A principled root export would re-export symbols from *many*
> modules at once while resolving the cross-module name collisions that arise (e.g. hydra-pg has
> multiple `model`/`coder`/`syntax` modules in different subdirectories). Until such a collision-safe
> aggregate entry is designed, all packages remain uniformly subpath-only. See #600.

### Check a literal type

Kernel types are plain tagged unions in TypeScript, so values can be constructed as object
literals:

```typescript
import { checkLiteral } from "hydra-kernel/dist/hydra/core/validate/model.js";
import { isGiven } from "hydra-kernel/dist/hydra/core/runtime.js";

const expected = { tag: "string" };
const value = { tag: "integer", value: { tag: "int32", value: 42 } };

// Type mismatch returns Given(TypeMismatch(...)) -- typed error, not a string
const result = checkLiteral(expected, value);
console.log(isGiven(result)); // true
```

---

## Scala

Hydra publishes per-package Maven artifacts for Scala 3 under group `net.fortytwo.hydra.scala`
(artifact ids carry sbt's `_3` cross-version suffix). In an sbt project:

```scala
libraryDependencies += "net.fortytwo.hydra.scala" %% "hydra-kernel" % "0.18.1"
```

The kernel modules have the same `hydra.*` shape as on the other hosts (`hydra.core.model`,
`hydra.core.validate.model`, and so on). For writing Hydra programs and domain models in Scala,
see the [Scala DSL guide](dsl-guide-scala.md).

---

## Lisp dialects (Clojure, Common Lisp, Emacs Lisp, Scheme)

The four Lisp targets are complete implementations but are not yet published to a package
registry (e.g. Clojars).
To use one, clone the repository and generate its `dist/<dialect>/` tree (for example with `bin/sync-clojure.sh`),
which needs the [contributor toolchain](contributor-setup.md); generated trees are not checked in.
See [packages/hydra-lisp/README.md](../packages/hydra-lisp/README.md) for build and test
instructions per dialect.

---

## Comparing strings the Hydra way

Hydra orders strings by Unicode code point
([ordering and equality](specification/ordering-and-equality.md)), and that order decides how sets and maps
iterate and print.
Several host languages order strings differently by default: Java, Scala, TypeScript and the JVM Lisps compare
UTF-16 code units, which disagrees with code point order for a character above U+FFFF against one in U+E000-FFFF
(for example U+1F600 against U+FF5E).
Python compares by code point natively.

If your own code must agree with Hydra's order, do not use the host's native string comparison or sorted collections
(`String.compareTo`, `TreeMap<String, ...>`, `Collections.sort`, JavaScript `<`, `sort()`).
Use Hydra's own comparison instead:

- **Java:** `hydra.core.overlay.java.util.Comparing.compare(a, b)`, or `compareStringsByCodePoint` for strings;
  `PersistentMap` and `PersistentSet` already order by it.
- **Scala:** `hydra.core.overlay.scala.lib.ordering.compare` (or `lt`, `gt`, ...).
- **Python:** native `<` and `sorted` already agree.
- **TypeScript, Lisp dialects:** no public comparator is documented yet (tracked in the #981 follow-ups).

## What's in `hydra.*`?

A handful of module names you'll touch most often as a library user:

| Module name | Contents |
|---|---|
| `hydra.core.model` | The kernel types: `Literal`, `LiteralType`, `Term`, `Type`, `Name`, etc. |
| `hydra.core.print.model` | Pretty-printers for literals, types, terms. |
| `hydra.core.validate.model` | Validators that return typed errors (e.g. `checkLiteral`, `checkTerm`). |
| `hydra.core.error.model` | The `InvalidTermError` / `InvalidTypeError` / `InvalidLiteralError` union types. |
| `hydra.pg.model` | Property-graph schema and value types (`GraphSchema`, `Graph`, `Vertex`, `Edge`). |
| `hydra.pg.overlay.java.dsl` | Fluent builders for constructing schemas and graphs (Java only at present; in Python, construct the `hydra.pg.model` records directly). |
| `hydra.pg.validate.model` | Property-graph validation against a schema. |
| `hydra.pg.error.model` | Property-graph validation errors. |
| `hydra.core.lib.maps`, `hydra.core.lib.lists`, etc. | Stdlib-style helpers, generic over host stdlib. |
| `hydra.core.overlay.java.util.Either` (Java) | Functional-style result wrapper; hand-written overlay type, not generated. Haskell uses native `Either`. |
| `hydra.core.reflect` | Runtime reflection on the kernel types (`literalType`, `literalVariant`, etc.). |

The full primitive lexicon is in
[`docs/hydra-lexicon.txt`](https://github.com/CategoricalData/hydra/blob/main/docs/hydra-lexicon.txt)
(~290 primitives with their type signatures, organized into 21 `hydra.core.lib.<sub>` module names).

---

## Next steps

- **Construct a typed schema**: see the per-language DSL guides ([Java](dsl-guide-java.md),
  [Python](dsl-guide-python.md), [Scala](dsl-guide-scala.md), [Haskell](dsl-guide.md)).
- **Encode types and data as property graphs or SHACL/RDF**: see
  [Property-graph and RDF/SHACL encodings](encodings-getting-started.md).
- **Convert schemas between formats**: see the coder documentation in `hydra-ext` (Avro ↔ Protobuf ↔ JSON Schema ↔
  GraphQL, etc.).
- **Generate code from a schema**: see [Generating code with Hydra](recipes/code-generation.md).
- **Reference project**: [HydraPop](https://github.com/CategoricalData/HydraPop) — TinkerPop validation, Java + Python.
