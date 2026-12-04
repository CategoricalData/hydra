# Hydra graphs demo

This demo takes a domain ontology (a set of Hydra type modules) and some domain data, and maps both into two
kinds of graph:

- **RDF with SHACL**: the types become SHACL shapes, the data becomes RDF, and pyshacl checks that the data
  conforms to the shapes.
- **Property graphs**: the data becomes a property graph (via `hydra.pg.subtermGraph`), written as GraphSON.
  You load it into TinkerGraph (Gremlin Server) and explore it in [gdotv](https://gdotv.com/).

Then it applies **the same mappings to Hydra itself**.
The kernel has an ontology (its type modules, such as `hydra.core.model` with `Term` and `Type`), and the kernel
is itself data (its modules, as values of `hydra.core.packaging.Module`).

Everything runs on the **published Hydra 0.18.1 packages** from PyPI.
There is no checkout build and no Haskell.
The kernel's modules come from the JSON bundled in the `hydra-kernel` package.

## Versions

| Component | Version | Notes |
|-----------|---------|-------|
| `hydra-kernel`, `hydra-python`, `hydra-pg`, `hydra-rdf` | 0.18.1 | PyPI, pinned in `requirements.txt` |
| Python | ≥ 3.12 | tested with 3.12.13 |
| `pyshacl` / `rdflib` | 0.40.2 / 7.6.0 | pinned in `requirements.txt` |
| Apache TinkerPop Gremlin Server (TinkerGraph) | 3.7.3 | downloaded by `bin/gremlin-server.sh` |
| Java (for Gremlin Server) | 11 or 17 | tested with 11.0.32 |

## Demo walkthrough

Run these from `demos/hydra-graphs/`.
Each step is a separate script, so you can drive the demo live.
Output goes to `output/<domain>/` (or `output/kernel/`).

### 0. Setup (once)

```bash
bin/setup.sh            # creates .venv with the pinned packages
```

### Part 1: a domain

The placeholder domain is a small library catalog in `domain/library/`:

- `model.hydra`: the ontology, with the types `Author`, `Genre` (a union), `Book` and `Library`.
- `data.hydra`: the data, with authors, books and a library. A book's `author = leGuin` *references* another
  data term.

**Show:** the two `.hydra` files. They are ordinary Hydra modules in the 0.18.1 textual syntax.

```bash
bin/types-to-shacl.sh   # 1. types -> SHACL shapes        (output/library/shapes.nt)
bin/data-to-rdf.sh      # 2. data  -> RDF                 (output/library/data.nt)
bin/validate.sh         # 3. pyshacl: data vs. shapes     -> Conforms: True
bin/validate.sh --invalid   #  ... a deliberately broken copy -> Conforms: False, with the violations listed
bin/data-to-graphson.sh # 4. data  -> property graph      (output/library/graph.jsonl)
```

**Show:**

- `shapes.nt`. Each record type is an `sh:NodeShape` with one `sh:property` per field (datatype and
  cardinality). A union is an `sh:xone`.
- `data.nt`. Each data term is a typed resource; its fields are triples.
- The validation reports: green for the generated data, and red for the broken copy, which shows what was removed
  or retyped.

Then serve the property graph and open it in gdotv:

```bash
bin/gremlin-server.sh output/library/graph.jsonl     # foreground; Ctrl-C to stop
```

The server listens on `ws://localhost:8182/gremlin` and logs `hydra-graphs: loaded 19 vertices, 19 edges`.
In gdotv, create a new connection of type **Gremlin Server**: host `localhost`, port `8182`, no SSL, no
authentication.
Then run, for example:

```groovy
g.V()                                                        // the whole graph: 19 vertices
g.V().hasLabel('Book').out('author').values('name')          // who wrote what
g.V().has('name', 'Town Library').out('books').out('listElement').values('title')
```

**Show:** vertices are labeled by type (`Book`, `Author`, `list<Book>`, ...).
Edges are either *containment* (a record's field, a list's elements) or *references* (`author` points at the
`Author` vertex, so Le Guin's two books share one author vertex).

### Part 2: Hydra itself

Run the same four steps with `--kernel`:

```bash
bin/types-to-shacl.sh --kernel     # hydra.core.model's types -> 34 SHACL shapes
bin/data-to-rdf.sh --kernel        # the hydra.core.model module, as data -> RDF
bin/validate.sh --kernel           # -> Conforms: True
bin/data-to-graphson.sh --kernel   # the module as a property graph: 733 vertices, 828 edges
bin/gremlin-server.sh output/kernel/graph.jsonl
```

**Show:**

- `shapes.nt`, which now contains `hydra.core.model.Type`, `Term`, `Literal`, and so on. Hydra's own type system,
  as SHACL.
- In gdotv, the module `hydra.core.model` as a graph: a `Module` vertex, its definitions, and each type's
  structure (records, fields, field types).
  Wherever a type refers to another type by name, a `refersTo` edge links the reference to that type's
  `TypeDefinition`, so the graph also shows how the kernel's types depend on each other.

```groovy
g.V().hasLabel('Module').out()                               // the module: its name, metadata, definitions
// the most-referenced types: Term (23), Type (21), Name (19), ...
g.V().hasLabel('Name').out('refersTo').out('name').values('wrapBody').groupCount().order(local).by(values, desc)
// the types that Term's definition uses directly
g.V().has('Name', 'wrapBody', 'hydra.core.model.Term').in('name').hasLabel('TypeDefinition').
  repeat(out().simplePath()).until(hasLabel('TypeDefinition')).out('name').values('wrapBody').dedup()
```

By default `--kernel` means `hydra.core.model`, which renders in gdotv in seconds.
`--modules NS,...` picks other kernel modules, and `--modules all` picks all 32 kernel modules that define types.
Use `all` for SHACL and RDF; it's too big to be useful in a viewer.
For all 32 modules, SHACL gives 296 shapes (39 types, such as function types, have no SHACL form) and RDF gives
18,447 triples. pyshacl reports `Conforms: True` after about two minutes:

```bash
bin/run-all.sh --kernel --modules all --out-dir output/kernel-all
```

### Bonus: a property graph schema from the types

```bash
bin/types-to-pg-schema.sh            # or --kernel; output/<name>/pg-schema.txt
```

This derives a property graph schema (`hydra.pg.model.GraphSchema`) from the ontology:
- each record type becomes a vertex type;
- fields with literal or enum values become its properties (`T?` marks an optional property);
- fields whose type is another record or union become edge types.

For the library:

```
(:Author {name: string, born: int32?})
(:Book {title: string, genre: Genre, year: int32, keywords: list<string>})
(:Library {name: string, city: string})
(:Book)-[:author]->(:Author)
(:Library)-[:books]->(:Book)
```

`pg-schema.hydra-term.txt` holds the same schema as a Hydra term, printed by the published encoders.
The derivation itself is demo code: the 0.18.1 packages have no mapping from types to a schema (that work is
#298).
It describes the domain as an application might model it.
That is a different view from the subterm graph written by `data-to-graphson.sh`, which has a vertex for every
nested value.

### Using another domain

Point the scripts at any directory of `.hydra` files:

```bash
bin/run-all.sh --domain path/to/my-domain          # steps 1-4; output in output/my-domain/
bin/gremlin-server.sh output/my-domain/graph.jsonl
```

Type modules form the ontology, and term modules form the data.
Give each data term a type signature (`term alice : Person = Person{...}`).
Write union values in the explicit form `inject(Genre){fantasy = unit}`: in 0.18.1 the `Genre{fantasy}`
shorthand is read as a record when the union is defined in another module.

## Dry-run checklist

Do this on the demo machine before the podcast:

1. `python3 --version` reports 3.12 or later, and `java -version` reports 11 or 17.
2. `bin/setup.sh` ends with `Ready:` and lists `hydra-* 0.18.1`.
3. `bin/run-all.sh` ends with `Conforms: True` and `19 GraphSON vertex lines`.
4. `bin/validate.sh --invalid` reports `Conforms: False` with 3 results.
5. `bin/run-all.sh --kernel` ends with `Conforms: True` and `733 GraphSON vertex lines`. It takes about a
   minute, so generate the kernel output ahead of time.
6. `bin/gremlin-server.sh output/library/graph.jsonl` logs `loaded 19 vertices, 19 edges`. The first run downloads
   Gremlin Server, so do this once with network access.
7. gdotv connects to `localhost:8182`, and `g.V()` shows the library graph. Stop the server (Ctrl-C), restart it
   with `output/kernel/graph.jsonl` (it logs `loaded 733 vertices, 828 edges`), reconnect, and check that the kernel
   graph renders.
8. If port 8182 is taken, stop whatever holds it (the port is fixed in `gremlin/gremlin-server.yaml`).

## How it works

`src/hydra_graphs.py` is the driver; the scripts call it.

| Step | Hydra functions (published packages) |
|------|--------------------------------------|
| read `.hydra` files | `hydra.core.parse.packaging.parse_modules` |
| read kernel modules | the JSON bundled in `hydra-kernel` (`hydra/hydra_kernel_json/`), via `hydra.core.json.decode` and `hydra.core.decode.packaging` |
| build the graph | `hydra.core.codegen.modules_to_graph` |
| types → SHACL | `hydra.rdf.shacl.coder.encode_type`, `hydra.rdf.shacl_rdf.shapes_graph_to_triples`, `hydra.rdf.serde` |
| data → RDF | `hydra.rdf.shacl.coder.encode_term` |
| data → property graph | `hydra.core.subterms.graph_to_term_graph`, `hydra.pg.subterm_graph.encode_term_graph` |
| property graph → GraphSON | `hydra.pg.graphson.utils.pg_elements_to_graphson`, `hydra.core.json.writer` |

For the kernel, each module is encoded as a `hydra.core.packaging.Module` value (`hydra.core.encode.packaging`).
Function bodies are replaced by their names, and type annotations (doc strings) are dropped, so the data is the
module's structure: its definitions and the types they define.

### Workarounds for the 0.18.1 packages

The driver includes small runtime workarounds, each commented in the code, for problems in the published 0.18.1
packages:

- **Python comparison of union values**: the structural comparator only knows the kernel's unions, so sorting a
  set of SHACL constraints fails. The driver registers the variant order of the hydra-rdf and hydra-pg unions.
- **`graph_to_term_graph`** looks up named types in the graph's `bound_types` rather than `schema_types`. The
  driver adds the schema types there.
- **SHACL coder**: unit values (enum variants) produce no triple, although the shapes require one. Decimal
  literals are not supported. The driver encodes unit as an empty typed resource and maps decimals to
  `xsd:decimal`.
- **N-Triples printing** recurses once per triple, so the driver prints triples one at a time.

`bin/validate.sh` runs pyshacl with `--max-depth 60` (set `SHACL_MAX_DEPTH` to change it), because the kernel's
shapes nest deeper than pyshacl's default allows.

It also makes some presentation choices:

- **Containment edges**: the 0.18.1 subterm-graph encoder emits edges only for references, so nested values
  would be disconnected. The driver adds an edge from each nested vertex's parent. `--no-containment` turns this
  off.
- **Labels**: vertices are labeled by type name rather than the printed structural type, and edge labels and
  property keys are the last step of the encoder's subterm path. `--raw-labels` keeps the encoder's own labels.
- **Type references**: `refersTo` edges from a type name to the definition of that type (see Part 2).
  `--no-resolve` turns this off.
- **Union shapes and pyshacl**: pyshacl treats a recursive check (e.g. a `Type` inside a `Type`) as passing, which
  breaks `sh:xone` for recursive unions. Each union branch gets a redundant `sh:minCount 1` guard, so only the
  matching branch passes. `--no-xone-guard` turns this off.

Pass these flags through the scripts, e.g. `bin/data-to-graphson.sh --raw-labels`.
