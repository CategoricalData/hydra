"""Hydra graphs demo driver: map a Hydra ontology and its data to SHACL, RDF and property graphs.

Runs entirely on the published Hydra packages (PyPI hydra-python, hydra-kernel, hydra-pg, hydra-rdf).

Inputs are either a domain directory of .hydra files (type modules = the ontology, term modules = the data),
or the Hydra kernel itself (--kernel), read from the JSON modules bundled in the hydra-kernel wheel.

Usage:
  python hydra_graphs.py shacl     (--domain DIR | --kernel) [--modules NS,...] --out FILE
  python hydra_graphs.py rdf       (--domain DIR | --kernel) [--modules NS,...] --out FILE
  python hydra_graphs.py graphson  (--domain DIR | --kernel) [--modules NS,...] --out FILE
  python hydra_graphs.py pg-schema (--domain DIR | --kernel) [--modules NS,...] --out FILE
  python hydra_graphs.py info      (--domain DIR | --kernel) [--modules NS,...]
"""

import argparse
import json
import os
import re
import sys
import threading
import time
import traceback
from decimal import Decimal

sys.setrecursionlimit(100000)

import hydra.core.decode.packaging as decode_packaging
import hydra.core.encode.packaging as encode_packaging
import hydra.core.json.decode as json_decode
import hydra.core.json.writer as json_writer
import hydra.core.model as core
import hydra.core.packaging as packaging
import hydra.core.print.model as print_core
import hydra.core.subterms as subterms
import hydra.pg.graphson.syntax as graphson_syntax
import hydra.pg.graphson.utils as graphson_utils
import hydra.pg.model as pg
import hydra.pg.subterm_graph as subterm_graph
import hydra.pg.utils as pg_utils
import hydra.rdf.serde as rdf_serde
import hydra.rdf.shacl.coder as shacl_coder
import hydra.rdf.shacl.model as shacl
import hydra.rdf.shacl_rdf as shacl_rdf
import hydra.rdf.syntax as rdf
import hydra.rdf.utils as rdf_utils
from hydra.core.bootstrap import types_by_name
from hydra.core.codegen import modules_to_graph
from hydra.core.graph import Graph
from hydra.core.json import model as json_model
from hydra.core.overlay.python.dsl.python import FrozenDict, Left, None_, Right
from hydra.core.overlay.python.sources.libraries import standard_library
from hydra.core.parse.packaging import parse_modules
from hydra.core.scoping import f_type_to_type_scheme
from hydra.core.strip import deannotate_type_recursive

import hydra.core.overlay.python.util._compare as _compare
import hydra.core.rewriting as rewriting

KERNEL_JSON_DIR = os.path.join(os.path.dirname(packaging.__file__), "..", "hydra_kernel_json")


def register_union_variant_orders(*modules):
    """Workaround for hydra-python 0.18.1: the structural comparator orders union variants only for kernel unions
    (Term, Type, Literal, ...), so a set holding two different variants of any other union (e.g. SHACL's
    PropertyShapeConstraint with both sh:minCount and sh:maxCount) fails with a TypeError when sorted.
    Register each union's declared variant order, read from the generated class's 'A | B | C' docstring."""
    for mod in modules:
        for cls in vars(mod).values():
            doc = getattr(cls, "__doc__", None) or ""
            if not isinstance(cls, type) or " | " not in doc:
                continue
            variants = tuple(v.strip() for v in doc.split("|"))
            if all(isinstance(vars(mod).get(v), type) for v in variants):
                family = mod.__name__ + "." + cls.__name__
                _compare._VARIANT_ORDER.setdefault(family, variants)
                for i, v in enumerate(variants):
                    _compare._VARIANT_FAMILY_AND_ORDINAL.setdefault(v, (family, i))


register_union_variant_orders(shacl, rdf, pg, graphson_syntax)


def patch_decimal_literals():
    """Workaround for hydra-rdf 0.18.1: neither the SHACL type encoder nor the RDF literal encoder has a case for
    Hydra's decimal literals (both raise TypeError). Map them to xsd:decimal."""
    encode_literal_type, encode_literal = shacl_coder.encode_literal_type, rdf_utils.encode_literal

    def encode_literal_type_with_decimal(lt):
        if isinstance(lt, core.LiteralTypeDecimal):
            return shacl_coder.common((shacl.CommonConstraintDatatype(rdf_utils.xml_schema_datatype_iri("decimal")),))
        return encode_literal_type(lt)

    def encode_literal_with_decimal(lit):
        if isinstance(lit, core.LiteralDecimal):
            return rdf.Literal(str(lit.value), rdf_utils.xml_schema_datatype_iri("decimal"), None_())
        return encode_literal(lit)
    shacl_coder.encode_literal_type = encode_literal_type_with_decimal
    rdf_utils.encode_literal = encode_literal_with_decimal


patch_decimal_literals()


def say(msg):
    print(msg, file=sys.stderr, flush=True)


def unwrap(result, what):
    match result:
        case Right(value=v):
            return v
        case Left(value=err):
            raise SystemExit(f"error: {what}: {getattr(err, 'value', err)}")
    raise SystemExit(f"error: {what}: unexpected result {result!r}")


# ---------------------------------------------------------------------------------------------------------------------
# Loading modules

def bootstrap_graph():
    return Graph(
        bound_terms=FrozenDict({}),
        bound_types=FrozenDict({}),
        class_constraints=FrozenDict({}),
        lambda_variables=frozenset(),
        metadata=FrozenDict({}),
        primitives=FrozenDict(standard_library()),
        schema_types=FrozenDict({}),
        type_variables=frozenset())


def bootstrap_schema_map():
    return FrozenDict({name: deannotate_type_recursive(f_type_to_type_scheme(typ).body)
                       for name, typ in types_by_name.items()})


def to_hydra_json(obj):
    if obj is None:
        return json_model.ValueNull()
    if isinstance(obj, bool):
        return json_model.ValueBoolean(obj)
    if isinstance(obj, Decimal):
        return json_model.ValueNumber(obj)
    if isinstance(obj, int):
        return json_model.ValueNumber(Decimal(obj))
    if isinstance(obj, str):
        return json_model.ValueString(obj)
    if isinstance(obj, list):
        return json_model.ValueArray(tuple(to_hydra_json(x) for x in obj))
    if isinstance(obj, dict):
        return json_model.ValueObject(tuple((k, to_hydra_json(v)) for k, v in obj.items()))
    raise ValueError(f"unexpected JSON value: {obj!r}")


class KernelLoader:
    """Loads kernel modules on demand from the JSON bundled in the hydra-kernel wheel."""

    def __init__(self, json_dir=KERNEL_JSON_DIR):
        self.json_dir = os.path.abspath(json_dir)
        self.bs_graph = bootstrap_graph()
        self.schema_map = bootstrap_schema_map()
        self.cache = {}

    def manifest(self, field="mainModules"):
        with open(os.path.join(self.json_dir, "manifest.json"), encoding="utf-8") as f:
            return json.load(f)[field]

    def raw(self, ns):
        with open(os.path.join(self.json_dir, *ns.split(".")) + ".json", encoding="utf-8") as f:
            return json.load(f, parse_float=Decimal)

    def type_modules(self):
        """The kernel modules which define types: the kernel's ontology."""
        return [ns for ns in self.manifest()
                if any("type" in d for d in self.raw(ns)["definitions"])]

    def load(self, ns):
        """Load a kernel module. Term definition bodies (the kernel's functions) are replaced by their names before
        decoding: this demo treats modules as data, and decoding every function body would take minutes."""
        if ns in self.cache:
            return self.cache[ns]
        obj = self.raw(ns)
        for d in obj["definitions"]:
            if "term" in d:
                d["term"]["body"] = {"literal": {"string": d["term"]["name"]}}
        value = to_hydra_json(obj)
        mod_name = core.Name("hydra.core.packaging.Module")
        term = unwrap(json_decode.from_json(self.schema_map, False, mod_name, core.TypeVariable(mod_name), value),
                      f"decoding {ns} from JSON")
        mod = unwrap(decode_packaging.module(self.bs_graph, term), f"decoding module {ns}")
        self.cache[ns] = mod
        return mod

    def load_closure(self, namespaces):
        """Load the given modules and all of their (transitive) dependencies, dependencies first."""
        result, seen = [], set()

        def visit(ns):
            if ns in seen:
                return
            seen.add(ns)
            mod = self.load(ns)
            for dep in mod.dependencies:
                visit(dep.module.value)
            result.append(mod)
        for ns in namespaces:
            visit(ns)
        return result


class Inputs:
    """The ontology (type modules), the data (term modules) and the universe needed to interpret them."""

    def __init__(self, ontology, data, universe, label):
        self.ontology = ontology
        self.data = data
        self.universe = universe
        self.label = label


def type_defs(mod):
    return [d.value for d in mod.definitions if isinstance(d, packaging.DefinitionType)]


def term_defs(mod):
    return [d.value for d in mod.definitions if isinstance(d, packaging.DefinitionTerm)]


def load_inputs(args):
    loader = KernelLoader()
    t0 = time.time()
    if args.kernel:
        # Default: hydra.core.model (Term, Type and friends), which renders in a viewer in seconds;
        # "all" selects every kernel module which defines types
        if args.modules == "all":
            names = loader.type_modules()
        else:
            names = args.modules.split(",") if args.modules else ["hydra.core.model"]
        selected = [loader.load(ns) for ns in names]
        # hydra.core.packaging defines Module, the type of the modules-as-data
        universe = loader.load_closure(names + ["hydra.core.packaging"])
        say(f"Loaded {len(selected)} kernel modules ({len(universe)} with dependencies) in {time.time() - t0:.1f}s")
        # For the kernel, the modules themselves are the data: each module is encoded as a hydra.core.packaging.Module
        return Inputs(ontology=selected, data=selected, universe=universe, label="kernel")
    sources = []
    for root, _, files in os.walk(args.domain):
        for fn in sorted(files):
            if fn.endswith(".hydra"):
                path = os.path.join(root, fn)
                with open(path, encoding="utf-8") as f:
                    sources.append((path, f.read()))
    if not sources:
        raise SystemExit(f"error: no .hydra files under {args.domain}")
    # Parse once without dependencies to find the kernel imports, then parse against them
    imports = set()
    for path, text in sources:
        for line in text.splitlines():
            if line.startswith("import hydra."):
                imports.add(line.split()[1])
    deps = loader.load_closure(sorted(imports))
    mods = list(unwrap(parse_modules(deps, sources), "parsing .hydra sources"))
    if args.modules:
        wanted = set(args.modules.split(","))
        mods = [m for m in mods if m.name.value in wanted]
    ontology = [m for m in mods if type_defs(m)]
    data = [m for m in mods if term_defs(m)]
    say(f"Parsed {len(sources)} .hydra files in {time.time() - t0:.1f}s: "
        f"{sum(len(type_defs(m)) for m in ontology)} types, {sum(len(term_defs(m)) for m in data)} data terms")
    return Inputs(ontology=ontology, data=data, universe=deps + mods, label="domain")


# ---------------------------------------------------------------------------------------------------------------------
# SHACL

def encode_shapes(inputs):
    defs, skipped = [], []
    for mod in inputs.ontology:
        for td in type_defs(mod):
            match shacl_coder.encode_type(td.name, td.body.body, 0):
                case Right(value=cp):
                    defs.append(shacl.Definition(rdf_utils.name_to_iri(td.name),
                                                 shacl.ShapeNode(shacl.NodeShape(cp))))
                case Left():
                    skipped.append(td.name.value)
    return shacl.ShapesGraph(frozenset(defs)), skipped


def cmd_shacl(args):
    inputs = load_inputs(args)
    shapes, skipped = encode_shapes(inputs)
    triples = shacl_rdf.shapes_graph_to_triples(shapes)
    text = to_ntriples(triples)
    if not args.no_xone_guard:
        text = add_xone_guards(text)
    write_text(args.out, text)
    say(f"{len(shapes.value)} shapes ({len(skipped)} types not expressible in SHACL), {len(triples)} triples -> {args.out}")


def add_xone_guards(ntriples):
    """Make union shapes usable with pyshacl when the union is recursive (e.g. hydra.core.model.Type, whose variants
    contain Types). A union becomes sh:xone over one-property node shapes; pyshacl skips a recursive property check and
    counts it as conforming, so every branch of a recursive union conforms vacuously and "exactly one" fails. Adding a
    non-recursive [sh:path P; sh:minCount 1] to each branch (already implied by the branch's own property shape) lets
    only the branch whose property is present conform."""
    from rdflib import BNode, Graph, Literal, RDF, Namespace
    from rdflib.collection import Collection
    SH = Namespace("http://www.w3.org/ns/shacl#")
    g = Graph()
    g.parse(data=ntriples, format="nt")
    for _, lst in list(g.subject_objects(SH.xone)):
        for branch in Collection(g, lst):
            for prop in list(g.objects(branch, SH.property)):
                for path in list(g.objects(prop, SH.path)):
                    guard = BNode()
                    g.add((guard, RDF.type, SH.PropertyShape))
                    g.add((guard, SH.path, path))
                    g.add((guard, SH.minCount, Literal(1)))
                    g.add((branch, SH.property, guard))
    return g.serialize(format="nt")


# ---------------------------------------------------------------------------------------------------------------------
# Data graphs

def simplify_module(mod):
    """Prepare a module for encoding as data: replace each term definition's body with its name (kernel term bodies
    are functions, which are neither RDF data nor useful graph content), and drop annotations from type bodies
    (their annotation maps are keyed by Name terms, which RDF's map encoding cannot express; the descriptions are
    kept in each definition's metadata)."""
    def simplify(d):
        if isinstance(d, packaging.DefinitionTerm):
            td = d.value
            return packaging.DefinitionTerm(packaging.TermDefinition(
                name=td.name, metadata=td.metadata, signature=td.signature,
                body=core.TermLiteral(core.LiteralString(td.name.value))))
        if isinstance(d, packaging.DefinitionType):
            td = d.value
            ts = td.body
            return packaging.DefinitionType(packaging.TypeDefinition(
                name=td.name, metadata=td.metadata,
                body=core.TypeScheme(ts.variables, deannotate_type_recursive(ts.body), ts.constraints)))
        return d
    return packaging.Module(mod.name, mod.metadata, mod.dependencies, tuple(simplify(d) for d in mod.definitions))


def data_graph(inputs):
    """A graph whose bindings are the data to encode, with the ontology's types in scope."""
    base = modules_to_graph(bootstrap_graph(), inputs.universe, inputs.universe)
    if inputs.label == "kernel":
        module_type = core.TypeScheme((), core.TypeVariable(packaging.Module.TYPE_), FrozenDict({}))
        terms = {core.Name(m.name.value): encode_packaging.module(simplify_module(m)) for m in inputs.data}
        types = {n: module_type for n in terms}
    else:
        wanted = {td.name for m in inputs.data for td in term_defs(m)}
        terms = {n: strip_annotations(t) for n, t in base.bound_terms.items() if n in wanted}
        types = {n: t for n, t in base.bound_types.items() if n in wanted}
    # Workaround for hydra-python 0.18.1: graph_to_term_graph looks up named record/union types in bound_types
    # rather than schema_types, so the schema types are added there too (they have no bound terms, so no roots).
    types = {**dict(base.schema_types), **types}
    return Graph(
        bound_terms=FrozenDict(terms),
        bound_types=FrozenDict(types),
        class_constraints=base.class_constraints,
        lambda_variables=base.lambda_variables,
        metadata=base.metadata,
        primitives=base.primitives,
        schema_types=base.schema_types,
        type_variables=base.type_variables), base


def strip_annotations(term):
    """Drop annotations (e.g. doc-comment descriptions), so that each data term's root is its value."""
    def f(recurse, t):
        if isinstance(t, core.TermAnnotated):
            return recurse(t.value.body)
        return recurse(t)
    return rewriting.rewrite_term(f, term)


def cmd_rdf(args):
    inputs = load_inputs(args)
    g, base = data_graph(inputs)
    prefix = "urn:hydra:module:" if inputs.label == "kernel" else "urn:hydra:data:"
    descs, cx, skipped = [], 0, []
    for name, term in sorted(g.bound_terms.items(), key=lambda kv: kv[0].value):
        term = inline_references(term, g.bound_terms)
        subject = rdf.ResourceIri(rdf.Iri(prefix + name.value))
        match shacl_coder.encode_term(subject, term, cx, base):
            case Right(value=(ds, cx2)):
                descs.extend(ds)
                cx = cx2
            case Left(value=err):
                skipped.append(name.value)
                say(f"  skipped {name.value}: {getattr(err, 'value', err)}")
    graph = rdf_utils.descriptions_to_graph(descs)
    write_text(args.out, to_ntriples(graph.value))
    say(f"{len(g.bound_terms) - len(skipped)} of {len(g.bound_terms)} terms encoded, "
        f"{len(graph.value)} triples -> {args.out}")


def inline_references(term, bindings):
    """Replace references to other data bindings (e.g. a book's author = leGuin) with the referenced terms.
    The SHACL term encoder only accepts concrete data, so a referenced entity becomes a nested description."""
    def f(recurse, t):
        if isinstance(t, core.TermVariable) and t.value in bindings:
            return recurse(bindings[t.value])
        # Workaround for hydra-rdf 0.18.1: encode_term emits no triple for a unit value, while encode_type gives a
        # unit-typed field sh:minCount 1, so enum values (union variants with unit payloads) never conform.
        # Encode unit as an empty resource of type hydra.core.model.Unit, so the field is present.
        if isinstance(t, core.TermUnit):
            return core.TermRecord(core.Record(UNIT_TYPE_NAME, ()))
        return recurse(t)
    return rewriting.rewrite_term(f, term)


UNIT_TYPE_NAME = core.Name("hydra.core.model.Unit")


def encode_value(term):
    """Property values: literals as GraphSON scalars; anything else (lists, optionals, ...) as its printed form."""
    match graphson_utils.encode_term_value(term):
        case Right() as r:
            return r
    return Right(graphson_syntax.ValueString(print_core.term(term)))


QUALIFIED_NAME = re.compile(r"\b(?:[a-z][A-Za-z0-9_]*\.)+([A-Z][A-Za-z0-9_]*)")


def relabel_vertices(pgraph, schema_types):
    """The subterm graph labels each vertex with its printed (structural) type; for a vertex whose type is a named
    schema type, use the type's name instead, and abbreviate qualified names (demo.library.model.Book -> Book)."""
    names = {}
    for name, ts in schema_types.items():
        local = name.value.split(".")[-1]
        names[print_core.type(ts.body)] = local
        names[print_core.type(deannotate_type_recursive(ts.body))] = local

    printed = sorted(names, key=len, reverse=True)

    def label(lbl):
        s = names.get(lbl)
        if s is None:
            s = lbl
            for p in printed:
                if p in s:
                    s = s.replace(p, names[p])
        return QUALIFIED_NAME.sub(r"\1", s)
    vertices = {vid: pg.Vertex(pg.VertexLabel(label(v.label.value)), v.id, v.properties)
                for vid, v in pgraph.vertices.items()}
    return pg.Graph(FrozenDict(vertices), pgraph.edges)


def string_id(term):
    return term.value.value


def add_containment_edges(pgraph):
    """Link each nested vertex to its parent (the nearest enclosing vertex). The published 0.18.1 subterm-graph encoder
    emits only reference edges, so without this the nested vertices of a term would be disconnected in a viewer.
    Vertex ids are '<binding>#<path>' (or '<binding>' for a root); the edge label is the last path step."""
    ids = {string_id(vid) for vid in pgraph.vertices}
    edges = dict(pgraph.edges)
    for vid in pgraph.vertices:
        sid = string_id(vid)
        if "#" not in sid:
            continue
        root, path = sid.split("#", 1)
        steps = path.split("/")
        parent = root
        for i in range(len(steps) - 1, 0, -1):
            candidate = root + "#" + "/".join(steps[:i])
            if candidate in ids:
                parent = candidate
                break
        label = steps[-1]
        eid = core.TermLiteral(core.LiteralString(sid + "#contains"))
        edges[eid] = pg.Edge(pg.EdgeLabel(label), eid, core.TermLiteral(core.LiteralString(parent)), vid, FrozenDict({}))
    return pg.Graph(pgraph.vertices, FrozenDict(edges))


def short_key(path):
    """The last step of a printed subterm path, without its kind: 'annotatedBody/recordField:title' -> 'title'."""
    step = path.replace("@", "/").split("/")[-1]
    if ":" not in step:
        return step
    kind, arg = step.split(":", 1)
    return kind if arg.isdigit() else arg


def shorten_labels(pgraph):
    """Shorten edge labels and property keys (printed subterm paths) to their last step, where unambiguous."""
    def props(m):
        short = {}
        for k, v in m.items():
            short.setdefault(short_key(k.value), []).append((k, v))
        return FrozenDict({(pg.PropertyKey(s) if len(kvs) == 1 else k): v
                           for s, kvs in short.items() for k, v in kvs})
    vertices = {vid: pg.Vertex(v.label, v.id, props(v.properties)) for vid, v in pgraph.vertices.items()}
    edges = {eid: pg.Edge(pg.EdgeLabel(short_key(e.label.value)), e.id, e.out, e.in_, props(e.properties))
             for eid, e in pgraph.edges.items()}
    return pg.Graph(FrozenDict(vertices), FrozenDict(edges))


def resolve_type_references(pgraph):
    """For modules as data: add a 'refersTo' edge from each hydra.core.model.Name value which names a type defined in
    the graph (e.g. the field type 'hydra.core.model.Type' inside the definition of Term) to that type's
    TypeDefinition vertex, making the module's type dependency graph visible."""
    def value_of(v, key):
        for k, t in v.properties.items():
            if short_key(k.value) == key and isinstance(t, core.TermLiteral) and isinstance(t.value, core.LiteralString):
                return t.value.value
        return None
    names = {vid: value_of(v, "wrapBody") for vid, v in pgraph.vertices.items()
             if value_of(v, "wrapTypeName") == "hydra.core.model.Name"}
    definitions = {}
    for e in pgraph.edges.values():
        if short_key(e.label.value) == "name" and e.in_ in names \
                and pgraph.vertices[e.out].label.value == "TypeDefinition":
            definitions[names[e.in_]] = e.out
    own_names = {e.in_ for e in pgraph.edges.values() if e.out in definitions.values()}
    edges = dict(pgraph.edges)
    for vid, name in names.items():
        target = definitions.get(name)
        if target is not None and vid not in own_names:
            eid = core.TermLiteral(core.LiteralString(string_id(vid) + "#refersTo"))
            edges[eid] = pg.Edge(pg.EdgeLabel("refersTo"), eid, vid, target, FrozenDict({}))
    return pg.Graph(pgraph.vertices, FrozenDict(edges))


def cmd_graphson(args):
    inputs = load_inputs(args)
    g, _ = data_graph(inputs)
    tg = unwrap(subterms.graph_to_term_graph(g), "building the term graph")
    pgraph = relabel_vertices(subterm_graph.encode_term_graph(tg), g.schema_types)
    if not args.no_containment:
        pgraph = add_containment_edges(pgraph)
    if not args.raw_labels:
        pgraph = shorten_labels(pgraph)
    if not args.no_resolve:
        pgraph = resolve_type_references(pgraph)
    say(f"Property graph: {len(pgraph.vertices)} vertices, {len(pgraph.edges)} edges")
    elements = pg_utils.property_graph_elements(pgraph)
    vertices = unwrap(graphson_utils.pg_elements_to_graphson(encode_value, elements), "encoding GraphSON")
    # One vertex per line (GraphSON "adjacency list" format, as read by TinkerGraph)
    write_text(args.out, "".join(json.dumps(json.loads(json_writer.print_json(v)), separators=(",", ":")) + "\n"
                                 for v in vertices))
    say(f"{len(vertices)} GraphSON vertex lines -> {args.out}")


# ---------------------------------------------------------------------------------------------------------------------
# PG schema (bonus): a property graph schema derived from the ontology's types

def derive_pg_schema(inputs):
    """Derive a hydra.pg.model.GraphSchema from the ontology: a vertex type per record type (and per union type with
    non-unit variants), a property per literal- or enum-valued field, and an edge type per field whose type is another
    record or union (possibly in a list or optional). Value types are Hydra types. This is a demo-side derivation; the
    published 0.18.1 hydra-pg has no types-to-schema mapping (see #298)."""
    defs = {td.name: deannotate_type_recursive(td.body.body) for m in inputs.ontology for td in type_defs(m)}

    def is_enum(t):
        return isinstance(t, core.TypeUnion) and all(isinstance(deannotate_type_recursive(f.type), core.TypeUnit)
                                                     for f in t.value)

    def target(t):
        """The named record/union a field type points to, through lists/sets/optionals; else None."""
        while isinstance(t, (core.TypeList, core.TypeSet, core.TypeOptional)):
            t = t.value
        if isinstance(t, core.TypeVariable) and t.value in defs and not is_enum(defs[t.value]) \
                and isinstance(defs[t.value], (core.TypeRecord, core.TypeUnion)):
            return t.value
        return None

    def local(name):
        return name.value.split(".")[-1]
    string_type = core.TypeLiteral(core.LiteralTypeString())
    vertices, edges = {}, {}
    for name, typ in sorted(defs.items(), key=lambda kv: kv[0].value):
        if not isinstance(typ, (core.TypeRecord, core.TypeUnion)) or is_enum(typ):
            continue
        props = []
        for f in typ.value:
            ftype = deannotate_type_recursive(f.type)
            tgt = target(ftype)
            if tgt is None:
                required = isinstance(typ, core.TypeRecord) and not isinstance(ftype, core.TypeOptional)
                props.append(pg.PropertyType(pg.PropertyKey(f.name.value), ftype, required))
            else:
                label = f"{local(name)}.{f.name.value}"
                edges[pg.EdgeLabel(label)] = pg.EdgeType(pg.EdgeLabel(label), string_type,
                                                         pg.VertexLabel(local(name)), pg.VertexLabel(local(tgt)), ())
        vertices[pg.VertexLabel(local(name))] = pg.VertexType(pg.VertexLabel(local(name)), string_type, tuple(props))
    return pg.GraphSchema(FrozenDict(vertices), FrozenDict(edges))


def short_type(t):
    """A property's type for the summary: 'T?' for optional<T>, with qualified names abbreviated."""
    if isinstance(t, core.TypeOptional):
        return short_type(t.value) + "?"
    return QUALIFIED_NAME.sub(r"\1", print_core.type(t))


def cmd_pg_schema(args):
    import hydra.core.encode.model as encode_core
    import hydra.pg.encode.model as encode_pg
    inputs = load_inputs(args)
    schema = derive_pg_schema(inputs)
    lines = []
    for vt in sorted(schema.vertices.values(), key=lambda v: v.label.value):
        props = ", ".join(f"{p.key.value}: {short_type(p.value)}" for p in vt.properties)
        lines.append(f"(:{vt.label.value} {{{props}}})")
    for et in sorted(schema.edges.values(), key=lambda e: e.label.value):
        lines.append(f"(:{et.out.value})-[:{et.label.value.split('.', 1)[1]}]->(:{et.in_.value})")
    summary = "\n".join(lines) + "\n"
    term = encode_pg.graph_schema(encode_core.type, schema)
    write_text(args.out, summary)
    write_text(os.path.splitext(args.out)[0] + ".hydra-term.txt", print_core.term(term) + "\n")
    print(summary, end="")
    say(f"{len(schema.vertices)} vertex types, {len(schema.edges)} edge types -> {args.out} "
        f"(and the GraphSchema as a Hydra term in {os.path.splitext(args.out)[0]}.hydra-term.txt)")


def cmd_info(args):
    inputs = load_inputs(args)
    for m in inputs.ontology:
        say(f"  ontology {m.name.value}: " + ", ".join(td.name.value.split(".")[-1] for td in type_defs(m)))
    for m in inputs.data:
        say(f"  data {m.name.value}: {len(term_defs(m))} terms")


def to_ntriples(triples):
    """Serialize triples one at a time: rdf_graph_to_ntriples recurses once per triple, which overflows on large graphs."""
    lines = {rdf_serde.rdf_graph_to_ntriples(rdf.Graph(frozenset([t]))).strip() for t in triples}
    return "".join(line + "\n" for line in sorted(lines))


def write_text(path, text):
    os.makedirs(os.path.dirname(os.path.abspath(path)), exist_ok=True)
    with open(path, "w", encoding="utf-8") as f:
        f.write(text)


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("command", choices=["shacl", "rdf", "graphson", "pg-schema", "info"])
    src = parser.add_mutually_exclusive_group(required=True)
    src.add_argument("--domain", help="directory of .hydra files (ontology + data)")
    src.add_argument("--kernel", action="store_true", help="use the Hydra kernel's own modules")
    parser.add_argument("--modules", help="comma-separated module names to include (default: all for --domain, "
                                          "hydra.core.model for --kernel; --kernel --modules all for every type module)")
    parser.add_argument("--out", help="output file")
    parser.add_argument("--no-xone-guard", action="store_true",
                        help="shacl: do not add the pyshacl recursion guards to union shapes (see add_xone_guards)")
    parser.add_argument("--raw-labels", action="store_true",
                        help="graphson: keep the encoder's full subterm paths as edge labels and property keys")
    parser.add_argument("--no-resolve", action="store_true",
                        help="graphson: do not add refersTo edges from type names to their definitions")
    parser.add_argument("--no-containment", action="store_true",
                        help="graphson: emit only the encoder's reference edges (no parent-child edges)")
    args = parser.parse_args()
    if args.command != "info" and not args.out:
        parser.error("--out is required")
    {"shacl": cmd_shacl, "rdf": cmd_rdf, "graphson": cmd_graphson, "pg-schema": cmd_pg_schema,
     "info": cmd_info}[args.command](args)


if __name__ == "__main__":
    # The generated code is deeply recursive; run with a large stack
    threading.stack_size(512 * 1024 * 1024)
    status = [0]

    def run():
        try:
            main()
        except SystemExit as e:
            if e.code not in (None, 0):
                print(e.code, file=sys.stderr)
                status[0] = 1
        except BaseException:
            traceback.print_exc()
            status[0] = 1
    t = threading.Thread(target=run)
    t.start()
    t.join()
    sys.exit(status[0])
