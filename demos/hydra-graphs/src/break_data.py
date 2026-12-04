"""Make a deliberately non-conforming copy of an N-Triples data file, to show SHACL validation catching errors.

Usage: python break_data.py DATA.nt OUT.nt

For a few typed resources, it removes one literal-valued property (violating sh:minCount) and replaces another
literal with a value of the wrong datatype (violating sh:datatype). It prints what it changed.
"""

import sys

from rdflib import BNode, Graph, Literal, RDF, XSD


def main(src, dst):
    g = Graph()
    g.parse(src, format="nt")
    subjects = sorted({s for s in g.subjects(RDF.type, None)}, key=lambda s: (isinstance(s, BNode), str(s)))
    removed = retyped = 0
    for s in subjects:
        literals = sorted(((p, o) for p, o in g.predicate_objects(s) if isinstance(o, Literal)), key=str)
        if not literals:
            continue
        if removed < 2:
            p, o = literals[0]
            g.remove((s, p, o))
            print(f"removed   {s} {p}")
            removed += 1
        elif retyped < 2:
            p, o = literals[0]
            wrong = Literal(42) if o.datatype == XSD.string else Literal("not a number")
            g.remove((s, p, o))
            g.add((s, p, wrong))
            print(f"retyped   {s} {p} -> {wrong.n3()}")
            retyped += 1
        if removed >= 2 and retyped >= 2:
            break
    g.serialize(dst, format="nt")


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2])
