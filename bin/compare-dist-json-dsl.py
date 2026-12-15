#!/usr/bin/env python3
"""Compare committed dist/json (generated from .hydra) against a DSL-regenerated tree, tolerating .hydra-only code.

Used by bin/verify-hydra-sources.sh --dsl. New kernel code is authored in .hydra only, so the committed JSON may
contain modules and definitions that no Haskell DSL twin defines. Those are reported as informational
("hydra-only") and do not fail the check. Real drift still fails:
  - a definition (or module) present only in the DSL regeneration,
  - a definition present on both sides with different content,
  - differing module metadata, or a different relative order of the definitions both sides share,
  - a differing dependency list, unless the committed side has hydra-only definitions (they may add imports),
    in which case the DSL side's dependencies must be a subset of the committed ones.
Modules named with --authored (a package's "hydraAuthored" list) are .hydra-authored by design: their DSL twin is
only a registration stub, so all of their committed definitions count as hydra-only and the module is not compared.

Usage: compare-dist-json-dsl.py [--authored MOD1,MOD2,...] COMMITTED_DIR DSL_DIR
Exit status: 0 = no drift, 1 = drift (details on stderr), 2 = usage error.
"""
import json
import sys
from pathlib import Path


def def_key(d):
    (kind, body), = d.items()
    return (kind, body["name"])


def load(path):
    return json.loads(path.read_text())


def main(argv):
    authored = set()
    if len(argv) >= 2 and argv[1] == "--authored":
        if len(argv) < 3:
            print(__doc__, file=sys.stderr)
            return 2
        authored = {m for m in argv[2].split(",") if m}
        argv = argv[:1] + argv[3:]
    if len(argv) != 3:
        print(__doc__, file=sys.stderr)
        return 2
    committed, dsl = Path(argv[1]), Path(argv[2])
    rel = lambda root: {p.relative_to(root) for p in root.rglob("*.json")}
    cfiles, dfiles = rel(committed), rel(dsl)
    problems, hydra_only = [], []  # hydra_only: (module, kind, name)

    for f in sorted(dfiles - cfiles):
        problems.append(f"{f}: module exists only in the DSL regeneration")
    for f in sorted(cfiles - dfiles):
        for d in load(committed / f).get("definitions", []):
            hydra_only.append((str(f), *def_key(d)))

    for f in sorted(cfiles & dfiles):
        c, d = load(committed / f), load(dsl / f)
        if c.get("name") in authored:
            for x in c.get("definitions", []):
                hydra_only.append((str(f), *def_key(x)))
            continue
        cdefs = {def_key(x): x for x in c.get("definitions", [])}
        ddefs = {def_key(x): x for x in d.get("definitions", [])}
        only_c = [k for k in cdefs if k not in ddefs]
        for k in only_c:
            hydra_only.append((str(f), *k))
        for k in ddefs:
            if k not in cdefs:
                problems.append(f"{f}: {k[1]} ({k[0]}) exists only in the DSL regeneration")
        for k in cdefs:
            if k in ddefs and cdefs[k] != ddefs[k]:
                problems.append(f"{f}: {k[1]} ({k[0]}) differs between .hydra and the DSL twin")
        common_c = [k for k in cdefs if k in ddefs]
        common_d = [k for k in ddefs if k in cdefs]
        if common_c != common_d:
            problems.append(f"{f}: shared definitions are in a different order")
        for field in sorted((set(c) | set(d)) - {"definitions", "dependencies"}):
            if c.get(field) != d.get(field):
                problems.append(f"{f}: module field '{field}' differs")
        cdeps, ddeps = c.get("dependencies", []), d.get("dependencies", [])
        if only_c:
            if not all(x in cdeps for x in ddeps):
                problems.append(f"{f}: DSL dependencies are not a subset of the committed ones")
        elif cdeps != ddeps:
            problems.append(f"{f}: dependencies differ")

    if hydra_only:
        mods = sorted({m for m, _, _ in hydra_only})
        print(f"compare-dist-json-dsl: hydra-only: {len(hydra_only)} definitions in {len(mods)} modules "
              "(no Haskell DSL twin; informational)")
        for m, kind, name in hydra_only:
            print(f"  hydra-only: {name} ({kind}) in {m}")
    else:
        print("compare-dist-json-dsl: hydra-only: 0 definitions")
    if problems:
        print(f"compare-dist-json-dsl: FAILED: {len(problems)} real mismatch(es):", file=sys.stderr)
        for p in problems[:60]:
            print("  " + p, file=sys.stderr)
        return 1
    print("compare-dist-json-dsl: OK (no drift between .hydra and the DSL twins)")
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
