#!/usr/bin/env python3
"""Print a hash of a package's interface as its dist/json main modules record it (#672 Step B).

The interface is what other packages' generated JSON can depend on: each main module's name, its type
definitions, and the name and signature of each term and primitive. Term bodies are left out, so an edit
that changes only how a definition is computed leaves the hash unchanged, and the dependents' dist/json
(which records only their own modules) stays current.

Usage: json-interface.py <dist/json/PKG/src/main/json>
"""
import hashlib
import json
import sys
from pathlib import Path


def interface(module: dict) -> dict:
    defs = []
    for d in module.get("definitions", []):
        if "term" in d:
            defs.append({"term": {"name": d["term"].get("name"), "signature": d["term"].get("signature")}})
        else:
            defs.append(d)
    return {"name": module.get("name"), "definitions": defs}


def main() -> int:
    if len(sys.argv) != 2:
        print(f"Usage: {sys.argv[0]} <dist/json/PKG/src/main/json>", file=sys.stderr)
        return 2
    root = Path(sys.argv[1])
    if not root.is_dir():
        print(f"json-interface.py: {root} is not a directory", file=sys.stderr)
        return 2
    h = hashlib.sha256()
    for p in sorted(root.rglob("*.json")):
        if p.name == "manifest.json":
            continue
        h.update(str(p.relative_to(root)).encode("utf-8"))
        h.update(b"\0")
        h.update(json.dumps(interface(json.loads(p.read_text())), sort_keys=True).encode("utf-8"))
        h.update(b"\n")
    print(h.hexdigest())
    return 0


if __name__ == "__main__":
    sys.exit(main())
