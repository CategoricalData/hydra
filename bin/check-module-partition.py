#!/usr/bin/env python3
"""Fail if any module is declared by more than one package (#733/#739, #672 C0d).

Every package's declared module set must partition the module universe: otherwise the routing map silently keeps one
declaration and drops the other. The Haskell head checks this in Hydra.PackageRouting.buildRoutingMap (with the
kernel's hydra.core.validate.packaging.checkModulePartition), and hydra.build.updatejson.updatePackage checks each
package against its own dependencies. Overlap between two packages neither of which depends on the other needs
every package's manifest at once, so this toolchain-free check reads them all and runs as one of CI's repository
integrity gates.

A package's declared modules are its manifest.json mainModules and testModules.

Usage:
  check-module-partition.py [--dist-json-root <dir>]

Exit code is nonzero iff some module is declared by more than one package.
"""

import argparse
import json
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--dist-json-root", default=str(REPO_ROOT / "dist" / "json"))
    args = ap.parse_args()

    manifests = sorted(Path(args.dist_json_root).glob("*/src/main/json/manifest.json"))
    if not manifests:
        print(f"ERROR: no manifests found under {args.dist_json_root}", file=sys.stderr)
        return 2

    owners: dict[str, list[str]] = {}
    for mf in manifests:
        pkg = mf.parent.parent.parent.parent.name
        manifest = json.loads(mf.read_text())
        for field in ("mainModules", "testModules"):
            for ns in manifest.get(field) or []:
                owners.setdefault(ns, []).append(pkg)

    overlaps = {ns: pkgs for ns, pkgs in owners.items() if len(set(pkgs)) > 1}
    if overlaps:
        print("FAIL: module(s) declared in more than one package:", file=sys.stderr)
        for ns in sorted(overlaps):
            print(f"  {ns}: {', '.join(sorted(set(overlaps[ns])))}", file=sys.stderr)
        return 1

    print(f"OK: {len(owners)} modules, each declared by exactly one of {len(manifests)} packages.")
    return 0


if __name__ == "__main__":
    sys.exit(main())
