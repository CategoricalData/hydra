#!/usr/bin/env python3
"""Verify no dist/json/<pkg>/src/main/json tree holds a module its manifest declares as a test module (#1068).

A package's manifest.json lists its test modules under "testModules"; their JSON belongs under src/test/json.
A generator that writes one under src/main/json leaves a stray copy, and a later change that globs src/main/json
would ship it as a main module.
This check also fails on any stray .json that matches a test module's path, whether or not git tracks it.

Usage:
  check-no-test-modules-in-main-json.py [--dist-json-root <dir>]

Exit code is nonzero iff some package has a test module's JSON under its src/main/json.
"""

import argparse
import json
import sys
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent


def check_package(pkg_dir: Path) -> list[str]:
    """Return one error string per test module of the package whose JSON sits under its src/main/json."""
    main_json = pkg_dir / "src" / "main" / "json"
    manifest = main_json / "manifest.json"
    if not manifest.is_file():
        return []
    test_modules = json.loads(manifest.read_text(encoding="utf-8")).get("testModules", [])
    errors = []
    for ns in test_modules:
        stray = main_json / (ns.replace(".", "/") + ".json")
        if stray.is_file():
            errors.append(f"{pkg_dir.name}: test module {ns} is written under src/main/json: {stray}")
    return errors


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--dist-json-root", type=Path, default=REPO_ROOT / "dist" / "json")
    args = parser.parse_args()
    root = args.dist_json_root
    if not root.is_dir():
        print(f"check-no-test-modules-in-main-json: no such directory: {root}", file=sys.stderr)
        return 2
    errors = []
    for pkg_dir in sorted(p for p in root.iterdir() if p.is_dir()):
        errors.extend(check_package(pkg_dir))
    for e in errors:
        print(f"ERROR: {e}", file=sys.stderr)
    if errors:
        print(f"check-no-test-modules-in-main-json: {len(errors)} stray test module file(s)", file=sys.stderr)
        return 1
    print("check-no-test-modules-in-main-json: OK")
    return 0


if __name__ == "__main__":
    sys.exit(main())
