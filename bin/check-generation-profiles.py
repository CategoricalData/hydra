#!/usr/bin/env python3
"""Verify that every package descriptor's module membership and generation profile reproduce the generated
manifest.json lists exactly (#851).

Each packages/<pkg>/package.json declares its source modules ("modules") and the derived families generated
from them ("generation"); see bin/lib/generation_profile.py for the semantics. Until every reader consumes the
descriptors directly, the generated dist/json/<pkg>/src/main/json/manifest.json lists still come from other
sources (the Haskell Manifest.hs files and the native Java/Python/Scala drivers), so this check asserts that the
two agree:

  modules main    == manifest mainModules minus the derived encode/decode modules of mainEncodingModules
  modules test    == manifest testModules
  generation.dsl  == manifest mainDslModules
  generation.encode == generation.decode == manifest mainEncodingModules

"types" selections are evaluated from the definitions in the package's dist/json module files.
Needs only python3 and the committed dist/json tree.

Usage: bin/check-generation-profiles.py [--root DIR] [PACKAGE ...]
Exit code 0 iff every checked package agrees.
"""
from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path

sys.path.insert(0, str(Path(__file__).resolve().parent / "lib"))
import generation_profile as gp  # noqa: E402


def derived_name(ns: str, family: str) -> str:
    """hydra.core.encodeModuleName / decodeModuleName: insert the family segment after the first two segments."""
    parts = ns.split(".")
    return ".".join(parts[:2] + [family] + parts[2:])


def module_defines_type(json_root: Path, ns: str) -> bool:
    path = json_root / (ns.replace(".", "/") + ".json")
    with open(path, encoding="utf-8") as f:
        mod = json.load(f)
    return any("type" in d for d in mod.get("definitions", []))


def diff(label: str, expected: list[str], actual: list[str]) -> list[str]:
    if expected == actual:
        return []
    missing = sorted(set(expected) - set(actual))
    extra = sorted(set(actual) - set(expected))
    return [f"  {label}: descriptor is missing {missing}, has extra {extra}"]


def check_package(root: Path, pkg: str) -> list[str]:
    pkg_dir = root / "packages" / pkg
    json_root = root / "dist" / "json" / pkg / "src" / "main" / "json"
    manifest_path = json_root / "manifest.json"
    if not manifest_path.is_file():
        return [f"  {manifest_path} does not exist"]
    with open(manifest_path, encoding="utf-8") as f:
        manifest = json.load(f)
    desc = gp.read_descriptor(pkg_dir)
    declared = gp.package_modules(pkg_dir, desc)
    if declared is None:
        return [f"  {pkg_dir / 'package.json'} declares no \"modules\""]
    main, test = declared

    enc = manifest.get("mainEncodingModules", [])
    derived = {derived_name(ns, fam) for ns in enc for fam in ("encode", "decode")}
    errors = diff("modules main", sorted(set(manifest.get("mainModules", [])) - derived), main)
    errors += diff("modules test", sorted(manifest.get("testModules", [])), test)
    if errors:
        return errors

    type_modules = {ns for ns in main if module_defines_type(json_root, ns)}
    families = gp.evaluate_generation(pkg_dir, desc, main, type_modules)
    errors += diff("generation.dsl", sorted(manifest.get("mainDslModules", [])), families["dsl"])
    errors += diff("generation.encode", sorted(enc), families["encode"])
    errors += diff("generation.decode", sorted(enc), families["decode"])
    return errors


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    ap.add_argument("--root", default=str(Path(__file__).resolve().parent.parent),
                    help="repository (worktree) root; default: this script's parent directory")
    ap.add_argument("packages", nargs="*", help="packages to check; default: every package in hydra.json")
    args = ap.parse_args()
    root = Path(args.root)
    pkgs = args.packages
    if not pkgs:
        with open(root / "hydra.json", encoding="utf-8") as f:
            pkgs = json.load(f)["packages"]

    failed = 0
    for pkg in pkgs:
        try:
            errors = check_package(root, pkg)
        except (gp.ProfileError, OSError, json.JSONDecodeError) as e:
            errors = [f"  {e}"]
        if errors:
            failed += 1
            print(f"FAIL {pkg}", file=sys.stderr)
            for line in errors:
                print(line, file=sys.stderr)
    if failed:
        print(f"check-generation-profiles: {failed} of {len(pkgs)} package descriptor(s) disagree with manifest.json",
              file=sys.stderr)
        return 1
    print(f"check-generation-profiles: all {len(pkgs)} package descriptors agree with manifest.json")
    return 0


if __name__ == "__main__":
    sys.exit(main())
