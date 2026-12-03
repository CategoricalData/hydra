"""Reference reader for the per-package module descriptor and generation profile (#851).

A package's module membership and its derived-module selection are declared in
packages/<pkg>/package.json, under two optional fields:

  "modules":    {"scan": {"test": <filter>}}              (.hydra-sourced packages)
                {"list": {"main": [...], "test": [...]}}   (packages authored in a host DSL)
  "generation": {"dsl": <selection>, "encode": <selection>, "decode": <selection>}

A <filter> is {"include": [<pattern>...], "exclude": [<pattern>...]} (both optional).
A <selection> is a filter plus "select": "none" | "types" | "all".

Semantics:
  - scan: the main modules are every packages/<pkg>/src/main/hydra/**.hydra file (path -> dotted name),
    minus those matched by the test filter; the test modules are those matched by it (absent = none).
  - list: the declared source modules, verbatim (no derived encode/decode names).
  - A family's result is sorted(distinct((base | included) - excluded)) over the package's MAIN modules, where
    base is {} for "none", the modules with at least one type definition for "types", and all of them for "all".
  - A pattern is an exact module name, or "prefix.*", which matches every module whose name starts with "prefix.".
  - An include pattern that matches no main module is an error. An absent family selects nothing.

This module is the Python mirror of the translingual evaluator in hydra.build; bin/check-generation-profiles.py
uses it to assert that the descriptors reproduce the generated manifest.json lists exactly.
"""
from __future__ import annotations

import json
from pathlib import Path

FAMILIES = ("dsl", "encode", "decode")
SELECTORS = ("none", "types", "all")


class ProfileError(Exception):
    """A malformed or inconsistent descriptor."""


def matches(pattern: str, name: str) -> bool:
    """Whether a module-name pattern (an exact name, or "prefix.*") matches a module name."""
    if pattern.endswith(".*"):
        return name.startswith(pattern[:-1])
    return name == pattern


def _patterns(obj: dict, key: str, where: str) -> list[str]:
    value = obj.get(key, [])
    if not isinstance(value, list) or not all(isinstance(p, str) for p in value):
        raise ProfileError(f"{where}: \"{key}\" must be a list of module-name patterns")
    return value


def apply_filter(flt: dict, names: list[str], where: str) -> list[str]:
    """The names matched by a filter's include patterns and not by its exclude patterns."""
    if not isinstance(flt, dict):
        raise ProfileError(f"{where}: expected an object")
    include = _patterns(flt, "include", where)
    exclude = _patterns(flt, "exclude", where)
    return [n for n in names
            if any(matches(p, n) for p in include) and not any(matches(p, n) for p in exclude)]


def select_modules(selection: dict, main: list[str], type_modules: set[str], where: str) -> list[str]:
    """Evaluate one family's selection over a package's main modules."""
    if not isinstance(selection, dict):
        raise ProfileError(f"{where}: expected an object")
    sel = selection.get("select")
    if sel not in SELECTORS:
        raise ProfileError(f"{where}: \"select\" must be one of {', '.join(SELECTORS)}")
    include = _patterns(selection, "include", where)
    exclude = _patterns(selection, "exclude", where)
    for p in include:
        if not any(matches(p, n) for n in main):
            raise ProfileError(f"{where}: include pattern {p!r} matches no main module of the package")
    if sel == "none":
        base = set()
    elif sel == "types":
        base = {n for n in main if n in type_modules}
    else:
        base = set(main)
    chosen = base | {n for n in main if any(matches(p, n) for p in include)}
    return sorted(n for n in chosen if not any(matches(p, n) for p in exclude))


def scan_hydra_sources(package_dir: Path) -> list[str]:
    """Every module name with a .hydra file under <package_dir>/src/main/hydra, sorted."""
    root = package_dir / "src" / "main" / "hydra"
    if not root.is_dir():
        return []
    return sorted(".".join(p.relative_to(root).with_suffix("").parts) for p in root.rglob("*.hydra"))


def read_descriptor(package_dir: Path) -> dict:
    path = package_dir / "package.json"
    with open(path, encoding="utf-8") as f:
        desc = json.load(f)
    if not isinstance(desc, dict):
        raise ProfileError(f"{path}: expected a JSON object")
    return desc


def package_modules(package_dir: Path, desc: dict) -> tuple[list[str], list[str]] | None:
    """The (main, test) source modules a descriptor declares, or None if it declares no "modules" field."""
    where = f"{package_dir / 'package.json'}: modules"
    src = desc.get("modules")
    if src is None:
        return None
    if not isinstance(src, dict) or len(src) != 1:
        raise ProfileError(f"{where}: expected exactly one of \"scan\" or \"list\"")
    (kind, body), = src.items()
    if kind == "scan":
        if not isinstance(body, dict):
            raise ProfileError(f"{where}.scan: expected an object")
        names = scan_hydra_sources(package_dir)
        test = apply_filter(body["test"], names, f"{where}.scan.test") if "test" in body else []
        test_set = set(test)
        return [n for n in names if n not in test_set], test
    if kind == "list":
        if not isinstance(body, dict):
            raise ProfileError(f"{where}.list: expected an object")
        main = _patterns(body, "main", f"{where}.list")
        test = _patterns(body, "test", f"{where}.list")
        return sorted(main), sorted(test)
    raise ProfileError(f"{where}: unknown variant {kind!r} (expected \"scan\" or \"list\")")


def evaluate_generation(package_dir: Path, desc: dict, main: list[str], type_modules: set[str]) -> dict[str, list[str]]:
    """The modules selected for each derived family. Families the profile omits select nothing."""
    where = f"{package_dir / 'package.json'}: generation"
    profile = desc.get("generation", {})
    if not isinstance(profile, dict):
        raise ProfileError(f"{where}: expected an object")
    unknown = sorted(set(profile) - set(FAMILIES))
    if unknown:
        raise ProfileError(f"{where}: unknown families {unknown} (expected {', '.join(FAMILIES)})")
    return {fam: select_modules(profile[fam], main, type_modules, f"{where}.{fam}") if fam in profile else []
            for fam in FAMILIES}
