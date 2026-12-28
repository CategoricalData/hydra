"""Regenerate the dist/json of .hydra-sourced packages on the Python host (#672 C0b).

The Python counterpart of heads/java/src/main/java/hydra/UpdateJson.java. All of the build logic is the host-neutral
hydra.build.updatejson.update_package: this driver only reads its inputs (package.json, the dependencies' dist/json
modules and manifests, the .hydra sources and the package's existing dist/json paths) and writes its result.

Usage (normally through bin/update-json.sh --host python):
  python -m hydra.update_json --hydra-root <dir> --dist-json-root <dir> [--package <pkg>]...
"""

import argparse
import json
import os
import sys
import threading
import time

from hydra.core.overlay.python.dsl.python import Given, Left, NONE_, Right
from hydra.core.overlay.python.util import ConsList
from hydra.core.print.errors import error as show_error
from hydra.generation import bootstrap_graph, bootstrap_schema_map, decode_module, parse_json_file

import hydra.build.updatejson

_START = time.time()


def log(message):
    try:
        with open("/proc/self/status", encoding="utf-8") as f:
            rss = next(int(line.split()[1]) // 1024 for line in f if line.startswith("VmRSS:"))
    except (OSError, StopIteration):
        rss = 0
    print(f"[{time.time() - _START:7.1f}s {rss:6d}MB] {message}", file=sys.stderr, flush=True)


def fail(message):
    print(f"update_json: {message}", file=sys.stderr)
    sys.exit(1)


def read_text(path):
    with open(path, encoding="utf-8") as f:
        return f.read()


def package_descriptor(hydra_root, pkg):
    return json.loads(read_text(os.path.join(hydra_root, "packages", pkg, "package.json")))


def dependency_closure(hydra_root, pkg):
    """The package's transitive dependencies, each after its own dependencies (as UpdateJson.dependencyClosure)."""
    out = []

    def add(p, visiting):
        if p in visiting:
            fail(f"{p}: package.json dependencies form a cycle")
        deps = package_descriptor(hydra_root, p).get("dependencies", [])
        if not isinstance(deps, list):
            fail(f"{p}: package.json dependencies: expected a list")
        for dep in deps:
            if dep not in out:
                add(dep, visiting | {p})
                out.append(dep)

    add(pkg, frozenset())
    return out


def sorted_files(root, suffix):
    """The files under root with the given suffix, as paths relative to root, in Java's sorted Path order."""
    found = []
    for directory, _, names in os.walk(root):
        for name in names:
            if name.endswith(suffix):
                found.append(os.path.relpath(os.path.join(directory, name), root))
    return sorted(found)


def load_main_modules(root):
    """Every module file under a dependency's dist/json main source root, so DSL wrappers resolve too."""
    if not os.path.isdir(root):
        fail(f"{root}: missing; regenerate the dependency's dist/json first")
    graph = bootstrap_graph()
    schema_map = bootstrap_schema_map()
    return [decode_module(graph, schema_map, parse_json_file(os.path.join(root, rel)))
            for rel in sorted_files(root, ".json") if rel != "manifest.json"]


def write_if_changed(path, content):
    data = content.encode("utf-8")
    if os.path.exists(path):
        with open(path, "rb") as f:
            if f.read() == data:
                return
    os.makedirs(os.path.dirname(path), exist_ok=True)
    with open(path, "wb") as f:
        f.write(data)


def update_package(hydra_root, dist_json_root, pkg):
    pkg_dir = os.path.join(hydra_root, "packages", pkg)
    out_root = os.path.join(dist_json_root, pkg)
    descriptor = read_text(os.path.join(pkg_dir, "package.json"))
    dep_modules = []
    dep_manifests = []
    for dep in dependency_closure(hydra_root, pkg):
        dep_json = os.path.join(dist_json_root, dep, "src", "main", "json")
        dep_modules.extend(load_main_modules(dep_json))
        dep_manifests.append(read_text(os.path.join(dep_json, "manifest.json")))
    log(f"{pkg}: loaded {len(dep_modules)} dependency modules; running hydra.build.updatejson.update_package")
    source_root = os.path.join(pkg_dir, "src", "main", "hydra")
    sources = [(rel, read_text(os.path.join(source_root, rel))) for rel in sorted_files(source_root, ".hydra")]
    existing = []
    for source_set in ("src/main/json", "src/test/json"):
        root = os.path.join(out_root, source_set)
        if os.path.isdir(root):
            existing.extend(os.path.join(source_set, rel) for rel in sorted_files(root, ".json"))
    exemptions_file = os.path.join(pkg_dir, "totality-exemptions.txt")
    exemptions = Given(read_text(exemptions_file)) if os.path.isfile(exemptions_file) else NONE_
    # Under textualSources {"only": [...]}, the unlisted modules keep their current source, so update_package reads
    # them from the package's own dist/json.
    own_modules = []
    if isinstance(package_descriptor(hydra_root, pkg).get("textualSources"), dict):
        own_modules = load_main_modules(os.path.join(out_root, "src", "main", "json"))
    result = hydra.build.updatejson.update_package(bootstrap_graph(), descriptor, ConsList.from_iterable(dep_modules),
        ConsList.from_iterable(dep_manifests), ConsList.from_iterable(sources), ConsList.from_iterable(existing),
        exemptions, ConsList.from_iterable(own_modules))
    match result:
        case Left(value=err):
            fail(f"{pkg}: {show_error(err)}")
        case Right(value=(writes, deletes)):
            pass
        case _:
            fail(f"{pkg}: unexpected update_package result: {type(result)}")
    for path, content in writes:
        write_if_changed(os.path.join(out_root, path), content)
    for path in deletes:
        os.remove(os.path.join(out_root, path))
        print(f"  pruned orphan JSON: {os.path.join(out_root, path)}", file=sys.stderr)
    log(f"{pkg}: wrote {len(writes)} files under {out_root}")


def textual_packages(hydra_root):
    """The default package set: the textually-sourced packages except the opt-in hydra-bench (as UpdateJson)."""
    packages_dir = os.path.join(hydra_root, "packages")
    return [p for p in sorted(os.listdir(packages_dir))
            if p != "hydra-bench" and os.path.isfile(os.path.join(packages_dir, p, "package.json"))
            and package_descriptor(hydra_root, p).get("textualSources") == "all"]


def main():
    parser = argparse.ArgumentParser(description=__doc__.splitlines()[0])
    parser.add_argument("--hydra-root", required=True)
    parser.add_argument("--dist-json-root", required=True)
    parser.add_argument("--package", action="append", default=[])
    args = parser.parse_args()
    hydra_root = os.path.abspath(args.hydra_root)
    dist_json_root = os.path.abspath(args.dist_json_root)
    for pkg in args.package or textual_packages(hydra_root):
        if package_descriptor(hydra_root, pkg).get("textualSources") is None:
            fail(f"{pkg}: package.json does not declare \"textualSources\"")
        update_package(hydra_root, dist_json_root, pkg)
    log("done")


def run_deep(fn):
    """Run fn with a large stack and recursion limit: inference on hydra-kernel recurses far past Python's defaults.

    The worker is a daemon thread, so a Ctrl-C (a KeyboardInterrupt in the joining main thread) ends the process."""
    sys.setrecursionlimit(200000)
    threading.stack_size(512 * 1024 * 1024)
    err = []

    def target():
        try:
            fn()
        except BaseException as e:  # noqa: BLE001
            err.append(e)

    t = threading.Thread(target=target, daemon=True)
    t.start()
    t.join()
    if err:
        if isinstance(err[0], SystemExit):
            sys.exit(err[0].code)
        raise err[0]


if __name__ == "__main__":
    run_deep(main)
