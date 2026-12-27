#!/usr/bin/env python3
"""Offline name-resolution and ordering check for .hydra sources (#1069).

Parses the given .hydra modules together with the generated Python kernel (hydra.core.parse.packaging.parse_modules),
resolving their names against the dependency modules in dist/json. Reports unresolved or ambiguous names and imports
missing their alias (parse_modules fails with a message), and definitions out of lexicographic order (the packaging
rule, hydra.core.validate.packaging.checkDefinitionOrdering).

Not meant to be run directly: bin/check-hydra-sources.sh assembles the kernel directory and puts it on PYTHONPATH,
caps memory, and passes the arguments through.

Usage: check-hydra-sources.py --root <dist root> --repo <worktree> [--compare REV] FILE.hydra...

With --compare REV, also parses each file's version at REV (git show) the same way and reports definitions that were
added, removed or changed. This catches mechanical rewrites that parse cleanly but silently drop data.
"""
import argparse
import hashlib
import os
import pickle
import re
import subprocess
import sys
import threading
import time

# The combinator parser recurses deeply: a module of a few thousand lines overflows the default stack.
sys.setrecursionlimit(2000000)
threading.stack_size(1024 * 1024 * 1024)

MODULE_RE = re.compile(r"^module (\S+)", re.M)
IMPORT_RE = re.compile(r"^import (\S+)", re.M)


def find_json(root, module_name):
    """The dist/json file holding a module, searching every package's src/main/json."""
    rel = module_name.replace(".", "/") + ".json"
    json_root = os.path.join(root, "dist", "json")
    for pkg in sorted(os.listdir(json_root)):
        for tree in ("main", "test"):
            base = os.path.join(json_root, pkg, "src", tree, "json")
            if os.path.isfile(os.path.join(base, rel)):
                return base
    return None


def strict_packages(repo):
    """The packages held to the fatal packaging profile (hydra.build.packaging.strictPackagingPackages)."""
    try:
        text = open(os.path.join(repo, "packages", "hydra-build", "src", "main", "hydra", "hydra", "build",
                                 "packaging.hydra"), encoding="utf-8").read()
        block = text[text.index("term strictPackagingPackages"):]
        return set(re.findall(r'PackageName\{"([^"]+)"\}', block.split("\n\n", 1)[0]))
    except (OSError, ValueError):
        return None


def manifest_modules(root):
    """(main, test) module names from every package's dist/json manifest."""
    import glob
    import json
    main, test = set(), set()
    for m in glob.glob(os.path.join(root, "dist", "json", "*", "src", "main", "json", "manifest.json")):
        try:
            data = json.load(open(m, encoding="utf-8"))
        except (OSError, ValueError):
            continue
        main.update(data.get("mainModules", []))
        test.update(data.get("testModules", []))
    return main, test


def order_errors(root, files, modules, repo):
    """(fatal, warnings): adjacent definitions whose local names are not in ASCII order.

    Matches the build: structural validation covers a package's main modules only, not its test modules (the manifest's
    testModules; a module the manifest does not know yet counts as a test module when its name has a `test` segment),
    and the ordering rule is an error under the strict packaging profile and a warning under the relaxed one
    (hydra.build.packaging).
    """
    strict = strict_packages(repo)
    main_names, test_names = manifest_modules(root)
    fatal, warnings = [], []
    for f, m in zip(files, modules):
        rel = os.path.relpath(f, repo).split(os.sep)
        name = m.name.value
        if name in test_names or (name not in main_names and "test" in name.split(".")):
            continue
        pkg = rel[1] if rel[0] == "packages" and len(rel) > 1 else None
        is_fatal = strict is None or pkg is None or pkg in strict
        prefix = m.name.value + "."
        prev = None
        for d in m.definitions:
            name = d.value.name.value
            local = name[len(prefix):] if name.startswith(prefix) else name
            if prev is not None and local < prev:
                (fatal if is_fatal else warnings).append(
                    f"{m.name.value}: definition '{local}' follows '{prev}' but sorts before it")
            prev = local
    return fatal, warnings


def at_rev(repo, rev, path):
    """The text of a file at a revision, or None when it did not exist there."""
    rel = os.path.relpath(path, repo)
    r = subprocess.run(["git", "-C", repo, "show", f"{rev}:{rel}"], capture_output=True, text=True)
    return r.stdout if r.returncode == 0 else None


def compare(repo, rev, deps_mods, files, new_modules, parse_modules, Left):
    """Definitions that differ between each module at REV and now; True when any do."""
    old_sources = [(f, t) for f in files if (t := at_rev(repo, rev, f)) is not None]
    if not old_sources:
        print(f"COMPARE: none of the files exist at {rev}", flush=True)
        return False
    old = parse_modules(deps_mods, old_sources)
    if isinstance(old, Left):
        print(f"COMPARE: the {rev} version does not resolve: {old.value}", flush=True)
        return True
    new_by_name = {m.name.value: m for m in new_modules}
    differs = False
    for om in old.value:
        nm = new_by_name.get(om.name.value)
        if nm is None:
            continue
        od = {d.value.name.value: d for d in om.definitions}
        nd = {d.value.name.value: d for d in nm.definitions}
        for n in sorted(od.keys() - nd.keys()):
            print(f"COMPARE: {om.name.value}: definition removed since {rev}: {n}", flush=True)
            differs = True
        for n in sorted(nd.keys() - od.keys()):
            print(f"COMPARE: {om.name.value}: definition added since {rev}: {n}", flush=True)
            differs = True
        for n in sorted(od.keys() & nd.keys()):
            if od[n] != nd[n]:
                print(f"COMPARE: {om.name.value}: definition changed since {rev}: {n}", flush=True)
                differs = True
    return differs


def defined_elsewhere_hint(repo, msg):
    """When an unresolved bare name is defined by a .hydra source of the worktree, say that dist/json is out of step."""
    m = re.search(r"unresolved bare name reference: '([^']+)'", msg)
    if not m:
        return ""
    pat = re.compile(r"^(?:term|type|primitive)\s+" + re.escape(m.group(1)) + r"\b", re.M)
    for dirpath, _, names in os.walk(os.path.join(repo, "packages")):
        if os.sep + "build" in dirpath or os.sep + "node_modules" in dirpath:
            continue
        for n in names:
            if n.endswith(".hydra"):
                f = os.path.join(dirpath, n)
                try:
                    if pat.search(open(f, encoding="utf-8").read()):
                        return (f"\n  hint: '{m.group(1)}' is defined in {os.path.relpath(f, repo)}, so the dist/json used for "
                                f"dependencies is out of step with this worktree: pass --dist-root <this worktree> "
                                f"(its own dist/json) or give that file too")
                except OSError:
                    pass
    return ""


def collect_resolution_errors(PA, Left, Right):
    """Make parse_modules keep going after a definition fails to resolve, recording each failure.

    parse_modules stops at the first definition whose names do not resolve. The generated module looks the per-
    definition resolver up in its globals on every call, so a wrapper that records the Left and returns the definition
    unchanged lets the rest of the module (and the other modules) be checked in the same run.
    """
    errors = []
    original = PA.resolve_name_refs_in_definition_with

    def resolve(mod_name, own_names, universe, def_):
        r = original(mod_name, own_names, universe, def_)
        if isinstance(r, Left):
            errors.append((mod_name.value, def_.value.name.value, r.value))
            return Right(def_)
        return r

    PA.resolve_name_refs_in_definition_with = resolve
    return errors


def memoize_parse_module(PA, kernel_id):
    """Parse each distinct source text once per run, and once per kernel across runs.

    parse_modules parses every file twice (a first pass, then again against the resolved universe) and the syntax
    pre-pass parses it a third time; the combinator parser dominates the run time. The result is a pure function of the
    text and the kernel, so it is kept in memory and, when HYDRA_CHECK_CACHE names a directory, pickled there keyed by
    the text's hash and the kernel's identity. A cache entry that fails to load is ignored.
    """
    original = PA.parse_module
    memo = {}
    cache_dir = os.environ.get("HYDRA_CHECK_CACHE")

    def parse(text):
        if text in memo:
            return memo[text]
        path = None
        if cache_dir:
            key = hashlib.sha256((kernel_id + "\0" + text).encode("utf-8")).hexdigest()
            path = os.path.join(cache_dir, key + ".pkl")
            try:
                with open(path, "rb") as f:
                    memo[text] = pickle.load(f)
                return memo[text]
            except Exception:
                pass
        r = original(text)
        memo[text] = r
        if path:
            try:
                os.makedirs(cache_dir, exist_ok=True)
                tmp = path + f".{os.getpid()}"
                with open(tmp, "wb") as f:
                    pickle.dump(r, f, protocol=pickle.HIGHEST_PROTOCOL)
                os.replace(tmp, path)
            except Exception:
                pass
        return r

    PA.parse_module = parse


def memoize_name_resolution(PA):
    """Resolve each (module, bare name) once.

    Every resolution scans the whole universe, and a module repeats the same few bare names many times; the result
    depends only on the module and the name, so it is kept for the run.
    """
    original = PA.resolve_name_ref_with
    memo = {}

    def resolve(mod_name, own_names, universe, n):
        key = (mod_name.value, n.value)
        if key not in memo:
            memo[key] = original(mod_name, own_names, universe, n)
        return memo[key]

    PA.resolve_name_ref_with = resolve


def derived_module_names(root):
    """The synthesized encoder and decoder modules of every package in dist/json.

    The build resolves bare names against the dependency modules WITHOUT these (heads/java .../UpdateJson.java,
    parseUniverse, as in the Haskell pipeline): otherwise a bare `type` in a module importing hydra.core.print.model
    and hydra.core.decode.model is ambiguous. The manifest's mainEncodingModules names the sources they derive from.
    """
    import glob
    import json
    from hydra.core.decoding import decode_module_name
    from hydra.core.encoding import encode_module_name
    from hydra.core.packaging import ModuleName
    names = set()
    for m in glob.glob(os.path.join(root, "dist", "json", "*", "src", "main", "json", "manifest.json")):
        try:
            sources = json.load(open(m, encoding="utf-8")).get("mainEncodingModules", [])
        except (OSError, ValueError):
            continue
        for src in sources:
            names.add(encode_module_name(ModuleName(src)).value)
            names.add(decode_module_name(ModuleName(src)).value)
    return names


def load_dependency(G, ModuleName, base, name, kernel_id):
    """A dependency module from its dist/json file, via the pickle cache when HYDRA_CHECK_CACHE is set.

    Decoding a module's JSON dominates the load time. The entry is keyed by the file's path, size and mtime and by the
    kernel's identity, so a regenerated dist/json or kernel misses; an entry that fails to load is ignored.
    """
    cache_dir = os.environ.get("HYDRA_CHECK_CACHE")
    path = os.path.join(base, name.replace(".", "/") + ".json")
    entry = None
    if cache_dir:
        st = os.stat(path)
        key = hashlib.sha256(f"{kernel_id}\0{path}\0{st.st_size}\0{st.st_mtime_ns}".encode()).hexdigest()
        entry = os.path.join(cache_dir, "dep-" + key + ".pkl")
        try:
            with open(entry, "rb") as f:
                return pickle.load(f)
        except Exception:
            pass
    loaded = G.load_modules_from_json(base, [ModuleName(name)])
    if entry:
        try:
            os.makedirs(cache_dir, exist_ok=True)
            tmp = entry + f".{os.getpid()}"
            with open(tmp, "wb") as f:
                pickle.dump(loaded, f, protocol=pickle.HIGHEST_PROTOCOL)
            os.replace(tmp, entry)
        except Exception:
            pass
    return loaded


def infer(root, mods, parsed, kernel_id, G, ModuleName):
    """Type-infer the parsed modules against their transitive dependencies; the error texts (empty when they all infer).

    The universe is the closure of the modules' dependencies in dist/json, derived encoder/decoder modules included
    (inference needs them even though name resolution does not). This is the Python-kernel equivalent of the type
    inference update-json runs, over the given modules only rather than a whole package.

    The modules are inferred in dependency order in groups of HYDRA_CHECK_INFER_GROUP (default 1), each result joining
    the universe for the next, so every step stays short, a progress line names the module being inferred (a timeout then
    says where it stopped), and a failure only skips the modules that depend on it.
    """
    from hydra.core import codegen
    from hydra.core.overlay.python.dsl.python import Left
    from hydra.core.typing import InferenceContext
    import hydra.core.print.errors as PE
    own = {m.name.value for m in parsed}
    loaded = {}
    todo = [d.module.value for m in parsed for d in m.dependencies]
    while todo:
        n = todo.pop()
        if n in loaded or n in own:
            continue
        base = find_json(root, n)
        if base is None:
            return [f"dependency {n}: no dist/json module of that name (stale dist/json?)"]
        m = load_dependency(G, ModuleName, base, n, kernel_id)[0]
        loaded[n] = m
        todo.extend(d.module.value for d in m.dependencies)
    # dependency order among the given modules
    by_name = {m.name.value: m for m in parsed}
    order, seen = [], set()

    def visit(n):
        if n in seen:
            return
        seen.add(n)
        for d in by_name[n].dependencies:
            if d.module.value in by_name:
                visit(d.module.value)
        order.append(n)

    for n in sorted(by_name):
        visit(n)
    group = max(1, int(os.environ.get("HYDRA_CHECK_INFER_GROUP", "1")))
    universe = list(loaded.values())
    ctx = InferenceContext(fresh_type_variable_count=0, trace=())
    failed, errors = set(), []
    for i in range(0, len(order), group):
        names = order[i:i + group]
        blocked = [d.module.value for n in names for d in by_name[n].dependencies if d.module.value in failed]
        if blocked:
            failed.update(names)
            print(f"infer {', '.join(names)}: skipped (depends on {blocked[0]}, which failed)", flush=True)
            continue
        print(f"infer {', '.join(names)}: ...", flush=True)
        t = time.time()
        res = codegen.infer_modules_given(ctx, G.bootstrap_graph(), tuple(universe), tuple(by_name[n] for n in names))
        if isinstance(res, Left):
            failed.update(names)
            errors.append(f"{', '.join(names)}: {PE.error(res.value)}")
            print(f"infer {', '.join(names)}: FAILED in {time.time() - t:.0f}s", flush=True)
        else:
            universe.extend(res.value)
            print(f"infer {', '.join(names)}: ok in {time.time() - t:.0f}s", flush=True)
    return errors


def first_difference(a, b, path=""):
    """The path and the two values at the first place two JSON values differ, or None."""
    if type(a) is not type(b):
        return path, a, b
    if isinstance(a, dict):
        for k in sorted(a.keys() | b.keys()):
            if k not in a or k not in b:
                return f"{path}/{k}", a.get(k, "<absent>"), b.get(k, "<absent>")
            d = first_difference(a[k], b[k], f"{path}/{k}")
            if d:
                return d
        return None
    if isinstance(a, list):
        for i, (x, y) in enumerate(zip(a, b)):
            d = first_difference(x, y, f"{path}[{i}]")
            if d:
                return d
        if len(a) != len(b):
            return f"{path}[len]", len(a), len(b)
        return None
    return None if a == b else (path, a, b)


def drop_nulls(x):
    """JSON without null-valued object keys: the Haskell encoder writes an absent optional as null, the Python one omits it."""
    if isinstance(x, dict):
        return {k: drop_nulls(v) for k, v in x.items() if v is not None}
    if isinstance(x, list):
        return [drop_nulls(v) for v in x]
    return x


def compare_twins(twin_dir, mods, G):
    """Compare each parsed module with its DSL twin's JSON (written by the Haskell driver); True when any differ.

    Both sides are serialized by the kernel's moduleToJson against the bootstrap schema, so JSON equality is the
    structural equality LoadedUniverseSpec checks (kernel .hydra against the DSL twin). The report names the first
    differing definition and the first differing place inside it.
    """
    import json
    from hydra.core import codegen
    from hydra.core.overlay.python.dsl.python import Left
    schema = G.bootstrap_schema_map()
    differs = False
    for m in mods:
        path = os.path.join(twin_dir, m.name.value + ".json")
        if not os.path.exists(path):
            continue
        r = codegen.module_to_json(schema, m)
        if isinstance(r, Left):
            print(f"TWIN: {m.name.value}: cannot serialize the parsed module: {r.value}", flush=True)
            differs = True
            continue
        mine, theirs = drop_nulls(json.loads(r.value)), drop_nulls(json.load(open(path, encoding="utf-8")))
        if mine == theirs:
            print(f"TWIN: {m.name.value}: equal to its DSL twin", flush=True)
            continue
        differs = True
        md = {d_name(d): d for d in mine.get("definitions", [])}
        td = {d_name(d): d for d in theirs.get("definitions", [])}
        if [d_name(d) for d in mine.get("definitions", [])] != [d_name(d) for d in theirs.get("definitions", [])]:
            print(f"TWIN: {m.name.value}: definitions differ in names or order: .hydra-only "
                  f"{sorted(md.keys() - td.keys())}, twin-only {sorted(td.keys() - md.keys())}", flush=True)
        for n in sorted(md.keys() & td.keys()):
            d = first_difference(md[n], td[n])
            if d:
                print(f"TWIN: {m.name.value}: definition {n.rsplit('.', 1)[-1]} differs at {d[0]}:\n"
                      f"    .hydra: {json.dumps(d[1])[:300]}\n    twin  : {json.dumps(d[2])[:300]}", flush=True)
                break
        else:
            d = first_difference({k: v for k, v in mine.items() if k != "definitions"},
                                 {k: v for k, v in theirs.items() if k != "definitions"})
            if d:
                print(f"TWIN: {m.name.value}: differs at {d[0]}: .hydra {json.dumps(d[1])[:200]} twin {json.dumps(d[2])[:200]}", flush=True)
    return differs


def d_name(d):
    """The name of a definition in a module's JSON."""
    for v in d.values() if isinstance(d, dict) else []:
        if isinstance(v, dict) and "name" in v:
            return v["name"] if isinstance(v["name"], str) else json_scalar(v["name"])
    return json_scalar(d)


def json_scalar(x):
    return x if isinstance(x, str) else repr(x)


def check(root, repo, files, rev=None, do_infer=False, twin_dir=None):
    import hydra.generation as G
    import hydra.core.parse.packaging as PA
    from hydra.core.overlay.python.dsl.python import Left, Right
    from hydra.core.packaging import ModuleName

    kernel_id = os.path.realpath(os.path.dirname(os.path.dirname(PA.__file__))) + str(os.path.getmtime(PA.__file__))
    memoize_parse_module(PA, kernel_id)
    sources = [(f, open(f, encoding="utf-8").read()) for f in files]
    own = set()
    for f, text in sources:
        m = MODULE_RE.search(text)
        if not m:
            print(f"{f}: no 'module' declaration", flush=True)
            return 1
        own.add(m.group(1))
    syntax_errors = []
    for f, text in sources:
        r = PA.parse_module(text)
        if isinstance(r, Left):
            syntax_errors.append(f"SYNTAX: {f}: {r.value}")
    if syntax_errors:
        print("\n".join(syntax_errors), flush=True)
        return 1
    deps = sorted({i for _, t in sources for i in IMPORT_RE.findall(t)} - own)
    t0 = time.time()
    derived = derived_module_names(root)
    mods = []
    for d in deps:
        if d in derived:
            continue
        base = find_json(root, d)
        if base is None:
            print(f"import {d}: no dist/json module of that name (stale dist/json, or a misspelled import)", flush=True)
            return 1
        mods.extend(load_dependency(G, ModuleName, base, d, kernel_id))
    t1 = time.time()
    memoize_name_resolution(PA)
    resolution_errors = collect_resolution_errors(PA, Left, Right)
    result = PA.parse_modules(mods, sources)
    if os.environ.get("HYDRA_CHECK_TIMING"):
        print(f"timing: load {len(deps)} dependencies {t1 - t0:.0f}s, resolve {time.time() - t1:.0f}s", flush=True)
    for mod, name, msg in resolution_errors:
        print(f"RESOLVE: {mod}: {name.rsplit('.', 1)[-1]}: {msg}{defined_elsewhere_hint(repo, msg)}", flush=True)
    if isinstance(result, Left):
        print(f"RESOLVE: {result.value}", flush=True)
        return 1
    fatal, warnings = order_errors(root, files, result.value, repo)
    for e in warnings:
        print(f"ORDER (warning, relaxed package): {e}", flush=True)
    for e in fatal:
        print(f"ORDER: {e}", flush=True)
    if resolution_errors or fatal:
        return 1
    if do_infer:
        t2 = time.time()
        errs = infer(root, mods, result.value, kernel_id, G, ModuleName)
        if os.environ.get("HYDRA_CHECK_TIMING"):
            print(f"timing: inference {time.time() - t2:.0f}s", flush=True)
        for e in errs:
            print(f"INFER: {e}"[:6000], flush=True)
        if errs:
            return 1
    if twin_dir and compare_twins(twin_dir, result.value, G):
        return 1
    if rev and compare(repo, rev, mods, files, result.value, PA.parse_modules, Left):
        return 1
    print(f"OK: {len(files)} module(s) parse, resolve{' and infer' if do_infer else ''} against {len(deps)} dependencies", flush=True)
    return 0


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--root", required=True)
    ap.add_argument("--repo", required=True, help="the git worktree the files belong to (for --compare)")
    ap.add_argument("--compare", metavar="REV")
    ap.add_argument("--twin-json", metavar="DIR", help="DIR/<module>.json from the DSL twins (written by the Haskell driver)")
    ap.add_argument("--infer", action="store_true", help="also type-infer the modules against their dependencies")
    ap.add_argument("files", nargs="+")
    args = ap.parse_args()
    os.environ["HYDRA_JSON_DIR"] = os.path.join(args.root, "dist", "json")
    rc = []

    def run():
        if os.environ.get("HYDRA_CHECK_PROFILE"):
            import cProfile, pstats
            pr = cProfile.Profile()
            rc.append(pr.runcall(check, args.root, args.repo, args.files, args.compare, args.infer, args.twin_json))
            pstats.Stats(pr).sort_stats("cumulative").print_stats(28)
        else:
            rc.append(check(args.root, args.repo, args.files, args.compare, args.infer, args.twin_json))

    t = threading.Thread(target=run)
    t.start()
    t.join()
    sys.exit(rc[0] if rc else 2)


if __name__ == "__main__":
    main()
