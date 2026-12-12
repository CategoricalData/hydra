"""hydra-migrate: move .hydra sources (or module JSON) between Hydra versions, via module JSON (#926).

  cli.py --from 0.18.1 --to 0.18.2 [--check | --in-place] FILE_OR_DIR...
  cli.py json --from V1 --to V2 IN.json OUT.json

Steps 1 and 3 run in separate environments: the source version's hydra-python in a venv made with uv
(--from-python PYTHON uses an existing one), the target version from PyPI the same way, or from a source tree
given by --to-path (a PYTHONPATH, for unpublished versions). Default (no flag): print the migrated text to stdout
for a single file; --check lists files that would change; --in-place rewrites only if the result re-parses
under the target to the same module.
"""
import argparse
import concurrent.futures
import json
import os
import subprocess
import sys
import tempfile

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
from migrations import migrate_json, same_module  # noqa: E402


def make_venv(version, root):
    venv = os.path.join(root, "venv-" + version)
    if not os.path.isdir(venv):
        subprocess.run(["uv", "venv", "-q", venv], check=True)
        subprocess.run(["uv", "pip", "install", "-q", "--python", os.path.join(venv, "bin", "python"),
                        "hydra-python==" + version], check=True)
    return os.path.join(venv, "bin", "python")


def target_cmd(args, root):
    """Argv prefix that runs a script under the target Hydra."""
    if args.to_path:
        return [sys.executable, "-I", os.path.join(HERE, "run_with_path.py"), args.to_path]
    return [make_venv(args.to_version, root), "-I"]


def files_under(paths):
    for p in paths:
        if os.path.isdir(p):
            for d, _, fs in os.walk(p):
                for f in sorted(fs):
                    if f.endswith(".hydra"):
                        yield os.path.join(d, f)
        else:
            yield p


def run(argv):
    """Run a step, keeping only the last line of its stderr (the generated code's tracebacks are long)."""
    r = subprocess.run(argv, stderr=subprocess.PIPE, text=True)
    if r.returncode != 0:
        lines = r.stderr.strip().splitlines()
        raise RuntimeError(lines[-1] if lines else f"exit {r.returncode}")


def migrate_text(path, args, src_py, tgt, tmp):
    j1, j2, out, j3 = (os.path.join(tmp, n) for n in ("a.json", "b.json", "out.hydra", "c.json"))
    run([src_py, "-I", os.path.join(HERE, "to_json.py"), path, j1])
    with open(j1, encoding="utf-8") as f:
        migrated = migrate_json(args.from_version, args.to_version, json.load(f))
    with open(j2, "w", encoding="utf-8") as f:
        json.dump(migrated, f, ensure_ascii=False)
    run(tgt + [os.path.join(HERE, "from_json.py"), j2, out])
    r = subprocess.run([sys.executable, "-I", os.path.join(HERE, "comments.py"), path, out])
    if r.returncode != 0:
        raise RuntimeError("comment re-attachment failed")
    text = open(out, encoding="utf-8").read()
    return text, migrated, out, j3


def reparses_same(tgt, out, j3, migrated, tmp):
    """The module the target parses from the migrated text equals the migrated module (ignoring spans)."""
    run(tgt + [os.path.join(HERE, "to_json.py"), out, j3])
    with open(j3, encoding="utf-8") as f:
        return same_module(migrated, json.load(f))


def main(argv=None):
    argv = sys.argv[1:] if argv is None else argv
    if argv and argv[0] == "json":
        jp = argparse.ArgumentParser(prog="hydra-migrate json", description="apply the JSON migrations only")
        jp.add_argument("--from", dest="from_version", required=True)
        jp.add_argument("--to", dest="to_version", required=True)
        jp.add_argument("infile")
        jp.add_argument("outfile")
        args = jp.parse_args(argv[1:])
        with open(args.infile, encoding="utf-8") as f:
            data = json.load(f)
        with open(args.outfile, "w", encoding="utf-8") as f:
            json.dump(migrate_json(args.from_version, args.to_version, data), f, indent=2, ensure_ascii=False)
        return 0
    ap = argparse.ArgumentParser(prog="hydra-migrate", epilog="also: hydra-migrate json --from V1 --to V2 IN OUT")
    ap.add_argument("--from", dest="from_version")
    ap.add_argument("--to", dest="to_version")
    ap.add_argument("--check", action="store_true", help="list files that would change")
    ap.add_argument("--in-place", action="store_true", help="rewrite files (only if the result re-parses the same)")
    ap.add_argument("--from-python", help="python of an existing environment with the source Hydra")
    ap.add_argument("--to-path", help="PYTHONPATH of a target Hydra source tree (unpublished versions)")
    ap.add_argument("--jobs", type=int, default=1, help="files to migrate in parallel")
    ap.add_argument("files", nargs="*", metavar="FILE_OR_DIR")
    args = ap.parse_args(argv)
    if not (args.from_version and args.to_version and args.files):
        ap.error("--from, --to and FILE_OR_DIR are required")
    if args.check and args.in_place:
        ap.error("--check and --in-place are exclusive")
    status = 0
    with tempfile.TemporaryDirectory() as root:
        src_py = args.from_python or make_venv(args.from_version, root)
        tgt = target_cmd(args, root)

        def one(path):
            """Migrate one file; returns (ok, stdout text, stderr text)."""
            with tempfile.TemporaryDirectory() as tmp:
                try:
                    text, migrated, out, j3 = migrate_text(path, args, src_py, tgt, tmp)
                except RuntimeError as e:
                    return False, "", f"error: {path}: could not be migrated (already {args.to_version}?): {e}\n"
                changed = text != open(path, encoding="utf-8").read()
                if args.check:
                    return True, path + "\n" if changed else "", ""
                if not args.in_place:
                    return True, text, ""
                if not changed:
                    return True, "", ""
                try:
                    same = reparses_same(tgt, out, j3, migrated, tmp)
                    why = "migrated text does not re-parse to the migrated module"
                except RuntimeError as e:
                    same, why = False, f"migrated text does not re-parse: {e}"
                if not same:
                    return False, "", f"error: {path}: {why}; not written\n"
                with open(path, "w", encoding="utf-8") as f:
                    f.write(text)
                return True, f"migrated {path}\n", ""

        with concurrent.futures.ThreadPoolExecutor(max_workers=args.jobs) as pool:
            for ok, out_text, err_text in pool.map(one, list(files_under(args.files))):
                sys.stdout.write(out_text)
                sys.stdout.flush()
                sys.stderr.write(err_text)
                status |= not ok
    return status


if __name__ == "__main__":
    sys.exit(main())
