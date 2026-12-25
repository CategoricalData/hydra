"""Acceptance test: for each fixture, the migrated module equals the module the target parses from the migrated text.

Usage: check_fixtures.py FROM_PYTHON|- TO_PYTHONPATH|- FIXTURE_DIR...  (`-`: build the target from PyPI)
Each FIXTURE_DIR is named `<from>-to-<to>` (e.g. 0.18.2-to-0.19.0); the versions come from the name.
Runs the CLI's own pipeline (to_json in the source environment, the JSON migrations, from_json in the target
environment), reparses the output under the target, and compares the modules (cli.reparses_same).
"""
import argparse
import os
import sys
import tempfile

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import cli  # noqa: E402


def main(from_py, to_path, dirs):
    failed = 0
    for d in dirs:
        from_version, to_version = os.path.basename(os.path.normpath(d)).split("-to-")
        args = argparse.Namespace(from_version=from_version, to_version=to_version,
                                  to_path=None if to_path == "-" else to_path)
        with tempfile.TemporaryDirectory() as root:
            failed += run(args, root, from_py, d)
    sys.exit(1 if failed else 0)


def run(args, root, from_py, d):
    if from_py == "-":
        from_py = cli.make_venv(args.from_version, root)
    tgt = cli.target_cmd(args, root)
    failed = 0
    for name in sorted(n for n in os.listdir(d) if n.endswith(".hydra")):
        with tempfile.TemporaryDirectory() as tmp:
            try:
                _text, migrated, out, j3 = cli.migrate_text(os.path.join(d, name), args, from_py, tgt, tmp)
                ok = cli.reparses_same(tgt, out, j3, migrated, tmp)
            except RuntimeError as e:
                print(f"FAIL {name}: {e}")
                failed += 1
                continue
        print(("ok   " if ok else "FAIL ") + name)
        failed += not ok
    return failed


if __name__ == "__main__":
    main(sys.argv[1], sys.argv[2], sys.argv[3:])
