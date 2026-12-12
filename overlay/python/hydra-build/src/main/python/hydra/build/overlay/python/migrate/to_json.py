"""Step 1 of hydra-migrate: parse a .hydra file with the installed Hydra and write its module JSON.

Runs inside an environment holding the *source* version's hydra-python wheel.
Usage: python -I to_json.py IN.hydra OUT.json
"""
import sys

from hydra.core.bootstrap import types_by_name
from hydra.core.codegen import module_to_json
from hydra.core.overlay.python.dsl.python import FrozenDict, Left
from hydra.core.parse.packaging import parse_module
from hydra.core.scoping import f_type_to_type_scheme
from hydra.core.strip import deannotate_type_recursive


def schema_map():
    return FrozenDict({n: deannotate_type_recursive(f_type_to_type_scheme(t).body)
                       for n, t in types_by_name.items()})


def main(src, dst):
    with open(src, encoding="utf-8") as f:
        text = f.read()
    parsed = parse_module(text)
    if isinstance(parsed, Left):
        sys.exit(f"{src}: {parsed.value}")
    out = module_to_json(schema_map(), parsed.value)
    if isinstance(out, Left):
        sys.exit(f"{src}: JSON encoding failed: {out.value}")
    with open(dst, "w", encoding="utf-8") as f:
        f.write(out.value)


def run_deep(fn, *args):
    """Run fn with a large stack and recursion limit: the generated parser and printer recurse deeply on big modules."""
    import threading
    sys.setrecursionlimit(200000)
    threading.stack_size(512 * 1024 * 1024)
    err = []
    def target():
        try:
            fn(*args)
        except BaseException as e:  # noqa: BLE001
            err.append(e)
    t = threading.Thread(target=target)
    t.start()
    t.join()
    if err:
        raise err[0]


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit("usage: to_json.py IN.hydra OUT.json")
    run_deep(main, sys.argv[1], sys.argv[2])
