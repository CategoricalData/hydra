"""Step 3 of hydra-migrate: decode module JSON with the installed Hydra and print it as canonical .hydra.

Runs inside an environment holding the *target* version's Hydra (hydra.generation is the head's loader).
Usage: python -I from_json.py IN.json OUT.hydra
"""
import sys

from hydra.core.print.packaging import module_definition
from hydra.generation import bootstrap_graph, bootstrap_schema_map, decode_module, parse_json_file


def main(src, dst):
    mod = decode_module(bootstrap_graph(), bootstrap_schema_map(), parse_json_file(src))
    with open(dst, "w", encoding="utf-8") as f:
        f.write(module_definition(mod))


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
        sys.exit("usage: from_json.py IN.json OUT.hydra")
    run_deep(main, sys.argv[1], sys.argv[2])
