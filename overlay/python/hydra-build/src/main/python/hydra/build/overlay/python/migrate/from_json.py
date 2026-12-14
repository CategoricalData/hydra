"""Step 3 of hydra-migrate: decode module JSON with the installed Hydra and print it as canonical .hydra.

Runs inside an environment holding the *target* version's hydra-kernel, and uses only what the published wheel ships
(the Python head's hydra.generation is not part of it).
Usage: python -I from_json.py IN.json OUT.hydra
"""
import json
import sys
from decimal import Decimal

import hydra.core.decode.packaging as decode_packaging
import hydra.core.json.decode as json_decode
import hydra.core.json.model as json_model
from hydra.core.bootstrap import types_by_name
from hydra.core.graph import Graph
from hydra.core.model import Name, TypeVariable
from hydra.core.overlay.python.dsl.python import FrozenDict, Left, Right
from hydra.core.overlay.python.sources.libraries import standard_library
from hydra.core.print.packaging import module_definition
from hydra.core.scoping import f_type_to_type_scheme
from hydra.core.strip import deannotate_type_recursive

MODULE = Name("hydra.core.packaging.Module")


def to_hydra_json(obj):
    """Python JSON (parsed with parse_float=Decimal, which keeps scale) to a hydra.core.json.model.Value."""
    if obj is None:
        return json_model.ValueNull()
    if isinstance(obj, bool):
        return json_model.ValueBoolean(obj)
    if isinstance(obj, (Decimal, int)):
        return json_model.ValueNumber(Decimal(obj))
    if isinstance(obj, str):
        return json_model.ValueString(obj)
    if isinstance(obj, list):
        return json_model.ValueArray(tuple(to_hydra_json(x) for x in obj))
    if isinstance(obj, dict):
        return json_model.ValueObject(tuple((k, to_hydra_json(v)) for k, v in obj.items()))
    raise ValueError(f"unexpected JSON type: {type(obj)}")


def bootstrap_graph():
    return Graph(bound_terms=FrozenDict({}), bound_types=FrozenDict({}), class_constraints=FrozenDict({}),
                 lambda_variables=frozenset(), metadata=FrozenDict({}), primitives=FrozenDict(standard_library()),
                 schema_types=FrozenDict({}), type_variables=frozenset())


def schema_map():
    return FrozenDict({n: deannotate_type_recursive(f_type_to_type_scheme(t).body)
                       for n, t in types_by_name.items()})


def decode_module(value):
    term = json_decode.from_json(schema_map(), False, MODULE, TypeVariable(MODULE), value)
    if isinstance(term, Left):
        raise RuntimeError(f"module JSON decode error: {term.value}")
    mod = decode_packaging.module(bootstrap_graph(), term.value)
    if isinstance(mod, Left):
        raise RuntimeError(f"module decode error: {mod.value.value}")
    return mod.value


def main(src, dst):
    with open(src, encoding="utf-8") as f:
        value = to_hydra_json(json.load(f, parse_float=Decimal))
    with open(dst, "w", encoding="utf-8") as f:
        f.write(module_definition(decode_module(value)))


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
