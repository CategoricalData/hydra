"""JSON-to-JSON migrations between Hydra versions, applied in order between to_json.py and from_json.py.

Each migration is identified by (from-version, to-version, change). A chain is the migrations whose version
steps lead from X to Y. Prototype: Python; the policy target is Hydra code (#926).
"""
import json
import struct
import sys

SOURCE_SPAN = {"variable": "sourceSpan"}


def _is_span_key(k):
    if k == SOURCE_SPAN:
        return True
    return isinstance(k, dict) and "annotated" in k and k["annotated"].get("body") == SOURCE_SPAN


def strip_source_spans(v):
    """0.18.1 -> 0.18.2: drop `sourceSpan` annotations. Offsets index the old text and are stale once reprinted."""
    if isinstance(v, list):
        return [strip_source_spans(x) for x in v]
    if not isinstance(v, dict):
        return v
    if set(v) == {"annotated"}:
        a = v["annotated"]
        ann = a.get("annotation")
        if isinstance(ann, dict) and set(ann) == {"map"}:
            entries = [e for e in ann["map"] if not _is_span_key(e["key"])]
            if not entries:
                return strip_source_spans(a["body"])
            a = dict(a, annotation={"map": entries})
        return {"annotated": {k: strip_source_spans(x) for k, x in a.items()}}
    return {k: strip_source_spans(x) for k, x in v.items()}


def type_scheme_variables_to_forall(m):
    """0.18.1 -> 0.18.2: a type definition's scheme variables become a Type.forall chain around the body.

    0.18.2 parses `type T = ∀a. X` to a scheme with no variables and `forall a. X` as the body (#926 facts 1.2).
    """
    for d in m.get("definitions", []):
        t = d.get("type")
        if t is None:
            continue
        scheme = t["body"]
        body = scheme["body"]
        for v in reversed(scheme.get("variables", [])):
            body = {"forall": {"parameter": v, "body": body}}
        scheme["variables"] = []
        scheme["body"] = body
    return m


def _round_float32(v):
    """Round every float32 literal to float32 precision: 0.18.1 JSON holds the widened double (3.140000104904175)
    where 0.18.2 holds the shortest float32 form (3.14); both are the same value."""
    if isinstance(v, list):
        return [_round_float32(x) for x in v]
    if not isinstance(v, dict):
        return v
    return {k: (struct.unpack("f", struct.pack("f", x))[0]
                if k == "float32" and isinstance(x, (int, float)) and not isinstance(x, bool)
                else _round_float32(x))
            for k, x in v.items()}


def same_module(migrated, reparsed):
    """The reparsed module equals the migrated one (ignoring spans), except that the printer may drop unused imports."""
    a, b = _round_float32(strip_source_spans(migrated)), _round_float32(strip_source_spans(reparsed))
    da, db = a.get("dependencies", []), b.get("dependencies", [])
    return all(x in da for x in db) and {**a, "dependencies": None} == {**b, "dependencies": None}


def unchanged(v):
    """0.18.2 -> 0.19.0: no kernel type that module JSON uses changed shape (checked by diffing the kernel type
    definitions between the tags), so module JSON is already in the 0.19.0 shape. The hop is registered so the chain
    exists; the breaking changes of this pair are in kernel function signatures and syntax, which the target's
    parser and printer handle (see the migrate README)."""
    return v


# (from, to, change, function), in chain order
MIGRATIONS = [
    ("0.18.1", "0.18.2", "type-scheme-variables-to-forall", type_scheme_variables_to_forall),
    ("0.18.1", "0.18.2", "strip-source-spans", strip_source_spans),
    ("0.18.2", "0.19.0", "module-json-unchanged", unchanged),
]


def chain(src, dst):
    """The migrations leading from version src to dst: each hop collects every migration leaving the current version."""
    out, cur = [], src
    while cur != dst:
        hop = [m for m in MIGRATIONS if m[0] == cur]
        if not hop:
            sys.exit(f"no migration chain from {src} to {dst}")
        out.extend(hop)
        cur = hop[0][1]
    return out


def migrate_json(src, dst, data):
    for _f, _t, _n, fn in chain(src, dst):
        data = fn(data)
    return data


if __name__ == "__main__":
    if len(sys.argv) != 5:
        sys.exit("usage: migrations.py FROM TO IN.json OUT.json")
    with open(sys.argv[3], encoding="utf-8") as f:
        data = json.load(f)
    with open(sys.argv[4], "w", encoding="utf-8") as f:
        json.dump(migrate_json(sys.argv[1], sys.argv[2], data), f, indent=2, ensure_ascii=False)
