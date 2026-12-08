"""Declared-variant order for coder-generated unions, per docs/specification/ordering-and-equality.md.

Two different variants of any generated union compare by the order the union declares them, read from the
``__variants__`` attribute the Python coder emits on every variant class. Declared order here deliberately
differs from name order. See #882."""

from __future__ import annotations

import pytest

from hydra.core.overlay.python.util._compare import compare


class Zeta:
    __variants__ = ("Zeta", "Alpha", "Mid")

    def __init__(self, value):
        self.value = value


class Alpha:
    __variants__ = ("Zeta", "Alpha", "Mid")

    def __init__(self, value):
        self.value = value


class Mid:
    __variants__ = ("Zeta", "Alpha", "Mid")

    def __init__(self, value):
        self.value = value


def test_mixed_variants_follow_declared_order():
    assert compare(Zeta(9), Alpha(0)) == -1
    assert compare(Alpha(0), Zeta(9)) == 1
    assert compare(Alpha(5), Mid(1)) == -1
    assert compare(Mid(1), Zeta(1)) == 1


def test_same_variant_compares_by_payload():
    assert compare(Alpha(1), Alpha(2)) == -1
    assert compare(Alpha(2), Alpha(1)) == 1
    assert compare(Alpha(1), Alpha(1)) == 0


def test_shacl_max_count_before_min_count():
    model = pytest.importorskip("hydra.rdf.shacl.model")
    assert compare(model.PropertyShapeConstraintMaxCount(1), model.PropertyShapeConstraintMinCount(1)) == -1
    assert compare(model.PropertyShapeConstraintMinCount(1), model.PropertyShapeConstraintMaxCount(1)) == 1
