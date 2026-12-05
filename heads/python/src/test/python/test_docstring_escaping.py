"""Regression test for #876: the Python coder must emit valid Python for any doc string.

A raw triple-double-quoted string cannot represent a content containing three double quotes,
nor one that ends with a double quote or a backslash. ``hydra.python.serde.string_to_expr``
falls back to a non-raw, escaped string in those cases, and keeps the raw form otherwise.
"""

import ast

import pytest
from hydra.core.overlay.python.dsl.python import Given
from hydra.core.serialization import print_expr
from hydra.python.serde import string_to_expr
from hydra.python.syntax import QuoteStyle, String, StringPrefix


def _emit(doc):
    s = String(value=doc, prefix=Given(StringPrefix.RAW), quote_style=QuoteStyle.TRIPLE_DOUBLE)
    return print_expr(string_to_expr(s))


@pytest.mark.parametrize("doc", [
    '"In-Warehouse"',            # ends with a quote
    'say """hi""" now',          # contains triple quotes
    'a trailing backslash \\',   # ends with a backslash
    '"starts with a quote',      # starts with a quote only
    'lambda \\x.e and "quotes" inside',
    'multi\nline "doc"',
    '',
])
def test_docstring_round_trips(doc):
    text = _emit(doc)
    assert ast.literal_eval(text) == doc


def test_safe_docstring_keeps_raw_form():
    assert _emit("plain \\x.e doc") == 'r"""plain \\x.e doc"""'
