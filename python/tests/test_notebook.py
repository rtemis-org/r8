"""What Jupyter and IPython show of a value, a table, and a class.

IPython calls `_repr_html_()` of an object, and of a class where it is a method of
Python, and `_repr_pretty_(printer, cycle)` of the class of the object.
"""

import re
from html import unescape
from types import MethodType
from typing import Any

import pytest

from rtemis import r8

FORGED = "<script>alert(1)</script>"
SHOWN = "&lt;script&gt;alert(1)&lt;/script&gt;"


class Key(r8.Struct, namespace="notebook_test", description=FORGED):
    label: str = r8.type_character()
    token: str = r8.field(r8.type_character(), sensitive=True)


class Keys(r8.Table, namespace="notebook_test", rules=r8.rule("n > 0")):
    label: r8.Vec[str] = r8.column(r8.type_character(), name=FORGED)
    token: r8.Vec[str] = r8.column(r8.type_character(), sensitive=True)
    n: r8.Vec[int] = r8.column(r8.type_integer())


KEY = Key(label=FORGED, token="hunter2")
KEYS = Keys(label=[FORGED, "b"], token=["hunter2", "x"], n=[1, 2])


class Printer:
    """The two parts of IPython's printer that a class reads."""

    def __init__(self, depth: int) -> None:
        self.stack = list(range(depth))
        self.shown = ""

    def text(self, text: str) -> None:
        self.shown += text


def text_of(html: str) -> str:
    return unescape(re.sub("<[^>]*>", "", html))


def pretty(x: Any, depth: int = 1) -> str:
    printer = Printer(depth)
    type(x)._repr_pretty_(x, printer, False)
    return printer.shown


@pytest.mark.parametrize("x", [KEY, KEYS, Key, Keys], ids=str)
def test_html_escapes_each_text_and_withholds_what_is_sensitive(x: Any) -> None:
    shown = x._repr_html_()
    assert SHOWN in shown
    assert "<script" not in shown and "hunter2" not in shown


def test_the_html_of_a_value_and_of_a_table() -> None:
    value, table = KEY._repr_html_(), KEYS._repr_html_()
    assert value.startswith('<pre class="r8"') and "&lt;sensitive&gt;" in value
    assert "&lt;sensitive&gt;" in table
    # The lines of the box join, and it holds what `repr()` prints in 80 characters.
    assert table.startswith(
        '<pre class="r8" style="line-height:normal;white-space:pre;overflow-x:auto">'
    )
    assert text_of(table) == repr(KEYS)


def test_a_long_table_shows_its_first_and_last_rows() -> None:
    n = 1000
    long = Keys(label=["a"] * n, token=["b"] * n, n=range(1, n + 1))
    shown = text_of(long._repr_html_())
    assert (
        "│     0 │" in shown and "│   999 │" in shown and "990 rows not shown" in shown
    )


def test_a_class_shows_its_declaration() -> None:
    text = pretty(Key)
    assert text.startswith("<r8 struct notebook_test::Key v1>")
    assert FORGED in text and "token" in text
    text = pretty(Keys)
    assert text.startswith("<r8 table type notebook_test::Keys v1>")
    assert "n > 0" in text


def test_a_class_within_another_object_is_named() -> None:
    assert pretty(Key, depth=2) == repr(Key)
    assert repr(Key) == "<class 'test_notebook.Key'>"


def test_ipython_finds_the_html_of_a_class() -> None:
    assert isinstance(Key._repr_html_, MethodType)
    for base in (r8.Struct, r8.Table):
        assert not isinstance(getattr(base, "_repr_html_", None), MethodType)
        assert pretty(base) == repr(base)
