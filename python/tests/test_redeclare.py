"""A class statement that runs again: what earlier classes and values take part in."""

import copy
import json
import traceback
from pathlib import Path
from typing import Any

import pytest

from rtemis import r8

T = """
class T(r8.Struct, namespace="redeclare_test"):
    a: float = r8.field(r8.type_double({0}), sensitive={1})
"""
S = """
class S(r8.Struct, namespace="redeclare_test"):
    t: T
    more: r8.Vec[T] = r8.type_vec(T)
"""
OUTER = """
class Outer(r8.Struct, namespace="redeclare_test"):
    s: S
"""
# A number whose digits no other text holds.
CONTENT = 7319.5


@pytest.fixture
def run() -> Any:
    held: dict[str, Any] = {"r8": r8, "__name__": "script"}

    def run(*statements: str) -> dict[str, Any]:
        for x in statements:
            exec(x, held)  # noqa: S102
        return dict(held)

    return run


def first(limit: str = "", sensitive: bool = False) -> str:
    return T.format(limit, sensitive)


def refused(kind: type[Exception], call: Any) -> str:
    with pytest.raises(kind) as e:
        call()
    assert getattr(e.value, "code", None) in ("declaration_changed", "value_problems")
    text = "".join(traceback.format_exception(e.value))
    assert "[declaration_changed]" in text and "7319" not in text
    return str(e.value)


def test_a_statement_that_runs_again_unchanged_keeps_its_values(run: Any) -> None:
    before = run(first(), S, OUTER)
    t = before["T"](a=1)
    s = before["S"](t=t, more=[t])
    after = run(first(), S, OUTER)
    assert after["S"](t=t, more=s.more) == s
    assert before["S"](t=after["T"](a=1), more=[t]) == s
    assert copy.replace(s, t=after["T"](a=1)) == s
    assert after["Outer"](s=s).s == s
    assert after["Outer"](s=s) == before["Outer"](s=s)
    assert r8.from_json(before["S"], r8.to_json(s)) == s


def test_a_class_that_names_an_earlier_declaration_is_refused(run: Any) -> None:
    held = run(first(), S, OUTER)
    s = held["S"](t=held["T"](a=1), more=[])
    now = run(first("max=9000"))
    t = now["T"](a=CONTENT)
    text = refused(r8.DeclarationError, lambda: held["S"](t=t, more=[]))
    assert "`S` was declared with a `T` that was declared again later." in text
    assert "declare `S` again, so that it takes the newer `T`" in text
    # `T` is two levels down from `Outer`.
    text = refused(r8.DeclarationError, lambda: held["Outer"](s=s))
    assert "`Outer` was declared with a `T` that was declared again later." in text
    refused(r8.DeclarationError, lambda: copy.replace(s, t=t))
    refused(r8.DeclarationError, lambda: r8.from_json(held["S"], "{}"))
    after = run(S, OUTER)
    x = after["Outer"](s=after["S"](t=t, more=[t]))
    assert x.s.t.a == CONTENT


def test_the_class_of_an_earlier_statement_makes_no_value(run: Any) -> None:
    held = run(first())
    run(first("max=9000"))
    text = refused(r8.DeclarationError, lambda: held["T"](a=CONTENT))
    assert "The class `T` was declared again after this one." in text
    table = """
class V(r8.Table, namespace="redeclare_test"):
    a: r8.Vec[float] = r8.column(r8.type_double({0}))
"""
    held = run(table.format(""))
    run(table.format("max=9000"))
    refused(r8.DeclarationError, lambda: held["V"](a=[CONTENT]))


def test_a_value_of_an_earlier_declaration_is_read_and_not_used(
    run: Any, tmp_path: Path
) -> None:
    held = run(first(), S)
    t = held["T"](a=1)
    s = held["S"](t=t, more=[t])
    now = run(first("max=9000"), S)
    # It prints, and its fields read.
    assert repr(t) == "T(a=1.0)" and s.t.a == 1
    fresh = now["T"](a=2)
    for t_of, more in ((t, []), (fresh, [t]), (fresh, s.more)):
        call = lambda t_of=t_of, more=more: now["S"](t=t_of, more=more)
        text = refused(r8.ValidationError, call)
        assert "make it again from its data" in text
    text = refused(r8.ValidationError, lambda: r8.to_json(s))
    assert "Cannot write `redeclare_test::S`" in text
    # A file keeps the declaration of its value.
    r8.write(s, tmp_path / "s.r8d")
    assert r8.read(tmp_path / "s.r8d").t.a == 1


def test_several_types_that_changed_are_named_together(run: Any) -> None:
    pair = """
class A(r8.Struct, namespace="redeclare_test"):
    a: int = r8.type_integer({0})
class B(r8.Struct, namespace="redeclare_test"):
    b: int = r8.type_integer({0})
"""
    both = """
class Both(r8.Struct, namespace="redeclare_test"):
    a: A
    b: B
"""
    held = run(pair.format(""), both)
    now = run(pair.format("max=9"))
    make = lambda: held["Both"](a=now["A"](a=1), b=now["B"](b=1))
    text = refused(r8.DeclarationError, make)
    says = "`Both` was declared with `A` and `B`, which were declared again later."
    assert says in text
    assert "so that it takes the newer `A` and `B`" in text
    assert run(pair.format("max=8") + both)["Both"]


def test_a_mark_that_a_later_statement_adds_holds_from_then_on(
    run: Any, tmp_path: Path
) -> None:
    held = run(first(), S)
    t = held["T"](a=CONTENT)
    s = held["S"](t=t, more=[t])
    now = run(first(sensitive=True))
    r8.write(t, tmp_path / "t.r8d")
    # The values made before withhold the content as well.
    withheld = (t, s.t, s.more[0], r8.read(tmp_path / "t.r8d"))
    for z in withheld:
        assert "7319" not in repr(z) + z._repr_html_()
        with pytest.raises(TypeError, match="field_sensitive"):
            _ = z.a
        assert r8.expose(z, "a") == CONTENT
    assert "7319" not in repr(s) + s._repr_html_()
    refused(r8.DeclarationError, lambda: held["S"](t=now["T"](a=CONTENT), more=[]))
    now = run(S, OUTER)
    x = now["S"](t=t, more=s.more)
    for y in (x, copy.replace(x, more=[t]), now["Outer"](s=s).s):
        for z in (y.t, *y.more):
            assert type(z) is now["T"]
            with pytest.raises(TypeError, match="field_sensitive"):
                _ = z.a
            assert r8.expose(z, "a") == CONTENT
        assert "7319" not in repr(y) + y._repr_html_()
    with pytest.raises(ValueError, match="sensitive"):
        r8.to_json(s)
    text = r8.to_json(s, sensitive="write")
    assert json.loads(text)["t"]["a"] == CONTENT


def test_a_table_made_before_its_column_was_marked_withholds_it(run: Any) -> None:
    table = """
class V(r8.Table, namespace="redeclare_test"):
    a: r8.Vec[float] = r8.column(r8.type_double(), sensitive={0})
"""
    x = run(table.format(False))["V"](a=[CONTENT])
    assert list(x["a"]) == [CONTENT]
    run(table.format(True))
    with pytest.raises(TypeError, match="column_sensitive"):
        x["a"]
    assert "sensitive" in repr(x) and "7320" not in repr(x) + x._repr_html_()


def test_a_mark_holds_whatever_else_the_statements_differ_in(
    run: Any, tmp_path: Path
) -> None:
    table = """
class V(r8.Table, namespace="redeclare_test", open=True):
    a: r8.Vec[float] = r8.column(r8.type_double({0}), sensitive={1})
    {2}
"""
    held = run(first(), S, table.format("", False, ""))
    t, v = held["T"](a=CONTENT), held["V"](a=[CONTENT], extra=[CONTENT])
    s = held["S"](t=t, more=[t])
    r8.write(s, tmp_path / "s.r8d")
    extra = "extra: r8.Vec[float] = r8.column(r8.type_double(), sensitive=True)"
    run(first("max=9000", True), S, table.format("max=9000", True, extra))
    for x in (s, r8.read(tmp_path / "s.r8d")):
        for z in (x.t, *x.more):
            with pytest.raises(TypeError, match="field_sensitive"):
                _ = z.a
            assert r8.expose(z, "a") == CONTENT
        assert "7319" not in repr(x) + x._repr_html_()
    for name in ("a", "extra"):
        with pytest.raises(TypeError, match="column_sensitive"):
            v[name]
    assert "732" not in repr(v) + v._repr_html_()
    # A mark of the earlier statement stays in its values.
    run(first("max=8000"), S, table.format("max=8000", False, ""))
    marked = run(first("max=8000", True))["T"](a=CONTENT)
    run(first("max=7500"))
    assert "7319" not in repr(marked)
