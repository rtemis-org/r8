"""The objects of an expression: `col`, its operators, and their refusals."""

import copy
import datetime
from string.templatelib import Template
from typing import Any

import numpy as np
import pytest

from rtemis import r8
from rtemis.r8 import col

limit, whole = 60, np.int64(60)
saved = r8.rule(t"a > 1 || b > 2")
name = "body mass"
day = datetime.date(2026, 1, 2)
untyped: Any = col


def refused(make: Any, error: type[Exception] = TypeError) -> Any:
    with pytest.raises(error) as e:
        make()
    return e.value


@pytest.mark.parametrize(
    ("made", "text"),
    [
        (col.age > limit, "age > 60"),
        (col.age >= whole, "age >= 60"),
        (col.age < 60.0, "age < 60.0"),
        (col.age <= col.top, "age <= top"),
        (col.site == 'c"d', r'site == "c\"d"'),
        (col.site != "b", 'site != "b"'),
        (col.day > day, 'day > "2026-01-02"'),
        (col.old == True, "old == true"),
        (col[name] + 1, "`body mass` + 1"),
        (col["visit.sbp"] + 1, "`visit.sbp` + 1"),
        (col.visit.sbp + 1, "visit.sbp + 1"),
        (col.visit["sbp"] + 1, "visit.sbp + 1"),
        (1 - col.a, "1 - a"),
        ((col.a + col.b) * 2, "(a + b) * 2"),
        (2 * col.a / col.b, "2 * a / b"),
        (col.a // 2 % 3, "floor_div(a, 2) % 3"),
        (col.a - (col.b - 1), "a - (b - 1)"),
        (-(col.a**2), "-a^2"),
        ((-col.a) ** 2, "(-a)^2"),
        (2**col.a, "2^a"),
        (whole * col.a, "60 * a"),
        (col.a + [1, 2.5], "a + [1, 2.5]"),
        (np.array([1, 2]) + col.a, "[1, 2] + a"),
        (
            (col.a > 1) & (col.b > 2) & (col.c > 3),
            "a > 1 && b > 2 && c > 3",
        ),
        ((col.a > 1) | (col.b > 2) & col.c, "a > 1 || b > 2 && c"),
        (~(col.a > 1) & ~col.b, "!(a > 1) && !b"),
        (col.c & saved, "c && (a > 1 || b > 2)"),
        (saved & col.c, "(a > 1 || b > 2) && c"),
    ],
)
def test_an_expression_is_the_text(made: r8.Expr, text: str) -> None:
    given, written = (
        r8.rule(untyped.x == 1, when=made),
        r8.rule(t"x == 1", when=Template(text)),
    )
    assert given == written
    assert hash(given) == hash(written)
    assert repr(given) == repr(written)


def test_the_kind_of_a_constant_is_kept() -> None:
    assert r8.rule(untyped.a > 10) != r8.rule(untyped.a > 10.0)


def test_an_expression_prints_as_a_template_string() -> None:
    assert repr((col.a > 1) & (col["b c"] == "d")) == 't"a > 1 && `b c` == \\"d\\""'
    assert repr(col) == "col"


@pytest.mark.parametrize(
    "make",
    [
        lambda: untyped.a > 1 and untyped.b > 2,
        lambda: untyped.a > 1 or untyped.b > 2,
        lambda: not untyped.a,
        lambda: 0 < untyped.a < 5,
        lambda: untyped.a in [1, 2],
        lambda: 1 if untyped.a else 2,
        lambda: bool(untyped.a),
    ],
)
def test_an_expression_has_no_truth_value(make: Any) -> None:
    e = refused(make)
    assert e.code == "expression_condition"
    assert "`(col.age > 18) & (col.age < 65)`" in str(e)


@pytest.mark.parametrize(
    ("make", "code", "text"),
    [
        (lambda: untyped.a > 1 & (untyped.b == 2), "joined", "The left side of `&`"),
        (lambda: (untyped.b == 2) | True, "joined", "The right side of `|`"),
        (lambda: untyped.a == untyped.b & untyped.c, "compared", "`b && c`"),
        (lambda: untyped.a & untyped.b > untyped.c, "compared", "`a && b`"),
        (lambda: untyped.a < untyped.b | untyped.c, "compared", "`b || c`"),
        (lambda: untyped.a > 1 & untyped.b > 2, "joined", "not `1`"),
        (lambda: ~untyped.a == untyped.b, "compared", "`!a`"),
        (lambda: untyped.a == saved, "compared", "`a > 1 || b > 2`"),
        (lambda: untyped.a == None, "operand", "not None"),
        (lambda: untyped.a == r8.missing, "operand", "is_missing(age)"),
        (lambda: untyped.a == [1, None], "operand", "leave the missing items out"),
        (lambda: {} + untyped.a, "operand", "The left side of `+`"),
        (lambda: untyped.a > 2**40, "integer", "2,147,483,647"),
        (lambda: untyped.a ^ 2, "power", "`**`"),
        (lambda: 2 ^ untyped.a, "power", "`**`"),
        (lambda: untyped.age.mean(), "called", "`r8.mean(col.age)`"),
        (lambda: untyped.visit.age.mean(), "called", "`r8.mean(col.visit.age)`"),
        (lambda: untyped("age"), "called", '`col["age"]`'),
        (lambda: untyped(), "called", '`col["age"]`'),
        (lambda: untyped[3], "name", "not 3"),
        (lambda: untyped[""], "name", 'not the text ""'),
        (lambda: (untyped.a + 1)["year"], "member", "`r8.year(...)`"),
        (lambda: list(untyped.a), "items", "`a`"),
        (lambda: len(untyped.a), "items", "`a`"),
        (lambda: 3 in untyped.a, "items", "`a`"),
        (lambda: untyped.a[0], "items", "`a`"),
        (lambda: list(untyped), "items", "`col`"),
    ],
)
def test_a_form_that_r8_lacks_is_refused(make: Any, code: str, text: str) -> None:
    e = refused(make)
    assert e.code == f"expression_{code}"
    assert text in str(e)


def test_an_attribute_of_an_expression_that_is_no_column_is_refused() -> None:
    e: Any = refused(lambda: (untyped.a + 1).b, AttributeError)
    assert e.code == "expression_member"


def test_a_protocol_finds_no_column() -> None:
    for x in (untyped, untyped.a):
        assert not hasattr(x, "_repr_html_")
        assert not hasattr(x, "__array__")
        refused(lambda x=x: x.__array_interface__, AttributeError)
    e: Any = refused(lambda: untyped._a, AttributeError)
    assert '`col["_a"]`' in str(e)
    assert repr(col["_a"]) == 't"`_a`"'
    refused(lambda: hash(untyped.a))
    refused(lambda: copy.deepcopy(untyped.a))


def test_a_condition_too_deep_is_refused() -> None:
    made = untyped.a > 0
    with pytest.raises(TypeError, match="levels"):
        for i in range(200):
            made = made & (untyped.a > i)


class Visits(r8.Table, namespace="expression_test", open=True):
    site: r8.Vec[str] = r8.column(r8.type_character())
    age: r8.Vec[int] = r8.column(r8.type_integer())


class Interval(r8.Struct, namespace="expression_test", rules=r8.rule(col.lo < col.hi)):
    lo: float = r8.type_double()
    hi: float = r8.type_double()


def visits() -> Visits:
    return Visits(site=["a", "b", "b"], age=[40, 60, 70])


def test_every_argument_takes_an_expression() -> None:
    x = visits()
    assert list(x.filter((col.age >= limit) & (col.site == "b"))["age"]) == [60, 70]
    made = x.set({"old": col.age > 50, "twice": col.age * 2})
    assert list(made["old"]) == [False, True, True]
    assert list(made["twice"]) == [80, 120, 140]
    of_all = x.summarize({"n": t"count({col.age > 50})"})
    assert list(of_all["n"]) == [2]
    wide = x.pivot("site", aggregates={"n": t"sum({col.age / 10})"}, verbosity=0)
    assert list(wide["b"]) == [13.0]
    assert r8.rule(col.lo < col.hi, when=col.lo > 0) == r8.rule(
        t"lo < hi", when=t"lo > 0"
    )
    assert Interval(lo=1, hi=2).hi == 2
    with pytest.raises(r8.ValidationError, match="lo < hi"):
        Interval(lo=2, hi=1)


def test_a_file_is_read_by_an_expression(tmp_path: Any) -> None:
    path = tmp_path / "visits.csv"
    r8.write_table(visits(), path)
    read = r8.read_table(path, filter=col.age > limit, verbosity=0)
    assert list(read["age"]) == [70]


def test_an_expression_enters_a_template_string() -> None:
    old = (col.age > 50) | (col.age < 20)
    assert r8.rule(t"{old} && site == {'b'}") == r8.rule(
        t'(age > 50 || age < 20) && site == "b"'
    )
    assert list(visits().filter(t"!{old}")["age"]) == [40]


def test_a_name_of_no_column_is_refused_where_a_table_reads_it() -> None:
    with pytest.raises(r8.ColumnNotFoundError, match="`agee`"):
        visits().filter(col.agee > 1)


@pytest.mark.parametrize("given", [untyped.site in [], untyped.age is None, True])
def test_a_constant_of_python_is_no_condition(given: Any) -> None:
    x = visits()
    for call in (
        lambda: x.filter(given),
        lambda: x.set({"rule": given}),
        lambda: x.summarize({"rule": given}),
        lambda: r8.rule(given),
    ):
        e = refused(call)
        assert e.code == "expression_constant"
        assert f"must be an expression of columns, not `{given}`" in str(e)


def test_map_takes_no_expression_of_columns() -> None:
    x = visits().select("age", verbosity=0)
    for call in (lambda: x.map(untyped.age + 1), lambda: x["age"].map(untyped.age)):
        assert refused(call).code == "expression_mapped"


def test_the_attribute_of_a_class_makes_no_comparison() -> None:
    key: Any = Visits.age
    for make in (lambda: key == 40, lambda: key != 40, lambda: 40 < key):
        e = refused(make)
        assert e.code == "column_key_compared"
        assert '`col["age"]`' in str(e)
    assert refused(lambda: untyped.age == key).code == "column_key_compared"
    assert {key: 1}[key] == 1
    assert list(visits()[key]) == [40, 60, 70]
