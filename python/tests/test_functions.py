"""The functions of r8 over the objects of an expression, `r8.mean(col.age)`."""

import datetime
import inspect
import json
import math
from string.templatelib import Template
from typing import Any

import pytest

from rtemis import r8
from rtemis.r8 import _core, col

FUNCTIONS = {name: (operands, named) for name, operands, named in _core.functions()}
# The names that Python's builtins have too.
BUILTINS = {"abs", "max", "min", "range", "round", "sum"}
untyped: Any = col
# The functions without their types, for calls that a type checker refuses.
r8_: Any = r8
saved = r8.rule(t"a > 1 || b > 2")


def rules(made: r8.Expr, text: str) -> tuple[r8.Rule, r8.Rule]:
    return r8.rule(untyped.x == 1, when=made), r8.rule(t"x == 1", when=Template(text))


class Labs(r8.Table, namespace="functions_test", open=True):
    id: r8.Vec[str] = r8.column(r8.type_character())
    site: r8.Vec[str] = r8.column(r8.type_character())
    visit: r8.Vec[datetime.date] = r8.column(r8.type_date())
    crp: r8.Vec[float | r8.Missing] = r8.column(r8.type_double(allow_missing=True))
    age: r8.Vec[int] = r8.column(r8.type_integer())


def labs() -> Labs:
    return Labs(
        id=["p01", "p02", "p03", "p04"],
        site=["north", "south", "north", "east"],
        visit=[datetime.date(2026, 1, day) for day in (12, 13, 13, 15)],
        crp=[4.2, 18.5, r8.missing, 27.1],
        age=[41, 63, 58, 70],
    )


@pytest.mark.parametrize("name", FUNCTIONS)
def test_a_function_has_the_arguments_of_r8(name: str) -> None:
    function = getattr(r8, name)
    operands, named = FUNCTIONS[name]
    parameters = inspect.signature(function).parameters.values()
    by_name = [p.name for p in parameters if p.kind is p.KEYWORD_ONLY]
    assert by_name == named
    by_place = [p for p in parameters if p.kind is p.POSITIONAL_OR_KEYWORD]
    # `from` is a word of Python's own.
    assert [p.name.removesuffix("_") for p in by_place] == operands
    assert (name in r8.__all__) == (name not in BUILTINS)


@pytest.mark.parametrize("name", sorted(FUNCTIONS.keys() - {"if_else"}))
def test_a_call_is_the_text(name: str) -> None:
    _, named = FUNCTIONS[name]
    parameters = inspect.signature(getattr(r8, name)).parameters.values()
    required = [p for p in parameters if p.kind is not p.KEYWORD_ONLY]
    given = [untyped[x] for x in "abcd"[: len(required)]]
    # A constant where the argument is no column.
    constants = {"group": 1, "coefficient": "spearman"}
    options = {n: constants.get(n, "y") for n in named}
    made = getattr(r8, name)(*given, **options)
    by_name = [f"{n} = {json.dumps(v)}" for n, v in options.items()]
    written = [*"abcd"[: len(given)], *by_name]
    text = f"{name}({', '.join(written)})"
    forms = {"is_in": "a in b", "fill_missing": "a ?? b"}
    from_object, from_text = rules(made, forms.get(name, text))
    assert from_object == from_text
    assert hash(from_object) == hash(from_text)


@pytest.mark.parametrize(
    ("made", "text"),
    [
        (r8.if_else(col.a > 1, "x", "y"), 'if a > 1 { "x" } else { "y" }'),
        (
            r8.if_else(col.a > 1, "x", saved, col.b, 2.5),
            "if a > 1 { 'x' } else if a > 1 || b > 2 { b } else { 2.5 }",
        ),
        (r8.is_in(col.a + 1, [1, 2]), "a + 1 in [1, 2]"),
        (~r8.is_in(col.a, ["x"]), '!(a in ["x"])'),
        (r8.fill_missing(col.a > 1, False) & col.b, "(a > 1 ?? false) && b"),
        (r8.round(col.a), "round(a)"),
        (r8.round(col.a, digits=2), "round(a, 2)"),
        (r8.replace(col.a, from_="b", to="c"), 'replace(a, "b", "c")'),
        (r8.extract_match(col.a, "b"), 'extract_match(a, "b")'),
        (r8.cor(col.a, col.b), "cor(a, b)"),
        (
            r8.parse_logical(col.a, true_strings="y", false_strings=["n", "no"]),
            'parse_logical(a, true_strings = "y", false_strings = ["n", "no"])',
        ),
        (r8.max(x=col.a), "max(a)"),
        (r8.pmin(1, col.a, col.b.c), "pmin(1, a, b.c)"),
        (col.a - r8.mean(col.a) / r8.sd(col.a), "a - mean(a) / sd(a)"),
        (r8.n() - r8.count(saved), "n() - count(a > 1 || b > 2)"),
    ],
)
def test_a_call_of_a_form_is_the_text(made: r8.Expr, text: str) -> None:
    from_object, from_text = rules(made, text.replace("'", '"'))
    assert from_object == from_text
    assert hash(from_object) == hash(from_text)


@pytest.mark.parametrize("name", FUNCTIONS)
def test_the_example_of_a_function_runs(name: str) -> None:
    text = inspect.getdoc(getattr(r8, name))
    assert text
    code = inspect.cleandoc(text.split("Example::\n\n")[1])
    assert f"r8.{name}(" in code
    made = eval(code, {"r8": r8, "col": col, "labs": labs()})
    assert isinstance(made, (r8.Table, r8.Rule))


def test_a_table_computes_a_call() -> None:
    x = labs()
    made = x.set({"group": r8.if_else(col.age > 60, "old", col.age > 50, "mid", "y")})
    assert list(made["group"]) == ["y", "old", "mid", "old"]
    of_sites = x.summarize({"n": r8.n(), "top": r8.max(col.age)}, by="site")
    assert list(of_sites["n"]) == [1, 2, 1]
    assert list(of_sites["top"]) == [70, 58, 63]
    high = x.filter(r8.fill_missing(col.crp > 10, True) & r8.is_in(col.age, [58, 63]))
    assert list(high["id"]) == ["p02", "p03"]


def test_the_text_of_a_missing_value_in_a_refusal_runs() -> None:
    with pytest.raises(TypeError) as e:
        r8_.if_else(col.age < 0, None, col.age)
    suggested = str(e.value).split("`")[-2]
    assert list(labs().set({"made": eval(suggested)})["made"]) == [41, 63, 58, 70]


@pytest.mark.parametrize(
    ("make", "code", "text"),
    [
        (lambda: r8_.mean(untyped["a"] and 1), "condition", "`&`"),
        (lambda: untyped.a.std(), "called", "`r8.sd(col.a)`"),
        (lambda: untyped.a.isin([1]), "called", "`r8.is_in(col.a, ...)`"),
        (lambda: untyped["b c"].foo(), "called", '`r8.mean(col["b c"])`'),
        (lambda: untyped.a.isna(), "called", '`t"is_missing(a)"`'),
        (lambda: r8_.mean("age"), "function", "`col.age`"),
        (lambda: r8_.mean("body mass"), "function", '`col["body mass"]`'),
        (lambda: r8_.mean([1, 2]), "function", "a list of 2 constants"),
        (lambda: r8_.mean(labs()["crp"]), "function", "visits.summarize("),
        (lambda: r8_.mean(labs()), "function", "not an object of class"),
        (lambda: r8_.pmin(), "function", "not an empty call"),
        (lambda: r8_.days_between("2026-01-01", "2026-01-02"), "function", "2026"),
        (lambda: r8_.is_in(col.a, {1, 2}), "operand", "as a list"),
        (lambda: r8_.is_in(col.a, [1, None]), "operand", "leave the missing"),
        (lambda: r8_.replace(col.a, "b", None), "operand", "argument `to`"),
        (lambda: r8_.pmin(col.a, None), "operand", "Argument 2 of `r8.pmin()`"),
        (lambda: r8_.if_else(col.a, 1, None), "operand", "{{ missing }}"),
        (lambda: r8_.round(col.a, 2**40), "integer", "argument `digits`"),
        (lambda: r8_.if_else(col.a, 1, col.b, 2), "branches", "not 4"),
        (lambda: r8_.if_else(True, 1, 2), "constant", "`condition`"),
        (lambda: r8_.if_else(col.a, 1, "b", 2, 3), "branch", 'not `"b"`'),
        (lambda: abs(untyped.a), "builtin", "`r8.abs(col.age)`"),
        (lambda: round(untyped.a, 1), "builtin", "`r8.round(col.age)`"),
        (lambda: math.floor(untyped.a), "builtin", "`r8.floor(col.age)`"),
        (lambda: math.ceil(untyped.a), "builtin", "`r8.ceiling(col.age)`"),
        (lambda: math.trunc(untyped.a), "builtin", "`r8.trunc(col.age)`"),
        (lambda: sum(untyped.a), "items", "`r8.sum(col.age)`"),
    ],
)
def test_a_call_that_r8_lacks_is_refused(make: Any, code: str, text: str) -> None:
    with pytest.raises(TypeError) as e:
        make()
    refusal: Any = e.value
    assert refusal.code == f"expression_{code}"
    assert text in str(refusal)


def test_an_attribute_of_a_class_is_no_argument() -> None:
    class Ages(r8.Table, namespace="functions_test"):
        age: r8.Vec[int] = r8.column(r8.type_integer())

    key: Any = Ages.age
    with pytest.raises(TypeError, match=r'`col\["age"\]`'):
        r8.mean(key)


def test_python_refuses_another_count_of_arguments() -> None:
    call: Any = r8.mean
    with pytest.raises(TypeError, match="positional argument"):
        call(col.a, col.b)
