"""`r8.missing`, the missing value of a scalar type, and `r8.is_missing()`."""

import copy
import operator
import pickle
from collections.abc import Callable
from datetime import datetime
from typing import Any
from zoneinfo import ZoneInfo

import numpy as np
import pytest

from rtemis import r8

missing: Any = r8.missing
AT = datetime(2026, 7, 1, 9, 30, tzinfo=ZoneInfo("Europe/Athens"))


class Visit(r8.Struct, namespace="missing"):
    age: int = r8.field(r8.type_integer(min=0), default=1)
    crp: float = r8.field(r8.type_double(nan=True), default=1.0)
    site: str = r8.field(r8.type_character(values=["a", "b"]), default="a")
    at: datetime = r8.field(r8.type_posixct(zone="Europe/Athens"), default=AT)


class Visits(r8.Table, namespace="missing", open=True):
    age: r8.Vec[int] = r8.column(r8.type_integer())


def refused(code: str, of: Callable[..., Any], *given: Any, **named: Any) -> str:
    with pytest.raises((TypeError, r8.ValidationError)) as e:
        of(*given, **named)
    assert f"[{code}]" in str(e.value)
    return str(e.value)


def test_there_is_one_missing_value() -> None:
    assert repr(missing) == str(missing) == f"{missing}" == "missing"
    assert type(missing)() is missing
    assert copy.copy(missing) is missing
    assert copy.deepcopy([missing])[0] is missing
    for protocol in range(pickle.HIGHEST_PROTOCOL + 1):
        assert pickle.loads(pickle.dumps(missing, protocol)) is missing


def test_the_missing_value_equals_itself_alone() -> None:
    same = missing
    assert missing == same and operator.ne(missing, same) is False
    for other in (None, 1, float("nan"), "missing", [missing]):
        assert missing != other and other != missing
    assert {missing, missing, None} == {missing, None}
    assert {missing: "none"}[missing] == "none"


BINARY = (
    "add sub mul truediv floordiv mod matmul pow lshift rshift and_ or_ xor lt le gt ge"
)


@pytest.mark.parametrize("name", BINARY.split())
def test_an_operator_is_refused(name: str) -> None:
    of = getattr(operator, name)
    # `@` of an array of `numpy` refuses every object without dimensions itself.
    array = [] if name == "matmul" else [np.array([1.0])]
    for other in (1, 0.5, None, missing, *array):
        refused("missing_operator", of, missing, other)
        refused("missing_operator", of, other, missing)


def test_a_number_and_a_condition_are_refused() -> None:
    for of in (operator.neg, operator.pos, operator.invert):
        refused("missing_operator", of, missing)
    assert "The function `abs()`" in refused("missing_operator", abs, missing)
    refused("missing_operator", divmod, 1, missing)
    text = refused("missing_operator", sum, [1, missing])
    assert "The operator `+`" in text and "if not r8.is_missing(item)" in text
    refused("missing_operator", sorted, [1, missing])
    refused("missing_condition", bool, missing)
    refused("missing_condition", operator.not_, missing)


def test_is_missing_tests_one_value() -> None:
    assert r8.is_missing(missing)
    x = Visits(age=[1, 2])
    for other in (None, float("nan"), np.float64(1), "missing", x):
        assert not r8.is_missing(other)
    labels = r8.Categorical(["a"], ["a"])
    for several in ([missing], (missing,), np.array([1]), x["age"], labels):
        text = refused("missing_items", r8.is_missing, several)
        assert "[r8.is_missing(item) for item in x]" in text


@pytest.mark.parametrize(
    ("name", "stated"),
    [
        ("age", "r8.type_integer(min=0)"),
        ("crp", "r8.type_double(nan=True)"),
        ("site", 'r8.type_character(values=["a", "b"])'),
        ("at", 'r8.type_posixct(zone="Europe/Athens")'),
    ],
)
def test_a_refused_missing_field_names_its_type_with_the_arguments(
    name: str, stated: str
) -> None:
    text = refused("na_value", Visit, **{name: missing})
    assert f"as {stated} requires" in text


def test_a_column_that_admits_no_missing_value_refuses_it() -> None:
    refused("missing_value", Visits, age=[1, missing])
    refused("type_mismatch", Visits, age=missing)


def test_a_column_takes_and_gives_the_missing_value() -> None:
    x = Visits(age=[1, 2], crp=[missing, 1.5], empty=[missing, None])  # ty: ignore
    assert x["crp"][0] is missing and list(x["empty"]) == [missing] * 2
    assert x == Visits(age=[1, 2], crp=[None, 1.5], empty=[None] * 2)  # ty: ignore
    assert missing in x["crp"] and x["crp"].index(missing) == 0
    assert x["empty"].count(missing) == 2
    made: Any = x.set({"note": ["a", missing], "arm": ["a", missing]})
    made = made.set_levels("arm", ["a", "b"])
    assert made["note"][1] is missing
    assert made.filter("is_missing(note)")["note"][0] is missing
    labels: Any = made["arm"]
    assert labels[1] is missing and list(labels) == ["a", missing]


def test_a_fill_is_a_value_of_its_column() -> None:
    x: Any = Visits(age=[1, 2, 2], test=["a", "a", "b"])  # ty: ignore
    x = x.set({"crp": [1.5, 2.5, 3.5]})
    refused("pivot_fill", x.pivot, "test", values_from="crp", by="age", fill=missing)
    wide = x.pivot("test", values_from="crp", by="age")
    assert list(wide["b"]) == [missing, 3.5]
