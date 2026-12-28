"""`r8.missing`, the missing value of a scalar type, and `r8.is_missing()`."""

import copy
import operator
import pickle
from collections.abc import Callable
from datetime import date, datetime
from pathlib import Path
from typing import Any
from zoneinfo import ZoneInfo

import numpy as np
import pytest

from rtemis import r8

missing: Any = r8.missing
AT = datetime(2026, 7, 1, 9, 30, tzinfo=ZoneInfo("Europe/Athens"))


class Visit(r8.Struct, namespace="missing"):
    age: int = r8.field(r8.type_integer(min=0), default=1)
    crp: float = r8.field(r8.type_double(), default=1.0)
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
        ("crp", "r8.type_double()"),
        ("site", 'r8.type_character(values=["a", "b"])'),
        ("at", 'r8.type_posixct(zone="Europe/Athens")'),
    ],
)
def test_a_refused_missing_field_names_its_type_with_the_arguments(
    name: str, stated: str
) -> None:
    text = refused("na_value", Visit, **{name: missing})
    assert "`allow_missing=True`" in text
    assert f"as {stated} requires" in text


def test_a_column_that_admits_no_missing_value_refuses_it() -> None:
    text = refused("missing_value", Visits, age=[1, missing])
    assert "`allow_missing=True`" in text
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


class Dose(r8.Struct, namespace="missing"):
    mg: float | r8.Missing = r8.type_double(min=0, allow_missing=True)
    given: date | r8.Missing = r8.field(
        r8.type_date(allow_missing=True), default=missing
    )
    arms: r8.Categorical = r8.field(
        r8.type_factor(levels=["a", "b"], allow_missing=True), default=["a", missing]
    )


class Doses(r8.Table, namespace="missing"):
    mg: r8.Vec[float | r8.Missing] = r8.column(r8.type_double(allow_missing=True))


def test_a_type_admits_the_missing_value(tmp_path: Path) -> None:
    x = Dose(mg=missing)
    assert x.mg is missing and x.given is missing and list(x.arms) == ["a", missing]
    assert Dose(mg=2.5).mg == 2.5 and Dose(mg=missing) == x
    text = refused("missing_field", Dose)
    assert "give `r8.missing`" in text and "`default=r8.missing`" in text
    # `None` is absent.
    refused("missing_value", Dose, mg=None)
    refused("missing_value", copy.replace, x, mg=None)
    assert "mg=missing, given=missing" in repr(x)
    assert copy.replace(x, mg=1).given is missing
    refused("below_min", Dose, mg=-1)
    r8.write(x, tmp_path / "x.r8d")
    assert r8.read(tmp_path / "x.r8d") == x
    assert r8.from_json(Dose, r8.to_json(x)) == x
    doses = Doses(mg=[1.0, missing, None, float("nan")])  # ty: ignore
    assert doses["mg"][1] is missing and doses["mg"][2] is missing
    r8.write(doses, tmp_path / "doses.r8d")
    assert r8.read(tmp_path / "doses.r8d") == doses


def test_a_default_stands_for_a_field_left_out_alone() -> None:
    class Weight(r8.Struct, namespace="missing"):
        kg: float | r8.Missing = r8.field(
            r8.type_double(allow_missing=True), default=70.0
        )

    assert Weight().kg == 70
    assert Weight(kg=missing).kg is missing
    text = refused("missing_value", Weight, kg=None)
    assert "give `r8.missing` for a missing value" in text


def test_the_annotation_states_the_missing_value() -> None:
    for annotation in (float, float | None):
        with pytest.raises(r8.DeclarationError, match=r"float \| r8\.Missing") as e:

            class Wrong(r8.Struct, namespace="missing"):
                mg: annotation = r8.type_double(allow_missing=True)

        assert e.value.code == "field_annotation"


def test_labels_can_be_missing() -> None:
    labels = r8.Categorical(["a", missing], levels=["a", "b"])
    assert list(labels) == ["a", missing] and "missing" in repr(labels)
    assert list(Dose(mg=1, arms=labels).arms) == list(labels)
    grades = r8.Ordinal(["low", missing], levels=["low", "high"])
    assert grades[0] < "high" and grades[1] is missing

    class Strict(r8.Struct, namespace="missing"):
        arms: r8.Categorical = r8.type_factor(levels=["a", "b"])

    assert "`allow_missing=True`" in refused("missing_value", Strict, arms=labels)


def test_a_function_of_map_returns_a_missing_value() -> None:
    x: Any = Visits(age=[1, 2])
    made = x.map(lambda v: missing, return_type=r8.type_double(allow_missing=True))
    assert list(made["age"]) == [missing]
    several = r8.type_vec(r8.type_integer(allow_missing=True))
    made = x.map(lambda v: [missing, 1], return_type=several)
    assert list(made["age"]) == [missing, 1]
