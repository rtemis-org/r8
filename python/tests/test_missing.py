"""`r8.missing`, the missing value of a scalar type, and `r8.is_missing()`."""

import copy
import logging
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
from rtemis.r8 import _core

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
    numbers = (nan, np.float64("nan"), np.float32("nan"), float("inf"))
    for other in (None, *numbers, np.float64(1), "missing", x):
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
    assert made.filter(t"is_missing(note)")["note"][0] is missing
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
    doses = Doses(mg=[1.0, missing, None, nan])  # ty: ignore
    assert repr(list(doses["mg"])) == "[1.0, missing, missing, nan]"
    r8.write(doses, tmp_path / "doses.r8d")
    assert r8.read(tmp_path / "doses.r8d") == doses


class Plan(r8.Struct, namespace="missing"):
    mg: float | r8.Missing | None = r8.optional(r8.type_double(allow_missing=True))
    note: str | None = r8.optional(r8.type_character())


def test_a_field_can_be_absent_and_can_be_missing(tmp_path: Path) -> None:
    states = [Plan(), Plan(mg=missing), Plan(mg=nan), Plan(mg=1.5)]
    assert states[0].mg is None and states[1].mg is missing
    assert repr(states[2].mg) == "nan" and states[2] != states[1]
    assert Plan(mg=None) == states[0]
    assert "mg=None" in repr(states[0]) and "mg=missing" in repr(states[1])
    assert states[0] != states[1] and states[1] != states[3]
    assert '"mg"' not in r8.to_json(states[0]) and '"mg":null' in r8.to_json(states[1])
    for i, x in enumerate(states):
        file = tmp_path / f"{i}.r8d"
        r8.write(x, file)
        for back in (r8.read(file), r8.from_json(Plan, r8.to_json(x))):
            assert back == x and repr(back) == repr(x)
    # A missing value stands only where the type admits one.
    text = refused("na_value", Plan, note=missing)
    assert "`allow_missing=True`" in text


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


nan: Any = float("nan")


@pytest.fixture
def log(caplog: pytest.LogCaptureFixture) -> pytest.LogCaptureFixture:
    """The messages of the package."""
    caplog.set_level(logging.INFO, "rtemis.r8")
    return caplog


class Reading(r8.Struct, namespace="missing"):
    crp: float | r8.Missing = r8.type_double(allow_missing=True)
    age: int | r8.Missing = r8.type_integer(allow_missing=True)
    site: str | r8.Missing = r8.type_character(allow_missing=True)
    day: date | r8.Missing = r8.type_date(allow_missing=True)


class Readings(r8.Table, namespace="missing", open=True):
    crp: r8.Vec[float | r8.Missing] = r8.column(r8.type_double(allow_missing=True))
    age: r8.Vec[int | r8.Missing] = r8.column(r8.type_integer(allow_missing=True))


open_readings: Any = Readings


@pytest.mark.parametrize("given", [nan, np.float64("nan")])
def test_a_double_holds_nan_and_another_type_refuses_it(
    given: Any, log: pytest.LogCaptureFixture
) -> None:
    x = Reading(crp=given, age=1, site="a", day=date(2026, 1, 1))
    assert repr(x.crp) == "nan" and "crp=nan" in repr(x)
    of: Any = {"crp": 1, "age": 1, "site": "a", "day": date(2026, 1, 1)}
    for name, code in [
        ("age", "not_integer"),
        ("site", "type_mismatch"),
        ("day", "type_mismatch"),
    ]:
        refused(code, Reading, **{**of, name: given})
    assert log.text == ""


class Bounded(r8.Struct, namespace="missing"):
    crp: float | r8.Missing = r8.type_double(min=0, allow_missing=True)


def test_a_bound_and_a_type_of_another_kind_refuse_nan() -> None:
    for name, code in [
        ("age", "not_integer"),
        ("site", "type_mismatch"),
        ("at", "type_mismatch"),
    ]:
        text = refused(code, Visit, **{name: nan})
        assert "`allow_missing=True`" not in text
    refused("nan_value", Bounded, crp=nan)
    assert repr(Visit(crp=nan).crp) == "nan"


@pytest.mark.parametrize(
    "ages",
    [
        [1, nan, None, missing],
        [1.0, np.float64("nan"), None, missing],
        np.ma.array([1.0, nan, 3.0, 4.0], mask=[0, 0, 1, 1]),
    ],
    ids=["ints", "floats", "masked"],
)
def test_a_column_of_integers_takes_nan_as_missing(
    ages: Any, log: pytest.LogCaptureFixture
) -> None:
    x = open_readings(crp=[1, nan, None, 4], age=ages)
    assert list(x["age"]) == [1, missing, missing, missing]
    assert "a NaN stored as missing" in log.text
    assert "`allow_missing=True`" in refused("missing_value", Visits, age=[1, nan])


def test_a_vec_of_doubles_gives_its_nan_to_integers(
    log: pytest.LogCaptureFixture,
) -> None:
    doubles = open_readings(crp=[1.0, nan], age=[1, 2])["crp"]
    assert list(open_readings(crp=doubles, age=doubles)["age"]) == [1, missing]
    assert "[stored_as_missing]" in log.text


def test_a_column_that_no_type_declares_takes_nan(
    log: pytest.LogCaptureFixture,
) -> None:
    x = open_readings(crp=[1, 2], age=[1, 2], n=[1, nan], none=[nan, None])
    assert log.text == ""
    assert repr(list(x["n"])) == "[1.0, nan]"
    assert repr(list(x["none"])) == "[nan, missing]"
    x = open_readings(crp=[1, 2], age=[1, 2], arm=["a", nan], is_in=[nan, True])
    assert list(x["arm"]) == ["a", missing] and list(x["is_in"]) == [missing, True]
    assert "`arm` and `is_in`: NaN values stored" in log.text


def test_labels_take_nan(log: pytest.LogCaptureFixture) -> None:
    labels = r8.Categorical(["a", nan], levels=["a", "b"])
    assert list(labels) == ["a", missing]
    assert "a NaN stored as missing" in log.text
    assert list(Dose(mg=1, arms=["b", nan]).arms) == ["b", missing]
    assert "Received: a `float`" in refused(
        "type_mismatch", r8.Categorical, ["a", 1.0, nan], levels=["a"]
    )


def test_numpy_reads_nan_and_refuses_a_missing_value() -> None:
    given = np.array([1.0, nan])
    x = open_readings(crp=given, age=[1, 2])
    read = np.asarray(x["crp"])
    assert np.shares_memory(read, np.asarray(x["crp"]))
    assert read[0] == 1 and np.isnan(read[1])
    y = open_readings(crp=[1.0, missing], age=[1, missing])
    for name in ("crp", "age"):
        with pytest.raises(BufferError, match="no missing values to be read"):
            np.asarray(y[name])


def test_nan_equals_nan_and_no_missing_value(tmp_path: Path) -> None:
    x = open_readings(crp=[1.0, nan], age=[1, 2])
    y = open_readings(crp=[1.0, missing], age=[1, 2])
    assert x != y and x["crp"] != y["crp"]
    again = open_readings(crp=[1.0, -nan], age=[1, 2])
    assert x == again and x["crp"] == again["crp"]
    assert hash(x["crp"]) == hash(again["crp"])
    assert _core.content_hash(x) != _core.content_hash(y)
    of: Any = {"age": 1, "site": "a", "day": date(2026, 1, 1)}
    a, b = Reading(crp=nan, **of), Reading(crp=missing, **of)
    assert a != b and a == Reading(crp=nan, **of) and a != Reading(crp=1, **of)
    assert _core.content_hash(a) != _core.content_hash(b)
    # A file keeps the two apart.
    r8.write(x, tmp_path / "x.r8d")
    assert _core.content_hash(r8.read(tmp_path / "x.r8d")) == _core.content_hash(x)


class Ratios(r8.Table, namespace="missing", rules=r8.rule(t"ratio > 0", id="ABOVE")):
    ratio: r8.Vec[float | r8.Missing] = r8.column(r8.type_double(allow_missing=True))


def test_a_rule_refuses_nan_and_holds_for_a_missing_value() -> None:
    make: Any = Ratios
    assert make(ratio=[1.5, missing]).rows == 2
    for given in ([1.5, nan], np.array([1.5, nan])):
        with pytest.raises(r8.ValidationError, match="ABOVE"):
            make(ratio=given)


def test_a_table_counts_nan_apart_from_missing() -> None:
    x = open_readings(crp=[1.0, nan, missing, nan], age=[1, 2, 3, 4])
    assert "1 missing" in repr(x) and "NaN" in repr(x)
    assert x.filter(t"is_missing(crp)").rows == 1
    assert x.filter(t"is_nan(crp)").rows == 2
    assert x.deduplicate(by="crp").rows == 3
    assert '`t"is_nan(crp)"`' in refused(
        "expression_problems", x.filter, t"crp > {nan}"
    )
    assert x.filter(t"crp < {float('inf')} ?? false").rows == 1
    assert "is_missing()" in refused("template_value", x.filter, t"crp > {missing}")
