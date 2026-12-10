"""The reading of Python's own objects, which the corpus does not state."""

import json
from datetime import UTC, date, datetime
from typing import Any

import numpy as np
import pytest

from rtemis.r8._core import Declarations, R8Error, math_library, read_r8d

# The `NaN` that R's `NA_real_` is.
NA_REAL = np.array([0x7FF00000000007A2], dtype=np.uint64).view(np.float64)


def struct(**fields: dict[str, Any]) -> Declarations:
    """The declaration of `p::S`, a struct of `fields`."""
    listed = [{"name": n, "type": t, "description": ""} for n, t in fields.items()]
    s = {"kind": "struct", "name": "S", "description": "", "version": 1}
    ir = {"$ir": 1, "namespace": "p", "types": [s | {"fields": listed}]}
    return Declarations([json.dumps(ir)])


def vec(**element: Any) -> dict[str, Any]:
    return {"kind": "vec", "element": element}


def codes(d: Declarations, **value: Any) -> list[str]:
    return [e["code"] for e in d.check("p::S", value)[0]]


def test_a_bool_is_no_integer() -> None:
    assert codes(struct(x={"kind": "integer"}), x=True) == ["type_mismatch"]
    assert codes(struct(x={"kind": "logical"}), x=1) == ["type_mismatch"]


def test_a_naive_datetime_is_civil_and_an_aware_one_an_instant() -> None:
    naive, aware = datetime(2026, 1, 1), datetime(2026, 1, 1, tzinfo=UTC)
    civil, instant = {"kind": "civil_datetime"}, {"kind": "posixct", "zone": "UTC"}
    assert codes(struct(x=civil), x=naive) == codes(struct(x=instant), x=aware) == []
    assert codes(struct(x=civil), x=aware) == ["type_mismatch"]
    assert codes(struct(x=instant), x=naive) == ["type_mismatch"]


def test_a_datetime_is_no_date() -> None:
    assert codes(struct(x={"kind": "date"}), x=datetime(2026, 1, 1)) == [
        "type_mismatch"
    ]


@pytest.mark.parametrize("held", [NA_REAL, NA_REAL.tolist()], ids=["array", "list"])
def test_a_nan_of_any_bits_is_a_number(held: Any) -> None:
    d = struct(x=vec(kind="option", inner={"kind": "double", "nan": True}))
    assert d.hash("p::S", {"x": held}) == d.hash("p::S", {"x": [float("nan")]})
    assert d.hash("p::S", {"x": held}) != d.hash("p::S", {"x": [None]})


def test_the_least_int32_is_a_number_out_of_range() -> None:
    d = struct(x=vec(kind="option", inner={"kind": "integer"}))
    assert codes(d, x=np.array([-(2**31)], dtype=np.int32)) == ["out_of_range"]
    assert codes(d, x=np.array([1 - 2**31], dtype=np.int32)) == []


@pytest.mark.parametrize("order", ["C", "F"])
def test_a_matrix_reads_by_column_in_either_layout(order: Any) -> None:
    d = struct(x={"kind": "matrix", "element": {"kind": "double"}})
    x = np.array([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]], order=order)
    read = json.loads(d.canonical("p::S", {"x": x}))["x"]
    assert read == {"data": [1, 4, 2, 5, 3, 6], "shape": [2, 3]}


@pytest.mark.parametrize("x", [2**53 + 1, 2**64 + 1])
def test_an_int_that_no_double_holds_is_refused(x: int) -> None:
    assert codes(struct(x={"kind": "double"}), x=x) == ["not_exact"]
    assert codes(struct(x={"kind": "json"}), x=[x]) == ["not_exact"]


@pytest.mark.parametrize(
    "x", [date(2026, 1, 1), b"a", float("nan"), np.array([1.0]), object()]
)
def test_an_object_without_a_json_form_is_refused(x: Any) -> None:
    found, _ = struct(x={"kind": "json"}).check("p::S", {"x": {"a": [x]}})
    assert [(e["code"], e["path"]) for e in found] == [("type_mismatch", "/x/a/0")]


def test_a_value_is_written_and_read() -> None:
    d = struct(x=vec(kind="double"), at={"kind": "date"})
    value = {"x": np.array([0.5, 1.5]), "at": date(2026, 1, 1)}
    name, read, held = read_r8d(d.write_r8d("p::S", value))
    assert (name, read) == ("p::S", {"x": [0.5, 1.5], "at": date(2026, 1, 1)})
    assert held.hash(name, read) == d.hash("p::S", value)


def test_the_math_library_is_the_platforms_until_set() -> None:
    assert math_library() == "platform"
    try:
        assert math_library("portable") == math_library() == "portable"
    finally:
        math_library("platform")
    with pytest.raises(R8Error) as e:
        math_library("fast")
    assert e.value.code == "math_library"
