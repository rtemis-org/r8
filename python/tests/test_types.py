"""The functions that declare a type: their arguments, what they refuse, and the
equality, the hash, and the code of a type."""

import inspect
from typing import Any

import numpy as np
import pytest

from rtemis import r8

DOUBLE = r8.type_double()

# The code of a type, as `repr()` gives it.
CODE = [
    "r8.type_logical()",
    "r8.type_integer(min=1, max=9, values=[1, 2], whole_doubles=True)",
    "r8.type_position()",
    "r8.type_double(min=0.0, exclusive_max=1.5, allow_missing=True)",
    "r8.type_logical(allow_missing=True)",
    "r8.type_integer(allow_missing=True)",
    "r8.type_position(allow_missing=True)",
    "r8.type_character(allow_missing=True)",
    "r8.type_date(allow_missing=True)",
    'r8.type_posixct(zone="UTC", allow_missing=True)',
    "r8.type_posixct_open(allow_missing=True)",
    "r8.type_civil_datetime(allow_missing=True)",
    'r8.type_factor(levels=["a", "b"], ordered=True, allow_missing=True)',
    "r8.type_factor_open(allow_missing=True)",
    "r8.type_vec(r8.type_date(allow_missing=True))",
    "r8.type_double(max=2.0, exclusive_min=1e-300, values=[1.5], integers=True)",
    'r8.type_character(pattern="^\\\\d\\n\\"é", values=["a", "b"])',
    "r8.type_raw()",
    "r8.type_date()",
    'r8.type_posixct(zone="Europe/Athens", round_to_microsecond=True)',
    "r8.type_posixct_open(round_to_microsecond=True)",
    "r8.type_civil_datetime()",
    'r8.type_factor(levels=["low", "high"], ordered=True)',
    "r8.type_factor_open(ordered=True)",
    "r8.type_semi_structured()",
    "r8.type_vec(r8.type_date(), min_length=0, max_length=3, unique=True)",
    'r8.type_btree_map(r8.type_raw(), keys=r8.type_character(pattern="^a"))',
    "r8.type_index_map(r8.type_vec(r8.type_matrix(r8.type_logical())))",
    "r8.type_matrix(r8.type_double(), nrow=2, ncol=0)",
    "r8.type_array(r8.type_integer(), dim=[2, 3, 4])",
    "r8.type_sparse_matrix(r8.type_double(), ncol=2)",
    "r8.optional(r8.type_vec(r8.type_date()))",
]


@pytest.mark.parametrize("code", CODE)
def test_the_code_of_a_type_makes_the_type(code: str) -> None:
    t = eval(code, {"r8": r8})
    assert repr(t) == code
    assert eval(repr(t), {"r8": r8}) == t


def test_the_code_of_a_type_holds_each_level() -> None:
    levels = [f"level {i}" for i in range(500)]
    assert eval(repr(r8.type_factor(levels)), {"r8": r8}) == r8.type_factor(levels)


def test_equal_types_have_one_hash() -> None:
    a = r8.type_double(min=0, values=[1, 2])
    b = r8.type_double(min=-0.0, values=np.array([1.0, 2.0]))
    assert a == b and hash(a) == hash(b) and len({a, b}) == 1
    assert a != r8.type_double(min=0)
    assert r8.type_integer(min=1) != r8.type_double(min=1)
    assert r8.type_factor(["a", "b"]) != r8.type_factor(["b", "a"])
    assert DOUBLE != "r8.type_double()"
    # Python's own `==` asks the other object, which decides.
    assert DOUBLE.__eq__(1) is NotImplemented


def test_a_type_is_immutable() -> None:
    x: Any = DOUBLE
    with pytest.raises(AttributeError):
        x.min = 1
    with pytest.raises(TypeError):
        r8.FieldType()


def test_one_value_is_a_list_of_one() -> None:
    assert r8.type_character(values="a") == r8.type_character(values=["a"])
    assert r8.type_factor("a") == r8.type_factor(("a",))
    assert r8.type_integer(values=2) == r8.type_integer(values=[2])
    assert r8.type_array(DOUBLE, dim=2) == r8.type_array(DOUBLE, dim=[2])


def test_an_infinity_on_its_own_side_is_no_bound() -> None:
    inf = float("inf")
    assert r8.type_double(min=-inf, max=inf) == DOUBLE
    finite = r8.type_double(exclusive_min=-inf, exclusive_max=inf)
    assert finite != DOUBLE and eval(repr(finite), {"r8": r8, "inf": inf}) == finite


def test_a_sparse_matrix_holds_doubles_by_default() -> None:
    assert r8.type_sparse_matrix() == r8.type_sparse_matrix(DOUBLE)


REFUSED: list[tuple[str, dict[str, Any], str]] = [
    ("type_double", {"min": "0"}, "type_mismatch"),
    ("type_double", {"min": float("inf")}, "number_invalid"),
    ("type_double", {"min": 1, "exclusive_min": 2}, "rule_violation"),
    ("type_double", {"integers": None}, "missing_value"),
    ("type_double", {"integers": 1}, "type_mismatch"),
    ("type_double", {"values": [1, "a"]}, "type_mismatch"),
    ("type_integer", {"min": 1.5}, "not_integer"),
    ("type_integer", {"max": 2**40}, "out_of_range"),
    ("type_character", {"pattern": "(a"}, "pattern_invalid"),
    ("type_character", {"pattern": "\ud800"}, "not_utf8"),
    ("type_posixct", {"zone": "Europe/Athen"}, "zone_unknown"),
    ("type_factor", {"levels": []}, "length_below_min"),
    ("type_factor", {"levels": ["a", "a"]}, "not_unique"),
    ("type_factor", {"levels": None}, "factor_levels_missing"),
    ("type_vec", {"type": float}, "not_field_type"),
    ("type_vec", {"type": r8.type_double}, "not_field_type"),
    ("type_vec", {"type": None}, "not_field_type"),
    ("type_vec", {"type": DOUBLE, "min_length": 3, "max_length": 1}, "rule_violation"),
    ("type_vec", {"type": DOUBLE, "min_length": -1}, "below_min"),
    ("type_btree_map", {"type": DOUBLE, "keys": DOUBLE}, "not_character_type"),
    ("type_matrix", {"type": DOUBLE, "nrow": 1.5}, "not_integer"),
    ("type_array", {"type": DOUBLE, "dim": [2, -1]}, "below_min"),
]


@pytest.mark.parametrize(("function", "arguments", "code"), REFUSED)
def test_a_refused_argument(
    function: str, arguments: dict[str, Any], code: str
) -> None:
    with pytest.raises(r8.DeclarationError) as e:
        getattr(r8, function)(**arguments)
    assert e.value.code == code
    assert isinstance(e.value, r8.Error) and isinstance(e.value, TypeError)
    assert not isinstance(e.value, ValueError)


def test_a_refusal_names_the_argument_in_python() -> None:
    with pytest.raises(r8.DeclarationError) as e:
        r8.type_vec(float)
    headline, expected, received = str(e.value).splitlines()
    assert headline == (
        "`type` must be a field type, not the class `float`. [not_field_type]"
    )
    assert "such as r8.type_double()" in expected
    assert received.strip() == "Received: the class `float`"


def test_every_problem_of_a_call_is_stated() -> None:
    with pytest.raises(r8.DeclarationError, match="2 invalid values"):
        r8.type_double(min="a", max="b")  # ty: ignore


def test_an_exception_of_an_argument_is_raised_as_it_is() -> None:
    class Broken:
        def __buffer__(self, flags: int, /) -> memoryview:
            raise RuntimeError("no buffer")

    with pytest.raises(RuntimeError, match="no buffer"):
        r8.type_double(values=Broken())


def test_optional_refuses_a_single_value_with_the_call_that_admits_a_missing_one() -> (
    None
):
    with pytest.raises(r8.DeclarationError) as e:
        r8.optional(DOUBLE)
    assert e.value.code == "option_atomic"
    call = str(e.value).split("`")[-2]
    assert eval(call, {"r8": r8}) == r8.type_double(allow_missing=True)


def test_a_type_nests_at_most_100_levels() -> None:
    t = DOUBLE
    with pytest.raises(r8.DeclarationError) as e:
        for _ in range(200):
            t = r8.type_vec(t)
    assert e.value.code == "too_deep"
    assert repr(t).count("type_vec") == 99
    assert eval(repr(t), {"r8": r8}) == t


def test_every_function_has_help() -> None:
    for name in r8.__all__:
        assert inspect.getdoc(getattr(r8, name)), name
