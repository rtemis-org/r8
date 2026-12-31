"""The reading of Python's own objects, which the corpus does not state."""

import ctypes
import json
from datetime import UTC, date, datetime
from typing import Any

import numpy as np
import pytest

from rtemis import r8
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


def test_the_order_of_the_keys_changes_nothing() -> None:
    option = {"kind": "option", "inner": vec(kind="double")}
    d = struct(a={"kind": "integer"}, b={"kind": "character"}, c=option)
    given = {"a": 1, "b": "x", "c": [2.5]}
    turned = {"c": [2.5], "b": "x", "a": 1}
    assert codes(d, **given) == codes(d, **turned) == []
    assert d.hash("p::S", given) == d.hash("p::S", turned)
    # An omitted member moves each later one, and an unknown one may stand first.
    assert codes(d, b="x", c=[2.5]) == ["missing_field"]
    assert codes(d, a=1, c=[2.5]) == ["missing_field"]
    assert codes(d, a=1, b="x") == []
    assert codes(d, z=0, a=1, b="x") == codes(d, a=1, b="x", z=0) == ["unknown_field"]
    assert codes(d, b=1, a="x") == ["type_mismatch", "type_mismatch"]


def test_a_member_whose_type_admits_a_missing_value_is_given() -> None:
    c = {"kind": "double", "allow_missing": True}
    assert codes(struct(a={"kind": "integer"}, c=c), a=1) == ["missing_field"]
    assert codes(struct(a={"kind": "integer"}, c=c), a=1, c=r8.missing) == []
    assert codes(struct(a={"kind": "integer"}, c=c), a=1, c=None) == ["missing_value"]


def test_a_datetime_is_no_date() -> None:
    assert codes(struct(x={"kind": "date"}), x=datetime(2026, 1, 1)) == [
        "type_mismatch"
    ]


@pytest.mark.parametrize("held", [NA_REAL, NA_REAL.tolist()], ids=["array", "list"])
def test_a_nan_of_any_bits_is_nan_and_no_missing_value(held: Any) -> None:
    d = struct(x=vec(kind="double", allow_missing=True))
    assert d.hash("p::S", {"x": held}) == d.hash("p::S", {"x": [float("nan")]})
    assert d.hash("p::S", {"x": held}) != d.hash("p::S", {"x": [None]})


def test_the_least_int32_is_a_number_out_of_range() -> None:
    d = struct(x=vec(kind="integer", allow_missing=True))
    assert codes(d, x=np.array([-(2**31)], dtype=np.int32)) == ["out_of_range"]
    assert codes(d, x=np.array([1 - 2**31], dtype=np.int32)) == []


@pytest.mark.parametrize("order", ["C", "F"])
def test_a_matrix_reads_by_column_in_either_layout(order: Any) -> None:
    d = struct(x={"kind": "matrix", "element": {"kind": "double"}})
    x = np.array([[1.0, 2.0, 3.0], [4.0, 5.0, 6.0]], order=order)
    read = json.loads(d.canonical("p::S", {"x": x}))["x"]
    assert read == {"data": [1, 4, 2, 5, 3, 6], "shape": [2, 3]}


@pytest.mark.parametrize("x", [2**54, 2**63, -(2**100), 2**1023])
def test_an_int_that_a_double_holds_is_a_double(x: int) -> None:
    d = struct(x={"kind": "double"})
    assert codes(d, x=x) == []
    assert d.canonical("p::S", {"x": x}) == d.canonical("p::S", {"x": float(x)})


def test_an_int_of_a_json_value_is_an_integer() -> None:
    d = struct(x={"kind": "semi_structured"})
    assert codes(d, x={"n": 2**31 - 1, "l": [True, 1, 1.0]}) == []
    assert d.hash("p::S", {"x": 1}) != d.hash("p::S", {"x": 1.0})
    assert d.hash("p::S", {"x": True}) != d.hash("p::S", {"x": 1})
    for x in (2**31, -(2**31), 2**64 + 1):
        found, _ = d.check("p::S", {"x": [x]})
        assert [(e["code"], e["path"]) for e in found] == [("out_of_range", "/x/0")]


@pytest.mark.parametrize(
    "x", [2**53 + 1, 2**64 + 1, 2**1024, -(10**5000)], ids=int.bit_length
)
def test_an_int_that_no_double_holds_is_refused(x: int) -> None:
    assert codes(struct(x={"kind": "double"}), x=x) == ["not_exact"]


def test_an_int_without_digits_is_named_by_its_bits() -> None:
    found, _ = struct(x={"kind": "double"}).check("p::S", {"x": 10**5000})
    assert "an integer of 16,610 bits is a whole number" in found[0]["message"]


@pytest.mark.parametrize(
    ("x", "shown"),
    [
        (2**62 + 1, "4611686018427387905"),
        (2**100, "1267650600228229401496703205376"),
        (-(2**63) - 1, "-9223372036854775809"),
        (-1e30, "-1e+30"),
        (10**5000, "an integer of 16,610 bits"),
    ],
    ids=["beyond-2**53", "beyond-i64", "below-i64", "float", "without-digits"],
)
def test_an_integer_out_of_range_is_shown_as_given(x: float, shown: str) -> None:
    for held, path in ({"x": x}, "/x"), ({"x": 1, "v": [1, x]}, "/v/1"):
        d = struct(x={"kind": "integer"}, v=vec(kind="integer"))
        found, _ = d.check("p::S", {"v": [1], **held})
        assert [(e["code"], e["path"]) for e in found] == [("out_of_range", path)]
        assert shown in found[0]["message"]


def test_a_refused_object_raises_its_code_at_its_path() -> None:
    d = struct(x=vec(kind="semi_structured"))
    with pytest.raises(R8Error) as e:
        d.check("p::S", {"x": [{"a": 1}, {1: 2}]})
    assert e.value.code == "type_mismatch"
    assert "`x[1]`" in str(e.value)
    assert "an `int`" in str(e.value)
    endless: list[Any] = []
    endless.append(endless)
    with pytest.raises(R8Error) as e:
        d.hash("p::S", {"x": endless})
    assert e.value.code == "too_deep"


def test_a_uint64_beyond_int64_is_read_by_its_type() -> None:
    d = struct(i=vec(kind="integer"), x=vec(kind="double"))
    big = np.array([1, 2**63], dtype=np.uint64)
    found, _ = d.check("p::S", {"i": big, "x": [1.0]})
    assert [(e["code"], e["path"]) for e in found] == [("out_of_range", "/i/1")]
    assert "9223372036854775808" in found[0]["message"]
    found, changes = d.check("p::S", {"i": [1], "x": big})
    assert (found, [c["code"] for c in changes]) == ([], ["stored_as_double"])
    read = json.loads(d.canonical("p::S", {"i": [1], "x": big}))["x"]
    assert [float(x) for x in read] == [1.0, 2.0**63]
    top = np.array([2**64 - 1], dtype=np.uint64)
    found, _ = d.check("p::S", {"i": [1], "x": top})
    assert [(e["code"], e["path"]) for e in found] == [("not_exact", "/x/0")]
    # The number is content, which a sensitive field withholds.
    assert "18446744073709551615" in found[0]["message"]
    x = {"name": "x", "type": {"kind": "double"}, "description": "", "sensitive": True}
    s = {"kind": "struct", "name": "S", "description": "", "version": 1, "fields": [x]}
    d = Declarations([json.dumps({"$ir": 1, "namespace": "p", "types": [s]})])
    message = d.check("p::S", {"x": 2**64 - 1})[0][0]["message"]
    assert "the value is a whole number" in message


@pytest.mark.parametrize(
    "x", [date(2026, 1, 1), b"a", float("nan"), np.array([1.0]), object()]
)
def test_an_object_without_a_json_form_is_refused(x: Any) -> None:
    found, _ = struct(x={"kind": "semi_structured"}).check("p::S", {"x": {"a": [x]}})
    assert [(e["code"], e["path"]) for e in found] == [
        ("not_semi_structured", "/x/a/0")
    ]


@pytest.mark.parametrize("order", ["<", ">"])
@pytest.mark.parametrize("cell", ["f4", "f8", "i1", "i2", "i4", "i8", "u2", "u4", "u8"])
def test_an_array_reads_in_either_order_of_bytes(cell: str, order: str) -> None:
    numbers = [1, 2, 100] if cell[0] == "u" else [1, -2, 100]
    d = struct(
        x=vec(kind="double"), m={"kind": "matrix", "element": {"kind": "double"}}
    )
    given = np.array(numbers, dtype=order + cell)
    held = {"x": given[::-1], "m": given.reshape(1, 3)}
    read = json.loads(d.canonical("p::S", held))
    assert read["x"] == numbers[::-1]
    assert read["m"] == {"data": numbers, "shape": [1, 3]}


def test_a_bound_holds_in_either_order_of_bytes() -> None:
    d = struct(x=vec(kind="double", min=0.0))
    assert codes(d, x=np.array([-1.0], dtype=">f8")) == ["below_min"]


def test_the_number_of_a_subclass_of_int_is_read_without_its_methods() -> None:
    class Odd(int):
        def __eq__(self, other: object) -> bool:
            raise AssertionError

        def __str__(self) -> str:
            raise AssertionError

        __lt__, __repr__, __hash__ = __eq__, __str__, int.__hash__

    d = struct(x={"kind": "double"})
    for x in (3, 2**70):
        assert codes(d, x=Odd(x)) == []
    assert codes(d, x=Odd(2**70 + 1)) == ["not_exact"]


def test_a_dictionary_that_changes_while_it_is_read_is_read_as_given() -> None:
    given: dict[str, Any] = {}

    class Grows:
        def __buffer__(self, flags: int) -> memoryview:
            given.update({f"k{i}": 1 for i in range(50)})
            return memoryview(np.array([1.0]))

    given |= {"x": Grows(), "y": 1.0}
    d = struct(x=vec(kind="double"), y={"kind": "double"})
    assert d.check("p::S", given)[0] == []
    assert len(given) == 52


def test_an_array_of_ctypes_is_read() -> None:
    d = struct(x=vec(kind="double"))
    given = {"x": (ctypes.c_double * 2)(0.5, 1.5)}
    assert d.hash("p::S", given) == d.hash("p::S", {"x": [0.5, 1.5]})


def test_a_masked_cell_is_a_missing_item() -> None:
    x = np.ma.array([0.5, 1.5], mask=[True, False])
    optional = struct(x=vec(kind="double", allow_missing=True))
    assert optional.hash("p::S", {"x": x}) == optional.hash("p::S", {"x": [None, 1.5]})
    found, _ = struct(x=vec(kind="double")).check("p::S", {"x": x})
    assert [(e["code"], e["path"]) for e in found] == [("missing_value", "/x/0")]
    unmasked = np.ma.array([0.5, 1.5])
    assert optional.hash("p::S", {"x": unmasked}) == optional.hash(
        "p::S", {"x": [0.5, 1.5]}
    )


def test_an_object_exports_its_buffer_once() -> None:
    class Counted:
        exports = 0

        def __buffer__(self, flags: int, /) -> memoryview:
            self.exports += 1
            return memoryview(np.array([self.exports], dtype=">i4"))

    x = Counted()
    assert struct(x=vec(kind="integer")).canonical("p::S", {"x": x}) == '{"x":[1]}'
    assert x.exports == 1


def test_the_error_of_an_export_is_raised() -> None:
    class Failing:
        def __buffer__(self, flags: int, /) -> memoryview:
            raise RuntimeError("the cells are gone")

    with pytest.raises(RuntimeError, match="the cells are gone"):
        codes(struct(x=vec(kind="double")), x=Failing())


def test_a_str_without_utf8_text_is_refused() -> None:
    d = struct(
        x={"kind": "character"}, v=vec(kind="character"), j={"kind": "semi_structured"}
    )
    s = "\ud800"
    found, _ = d.check("p::S", {"x": s, "v": ["a", s], "j": {"a": s}})
    at = [(e["code"], e["path"]) for e in found]
    assert at == [("not_utf8", "/x"), ("not_utf8", "/v/1"), ("not_utf8", "/j/a")]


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
        math_library("fast")  # ty: ignore[invalid-argument-type]
    assert e.value.code == "not_in_values"
    assert str(e.value).splitlines() == [
        '`name` must be one of "platform" or "portable", not "fast". [value_problems_argument]',
        "  `name` [not_in_values]",
        '    Expected: one of "platform" or "portable"',
        '    Received: "fast"',
    ]
    with pytest.raises(R8Error) as e:
        math_library(3)  # ty: ignore[invalid-argument-type]
    assert e.value.code == "type_mismatch"
    assert math_library() == "platform"


def test_a_type_name_that_does_not_parse_is_refused_by_the_cores_words() -> None:
    d = struct(x={"kind": "integer"})
    with pytest.raises(R8Error) as e:
        d.hash("a::b::c", {"x": 1})
    assert e.value.code == "type_name_invalid"
    assert (
        str(e.value)
        == "`a::b::c` is not a qualified name of the form `namespace::Name`"
    )


def test_a_type_that_the_declarations_lack_is_unknown() -> None:
    d = struct(x={"kind": "integer"})
    with pytest.raises(R8Error) as e:
        d.hash("p::T", {"x": 1})
    assert e.value.code == "unknown_type"
    assert str(e.value).splitlines() == [
        "`p::T` is not declared in the IR documents given. [unknown_type]",
        "    Expected: a type of the IR documents given",
        "    Received: the R8 type `p::T`",
        "  Suggestion: give the IR document that declares `p::T`",
    ]
    _, _, read = read_r8d(d.write_r8d("p::S", {"x": 1}))
    with pytest.raises(R8Error) as e:
        read.hash("p::T", {"x": 1})
    assert (
        str(e.value).splitlines()[0]
        == "`p::T` is not declared in the file. [unknown_type]"
    )


def test_a_document_is_refused_with_each_of_its_problems() -> None:
    field = {"type": {"kind": "integer"}, "description": ""}
    fields = [field | {"name": n} for n in ("x", "x", "y", "y")]
    s = {"kind": "struct", "name": "S", "description": "", "version": 1}
    ir = {"$ir": 1, "namespace": "p", "types": [s | {"fields": fields}]}
    with pytest.raises(R8Error) as e:
        Declarations([json.dumps(ir)])
    assert e.value.code == "duplicate_field"
    assert str(e.value).splitlines() == [
        "duplicate field `x` [duplicate_field at /types/0/fields/1/name]",
        "duplicate field `y` [duplicate_field at /types/0/fields/3/name]",
    ]


def test_bytes_that_are_no_file_are_refused_as_the_file() -> None:
    with pytest.raises(R8Error) as e:
        read_r8d(b"xx")
    assert e.value.code == "r8d_magic"
    assert str(e.value).startswith("the file is not an R8 data file:")


def test_an_invalid_value_is_refused_with_each_of_its_problems() -> None:
    d = struct(x={"kind": "integer"}, y={"kind": "character"})
    with pytest.raises(R8Error) as e:
        d.hash("p::S", {"x": "a", "y": 2})
    assert e.value.code == "type_mismatch"
    assert str(e.value).splitlines() == [
        "`p::S` has 2 invalid fields. [value_problems]",
        "  `x` [type_mismatch]",
        "    Expected: an integer",
        "    Received: a `str`",
        "  `y` [type_mismatch]",
        "    Expected: a string",
        "    Received: an `int`",
    ]


def test_a_message_names_a_place_and_a_value_as_python_writes_it() -> None:
    d = struct(w=vec(kind="double", min=0), b={"kind": "logical"})
    for value, lines in (
        ({"w": [1.0, "a"], "b": True}, ["  `w`: 1 value at `w[1]` [type_mismatch]"]),
        ({"w": [1.0, float("nan")], "b": True}, ["    Received: nan"]),
        (
            {"w": [1.0], "b": "x"},
            ["  `b` [type_mismatch]", "    Expected: True or False"],
        ),
    ):
        with pytest.raises(R8Error) as e:
            d.hash("p::S", value)
        assert set(lines) <= set(str(e.value).splitlines())
    [found] = d.check("p::S", {"w": [1.0, "a"], "b": True})[0]
    assert found["path"] == "/w/1"
    assert "`w[1]`" in found["message"]


def test_a_problem_carries_the_cores_suggestion_where_it_has_one() -> None:
    d = struct(x={"kind": "semi_structured"}, i={"kind": "integer"})
    errors = d.check("p::S", {"x": 2**40, "i": 2**40})[0]
    assert [e["code"] for e in errors] == ["out_of_range", "out_of_range"]
    assert errors[0]["suggestion"] == "give `x` as a double, with `float()`"
    assert "suggestion" not in errors[1]


def open_table() -> Declarations:
    """The declaration of `p::T`, an open table of no declared columns."""
    t = {"kind": "table", "name": "T", "description": "", "version": 1}
    ir = {"$ir": 1, "namespace": "p", "types": [t | {"columns": [], "open": True}]}
    return Declarations([json.dumps(ir)])


def listed(ty: dict[str, Any], **members: Any) -> list[tuple[str, str, str]]:
    """The errors of a table of one double column `x` whose type `$columns`
    lists as `ty`, with the further members `members`."""
    value = {"$length": 1, "x": [1.0], "$columns": {"x": ty}} | members
    found, _ = open_table().check("p::T", value)
    return [(e["code"], e["path"], e["message"]) for e in found]


@pytest.mark.parametrize(
    ("x", "shown"), [(date(2026, 1, 1), "a date"), (b"1", "bytes")]
)
def test_an_object_of_no_document_form_in_the_metadata_is_refused(
    x: Any, shown: str
) -> None:
    assert listed({"kind": "double", "max": 2.0}) == []
    [(code, path, message)] = listed({"kind": "double", "max": x})
    assert (code, path) == ("column_type", "/$columns/x")
    assert f"invalid type: {shown}" in message


@pytest.mark.parametrize("x", [float("nan"), float("inf")])
def test_a_number_that_is_not_finite_in_the_metadata_is_refused(x: float) -> None:
    for ty in [
        {"kind": "double", "max": x},
        {"kind": "double", "values": [1.0, x]},
    ]:
        [(code, path, message)] = listed(ty)
        assert (code, path) == ("column_type", "/$columns/x")
        assert "a declaration holds finite numbers only" in message
    rule = {"invariant": {"<": [{"val": ["x"]}, x]}}
    [(code, path, message)] = listed({"kind": "double"}, **{"$rules": [rule]})
    assert (code, path) == ("table_form", "/$rules/0")
    assert "finite" in message
    rule = {"invariant": {"<": [{"val": ["x"]}, 2.0]}}
    assert listed({"kind": "double"}, **{"$rules": [rule]}) == []


def test_an_entry_of_the_rules_that_reads_as_no_rule_is_refused_in_the_cores_words() -> (
    None
):
    [(code, path, message)] = listed({"kind": "double"}, **{"$rules": [{"inv": 1}]})
    assert (code, path) == ("table_form", "/$rules/0")
    assert (
        "an entry of `$rules` does not read as a rule: unknown field `inv`" in message
    )


def test_an_int_of_the_metadata_that_no_double_holds_is_refused() -> None:
    assert listed({"kind": "double", "max": 2**63}) == []
    [(code, path, message)] = listed({"kind": "double", "max": 2**63 + 1})
    assert (code, path) == ("column_type", "/$columns/x")
    assert "invalid type: a number" in message


def test_the_metadata_of_a_table_reads_back_from_its_file() -> None:
    rules = [
        {"id": "SMALL", "invariant": {"<": [{"val": ["x"]}, {"$integer": 10}]}},
        {"invariant": {">": [{"val": ["x"]}, 0.5]}, "description": "Above a half."},
    ]
    value = {
        "$length": 2,
        "x": [1.0, 2.0],
        "$columns": {"x": {"kind": "double", "min": 0.0}},
        "$facts": {"x": {"description": "Mass", "unit": "kg"}},
        "$rules": rules,
    }
    d = open_table()
    assert d.check("p::T", value)[0] == []
    _, read, _ = read_r8d(d.write_r8d("p::T", value))
    assert {k: read[k] for k in ("$columns", "$facts", "$rules")} == {
        k: value[k] for k in ("$columns", "$facts", "$rules")
    }
    assert type(read["$rules"][0]["invariant"]["<"][1]["$integer"]) is int
    assert type(read["$rules"][1]["invariant"][">"][1]) is float
