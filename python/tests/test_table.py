"""The table of the core as Python's object, and the sequence of a column."""

import json
from datetime import UTC, date, datetime
from typing import Any
from zoneinfo import ZoneInfo

import numpy as np
import pytest

from rtemis import r8
from rtemis.r8._core import Declarations, R8Error, Table, read_r8d

OPTION = {"kind": "option", "inner": {"kind": "character"}}
COLUMNS = {
    "id": {"kind": "integer"},
    "dose": {"kind": "option", "inner": {"kind": "double"}},
    "late": {"kind": "logical"},
    "note": OPTION,
    "day": {"kind": "date"},
    "at": {"kind": "posixct", "zone": "Europe/Athens"},
    "civil": {"kind": "civil_datetime"},
    "arm": {"kind": "factor", "levels": ["b", "a"], "missing": True},
}
AT = datetime(2026, 7, 1, 9, 30, tzinfo=ZoneInfo("Europe/Athens"))
VALUE: dict[str, Any] = {
    "$length": 3,
    "id": [1, 2, 3],
    "dose": [0.5, float("nan"), 2.0],
    "late": [True, False, True],
    "note": ["x", None, "é"],
    "day": [date(2026, 1, 1), date(1969, 12, 31), date(2000, 2, 29)],
    "at": [AT, AT, AT],
    "civil": [datetime(1969, 12, 31, 23, 59, 59, 999999)] * 3,
    "arm": ["a", None, "b"],
}


def declared(**columns: dict[str, Any]) -> Declarations:
    """The declaration of `p::T`, a table of `columns`, and of the struct `p::S`."""
    listed = [{"name": n, "type": t, "description": ""} for n, t in columns.items()]
    t = {"kind": "table", "name": "T", "description": "", "version": 1}
    s = {"kind": "struct", "name": "S", "description": "", "version": 1, "fields": []}
    types = [t | {"columns": listed}, s]
    return Declarations([json.dumps({"$ir": 1, "namespace": "p", "types": types})])


def made(**columns: Any) -> Table:
    """The table of `columns`, those of `VALUE` that `columns` leaves out."""
    return declared(**COLUMNS).table("p::T", VALUE | columns)[0]


def test_a_table_states_its_type_its_rows_and_its_names() -> None:
    t = made()
    assert (t.type, t.rows, t.names) == ("p::T", 3, list(COLUMNS))


def test_a_column_reads_each_kind_of_cell() -> None:
    t = made()
    for name in COLUMNS:
        column = t.column(name)
        assert len(column) == 3
        read = list(column)
        # The probe's table reads each missing cell, a `NaN` included, as `None`.
        cells = [None if r8.is_missing(x) else x for x in VALUE[name]]
        assert [type(x) for x in read] == [type(x) for x in cells]
        assert repr(read) == repr(cells)
    assert t.column("at")[0].tzinfo == ZoneInfo("Europe/Athens")


def test_the_positions_of_a_column_are_those_of_a_list() -> None:
    column, cells = made().column("id"), VALUE["id"]
    assert (column[0], column[-1], column[np.int64(1)]) == (1, 3, 2)
    for s in [slice(1, None), slice(-2, 99), slice(2, 1), slice(None)]:
        assert list(column[s]) == cells[s]
    assert list(column[1:][1:]) == [3]
    for i in [3, -4]:
        with pytest.raises(IndexError, match="3 items"):
            column[i]
    assert list(column[::2]) == [1, 3]
    for index in [[0], "id", 1.0, np.array([True, False, True])]:
        with pytest.raises(TypeError):
            column[index]  # ty: ignore[invalid-argument-type]


def test_numpy_reads_the_cells_without_a_copy() -> None:
    t = made()
    for name, kind in [("id", np.int32), ("dose", np.float64), ("late", np.bool)]:
        column = t.column(name)
        a, b = np.asarray(column), np.asarray(column[1:])
        assert a.dtype == b.dtype == kind
        assert repr(a.tolist()) == repr(VALUE[name])
        assert repr(b.tolist()) == repr(VALUE[name][1:])
        assert np.shares_memory(a, b)
        assert not a.flags.writeable
    # An array keeps its cells after the table and the column are gone.
    a = np.asarray(made().column("dose"))
    assert a[2] == 2.0
    assert np.asarray(t.column("late")[:0]).tolist() == []


def test_a_column_of_another_form_gives_no_buffer() -> None:
    d = declared(x={"kind": "option", "inner": {"kind": "integer"}})
    column = d.table("p::T", {"$length": 2, "x": [1, None]})[0].column("x")
    with pytest.raises(BufferError, match=r"missing values .* `list\(column\)`"):
        memoryview(column)
    assert list(column) == [1, None]
    assert memoryview(column[:1]).tolist() == [1]
    with pytest.raises(BufferError, match="texts"):
        memoryview(made().column("note"))
    with pytest.raises(BufferError, match="not a factor"):
        memoryview(made().column("arm"))


@pytest.mark.parametrize("read", [np.asarray, np.array])
def test_numpy_refuses_a_column_that_no_array_holds(read: Any) -> None:
    d = declared(x={"kind": "option", "inner": {"kind": "double"}})
    column = d.table("p::T", {"$length": 2, "x": [1.5, None]})[0].column("x")
    with pytest.raises(BufferError, match="missing values"):
        read(column)
    assert read(column[:1]).tolist() == [1.5]
    for name, held in [("note", "texts"), ("day", "dates"), ("arm", "a factor")]:
        with pytest.raises(BufferError, match=f"not {held}"):
            read(made().column(name))
    # The array that a caller asks of the column itself is that of its buffer.
    dose = made().column("dose")
    assert np.shares_memory(dose.__array__(), np.asarray(dose))
    assert not np.shares_memory(dose.__array__(copy=True), np.asarray(dose))
    assert read(dose, dtype=np.float32).dtype == np.float32


def test_a_table_copies_the_arrays_that_it_is_made_of() -> None:
    dose = np.array([0.5, 1.0, 2.0])
    t = made(dose=dose)
    dose[0] = 9.0
    assert t.column("dose")[0] == 0.5


def test_a_change_of_storage_is_reported() -> None:
    d = declared(**COLUMNS)
    _, changes = d.table("p::T", VALUE | {"id": [1.0, 2.0, 3.0]})
    assert changes == [{"code": "stored_as_integer", "path": "/id", "count": 3}]


def refused(d: Declarations, type: str, value: Any) -> str:
    with pytest.raises(R8Error) as e:
        d.table(type, value)
    return e.value.code


def test_what_a_table_refuses() -> None:
    d = declared(**COLUMNS)
    assert refused(d, "p::T", VALUE | {"id": [1, 2]}) == "column_length"
    assert refused(d, "p::T", VALUE | {"id": [1, None, 3]}) == "missing_value"
    assert refused(d, "p::T", VALUE | {"note": ["a\0b", "", ""]}) == "nul_character"
    assert refused(d, "p::Absent", VALUE) == "unknown_type"
    assert refused(d, "p::S", {}) == "type_mismatch"
    with pytest.raises(R8Error) as e:
        made().column("doze")
    assert e.value.code == "unknown_column"


def test_a_table_of_another_declaration_is_refused() -> None:
    t = made()
    same = declared(**COLUMNS)
    assert same.hash("p::T", t) == same.hash("p::T", VALUE)
    other = declared(**COLUMNS | {"dose": {"kind": "double", "max": 1.0}})
    with pytest.raises(R8Error) as e:
        other.hash("p::T", t)
    assert e.value.code == "declaration_changed"
    with pytest.raises(R8Error) as e:
        same.hash("p::S", t)
    assert e.value.code == "type_mismatch"


def test_a_table_is_made_under_the_declarations_of_a_file() -> None:
    d = declared(**COLUMNS)
    name, value, held = read_r8d(d.write_r8d("p::T", made()))
    t, changes = held.table(name, value)
    assert changes == []
    assert d.hash("p::T", t) == held.hash(name, t) == d.hash("p::T", VALUE)


def test_a_table_of_no_row_reads_back() -> None:
    d = declared(x={"kind": "double"}, at={"kind": "posixct", "zone": "UTC"})
    t = d.table("p::T", {"$length": 0, "x": [], "at": []})[0]
    assert (t.rows, len(t.column("x")), list(t.column("at"))) == (0, 0, [])
    assert np.asarray(t.column("x")).dtype == np.float64
    cells = {"x": [1.0], "at": [datetime(2026, 1, 1, tzinfo=UTC)]}
    one = d.table("p::T", {"$length": 1} | cells)[0]
    assert one.column("at")[0] == datetime(2026, 1, 1, tzinfo=UTC)
