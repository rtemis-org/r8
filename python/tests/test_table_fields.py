"""A field that holds a table of a declared class."""

import copy
import json
from pathlib import Path
from typing import Any

import pytest

from rtemis import r8


class Visits(
    r8.Table,
    namespace="table_fields_test",
    rules=r8.rule("dbp < sbp", id="PRESSURES"),
):
    id: r8.Vec[int] = r8.column(r8.type_integer(min=1), unique=True)
    sbp: r8.Vec[float] = r8.column(r8.type_double(min=0), unit="mm[Hg]")
    dbp: r8.Vec[float] = r8.column(r8.type_double(min=0), unit="mm[Hg]")


class Study(r8.Struct, namespace="table_fields_test"):
    name: str = r8.type_character()
    visits: Visits
    earlier: Visits | None = r8.field(default=None)
    parts: r8.Vec[Visits] = r8.type_vec(Visits, max_length=2)


class Labs(r8.Table, namespace="table_fields_test"):
    id: r8.Vec[int] = r8.column(r8.type_integer())
    crp: r8.Vec[float] = r8.column(r8.type_double(), sensitive=True)


class Patient(r8.Struct, namespace="table_fields_test"):
    labs: Labs
    more: r8.Vec[Labs] = r8.type_vec(Labs)


# The cells of `crp`, whose digits no other text holds.
CRP = [7319.5, 8426.5]


def visits(**changes: Any) -> Visits:
    columns: dict[str, Any] = {"id": [1, 2], "sbp": [120, 118], "dbp": [80, 76]}
    make: Any = Visits
    return make(**(columns | changes))


def study() -> Study:
    return Study(name="s", visits=visits(), parts=[visits(id=[3, 4])])


def patient() -> Patient:
    labs = Labs(id=[1, 2], crp=CRP)
    return Patient(labs=labs, more=[labs])


def refused(kind: type[Exception], code: str, call: Any) -> str:
    with pytest.raises(kind) as e:
        call()
    assert getattr(e.value, "code", None) == code
    return str(e.value)


def test_a_field_reads_as_the_table_of_its_class() -> None:
    x = study()
    assert type(x.visits) is Visits and x.visits == visits()
    assert list(x.visits["sbp"]) == [120, 118]
    assert x.earlier is None
    assert type(x.parts[0]) is Visits and list(x.parts[0]["id"]) == [3, 4]
    assert x == study() and x != copy.replace(x, visits=visits(sbp=[121, 118]))
    assert copy.replace(x, earlier=visits()).earlier == visits()


def test_a_field_refuses_another_table() -> None:
    make: Any = Study
    labs = Labs(id=[1], crp=[1.0])
    for given, code in [
        (labs, "type_mismatch"),
        ({"id": [1], "sbp": [120], "dbp": [80]}, "type_mismatch"),
        (None, "missing_value"),
        (1, "type_mismatch"),
    ]:
        text = refused(
            r8.ValidationError,
            code,
            lambda given=given: make(name="s", visits=given, parts=[]),
        )
        assert "`visits`" in text


def test_the_print_of_a_value_states_the_shape_of_its_table() -> None:
    assert repr(study()) == (
        "Study(name='s', visits=<table_fields_test::Visits: 2 rows x 3 columns>, "
        "earlier=None, parts=Vec([<table_fields_test::Visits: 2 rows x 3 columns>]))"
    )
    assert "visits" in study()._repr_html_()


def test_the_class_states_the_annotation(tmp_path: Path) -> None:
    def annotated() -> None:
        class Other(r8.Struct, namespace="table_fields_test"):
            visits: int = Visits  # ty: ignore[invalid-assignment]

    text = refused(r8.DeclarationError, "field_annotation", annotated)
    assert "`Visits`, not `int`" in text

    def nested() -> None:
        class Other(r8.Table, namespace="table_fields_test"):
            visits: r8.Vec[Visits] = r8.column(Visits)

    refused(r8.DeclarationError, "declaration_failed", nested)


def test_a_file_and_json_hold_the_table(tmp_path: Path) -> None:
    file, x = tmp_path / "study.r8d", study()
    r8.write(x, file)
    y = r8.read(file)
    assert type(y) is Study and type(y.visits) is Visits and y == x
    text = r8.to_json(x)
    assert json.loads(text)["visits"]["sbp"] == [120, 118]
    assert r8.from_json(Study, text) == x


def test_a_file_whose_types_no_class_declares(tmp_path: Path) -> None:
    code = """
class T(r8.Table, namespace="alone"):
    a: r8.Vec[int] = r8.column(r8.type_integer(max={0}), sensitive=True)

class S(r8.Struct, namespace="alone"):
    t: T
"""
    held: dict[str, Any] = {"r8": r8, "__name__": "script"}
    exec(code.format(5), held)  # noqa: S102
    first, file = held["S"], tmp_path / "s.r8d"
    r8.write(first(t=held["T"](a=[1])), file)
    exec(code.format(9), held)  # noqa: S102
    x = r8.read(file)
    assert not isinstance(x.t, held["T"])
    refused(TypeError, "column_sensitive", lambda: x.t["a"])
    # A table of another declaration of its class is made again from its data.
    text = refused(r8.ValidationError, "declaration_changed", lambda: held["S"](t=x.t))
    assert "make it again from its data" in text and "r8.update" not in text


def test_every_path_keeps_the_mark_of_a_sensitive_column(tmp_path: Path) -> None:
    expose: Any = r8.expose
    file, x = tmp_path / "patient.r8d", patient()
    r8.write(x, file)
    changed = copy.replace(x, more=[])
    for y in (x, r8.read(file), copy.copy(x), changed):
        for table in (y.labs, *y.more):
            refused(TypeError, "column_sensitive", lambda table=table: table["crp"])
            refused(
                TypeError,
                "column_sensitive",
                lambda table=table: expose(table, "crp"),
            )
            shown = repr(table) + table._repr_html_()
            assert "sensitive" in shown and "7319" not in shown
        shown = repr(y) + y._repr_html_() + repr(y.more)
        assert "7319" not in shown and "8426" not in shown
        for sensitive in ("refuse", "write"):
            text = refused(
                ValueError,
                "json_columns_sensitive",
                lambda y=y, sensitive=sensitive: r8.to_json(y, sensitive=sensitive),
            )
            assert "`crp`" in text and "7319" not in text
    # The file holds the cells.
    assert r8.read(file) == x


def test_a_refusal_withholds_a_sensitive_column() -> None:
    make: Any = Patient
    text = refused(
        r8.ValidationError,
        "type_mismatch",
        lambda: make(labs=[Labs(id=[1, 2], crp=CRP)], more=[]),
    )
    assert "7319" not in text
    text = refused(
        r8.ValidationError, "type_mismatch", lambda: visits(sbp=patient().labs)
    )
    assert "7319" not in text


def test_the_class_of_an_earlier_statement_is_refused() -> None:
    code = """
class T(r8.Table, namespace="outdated"):
    a: r8.Vec[int] = r8.column(r8.type_integer(max={0}))
"""
    held: dict[str, Any] = {"r8": r8, "__name__": "script"}
    exec(code.format(5), held)  # noqa: S102
    first = held["T"]
    exec(code.format(9), held)  # noqa: S102

    def use() -> None:
        class S(r8.Struct, namespace="outdated"):
            t: first  # ty: ignore[invalid-type-form]

    refused(r8.DeclarationError, "class_outdated", use)
    assert first.__r8_declaration__ != held["T"].__r8_declaration__


def test_an_extra_column_keeps_its_mark(tmp_path: Path) -> None:
    code = """
class Open(r8.Table, namespace="extra", open=True):
    a: r8.Vec[int] = r8.column(r8.type_integer())

class S(r8.Struct, namespace="extra"):
    t: Open
"""
    held: dict[str, Any] = {"r8": r8, "__name__": "script"}
    exec(code, held)  # noqa: S102
    # `crp` of `Labs` comes with its mark in a table given to an open class.
    marked = Labs(id=[1, 2], crp=CRP)
    r8.write(marked, tmp_path / "labs.r8d")
    x = held["S"](t=held["Open"](a=[1, 2], b=[3.5, 4.5]))
    assert list(x.t["b"]) == [3.5, 4.5]
    r8.write(x, tmp_path / "x.r8d")
    assert r8.read(tmp_path / "x.r8d") == x


def test_a_table_takes_the_mark_that_its_class_states_now() -> None:
    code = """
class T(r8.Table, namespace="mark_added"):
    a: r8.Vec[float] = r8.column(r8.type_double(), sensitive={0})

class S(r8.Struct, namespace="mark_added"):
    t: T
    more: r8.Vec[T] = r8.type_vec(T)

class Outer(r8.Struct, namespace="mark_added"):
    s: S
"""
    held: dict[str, Any] = {"r8": r8, "__name__": "script"}
    exec(code.format(False), held)  # noqa: S102
    plain = held["T"](a=CRP)
    before = held["S"](t=plain, more=[plain])
    exec(code.format(True), held)  # noqa: S102
    given = [
        held["S"](t=plain, more=[plain]),
        held["S"](t=before.t, more=before.more),
        held["Outer"](s=before).s,
    ]
    for x in given:
        for t in (x.t, *x.more):
            assert type(t) is held["T"]
            refused(TypeError, "column_sensitive", lambda t=t: t["a"])
            assert "7319" not in repr(t) and "7320" not in repr(t)
