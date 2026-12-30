"""The class statement of a table, its call, its columns, and its file."""

import copy
import datetime
import inspect
import logging
import types
from collections.abc import Iterator
from pathlib import Path
from typing import Any

import numpy as np
import pytest

from rtemis import r8
from rtemis.r8 import _core

UTC = datetime.UTC


class Visits(
    r8.Table,
    namespace="tables_test",
    description="The visits",
    rules=r8.rule("end >= start", id="ORDER"),
):
    patient: r8.Vec[str] = r8.column(r8.type_character(), unique=True)
    start: r8.Vec[float] = r8.column(r8.type_double(min=0), unit="days")
    end: r8.Vec[float] = r8.column(r8.type_double())
    mean_sbp: r8.Vec[int] = r8.column(
        r8.type_integer(), name="mean sbp", required=False
    )


class Open(r8.Table, namespace="tables_test", open=True):
    id: r8.Vec[int] = r8.column(r8.type_integer())


def visits(**changes: Any) -> Any:
    columns: dict[str, Any] = {
        "patient": ["a", "b", "c"],
        "start": [0.0, 1.5, 2.0],
        "end": [2.0, 4.0, 2.0],
        "mean_sbp": [120, 130, 118],
    }
    given = {k: v for k, v in (columns | changes).items() if v is not None}
    make: Any = Visits
    return make(**given)


@pytest.fixture
def messages() -> Iterator[list[str]]:
    """The messages that the logger of R8 receives."""
    out: list[str] = []

    class Handler(logging.Handler):
        def emit(self, record: logging.LogRecord) -> None:
            out.append(record.getMessage())

    logger, handler = logging.getLogger("rtemis.r8"), Handler()
    logger.addHandler(handler)
    logger.setLevel(logging.INFO)
    yield out
    logger.removeHandler(handler)
    logger.setLevel(logging.NOTSET)


def raised(
    kind: type[BaseException], code: str, call: Any, *args: Any, **named: Any
) -> str:
    with pytest.raises(kind) as e:
        call(*args, **named)
    assert type(e.value) is kind
    assert getattr(e.value, "code", None) == code
    return str(e.value)


def test_a_call_makes_a_table() -> None:
    x = visits()
    assert type(x) is Visits and isinstance(x, r8.Table)
    assert x.rows == 3
    assert x.names == ["patient", "start", "end", "mean sbp"]
    assert list(x["patient"]) == ["a", "b", "c"]
    assert list(x["mean sbp"]) == [120, 130, 118]
    assert isinstance(x["start"], r8.Vec)
    assert np.asarray(x["start"]).tolist() == [0.0, 1.5, 2.0]


def test_a_column_is_given_as_any_sequence(messages: list[str]) -> None:
    held = visits()
    x = visits(
        patient=("a", "b", "c"), start=np.array([0.0, 1.5, 2.0]), end=held["end"]
    )
    assert x == held
    y = visits(end=[2, 4, 2], **{"mean_sbp": None, "mean sbp": [120, 130, 118]})
    assert y == held
    assert messages == []
    assert visits(end=np.array([2, 4, 2])) == held
    assert len(messages) == 1 and "`end`" in messages[0]


def test_a_table_can_lack_a_column_that_is_not_required() -> None:
    x = visits(mean_sbp=None)
    assert x.names == ["patient", "start", "end"]
    assert "`mean sbp`" in raised(
        r8.ColumnNotFoundError, "unknown_column", x.__getitem__, "mean sbp"
    )


REFUSED = [
    ({"start": [-1.0, 0.0, 0.0]}, "`start`: 1 value at row 0"),
    ({"start": [0.0, 1.0]}, "`start`"),
    ({"start": None}, "`start`"),
    ({"start": 1.0}, "`start`"),
    ({"start": "abc"}, "`start`"),
    ({"start": ["a", "b", "c"]}, "`start"),
    ({"start": [0.0, None, 0.0]}, "`start`: 1 missing value at row 1"),
    ({"start": [[0.0], [1.0], [2.0]]}, "`start"),
    ({"start": {"a": 1.0}}, "`start`"),
    ({"start": object()}, "`start`"),
    ({"end": [0.0, 0.0, 0.0]}, "ORDER"),
    ({"patient": ["a", "a", "b"]}, "`patient"),
    ({"agee": [1, 2, 3]}, "`agee`"),
]


@pytest.mark.parametrize(("changes", "text"), REFUSED)
def test_a_refused_table(changes: dict[str, Any], text: str) -> None:
    if "start" in changes and changes["start"] is None:
        with pytest.raises(r8.ValidationError) as e:
            make: Any = Visits
            make(patient=["a"], end=[1.0])
    else:
        with pytest.raises(r8.ValidationError) as e:
            visits(**changes)
    assert text in str(e.value), str(e.value)
    assert "tables_test::Visits" in str(e.value)
    assert e.value.problems
    assert "$length" not in str(e.value) and "$columns" not in str(e.value)


def test_a_table_without_rows() -> None:
    x = visits(patient=[], start=[], end=[], mean_sbp=[])
    assert x.rows == 0 and list(x["start"]) == []


def test_the_columns_are_given_by_name() -> None:
    make: Any = Visits
    text = raised(TypeError, "fields_unnamed", make, ["a"])
    assert "The columns of `Visits`" in text and "patient=..." in text
    base: Any = r8.Table
    assert "`r8.Table`" in raised(TypeError, "class_undeclared", base)


def test_an_attribute_names_the_brackets() -> None:
    x = visits()
    assert '`x["start"]`' in raised(
        AttributeError, "column_attribute", getattr, x, "start"
    )
    assert '`x["mean sbp"]`' in raised(
        AttributeError, "column_attribute", getattr, x, "mean_sbp"
    )
    assert not hasattr(x, "start")
    with pytest.raises(AttributeError, match="'Visits' object has no attribute 'agee'"):
        x.agee  # noqa: B018
    with pytest.raises(AttributeError):
        x.start = [1.0]
    with pytest.raises(TypeError):
        x["start"] = [1.0]


def test_a_name_that_no_column_has() -> None:
    x = visits()
    text = raised(r8.ColumnNotFoundError, "unknown_column", x.__getitem__, "strat")
    assert "`strat`" in text and "`start`" in text
    assert "\\n" not in text
    with pytest.raises(KeyError):
        x["strat"]
    raised(TypeError, "type_mismatch", x.__getitem__, 0)


def test_a_table_is_no_sequence_and_never_changes() -> None:
    x = visits()
    with pytest.raises(TypeError):
        iter(x)
    with pytest.raises(TypeError):
        hash(x)
    assert copy.copy(x) is x and copy.deepcopy(x) is x


def test_equal_tables() -> None:
    assert visits() == visits()
    assert visits() != visits(start=[0.0, 0.0, 0.0])
    assert visits() != visits(mean_sbp=None)
    assert visits() != 1 and visits() != Open(id=[1])
    assert _core.content_hash(visits()) == _core.content_hash(visits())


def test_the_text_is_the_grid(monkeypatch: pytest.MonkeyPatch) -> None:
    monkeypatch.setenv("COLUMNS", "70")
    text = repr(visits())
    assert "tables_test::Visits" in text and "mean sbp" in text and "118" in text
    assert max(map(len, text.splitlines())) <= 70
    long = visits(
        patient=[str(i) for i in range(1000)],
        start=[0.0] * 1000,
        end=[1.0] * 1000,
        mean_sbp=None,
    )
    assert len(repr(long).splitlines()) < 30


def test_an_open_table_takes_other_columns() -> None:
    zone = datetime.UTC
    make: Any = Open
    when = [datetime.datetime(2026, 1, 1, tzinfo=zone)] * 2
    x = make(id=[1, 2], when=when, note=["a", None], mean=[1, 2.5], day=[
        datetime.date(2026, 1, 1)] * 2, flag=[True, False], none=[None, None])  # fmt: skip
    assert x.names == ["id", "when", "note", "mean", "day", "flag", "none"]
    assert list(x["when"]) == when
    assert list(x["mean"]) == [1.0, 2.5]
    assert list(x["flag"]) == [True, False]
    assert x["note"][0] == "a"
    assert x["note"][1] is r8.missing
    with pytest.raises(r8.ValidationError, match="`other"):
        make(id=[1, 2], other=[1, "a"])
    with pytest.raises(r8.ValidationError, match="`other`"):
        make(id=[1, 2], other=[1])
    with pytest.raises(r8.ValidationError, match="`other`"):
        make(id=[1, 2], other=1)
    again = make(id=[1, 2], when=x["when"], note=["a", "b"])
    assert list(again["when"]) == when


def test_the_file_of_a_table(tmp_path: Path, messages: list[str]) -> None:
    file, x = tmp_path / "visits.r8d", visits()
    r8.write(x, file)
    assert messages[0].startswith(f"Wrote 3 rows × 4 columns to {file} (r8d, ")
    y = r8.read(file)
    assert messages[1:] == [
        f"Read {file} as tables_test::Visits: 3 rows × 4 columns. [file_read]"
    ]
    assert type(y) is Visits and y == x
    assert _core.content_hash(y) == _core.content_hash(x)
    raised(FileExistsError, "file_exists", r8.write, x, file)


def test_some_columns_of_a_file(tmp_path: Path, messages: list[str]) -> None:
    file, x = tmp_path / "visits.r8d", visits()
    r8.write(x, file)
    # A table with every column that its type requires is of its class.
    y = r8.read(file, columns=("end", "start", "patient"))
    assert type(y) is Visits and y == visits(mean_sbp=None)
    messages.clear()
    # Another is a raven, and the rule that reads a column left out goes.
    for columns, names in [("end", ["end"]), (["end", "patient"], ["end", "patient"])]:
        y = r8.read(file, columns=columns)
        assert not isinstance(y, Visits) and isinstance(y, r8.Table)
        assert y.names == names and y["end"] == x["end"]
        text = "\n".join(messages)
        assert "[rules_dropped]" in text and "`tables_test::Visits` requires" in text
        messages.clear()
    e = raised(r8.ColumnNotFoundError, "unknown_column", r8.read, file, columns="ends")
    assert "`patient`" in e
    raised(ValueError, "not_unique", r8.read, file, columns=["end"] * 2)
    raised(TypeError, "type_mismatch", r8.read, file, columns=1)

    class One(r8.Struct, namespace="tables_test"):
        n: int = r8.type_integer()

    one = tmp_path / "one.r8d"
    r8.write(One(n=1), one)
    e = raised(r8.DocumentError, "r8d_not_table", r8.read, one, columns="n")
    assert "must hold a table" in e


def test_a_table_of_a_file_alone(tmp_path: Path, messages: list[str]) -> None:
    code = 'class T(r8.Table, namespace="file_alone", open=True):\n'
    code += "    lambda_: r8.Vec[int] = r8.column(r8.type_integer(max={}))"
    held: dict[str, Any] = {"r8": r8, "__name__": "script"}
    exec(code.format(5), held)  # noqa: S102
    first, file = held["T"], tmp_path / "t.r8d"
    r8.write(first(lambda_=[1, 2], other=["a", "b"]), file)
    # Another process declares the type otherwise.
    exec(code.format(9), held)  # noqa: S102
    x = r8.read(file)
    assert type(x) is first and not isinstance(x, held["T"])
    assert "was made with another declaration of `file_alone::T`" in messages[-1]
    assert x.names == ["lambda", "other"]


def test_the_class_of_a_declaration() -> None:
    from rtemis.r8 import _table

    x = _table.class_of(Visits.__r8_declaration__)
    try:
        assert x.__module__ == "tables_test" and x.__name__ == "Visits"
        assert isinstance(visits(), x)
        made: Any = x
        assert made(patient=["a"], start=[0.0], end=[1.0]).rows == 1
    finally:
        _core.hold_class(Visits)


def test_the_signature_shows_the_columns() -> None:
    shown = inspect.signature(Visits).parameters
    assert list(shown) == ["patient", "start", "end", "mean_sbp"]
    assert shown["start"].default is inspect.Parameter.empty
    assert shown["mean_sbp"].default is ...
    assert shown["start"].annotation == r8.Vec[float]


@pytest.fixture
def script() -> dict[str, Any]:
    return {"r8": r8, "__name__": "script"}


STATEMENTS = [
    (
        "a: int = r8.column(r8.type_integer())",
        "field_annotation",
        "The annotation of `A.a` must be `r8.Vec[int]`, not `int`.",
    ),
    (
        "a = r8.column(r8.type_integer())",
        "field_annotation_missing",
        "write `a: r8.Vec[int] = r8.column(r8.type_integer(), ...)`",
    ),
    (
        "a = r8.type_integer()",
        "field_annotation_missing",
        "write `a: r8.Vec[int] = r8.column(r8.type_integer())`",
    ),
    (
        "a: r8.Vec[float]",
        "field_type_missing",
        "write `a: r8.Vec[float] = r8.column(r8.type_double())`",
    ),
    ("a: r8.Vec[int] = [1]", "field_type_missing", "The column `A.a` must state"),
    ("a: r8.Vec[int] = r8.column(int)", "not_field_type", "the class `int`"),
    (
        "a: r8.Vec[int] = r8.column(r8.type_integer(), name='$a')",
        "declaration_failed",
        "$a",
    ),
    (
        "a: r8.Vec[int] = r8.column(r8.type_integer(), unique=1)",
        "type_mismatch",
        "`unique`",
    ),
    (
        "a: r8.Vec[r8.Vec[int]] = r8.column(r8.type_vec(r8.type_integer()))",
        "declaration_failed",
        "`a`",
    ),
]


@pytest.mark.parametrize(("column", "code", "text"), STATEMENTS)
def test_a_refused_column(
    script: dict[str, Any], column: str, code: str, text: str
) -> None:
    with pytest.raises(r8.DeclarationError) as e:
        exec(f'class A(r8.Table, namespace="demo"):\n    {column}', script)  # noqa: S102
    assert e.value.code == code and text in str(e.value), str(e.value)


def test_the_bare_type_declares_a_column(script: dict[str, Any]) -> None:
    code = 'class A(r8.Table, namespace="tables_test"):\n    a: r8.Vec[int] = '
    exec(code + "r8.type_integer()", script)  # noqa: S102
    first = script["A"]
    exec(code + "r8.column(r8.type_integer())", script)  # noqa: S102
    assert first.__r8_declaration__ == script["A"].__r8_declaration__
    assert isinstance(first(a=[1]), script["A"])
    assert _core.declaration_hash(first) == _core.declaration_hash(script["A"])


def test_what_is_not_built_says_so(script: dict[str, Any]) -> None:
    with pytest.raises(NotImplementedError) as e:
        exec("class B(Visits): ...", script | {"Visits": Visits})  # noqa: S102
    assert "write `class B(r8.Table)`" in str(e.value)
    # A type that no column holds is refused in every host.
    code = """class A(r8.Table, namespace="demo"):
    a: dict = r8.column(r8.type_btree_map(r8.type_double()))"""
    with pytest.raises(r8.DeclarationError) as e:
        exec(code, script)  # noqa: S102
    assert "in R" not in str(e.value) and "`a`" in str(e.value)
    with pytest.raises(r8.DeclarationError, match=r"class A\(r8.Table, namespace="):
        exec("class A(r8.Table):\n    a: r8.Vec[int] = r8.type_integer()", script)  # noqa: S102


@pytest.mark.parametrize(
    "field",
    [
        "a: Visits",
        "a: Visits | None",
        "a: Visits = r8.field()",
        "a: Visits = r8.field(Visits)",
        "a: Visits = Visits",
        "a: r8.Vec[Visits] = r8.type_vec(Visits)",
    ],
)
def test_a_field_takes_a_class_of_a_table(script: dict[str, Any], field: str) -> None:
    code = f'class A(r8.Struct, namespace="demo"):\n    {field}'
    held: dict[str, Any] = script | {"Visits": Visits}
    exec(code, held)  # noqa: S102
    given = [visits()] if "Vec" in field else visits()
    a = held["A"](a=given).a
    assert (a[0] if "Vec" in field else a) == visits()


def test_a_range_is_a_sequence_of_integers() -> None:
    class Rows(r8.Table, namespace="tables_test"):
        n: r8.Vec[int] = r8.column(r8.type_integer())

    assert Rows(n=range(3, 0, -1)) == Rows(n=[3, 2, 1])
    assert Rows(n=range(0)) == Rows(n=[])
    for n in (2**31, 10**30):
        with pytest.raises(r8.ValidationError, match="Received: a `range`"):
            Rows(n=range(n))


def test_a_sensitive_column_is_withheld() -> None:
    held = types.SimpleNamespace(r8=r8)
    code = 'class Secret(r8.Table, namespace="tables_test"):\n'
    code += "    token: r8.Vec[str] = r8.column(r8.type_character(), sensitive=True)"
    scope: dict[str, Any] = {"r8": held.r8, "__name__": "script"}
    exec(code, scope)  # noqa: S102
    x = scope["Secret"](token=["hunter2"])
    assert "hunter2" not in repr(x)
    with pytest.raises(TypeError, match="column_sensitive") as e:
        x["token"]
    assert "hunter2" not in str(e.value) and "`token`" in str(e.value)
    with pytest.raises(TypeError, match="column_sensitive"):
        r8.expose(x, "token")
    with pytest.raises(TypeError, match="not_struct_value"):
        visits: Any = Visits(patient=[], start=[], end=[], mean_sbp=[])
        r8.expose(visits, "patient")


def built_for_the_type_checker() -> None:
    x = Visits(patient=["a"], start=[0.0], end=np.zeros(1), mean_sbp=[1])
    first: str = x["patient"][0]
    del first
    Visits(patient=[1], start=[0.0], end=[1.0], mean_sbp=[1])  # ty: ignore[invalid-argument-type]  # pyright: ignore[reportArgumentType]


def opened(**columns: Any) -> Any:
    """A table of the open class `Open`, whose call takes other columns too."""
    make: Any = Open
    return make(**columns)


@pytest.mark.parametrize(
    ("dtype", "kind"),
    [("f8", "double"), ("f4", "double"), ("i4", "integer"), ("u1", "integer")]
    + [("bool", "logical")],
)
def test_an_array_without_cells_gives_its_column_the_type_of_its_dtype(
    dtype: str, kind: str
) -> None:
    empty = np.array([], dtype=dtype)
    for x in (opened(id=[], extra=empty), Open(id=[]).set({"extra": empty})):
        assert f"│ {kind} │" in repr(x)


def test_a_column_of_an_empty_list_states_its_type() -> None:
    text = (
        "`extra` must be a column that states the type of its values, not an empty "
        "list. [column_type]\n  Suggestion: declare `extra` in the class, or give an "
        "array with a dtype, such as `np.array([], dtype=float)`"
    )
    for make in (
        lambda: opened(id=[], extra=[]),
        lambda: Open(id=[]).set({"extra": []}),
    ):
        with pytest.raises(r8.ValidationError) as e:
            make()
        assert e.value.code == "column_type"
        assert str(e.value) == text
        assert [p["code"] for p in e.value.problems] == ["column_type"]
    typed = Open(id=[]).set({"extra": []}, types={"extra": r8.type_double()})
    assert "│ double │" in repr(typed)


@pytest.mark.parametrize(
    ("values", "kind", "suggested"),
    [
        ([22.5, 1.0], "double", "r8.type_double()"),
        ([22.5, None], "double", "r8.type_double(allow_missing=True)"),
        (np.array([22.5, 1.0]), "double", "r8.type_double()"),
        (np.array([22.5, np.nan]), "double", "r8.type_double(allow_missing=True)"),
        ([1, 2], "integer", "r8.type_integer()"),
        (["a", None], "character", "r8.type_character(allow_missing=True)"),
    ],
)
def test_a_column_of_none_takes_the_type_that_the_refusal_suggests(
    values: Any, kind: str, suggested: str
) -> None:
    x = opened(id=[1, 2], extra=[None, None])
    with pytest.raises(r8.ValidationError) as e:
        x.set({"extra": values})
    assert e.value.code == "column_type_changed"
    types = f'types={{"extra": {suggested}}}'
    assert str(e.value) == (
        f"`extra` must be logical, the type of its column, not {kind}. "
        "[column_type_changed]\n  Suggestion: to change the column's type, "
        f"add `{types}`"
    )
    done = eval(f'x.set({{"extra": values}}, {types})', {"x": x, "r8": r8} | locals())
    assert f"│ {kind}" in repr(done) or f"{kind} │" in repr(done)


def test_a_column_of_none_is_converted_by_types_alone() -> None:
    x = opened(id=[1, 2], extra=[None, None])
    done = x.set(types={"extra": r8.type_double(allow_missing=True)})
    assert list(done["extra"]) == [r8.missing, r8.missing]


def test_an_array_of_another_type_names_the_types_of_a_column() -> None:
    x = opened(id=[1, 2], extra=["a", "b"])
    with pytest.raises(r8.ValidationError) as e:
        x.set({"extra": np.array([1.5, 2.5])})
    assert "must be character, the type of its column, not double." in str(e.value)
    with pytest.raises(r8.ValidationError) as e:
        x.set({"extra": [1.5, 2.5]})
    assert "`extra[0]`" in str(e.value)
