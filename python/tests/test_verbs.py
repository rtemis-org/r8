"""The methods of a table that make a table of another."""

import datetime
import logging
from collections.abc import Iterator
from typing import Any, assert_type

import numpy as np
import pytest

from rtemis import r8


class Labs(
    r8.Table, namespace="verbs_test", open=True, rules=r8.rule("age > 0", id="AGE")
):
    id: r8.Vec[str] = r8.column(r8.type_character())
    age: r8.Vec[float] = r8.column(r8.type_double(), unit="years")
    crp: r8.Vec[float] = r8.column(r8.type_double(), sensitive=True)


def labs() -> Labs:
    make: Any = Labs
    return make(
        id=["a", "b", "c"],
        age=[40.0, 71.5, 66.0],
        crp=[1.0, 8.5, 3.0],
        bmi=[22.5, None, 31.0],
    )


@pytest.fixture
def messages() -> Iterator[list[str]]:
    """The messages that the logger of r8 receives."""
    out: list[str] = []

    class Handler(logging.Handler):
        def emit(self, record: logging.LogRecord) -> None:
            assert record.levelno == logging.INFO
            out.append(record.getMessage())

    logger, handler = logging.getLogger("rtemis.r8"), Handler()
    logger.addHandler(handler)
    logger.setLevel(logging.INFO)
    yield out
    logger.removeHandler(handler)
    logger.setLevel(logging.NOTSET)


def raised(kind: type[BaseException], call: Any, *args: Any, **named: Any) -> str:
    with pytest.raises(kind) as e:
        call(*args, **named)
    assert type(e.value) is kind
    assert getattr(e.value, "code", None)
    return str(e.value)


def test_filter_keeps_the_rows_where_the_condition_is_true() -> None:
    x = labs()
    kept = x.filter("age > 65")
    assert_type(kept, Labs)
    assert type(kept) is Labs
    assert list(kept["id"]) == ["b", "c"]
    assert x.rows == 3
    assert list(x.filter("crp > 2", n_threads=1)["id"]) == ["b", "c"]


def test_the_missing_rows_of_a_filter_are_a_message(messages: list[str]) -> None:
    x = labs()
    assert list(x.filter("bmi > 0")["id"]) == ["a", "c"]
    (message,) = messages
    assert message.startswith("1 of 3 rows was left out because `bmi` is missing")
    assert "`bmi > 0 || is_missing(bmi)`" in message
    x.filter("bmi > 0", verbosity=0)
    assert len(messages) == 1


def test_a_message_prints_once_in_a_run(capfd: pytest.CaptureFixture[str]) -> None:
    logger = logging.getLogger("rtemis.r8")
    propagates, logger.propagate = logger.propagate, False
    try:
        for _ in range(2):
            labs().filter("bmi > 1000")
    finally:
        logger.propagate = propagates
    out, err = capfd.readouterr()
    assert out == "" and err.count("left out because") == 1


def test_select_and_drop_name_columns(messages: list[str]) -> None:
    x = labs()
    two = x.select(["age", "id"])
    assert_type(two, r8.Table)
    assert isinstance(two, r8.Table) and not isinstance(two, Labs)
    assert two.names == ["age", "id"]
    assert "crp" in messages[0]
    assert x.select("age").names == ["age"]
    messages.clear()
    fewer = x.drop("bmi")
    assert_type(fewer, r8.Table)
    assert isinstance(fewer, Labs) and fewer.names == ["id", "age", "crp"]
    assert messages == []


def test_sort_orders_the_rows() -> None:
    x = labs()
    assert_type(x.sort("age"), Labs)
    assert list(x.sort("age")["id"]) == ["a", "c", "b"]
    assert list(x.sort("age", descending="age")["id"]) == ["b", "c", "a"]
    assert list(x.sort(["bmi", "id"], n_threads=2)["id"]) == ["a", "c", "b"]


def test_rename_takes_one_name_or_lists() -> None:
    x = labs()
    assert_type(x.rename("bmi", "body mass"), Labs)
    assert x.rename("bmi", "body mass").names[-1] == "body mass"
    assert x.rename(["bmi"], ["b"]).names[-1] == "b"
    pairs: Any = {"bmi": "b"}
    assert 'x.rename("bmi", "b")' in raised(TypeError, x.rename, pairs)
    raised(r8.ValidationError, x.rename, "age", "years")
    raised(r8.ValidationError, x.rename, "bmi")


def test_a_result_keeps_the_marks_of_sensitive_columns() -> None:
    x = labs()
    for made in (x.filter("age > 0"), x.sort("age"), x.select(["id", "crp"])):
        assert "8.5" not in repr(made)
        with pytest.raises(TypeError):
            made["crp"]


def test_a_name_of_no_column_is_not_found() -> None:
    x = labs()
    for call in (
        lambda: x.filter("agee > 1"),
        lambda: x.select(["id", "agee"]),
        lambda: x.drop("agee"),
        lambda: x.sort("agee"),
        lambda: x.rename("agee", "b"),
    ):
        text = raised(r8.ColumnNotFoundError, call)
        assert "agee" in text and "@" not in text


def test_an_expression_is_refused_by_its_fault() -> None:
    x = labs()
    text = raised(r8.ValidationError, x.filter, "age >")
    assert text.startswith("`rule` must be an expression of r8;")
    raised(r8.ValidationError, x.filter, "age + 1")
    text = raised(NotImplementedError, x.filter, "age > @limit")
    assert "`@limit`" in text and "write the value itself" in text


def test_an_argument_is_refused_by_its_kind_and_its_value() -> None:
    x = labs()
    for given in (None, 3, r8.rule("age > 1")):
        raised(TypeError, x.filter, given)
    raised(TypeError, x.filter, "age > 1", verbosity=True)
    raised(TypeError, x.select, {"id"})
    raised(ValueError, x.filter, "age > 1", n_threads=0)
    raised(ValueError, x.filter, "age > 1", verbosity=-1)
    raised(ValueError, x.select, [1])


def test_a_table_of_an_earlier_declaration_is_refused() -> None:
    def declare(least: float) -> Any:
        class Doses(r8.Table, namespace="verbs_test"):
            dose: r8.Vec[float] = r8.column(r8.type_double(min=least))

        return Doses

    x = declare(0)(dose=[1.0])
    assert x.sort("dose").rows == 1
    declare(1)
    text = raised(r8.ValidationError, x.sort, "dose")
    assert "another declaration" in text


def test_set_takes_calculations_and_cells() -> None:
    x = labs()
    made = x.set({"months": "age * 12", "site": ["n", "s", "n"], "bmi": [1, 2, 3]})
    assert_type(made, r8.Table)
    assert isinstance(made, Labs)
    assert made.names == ["id", "age", "crp", "bmi", "months", "site"]
    assert list(made["months"]) == [480.0, 858.0, 792.0]
    assert list(made["site"]) == ["n", "s", "n"]
    assert x.names == ["id", "age", "crp", "bmi"]
    assert list(x.set({"n": "n()", "old": x["age"]})["n"]) == [3, 3, 3]


def test_set_computes_over_groups() -> None:
    x = labs().set({"site": ["n", "s", "n"]})
    made = x.set({"mean": "mean(age)"}, by="site", memory_limit=1e9)
    assert list(made["mean"]) == [53.0, 71.5, 53.0]


def test_a_declared_column_keeps_its_type(messages: list[str]) -> None:
    x = labs()
    ages = np.array([1, 2, 3])
    assert list(x.set({"age": ages})["age"]) == [1.0, 2.0, 3.0]
    assert len(messages) == 1 and "3 integers" in messages[0]
    assert "AGE" in raised(r8.ValidationError, x.set, {"age": [1.0, -1.0, 2.0]})
    text = raised(r8.ValidationError, x.set, {"age": ["a", "b", "c"]})
    assert "a number" in text or "double" in text


def test_set_refuses_what_is_no_column() -> None:
    x = labs()
    assert '`x.set({"ratio"' in raised(TypeError, x.set, ["age"])
    raised(TypeError, x.set, {1: "age"})
    raised(r8.ValidationError, x.set, {"a": 3.5})
    raised(r8.ValidationError, x.set, {"a": [1.0]})
    raised(r8.ColumnNotFoundError, x.set, {"site": "north"})
    assert list(x.set({"site": '"north"'})["site"]) == ["north"] * 3
    raised(r8.ValidationError, x.set, {"a": "age +"})
    text = raised(r8.ValidationError, x.set, {"bmi": ["a", "b", "c"]})
    assert "Expected: a number" in text


def test_summarize_gives_a_row_for_each_group() -> None:
    x = labs().set({"site": ["n", "s", "n"]})
    made = x.summarize({"n": "n()", "oldest": "max(age)"}, by="site")
    assert_type(made, r8.Table)
    assert made.names == ["site", "n", "oldest"]
    assert list(made["site"]) == ["n", "s"] and list(made["n"]) == [2, 1]
    assert list(made["oldest"]) == [66.0, 71.5]
    assert x.summarize({"n": "n()"}).rows == 1
    raised(TypeError, x.summarize, "n()")
    raised(TypeError, x.summarize, {"n": 3})
    raised(r8.ValidationError, x.summarize, {"a": "age"})
    raised(r8.ColumnNotFoundError, x.summarize, {"n": "n()"}, by="sites")


def test_a_column_of_a_sensitive_one_is_sensitive() -> None:
    x = labs()
    for made in (
        x.set({"twice": "crp * 2"}).select(["id", "twice"]),
        x.summarize({"twice": "mean(crp)"}),
    ):
        with pytest.raises(TypeError) as e:
            made["twice"]
        assert getattr(e.value, "code", None) == "column_sensitive"


class Results(r8.Table, namespace="verbs_test"):
    patient: r8.Vec[str] = r8.column(r8.type_character())
    test: r8.Vec[str] = r8.column(r8.type_character())
    value: r8.Vec[float] = r8.column(r8.type_double(), sensitive=True)
    n: r8.Vec[int] = r8.column(r8.type_integer())


def results() -> Results:
    make: Any = Results
    return make(
        patient=["a", "a", "b"],
        test=["crp", "ldl", "crp"],
        value=[1.5, 2.5, 8.5],
        n=[1, 2, 3],
    )


def test_pivot_gives_a_column_for_each_name(messages: list[str]) -> None:
    x = results()
    wide = x.pivot("test", values_from="n", by="patient")
    assert_type(wide, r8.Table)
    assert wide.names == ["patient", "crp", "ldl"]
    assert list(wide["crp"]) == [1, 3] and "missing" in repr(wide)
    filled = x.pivot("test", values_from="n", by="patient", fill=0)
    assert list(filled["ldl"]) == [2, 0]
    messages.clear()
    counts = x.pivot("test", aggregates={"rows": "n()"}, by="patient", verbosity=0)
    assert list(counts["ldl"]) == [1, 0] and messages == []
    sums = {"a": "n()", "b": "sum(n)"}
    both = x.pivot("test", aggregates=sums, by="patient", separator=".")
    assert both.names == ["patient", "a.crp", "a.ldl", "b.crp", "b.ldl"]


def test_pivot_refuses() -> None:
    x = results()
    text = raised(
        r8.ValidationError, x.pivot, "patient", values_from="n", max_columns=1
    )
    assert "max_columns" in text
    raised(r8.ColumnNotFoundError, x.pivot, "tests", values_from="n", by="patient")
    raised(TypeError, x.pivot, "test", values_from="n", by="patient", fill={"a": 1})
    raised(TypeError, x.pivot, ["test"], values_from="n")
    raised(TypeError, x.pivot, "test", aggregates="n()")


def test_unpivot_stacks_columns() -> None:
    x = results().select(["patient", "n"]).set({"m": "n * 2"})
    long = x.unpivot(["n", "m"], names_to="what", values_to="number")
    assert_type(long, r8.Table)
    assert long.names == ["patient", "what", "number"]
    assert list(long["number"]) == [1, 2, 2, 4, 3, 6]
    by_column = x.unpivot(["n", "m"], row_order="column_major")
    assert list(by_column["value"]) == [1, 2, 3, 2, 4, 6]
    two = x.set({"o": "n", "p": "m"}).unpivot(
        {"first": ["n", "m"], "second": ["o", "p"]}, labels=["one", "two"]
    )
    assert two.names == ["patient", "name", "first", "second"] and two.rows == 6


def test_unpivot_refuses() -> None:
    x = results()
    raised(r8.ColumnNotFoundError, x.unpivot, ["n", "zz"])
    raised(r8.ValidationError, x.unpivot, ["n", "patient"])
    raised(ValueError, x.unpivot, "n", row_order="rows")
    raised(TypeError, x.unpivot, "n", drop_missing="yes")
    raised(TypeError, x.unpivot, 3)


def test_a_reshape_keeps_the_marks_of_sensitive_columns() -> None:
    x = results()
    wide = x.pivot("test", values_from="value", by="patient")
    long = x.select(["patient", "value"]).unpivot("value")
    for made, name in ((wide, "crp"), (long, "value")):
        assert "8.5" not in repr(made)
        with pytest.raises(TypeError) as e:
            made[name]
        assert getattr(e.value, "code", None) == "column_sensitive"


class Visits(r8.Table, namespace="verbs_test", open=True):
    patient: r8.Vec[str] = r8.column(r8.type_character())
    day: r8.Vec[datetime.date] = r8.column(r8.type_date())


def visits() -> Visits:
    make: Any = Visits
    days = [datetime.date(2026, 1, 10), datetime.date(2026, 3, 2)]
    return make(patient=["a", "b"], day=days, sbp=[120, 131])


def test_join_pairs_the_rows_of_equal_keys(messages: list[str]) -> None:
    x, y = results(), visits()
    made = x.join(y)
    assert_type(made, r8.Table)
    assert made.names == ["patient", "test", "value", "n", "day", "sbp"]
    assert list(made["sbp"]) == [120, 120, 131]
    assert "`patient`" in messages[0]
    messages.clear()
    renamed = y.rename("sbp", "n")
    made = x.join(renamed, by="patient", suffix_y="_visit", verbosity=0)
    assert list(made["n_visit"]) == [120, 120, 131] and messages == []
    only_a = y.filter('patient == "a"')
    assert x.join(only_a, by=["patient"], how="anti").rows == 1
    assert isinstance(x.join(only_a, by="patient", how="semi"), Results)


def test_join_refuses() -> None:
    x, y = results(), visits()
    raised(r8.ColumnNotFoundError, x.join, y, by="zz")
    raised(r8.ValidationError, y.join, x, by="patient")
    few = y.filter('patient == "a"')
    raised(r8.ValidationError, x.join, few, by="patient", must_match="x")
    raised(ValueError, x.join, y, by="patient", how="outer")
    raised(TypeError, x.join, {"patient": ["a"]})
    raised(MemoryError, x.join, y, by="patient", memory_limit=1)


def test_join_asof_takes_the_nearest_row(caplog: pytest.LogCaptureFixture) -> None:
    make: Any = Visits
    first, last = datetime.date(2026, 1, 20), datetime.date(2026, 6, 1)
    x, y = make(patient=["a", "b"], day=[first, last]), visits()
    made = x.join_asof(y, "day", by="patient", suffix_y="_y")
    assert list(made["sbp"]) == [120, 131]
    near = datetime.timedelta(days=30)
    made = x.join_asof(
        y, "day", by="patient", suffix_y="_y", max_distance=near, how="inner"
    )
    assert list(made["patient"]) == ["a"]
    with caplog.at_level("INFO", logger="rtemis.r8"):
        x.join_asof(y, "day", by="patient", suffix_y="_y", max_distance=near)
    assert "max_distance=timedelta(days=30)" in caplog.text
    for near, text in (
        (datetime.timedelta(days=1, hours=12), "36 hours"),
        (datetime.timedelta(seconds=1, microseconds=5), "1000005 microseconds"),
    ):
        e = raised(
            r8.ValidationError,
            x.join_asof,
            y,
            "day",
            by="patient",
            suffix_y="_y",
            max_distance=near,
        )
        assert text in e
    y = y.rename("sbp", "age")
    for wrong in ("30 days", True, 30):
        raised(
            r8.ValidationError,
            x.join_asof,
            y,
            "day",
            by="patient",
            suffix_y="_y",
            max_distance=wrong,
        )


def test_join_overlap_takes_the_interval_of_a_point() -> None:
    class Stays(r8.Table, namespace="verbs_test"):
        patient: r8.Vec[str] = r8.column(r8.type_character())
        start: r8.Vec[int] = r8.column(r8.type_integer())
        end: r8.Vec[int] = r8.column(r8.type_integer())

    make: Any = Stays
    stays = make(patient=["a", "b"], start=[1, 1], end=[2, 3])
    made = results().join_overlap(
        stays,
        "[)",
        point="n",
        endpoints_y=["start", "end"],
        by="patient",
        how="inner",
    )
    assert list(made["n"]) == [1]
    closed = results().join_overlap(
        stays, "[]", point="n", endpoints_y=["start", "end"], how="inner", verbosity=0
    )
    assert list(closed["n"]) == [1, 2, 3]
    raised(ValueError, results().join_overlap, stays, "[", point="n")
    raised(r8.ValidationError, results().join_overlap, stays, "[)", by="patient")


def test_a_join_keeps_the_marks_of_sensitive_columns() -> None:
    made = visits().join(results(), by="patient", relationship="one_to_many")
    assert "8.5" not in repr(made)
    with pytest.raises(TypeError) as e:
        made["value"]
    assert getattr(e.value, "code", None) == "column_sensitive"


def test_bind_puts_the_rows_one_after_another() -> None:
    x = labs()
    made = r8.bind([x, x.filter("age > 65")])
    assert_type(made, Labs)
    assert type(made) is Labs and list(made["id"]) == ["a", "b", "c", "b", "c"]
    assert "8.5" not in repr(made)
    assert r8.bind((x,)) == x
    assert "`r8.bind([x, y])`" in raised(TypeError, r8.bind, x)
    raised(TypeError, r8.bind, [x, 3])
    raised(r8.ValidationError, r8.bind, [x, results()])
    raised(r8.ValidationError, r8.bind, [])


def test_convert_gives_a_table_of_the_class(messages: list[str]) -> None:
    class Ages(r8.Table, namespace="verbs_test"):
        id: r8.Vec[str] = r8.column(r8.type_character())
        age: r8.Vec[float] = r8.column(r8.type_double(min=0))

    x = labs().select(["id", "age"]).rename("age", "years")
    make: Any = r8.convert
    text = raised(r8.ValidationError, make, x, Ages)
    assert "age" in text
    made = r8.convert(x.rename("years", "age"), Ages)
    assert_type(made, Ages)
    assert type(made) is Ages and list(made["age"]) == [40.0, 71.5, 66.0]
    raised(TypeError, make, x, "Ages")
    raised(TypeError, make, {"id": ["a"]}, Ages)
    raised(TypeError, make, x, r8.type_double())


def test_convert_shows_no_sensitive_column() -> None:
    class Plain(r8.Table, namespace="verbs_test"):
        id: r8.Vec[str] = r8.column(r8.type_character())
        crp: r8.Vec[float] = r8.column(r8.type_double())

    raised(r8.ValidationError, r8.convert, labs().select(["id", "crp"]), Plain)


def test_the_key_of_a_column_reads_it() -> None:
    x = labs()
    assert_type(x[Labs.age], r8.Vec[float])
    assert x[Labs.age] == x["age"]
    assert repr(Labs.age) == "Labs.age"
    assert list(x.filter("age > 65")[Labs.id]) == ["b", "c"]
    with pytest.raises(TypeError):
        x[Labs.crp]
    raised(r8.ColumnNotFoundError, lambda: x.select("id")[Labs.age])
    raised(AttributeError, getattr, x, "age")


def test_a_column_can_have_the_name_of_a_method() -> None:
    class Counts(r8.Table, namespace="verbs_test"):
        n_rows: r8.Vec[int] = r8.column(r8.type_integer(), name="rows")
        filter: r8.Vec[str] = r8.column(r8.type_character())  # ty: ignore[incompatible-attribute-override]

    make: Any = Counts
    x: Any = make(n_rows=[4, 5], filter=["a", "b"])
    assert x.rows == 2 and list(x["rows"]) == [4, 5]
    assert list(x[Counts.n_rows]) == [4, 5]
    assert list(x.filter("rows > 4")["filter"]) == ["b"]
