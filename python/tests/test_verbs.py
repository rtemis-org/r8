"""The methods of a table that make a table of another."""

import datetime
import decimal
import inspect
import logging
import zoneinfo
from collections.abc import Iterator
from string.templatelib import Template
from typing import Any, assert_type

import numpy as np
import pytest

from rtemis import r8


class Labs(
    r8.Table, namespace="verbs_test", open=True, rules=r8.rule(t"age > 0", id="AGE")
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
    kept = x.filter(t"age > 65")
    assert_type(kept, Labs)
    assert type(kept) is Labs
    assert list(kept["id"]) == ["b", "c"]
    assert x.rows == 3
    assert list(x.filter(t"crp > 2", n_threads=1)["id"]) == ["b", "c"]


def test_a_filter_refuses_a_condition_that_is_missing_in_a_row() -> None:
    x = labs()
    message = raised(r8.ValidationError, x.filter, t"bmi > 0")
    headline = (
        "The condition `bmi > 0` is missing in 1 of 3 rows, row 2, because `bmi` is"
    )
    assert headline in message and '`t"bmi > 0 ?? false"`' in message
    assert list(x.filter(t"bmi > 0 ?? false")["id"]) == ["a", "c"]
    assert list(x.filter(t"bmi > 0 ?? true")["id"]) == ["a", "b", "c"]


def test_a_message_prints_once_in_a_run(capfd: pytest.CaptureFixture[str]) -> None:
    logger = logging.getLogger("rtemis.r8")
    propagates, logger.propagate = logger.propagate, False
    try:
        for _ in range(2):
            labs().filter(t"true")
    finally:
        logger.propagate = propagates
    out, err = capfd.readouterr()
    assert out == "" and err.count("The condition reads no column, so") == 1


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


def test_deduplicate_keeps_the_first_row_of_each_combination() -> None:
    x = r8.bind([labs(), labs().set({"age": t"age + 1"})])
    first = x.deduplicate(by="id")
    assert_type(labs().deduplicate(by="id"), Labs)
    assert type(first) is Labs and list(first["age"]) == [40.0, 71.5, 66.0]
    last = x.sort("age", descending="age").deduplicate(by=["id"])
    assert list(last["age"]) == [72.5, 67.0, 41.0]
    assert x.deduplicate().rows == 6 and r8.bind([x, x]).deduplicate().rows == 6
    # A missing value equals a missing value.
    assert x.deduplicate(by="bmi", memory_limit=1e6).rows == 3


def test_deduplicate_refuses_columns_that_it_cannot_compare() -> None:
    x = labs()
    text = raised(r8.ColumnNotFoundError, x.deduplicate, by="idd")
    assert "`idd` is not a column" in text
    text = raised(r8.ValidationError, x.deduplicate, by=[])
    assert text.startswith("`by` must name at least one column")
    raised(r8.ValidationError, x.deduplicate, by=["id", "id"])
    raised(TypeError, x.deduplicate, by=3)
    raised(MemoryError, x.deduplicate, memory_limit=1)


def test_pairwise_cor_gives_a_row_for_each_pair(messages: list[str]) -> None:
    x = labs().set({"twice": t"age * 2", "rank": [1, 3, 2]})
    messages.clear()
    made = x.pairwise_cor(["age", "twice", "rank"])
    assert_type(made, r8.Table)
    assert made.names == ["column_x", "column_y", "correlation", "n_used"]
    assert list(made["column_x"]) == ["age", "age", "twice"]
    assert list(made["column_y"]) == ["twice", "rank", "rank"]
    assert made["correlation"][0] == 1.0 and 0.9 < made["correlation"][1] < 1.0
    ranks = x.pairwise_cor(["age", "rank"], coefficient="spearman", n_threads=2)
    assert list(ranks["correlation"]) == [1.0]
    left = x.pairwise_cor(["age", "bmi"], skip_missing=True)
    assert list(left["n_used"]) == [2] and messages == []


def test_the_correlation_of_a_sensitive_column_is_sensitive() -> None:
    made = labs().pairwise_cor(["age", "crp"])
    assert repr(made).count("<sensitive>") == 2


def test_pairwise_cor_refuses_other_columns_and_other_words() -> None:
    x = labs()
    text = raised(r8.ValidationError, x.pairwise_cor, ["age", "id"])
    assert text.startswith("`columns` must name columns of numbers, not `id`")
    assert "at least two columns" in raised(r8.ValidationError, x.pairwise_cor, [])
    raised(r8.ColumnNotFoundError, x.pairwise_cor, ["age", "bim"])
    text = raised(ValueError, x.pairwise_cor, ["age", "bmi"], coefficient="kendall")
    assert "pearson" in text and "spearman" in text and "kendall" in text
    raised(TypeError, x.pairwise_cor, ["age", "bmi"], skip_missing="yes")
    # The arguments of `pandas.DataFrame.corr()`.
    text = raised(TypeError, x.pairwise_cor, ["age", "bmi"], method="spearman")
    assert 'write `coefficient="spearman"`' in text
    text = raised(TypeError, x.pairwise_cor, ["age", "bmi"], use="complete.obs")
    assert "write `skip_missing=True`" in text


def test_rank_gives_each_row_its_place_in_its_group() -> None:
    x = r8.bind([labs(), labs()])
    whole = x.set({"place": t"rank(age)"})
    n = x.rows
    assert sum(whole["place"]) == n * (n + 1) / 2
    grouped = x.set({"place": t"rank(age)"}, by="id")
    assert set(grouped["place"]) == {1.5}
    assert "max(rank(age))" in raised(
        r8.ValidationError, x.summarize, {"r": t"rank(age)"}
    )
    raised(r8.ValidationError, x.set, {"r": t"rank(age, skip_missing = true)"})


def test_row_number_numbers_the_rows_of_each_group() -> None:
    x = r8.bind([labs(), labs()])
    assert list(x.set({"nth": t"row_number()"})["nth"]) == list(range(1, x.rows + 1))
    again = x.set({"nth": t"row_number()"}, by="id")
    n = x.rows // 2
    assert list(again["nth"]) == [1] * n + [2] * n
    assert "rank(age)" in raised(r8.ValidationError, x.set, {"nth": t"row_number(age)"})


def test_cor_gives_one_correlation_for_each_group() -> None:
    x = r8.bind([labs(), labs()])
    made = x.summarize({"r": t"cor(age, bmi, skip_missing = true)"})
    left = x.pairwise_cor(["age", "bmi"], skip_missing=True)
    assert made["r"][0] == left["correlation"][0]
    kept = x.summarize({"r": t"cor(age, bmi)"})
    assert kept.filter(t"is_missing(r)").rows == 1
    ranks = x.summarize({"r": t'cor(age, age, coefficient = "spearman")'})
    assert list(ranks["r"]) == [1.0]
    for text, written in [
        (
            'cor(age, bmi, method = "spearman")',
            'cor(age, bmi, coefficient = "spearman")',
        ),
        ('cor(age, bmi, use = "complete.obs")', "cor(age, bmi, skip_missing = true)"),
        ("corr(age, bmi)", "cor(age, bmi)"),
        ("avg(bmi)", "mean(bmi)"),
        ("std(bmi)", "sd(bmi)"),
        ("var(bmi)", "variance(bmi)"),
    ]:
        assert f"write `{written}`" in raised(
            r8.ValidationError, x.summarize, {"r": Template(text)}
        )
    # The covariance, near `cor` in its letters alone.
    text = raised(r8.ValidationError, x.summarize, {"r": t"cov(age, bmi)"})
    assert "`cov` is not a function of r8." in text


def test_an_unknown_argument_is_refused_with_the_parameter_to_use() -> None:
    x = labs()
    text = raised(TypeError, x.pairwise_cor, ["age", "bmi"], method="spearman")
    assert '`coefficient="spearman"`' in text
    text = raised(TypeError, x.join, x, on=["id", "age"], unmatched="keep")
    assert '`by=["id", "age"]`' in text
    assert '`by="id"`' in raised(TypeError, x.deduplicate, subset="id")
    assert "`skip_missing=True`" in raised(TypeError, x.pairwise_cor, [], skip_mis=True)
    text = raised(TypeError, x.select, "id", verbosty=0)
    assert "use the parameter `verbosity`" in text
    text = raised(TypeError, x.filter, t"age > 1", other=x)
    assert "<Labs>" in text and "40" not in text and "`self`" not in text
    assert "<Vec>" in raised(TypeError, x.sort, "id", other=x["id"])
    for value, shown in {None: "None", 0.5: "0.5", 2: "2", "é": '"é"'}.items():
        assert f"`other={shown}`" in raised(TypeError, x.sort, "id", other=value)
    assert "<list>" in raised(TypeError, x.sort, "id", other=["a"] * 6)
    raised(TypeError, r8.bind, [x], colums="id")
    raised(TypeError, r8.convert, x, Labs, strict=True)


def test_other_errors_of_a_call_pass_as_they_are() -> None:
    x = labs()
    call: Any = x.select
    with pytest.raises(TypeError, match="missing 1 required positional argument"):
        call(verbosity=0)
    with pytest.raises(TypeError, match="positional argument"):
        call("id", "age")
    raised(TypeError, x.deduplicate, by=3)
    assert list(inspect.signature(r8.Table.select).parameters) == [
        "self",
        "columns",
        "verbosity",
    ]
    assert r8.Table.select.__doc__


def test_n_distinct_counts_the_values_of_a_calculation() -> None:
    x = r8.bind([labs(), labs()])
    assert list(x.summarize({"n": t"n_distinct(id)"})["n"]) == [3]
    each = x.set({"ids": t"n_distinct(id)"}, by="age")
    assert list(each["ids"]) == [1] * 6


def test_rename_takes_one_name_or_lists() -> None:
    x = labs()
    assert_type(x.rename("bmi", "body mass"), Labs)
    assert x.rename("bmi", "body mass").names[-1] == "body mass"
    assert x.rename(["bmi"], ["b"]).names[-1] == "b"
    pairs: Any = {"bmi": "b"}
    assert 'x.rename("bmi", "b")' in raised(TypeError, x.rename, pairs)
    raised(r8.ValidationError, x.rename, "age", "years")
    raised(r8.ValidationError, x.rename, "bmi")


def levels(x: Any, column: str) -> tuple[str, ...]:
    """The levels of the column `column`, in order."""
    return x[column].levels


def test_set_levels_states_the_levels_in_order(messages: list[str]) -> None:
    x = labs().set({"site": ["north", None, "south"]})
    y = x.set_levels("site", ["south", "north", "west"])
    assert_type(y, r8.Table)
    assert type(y) is type(x)
    assert levels(y, "site") == ("south", "north", "west")
    assert list(y.sort("site")["id"]) == ["c", "a", "b"]
    assert not messages
    z = y.set_levels("site", ("north", "south"))
    assert levels(z, "site") == ("north", "south")
    assert '"west"' in messages[0]
    y.set_levels(column="site", levels=["north", "south"], verbosity=0)
    assert len(messages) == 1
    text = raised(r8.ValidationError, x.set_levels, "site")
    assert 'x.set_levels("site", levels=["north", "south"])' in text
    assert "(1 cell)" in raised(r8.ValidationError, y.set_levels, "site", "north")
    raised(r8.ColumnNotFoundError, x.set_levels, "sites", ["north"])
    names: Any = ["site", "id"]
    raised(TypeError, x.set_levels, names, ["north"])


def test_nan_to_missing_takes_columns_or_every_column_of_doubles(
    messages: list[str],
) -> None:
    x = labs().set({"bmi": [float("nan"), None, 31.0], "ratio": [0.5, np.nan, np.nan]})
    messages.clear()
    y = x.nan_to_missing("bmi")
    assert list(y["bmi"]) == [r8.missing, r8.missing, 31]
    assert repr(list(y["ratio"])) == "[0.5, nan, nan]"
    assert messages[0].startswith("NaN became missing in 1 of 3 rows of `bmi`.")
    assert list(y.nan_to_missing(["ratio"])["ratio"]) == [0.5, r8.missing, r8.missing]
    messages.clear()
    messages.clear()
    # `age` and `crp` admit no missing value in the type, so the result is a raven.
    y = x.nan_to_missing(verbosity=0)
    assert messages == []
    assert not isinstance(y, Labs)
    assert list(y["ratio"]) == [0.5, r8.missing, r8.missing]
    x.nan_to_missing()
    assert messages[0].startswith("`age` and `crp` can hold missing values after")
    # Distinct numbers stay distinct, so a unique column stays unique, without a message.
    marked = x.set({"score": [1.5, np.nan, 2.5]}).set(unique={"score": True})
    messages.clear()
    y = marked.nan_to_missing("score")
    assert len(messages) == 1 and messages[0].startswith("NaN became missing")
    raised(r8.ValidationError, r8.bind, [y, y])
    assert "`id`" in raised(r8.ValidationError, x.nan_to_missing, "id")
    raised(r8.ColumnNotFoundError, x.nan_to_missing, "bmj")


def test_omit_missing_and_require_nonmissing(messages: list[str]) -> None:
    x = labs().set({"ratio": [0.5, np.nan, np.nan]})
    messages.clear()
    y = x.omit_missing("bmi")
    assert list(y["id"]) == ["a", "c"]
    # `NaN` is a number, and stays.
    assert repr(list(y["ratio"])) == "[0.5, nan]"
    assert messages[0].startswith("`omit_missing()` left out 1 of 3 rows: `bmi` is")
    # The result is of the type of the table, whose declared columns keep their types.
    assert isinstance(y, Labs)
    messages.clear()
    assert x.omit_missing(verbosity=0) == y.omit_missing()
    assert y.require_nonmissing(["bmi", "ratio"]) == y.omit_missing()
    assert messages == []
    assert "in row 2" in raised(r8.ValidationError, x.require_nonmissing, "bmi")
    assert "`bmi`" in raised(r8.ValidationError, x.require_nonmissing)
    raised(r8.ColumnNotFoundError, x.omit_missing, "bmj")
    raised(r8.ColumnNotFoundError, x.require_nonmissing, "bmj")


def test_rename_levels_takes_one_name_or_lists() -> None:
    x = labs().set({"site": ["n", None, "s"]}).set_levels("site", ["n", "s"])
    y = x.rename_levels("site", "n", "north")
    assert_type(y, r8.Table)
    assert type(y) is type(x)
    assert levels(y, "site") == ("north", "s")
    one = x.rename_levels("site", ["n", "s"], ["Oslo", "Oslo"])
    assert levels(one, "site") == ("Oslo",)
    text = raised(r8.ValidationError, x.rename_levels, "site", "n", "s")
    assert 'x.rename_levels("site", ["n", "s"], ["s", "s"])' in text
    raised(r8.ValidationError, x.rename_levels, "site", "north", "n")


def test_a_computed_text_is_stored_as_the_level_that_it_names() -> None:
    x = labs().set({"site": ["n", None, "s"]}).set_levels("site", ["n", "s"])
    y = x.set({"site": t'if age > 50 {{ "n" }} else {{ "s" }}'})
    assert levels(y, "site") == ("n", "s")
    assert list(y["site"]) == ["s", "n", "n"]
    raised(r8.ValidationError, x.set, {"site": t'"west"'})


def test_a_result_keeps_the_marks_of_sensitive_columns() -> None:
    x = labs()
    for made in (x.filter(t"age > 0"), x.sort("age"), x.select(["id", "crp"])):
        assert "8.5" not in repr(made)
        with pytest.raises(TypeError):
            made["crp"]


def test_a_name_of_no_column_is_not_found() -> None:
    x = labs()
    for call in (
        lambda: x.filter(t"agee > 1"),
        lambda: x.select(["id", "agee"]),
        lambda: x.drop("agee"),
        lambda: x.sort("agee"),
        lambda: x.rename("agee", "b"),
    ):
        text = raised(r8.ColumnNotFoundError, call)
        assert "agee" in text and "@" not in text


def test_an_expression_is_refused_by_its_fault() -> None:
    x = labs()
    text = raised(r8.ValidationError, x.filter, t"age >")
    assert text.startswith("`rule` must be an expression of r8;")
    raised(r8.ValidationError, x.filter, t"age + 1")
    text = raised(r8.ValidationError, x.filter, t"age > @limit")
    assert '`t"age > {limit}"`' in text


def test_an_argument_is_refused_by_its_kind_and_its_value() -> None:
    x = labs()
    for given in (None, 3, r8.rule(t"age > 1")):
        raised(TypeError, x.filter, given)
    raised(TypeError, x.filter, t"age > 1", verbosity=True)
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
    made = x.set({"months": t"age * 12", "site": ["n", "s", "n"], "bmi": [1, 2, 3]})
    assert_type(made, r8.Table)
    assert isinstance(made, Labs)
    assert made.names == ["id", "age", "crp", "bmi", "months", "site"]
    assert list(made["months"]) == [480.0, 858.0, 792.0]
    assert list(made["site"]) == ["n", "s", "n"]
    assert x.names == ["id", "age", "crp", "bmi"]
    assert list(x.set({"n": t"n()", "old": x["age"]})["n"]) == [3, 3, 3]


def test_round_gives_what_round_of_python_gives() -> None:
    draw = np.random.default_rng(1)
    # Numbers that end in 5 behind the last digit kept, their neighbors, and others.
    fives = (draw.integers(-(10**6), 10**6, 20_000) * 10 + 5) / 1000
    values = np.concatenate(
        [fives, np.nextafter(fives, np.inf), draw.normal(0, 1e4, 20_000)]
    )
    size = len(values)
    make: Any = Labs
    x = make(id=["a"] * size, age=[1.0] * size, crp=[1.0] * size, v=values)
    for digits in (-2, -1, 0, 1, 2, 6, 25):
        made = x.set({"r": t"round(v, {digits})"})["r"]
        expected = [round(v, digits) for v in values.tolist()]
        assert np.asarray(made).tolist() == expected, digits


def test_the_names_of_a_day_and_of_a_month() -> None:
    x = labs().set({"site": ["2026-01-05", "2026-02-01", "2026-04-30"]}, verbosity=0)
    names = {
        n: Template(f"{n}(parse_date(site))") for n in ["weekday_name", "month_name"]
    }
    made = x.set(names)
    assert list(made["weekday_name"]) == ["Monday", "Sunday", "Thursday"]
    assert list(made["month_name"]) == ["January", "February", "April"]
    late = made.filter(
        t'weekday_name >= "Thursday" && month_name(parse_date(site)) > "March"'
    )
    assert list(late["month_name"]) == ["April"]


def test_time_between_two_times() -> None:
    texts = ["2026-03-29 00:59Z", "2026-03-29 01:30Z", "2026-10-25 23:30Z"]
    x = labs().set({"site": texts}, verbosity=0)
    first = 'parse_instant("2026-03-29 01:00Z")'
    made = x.set(
        {
            "minutes": Template(f"minutes_between({first}, parse_instant(site))"),
            "days": t'days_between("2026-03-01", parse_date(extract_match(site, "^[0-9-]+")))',
        }
    )
    of = [datetime.datetime.fromisoformat(t).timestamp() for t in texts]
    start = datetime.datetime.fromisoformat("2026-03-29 01:00Z").timestamp()
    assert list(made["minutes"]) == [(t - start) / 60 for t in of]
    assert list(made["days"]) == [28.0, 28.0, 238.0]
    text = raised(
        r8.ValidationError, x.set, {"d": Template(f"parse_instant(site) - {first}")}
    )
    assert "hours_between(" in text


def test_years_between_two_dates() -> None:
    x = labs().set({"site": ["2008-05-05", "2004-02-29", "2004-03-02"]}, verbosity=0)
    made = x.set({"age": t'years_between(parse_date(site), "2022-03-01")'})
    assert list(made["age"]) == [13 + 300 / 365, 18.0, 17 + 364 / 365]


def test_date_and_hour_read_the_clock_of_the_zone() -> None:
    texts = ["2026-03-29 00:59Z", "2026-03-29 01:00Z", "2026-10-25 23:30Z"]
    x = labs().set({"site": texts}, verbosity=0)
    zone = zoneinfo.ZoneInfo("Europe/Oslo")
    clocks = [datetime.datetime.fromisoformat(t).astimezone(zone) for t in texts]
    at = 'parse_instant(site, time_zone = "Europe/Oslo")'
    made = x.set({"day": Template(f"date({at})"), "hour": Template(f"hour({at})")})
    assert list(made["day"]) == [t.date() for t in clocks]
    assert list(made["hour"]) == [t.hour for t in clocks]
    parts = {n: Template(f"{n}({at})") for n in ["year", "month", "day", "weekday"]}
    made = x.set({f"its_{n}": e for n, e in parts.items()})
    assert list(made["its_weekday"]) == [t.isoweekday() for t in clocks]
    assert list(made["its_day"]) == [t.day for t in clocks]
    text = raised(r8.ValidationError, x.set, {"h": t"hour(parse_instant(site))"})
    assert "with_time_zone(" in text


def test_set_computes_over_groups() -> None:
    x = labs().set({"site": ["n", "s", "n"]})
    made = x.set({"mean": t"mean(age)"}, by="site", memory_limit=1e9)
    assert list(made["mean"]) == [53.0, 71.5, 53.0]


def test_a_declared_column_keeps_its_type(messages: list[str]) -> None:
    x = labs()
    ages = np.array([1, 2, 3])
    assert list(x.set({"age": ages})["age"]) == [1.0, 2.0, 3.0]
    assert len(messages) == 1 and "3 integers" in messages[0]
    assert "AGE" in raised(r8.ValidationError, x.set, {"age": [1.0, -1.0, 2.0]})
    text = raised(r8.ValidationError, x.set, {"age": ["a", "b", "c"]})
    assert "a number" in text or "double" in text


def test_set_states_the_types_and_the_facts_of_columns() -> None:
    x = labs().set({"n": [1, 2, 3]})
    made = x.set(types={"n": r8.type_double()}, unit={"n": "mg"})
    assert list(made["n"]) == [1.0, 2.0, 3.0] and " mg " in repr(made)
    # A conversion keeps the facts, and `None` removes one.
    again = made.set(types={"n": r8.type_double(min=0)})
    assert " mg " in repr(again)
    assert " mg " not in repr(again.set(unit={"n": None}))
    # The type of given cells, and of a calculation.
    typed = {"a": r8.type_double(), "b": r8.type_double()}
    both = x.set({"a": [1, 2, 3], "b": t"n * 2"}, types=typed)
    assert list(both["a"]) + list(both["b"]) == [1.0, 2.0, 3.0, 2.0, 4.0, 6.0]
    hidden = x.set({"note": t'"seen"'}, sensitive={"note": True})
    assert "<sensitive>" in repr(hidden) and "seen" not in repr(hidden)
    assert "seen" in repr(hidden.set(sensitive={"note": False}))
    unique = x.set(unique={"n": True})
    raised(r8.ValidationError, r8.bind, [unique, unique])
    assert x.set() == x


def test_set_refuses_what_states_no_type_or_fact() -> None:
    x = labs().set({"n": [1, 2, 3]})
    double = r8.type_double()
    for kind, texts, given in [
        (TypeError, ['`types["n"]` must be a column type'], {"types": {"n": float}}),
        (TypeError, ['`types["n"]`'], {"types": {"n": r8.type_vec(double)}}),
        (TypeError, ["`x.set(types="], {"types": [double]}),
        (r8.ColumnNotFoundError, ["`zz`"], {"types": {"zz": double}}),
        (
            r8.ValidationError,
            ["`age` [calc_type"],
            {"types": {"age": r8.type_integer()}},
        ),
        (TypeError, ['`unit["n"]` must be a string'], {"unit": {"n": 3}}),
        (TypeError, ["`x.set(unit="], {"unit": "mg"}),
        (r8.ColumnNotFoundError, ["`zz`"], {"unit": {"zz": "mg"}}),
        (r8.ValidationError, ["in the declaration of"], {"unit": {"age": "days"}}),
        (TypeError, ['`sensitive["n"]`'], {"sensitive": {"n": "yes"}}),
        (TypeError, ['`unique["n"]`'], {"unique": {"n": None}}),
        (r8.ValidationError, ["`of` must"], {"of": {"n": "id"}}),
    ]:
        said = raised(kind, x.set, **given)
        assert all(text in said for text in texts), said


def suggested(text: str, x: r8.Table) -> Any:
    """The result of the one call that the message `text` suggests for the table `x`."""
    code = text.split("Suggestion: ")[1]
    code = code[: code.index(")}") + 2] if ")}" in code else code[: code.index("}") + 1]
    rest = text.split(code)[1]
    return eval(code + rest[: rest.index(")") + 1], {"r8": r8, "x": x})


def test_the_calls_that_a_refusal_suggests_run() -> None:
    zone = datetime.UTC
    at = [datetime.datetime(2026, 1, 1, tzinfo=zone)] * 3
    athens = {"q": r8.type_posixct(zone="Europe/Athens")}
    lo_hi = r8.type_factor(["lo", "hi"], ordered=True)
    hi_lo = r8.type_factor(["hi", "lo"], ordered=True)
    x = labs().set(
        {
            "n": [1, 2, 3],
            "m": [1.5, 2.5, 3.5],
            "p": at,
            "q": at,
            "a": t'"lo"',
            "b": t'"hi"',
        }
    )
    x = x.set(types=athens, unit={"bmi": "kg/m2"}, convert_zones=True)
    ordered = x.set(types={"a": lo_hi, "b": hi_lo})
    lo, hi = r8.type_factor(["lo"]), r8.type_factor(["hi"])
    plain = x.set(types={"a": lo, "b": hi})
    for table, columns in [
        (x, ["m", "n"]),
        (x, ["bmi", "m"]),
        (x, ["p", "q"]),
        (ordered, ["a", "b"]),
        (plain, ["a", "b"]),
    ]:
        text = raised(r8.ValidationError, table.unpivot, columns)
        assert suggested(text, table).unpivot(columns).rows == 6, text
    # No call gives factors of other levels one order.
    other = x.set(types={"a": lo_hi, "b": r8.type_factor(["hi", "top"], ordered=True)})
    assert "Suggestion" not in raised(r8.ValidationError, other.unpivot, ["a", "b"])


def test_the_calls_that_a_refused_bind_suggests_give_tables_that_bind() -> None:
    def table(**columns: Any) -> r8.Table:
        make: Any = Labs
        return make(
            id=["a", "b", "c"], age=[40.0, 71.5, 66.0], crp=[1.0] * 3, **columns
        )

    def at(zone: str) -> r8.Table:
        when = datetime.datetime(2026, 1, 1, 12, tzinfo=zoneinfo.ZoneInfo(zone))
        return table(w=[when] * 3)

    whole, part = table(v=[1, 2, 3]), table(v=[1.5, 2.5, 3.5])
    bounded = part.set(types={"v": r8.type_double(min=0.0)})
    for pair in [
        (whole, part),
        (part, whole),
        (bounded, part),
        (whole, bounded),
        (at("UTC"), at("Europe/Athens")),
    ]:
        text = raised(r8.ValidationError, r8.bind, pair)
        assert r8.bind([suggested(text, x) for x in pair]).rows == 6, text
    # No call makes one type of texts and numbers.
    text = raised(r8.ValidationError, r8.bind, [whole, table(v=["a", "b", "c"])])
    assert "Suggestion" not in text


def test_a_refused_type_names_the_call_that_gives_it() -> None:
    x = labs()
    number = {"bmi": r8.type_double()}
    text = raised(r8.ValidationError, x.set, types=number)
    assert 'x.set(types={"bmi": r8.type_double(allow_missing=True)})' in text
    assert suggested(text, x).rows == 3
    x = x.set({"g": t'"lo"'}, types={"g": r8.type_factor(["lo", "hi"], ordered=True)})
    other = {"g": r8.type_factor(["hi", "lo"], ordered=True)}
    text = raised(r8.ValidationError, x.set, types=other)
    assert "reorder_levels=True" in text
    assert suggested(text, x).rows == 3


def test_texts_for_an_open_factor_name_the_call_that_states_the_levels() -> None:
    x = labs().set({"site": t'"a"'})
    for ordered in (False, True):
        openly = {"site": r8.type_factor_open(ordered=ordered)}
        text = raised(r8.ValidationError, x.set, types=openly)
        assert "Received: a character vector" in text
        code = text.split("Suggestion: ")[1].split(" makes")[0]
        levels = eval(code.replace("...", '["a", "b"]'), {"r8": r8, "x": x})
        assert "open" in repr(levels.set(types=openly))
    # Numbers are no levels.
    text = raised(r8.ValidationError, x.set, types={"age": r8.type_factor_open()})
    assert "Suggestion" not in text


@pytest.mark.parametrize(
    ("cells", "of", "gives"),
    [
        ([None, datetime.time(9), datetime.time(10)], "time", None),
        ([datetime.time(9)] * 3, "time", ["09:00:00"] * 3),
        ([datetime.timedelta(minutes=1)] * 3, "timedelta", [60.0] * 3),
        ([decimal.Decimal("1.5")] * 3, "Decimal", [1.5] * 3),
        ([b"a"] * 3, "bytes", None),
        ([[1.0]] * 3, "list", None),
        ([1.5, datetime.time(9), 2.5], "", None),
    ],
)
def test_cells_that_no_column_holds_are_refused(
    cells: list[Any], of: str, gives: list[Any] | None
) -> None:
    x = labs()
    text = raised(r8.ValidationError, x.set, {"w": cells})
    if of:
        assert "Expected: a sequence of `bool`, `int`," in text
        assert f"Received: a `list` of `{of}`" in text
    else:
        assert "1 value at `w[1]`" in text
    if gives:
        code = text.split("Suggestion: `")[1].split("`")[0]
        assert list(x.set({"w": eval(code, {"w": cells})})["w"]) == gives, text
    assert x.set({"w": [None] * 3}).names[-1] == "w"


def test_an_array_of_datetime64_is_refused_with_the_list_to_give() -> None:
    make: Any = Labs
    given = {"id": ["a", "b"], "age": [1.0, 2.0], "crp": [1.0, 2.0]}
    x = make(**given)
    for unit, of, last in [
        ("D", "dates", datetime.date(2026, 1, 2)),
        ("s", "date-times", datetime.datetime(2026, 1, 2)),
        ("ns", "date-times, without the digits", datetime.datetime(2026, 1, 2)),
    ]:
        for texts in (["2026-01-01", "2026-01-02"], ["NaT", "2026-01-02"]):
            w = np.array(texts, dtype=f"datetime64[{unit}]")
            one = raised(r8.ValidationError, make, **given, w=w)
            two = raised(r8.ValidationError, x.set, {"w": w})
            for text in (one, two):
                assert f"a `ndarray` of `datetime64[{unit}]`" in text
                assert f"gives a list of its {of}" in text
            code = one.split("Suggestion: `")[1].split("`")[0]
            assert make(**given, w=eval(code, {"w": w}))["w"][1] == last


def test_no_object_is_refused_in_the_words_of_the_json_form() -> None:
    make: Any = Labs
    for w in [np.ones(1, complex), 3.0, "a", {"a": 1}, object(), None, labs()]:
        text = raised(r8.ValidationError, make, id=["a"], age=[1.0], crp=[1.0], w=w)
        assert "$" not in text and "`w`" in text


class Amounts(r8.Table, namespace="verbs_two", open=True):
    n: r8.Vec[int] = r8.column(r8.type_integer())
    w: r8.Vec[float] = r8.column(r8.type_double())


class Weights(r8.Table, namespace="verbs_two", open=True):
    n: r8.Vec[float] = r8.column(r8.type_double())


class Notes(r8.Table, namespace="verbs_two"):
    n: r8.Vec[str] = r8.column(r8.type_character())


def test_a_refusal_of_declared_columns_names_the_class_to_declare() -> None:
    x = Amounts(n=[1], w=[2.0])
    text = raised(r8.ValidationError, x.unpivot, ["n", "w"])
    assert "gives `n` the type `r8.type_double()`" in text
    assert "with `r8.convert(x, T)`" in text
    y = x.set({"v": [1.0]}, unit={"v": "kg"})
    text = raised(r8.ValidationError, y.unpivot, ["v", "w"])
    assert 'gives `w` the unit "kg"' in text


def test_a_bind_of_two_classes_names_the_one_that_fits_both() -> None:
    x, y = Amounts(n=[1], w=[2.0]), Weights(n=[1.5])
    text = raised(r8.ValidationError, r8.bind, [y, x])
    assert "r8.convert(x, Weights) gives `x`, value 2, the type" in text
    text = raised(r8.ValidationError, r8.bind, [x, y])
    assert "r8.convert(x, Weights) gives `x`, the first value, the type" in text
    text = raised(r8.ValidationError, r8.bind, [x, Notes(n=["a"])])
    assert "gives `n` and `w` one type, and convert each value to it" in text


def test_a_conversion_to_another_declared_unit_names_both_ways() -> None:
    class Grams(r8.Table, namespace="verbs_two"):
        n: r8.Vec[float] = r8.column(r8.type_double(), unit="g")

    class Kilograms(r8.Table, namespace="verbs_two"):
        n: r8.Vec[float] = r8.column(r8.type_double(), unit="kg")

    text = raised(r8.ValidationError, r8.convert, Kilograms(n=[1.0]), Grams)
    assert 'declare `n` in "kg", or make the table' in text


def test_set_names_the_kind_of_column_that_the_type_wants() -> None:
    x = labs()
    for ty, noun in [
        (r8.type_character(), "a character vector"),
        (r8.type_logical(), "a logical vector"),
        (r8.type_date(), "a date vector"),
    ]:
        text = raised(r8.ValidationError, x.set, {"z": x["age"]}, types={"z": ty})
        assert f"Expected: {noun}\n    Received: a double vector" in text


def test_set_refuses_what_is_no_column() -> None:
    x = labs()
    assert '`x.set({"ratio"' in raised(TypeError, x.set, ["age"])
    raised(TypeError, x.set, {1: "age"})
    raised(r8.ValidationError, x.set, {"a": 3.5})
    raised(r8.ValidationError, x.set, {"a": [1.0]})
    raised(r8.ColumnNotFoundError, x.set, {"site": t"north"})
    assert list(x.set({"site": t'"north"'})["site"]) == ["north"] * 3
    raised(r8.ValidationError, x.set, {"a": t"age +"})
    text = raised(r8.ValidationError, x.set, {"bmi": ["a", "b", "c"]})
    assert "Expected: a number" in text


def test_summarize_gives_a_row_for_each_group() -> None:
    x = labs().set({"site": ["n", "s", "n"]})
    made = x.summarize({"n": t"n()", "oldest": t"max(age)"}, by="site")
    assert_type(made, r8.Table)
    assert made.names == ["site", "n", "oldest"]
    assert list(made["site"]) == ["n", "s"] and list(made["n"]) == [2, 1]
    assert list(made["oldest"]) == [66.0, 71.5]
    assert x.summarize({"n": t"n()"}).rows == 1
    raised(TypeError, x.summarize, "n()")
    raised(TypeError, x.summarize, {"n": 3})
    raised(r8.ValidationError, x.summarize, {"a": t"age"})
    raised(r8.ColumnNotFoundError, x.summarize, {"n": t"n()"}, by="sites")


def test_a_column_of_a_sensitive_one_is_sensitive() -> None:
    x = labs()
    for made in (
        x.set({"twice": t"crp * 2"}).select(["id", "twice"]),
        x.summarize({"twice": t"mean(crp)"}),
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
    counts = x.pivot("test", aggregates={"rows": t"n()"}, by="patient", verbosity=0)
    assert list(counts["ldl"]) == [1, 0] and messages == []
    sums = {"a": t"n()", "b": t"sum(n)"}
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
    x = results().select(["patient", "n"]).set({"m": t"n * 2"})
    long = x.unpivot(["n", "m"], names_to="what", values_to="number")
    assert_type(long, r8.Table)
    assert long.names == ["patient", "what", "number"]
    assert list(long["number"]) == [1, 2, 2, 4, 3, 6]
    by_column = x.unpivot(["n", "m"], row_order="column_major")
    assert list(by_column["value"]) == [1, 2, 3, 2, 4, 6]
    two = x.set({"o": t"n", "p": t"m"}).unpivot(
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
    only_a = y.filter(t'patient == "a"')
    assert x.join(only_a, by=["patient"], how="anti").rows == 1
    assert isinstance(x.join(only_a, by="patient", how="semi"), Results)


def test_join_refuses() -> None:
    x, y = results(), visits()
    raised(r8.ColumnNotFoundError, x.join, y, by="zz")
    raised(r8.ValidationError, y.join, x, by="patient")
    few = y.filter(t'patient == "a"')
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
    made = r8.bind([x, x.filter(t"age > 65")])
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
    assert list(x.filter(t"age > 65")[Labs.id]) == ["b", "c"]
    with pytest.raises(TypeError):
        x[Labs.crp]
    raised(r8.ColumnNotFoundError, lambda: x.select("id")[Labs.age])
    raised(AttributeError, getattr, x, "age")


def test_a_column_can_have_the_name_of_a_method() -> None:
    class Counts(r8.Table, namespace="verbs_test"):
        n_rows: r8.Vec[int] = r8.column(r8.type_integer(), name="rows")
        filter: r8.Vec[str] = r8.column(r8.type_character())  # ty: ignore[incompatible-attribute-override]  # pyright: ignore[reportIncompatibleMethodOverride]

    make: Any = Counts
    x: Any = make(n_rows=[4, 5], filter=["a", "b"])
    assert x.rows == 2 and list(x["rows"]) == [4, 5]
    assert list(x[Counts.n_rows]) == [4, 5]
    assert list(x.filter(t"rows > 4")["filter"]) == ["b"]


def test_map_gives_a_value_for_each_column(messages: list[str]) -> None:
    x = labs().select(["age", "bmi"], verbosity=0)
    made = x.map(t"mean")
    assert_type(made, r8.Table)
    assert made.rows == 1 and list(made["age"]) == [pytest.approx(59.16667)]
    assert made["bmi"][0] is r8.missing
    assert not isinstance(made, Labs)
    ends = x.map(t"range(.x, skip_missing = true)", n_threads=1)
    assert list(ends["bmi"]) == [22.5, 31.0]
    low = 40
    assert list(x.map(t"|col| col - {low}")["age"]) == [0.0, 31.5, 26.0]
    assert messages == []
    counts = "|col| length(filter(col, .x > 30{}))"
    assert list(x.map(Template(counts.format(" ?? false")))["bmi"]) == [1]
    message = raised(r8.ValidationError, x.map, Template(counts.format("")))
    assert "not missing for 1 of 3 items, item 2" in message
    assert messages == []


def test_map_keeps_the_mark_of_a_sensitive_column() -> None:
    x = labs().select(["age", "crp"])
    for text in ("max", "|col| col * 2", "|col| col + crp"):
        made = x.map(Template(text))
        assert "8.5" not in repr(made)
        raised(TypeError, lambda made=made: made["crp"])
    # A column computed from a sensitive one is sensitive too.
    raised(TypeError, lambda: x.map(t"|col| col + crp")["age"])
    assert list(x.map(t"max")["age"]) == [71.5]
    crp = x.select(["crp"])
    text = raised(r8.ValidationError, crp.map, t"|col| as_integer(col)")
    assert "8.5" not in text


def rank(x: Any) -> Any:
    """The position of each value in order, from 1."""
    order = sorted(x)
    return [order.index(v) + 1 for v in x]


def top(x: Any) -> Any:
    return max(v for v in x if v is not r8.missing)


def test_map_calls_a_function_for_each_column(messages: list[str]) -> None:
    x = labs().select(["age", "bmi"], verbosity=0)
    seen: list[Any] = []

    def largest(v: r8.Vec[float]) -> float:
        seen.append(v)
        return top(v)

    made = x.map(largest, return_type=r8.type_double())
    assert_type(made, r8.Table)
    assert [type(v) for v in seen] == [r8.Vec, r8.Vec]
    assert made.rows == 1 and made.names == x.names
    assert list(made["age"]) == [71.5] and list(made["bmi"]) == [31.0]
    assert not isinstance(made, Labs)
    ranks = x.select("age").map(rank, return_type=r8.type_vec(r8.type_integer()))
    assert list(ranks["age"]) == [1, 3, 2]
    group = r8.type_factor(levels=["low", "high"])
    groups = x.map(lambda v: ["low", "high"], return_type=group, verbosity=0)
    assert list(groups["bmi"]) == ["low", "high"]
    # A value of a library, a function without a name, and a `Vec`.
    means = x.map(lambda v: np.float64(len(v)), return_type=r8.type_double())
    assert list(means["age"]) == [3.0]
    several = r8.type_vec(r8.type_double())
    assert list(x.map(lambda v: v[::2], return_type=several)["age"]) == [40.0, 66.0]
    assert list(x.map(lambda v: np.array([1.5]), return_type=several)["bmi"]) == [1.5]
    text = x.map(lambda v: "a", return_type=r8.type_character())
    assert list(text["age"]) == ["a"]
    none = x.map(lambda v: [], return_type=several)
    assert none.rows == 0 and none.names == x.names
    assert messages == []


def test_map_refuses_what_a_function_returns() -> None:
    x = labs().select(["age", "bmi"], verbosity=0)
    one, several = r8.type_double(), r8.type_vec(r8.type_double())
    for f, ty in [
        (lambda v: r8.missing, one),
        (lambda v: "a", one),
        (lambda v: [1.0, 2.0], one),
        (lambda v: None, one),
        (lambda v: v, one),
        (lambda v: 1.0, several),
        (lambda v: ["a"], several),
        (lambda v: v, r8.type_vec(r8.type_character())),
        (lambda v: 200.0, r8.type_double(max=100)),
        (lambda v: v[:2], r8.type_vec(r8.type_double(), max_length=1)),
        (lambda v: [1.0, 1.0], r8.type_vec(r8.type_double(), unique=True)),
    ]:
        text = raised(r8.ValidationError, x.map, f, return_type=ty)
        assert "age" in text
    present = lambda v: [i for i in v if i is not r8.missing]
    with pytest.raises(r8.ValidationError) as e:
        x.map(lambda v: v, return_type=several)
    assert "`bmi`: 1 missing value" in str(e.value)
    assert e.value.__notes__ == ["`map()` called `f()` for the column `bmi`."]
    text = raised(r8.ValidationError, x.map, present, return_type=several)
    assert "3" in text and "2" in text and "bmi" in text


def test_map_passes_the_exception_of_a_function() -> None:
    x = labs().select(["age", "bmi"], verbosity=0)

    def ratio(v: Any) -> float:
        return 1 / (len([i for i in v if i is not r8.missing]) - 2)

    with pytest.raises(ZeroDivisionError) as e:
        x.map(ratio, return_type=r8.type_double())
    assert e.value.__notes__ == ["`map()` called `ratio()` for the column `bmi`."]


def test_map_gives_a_function_no_sensitive_column() -> None:
    seen: list[Any] = []
    x = labs().select(["age", "crp"])
    text = raised(TypeError, x.map, seen.append, return_type=r8.type_double())
    assert "crp" in text and "8.5" not in text and seen == []


def test_map_needs_the_type_that_a_function_returns() -> None:
    x = labs().select(["age", "bmi"], verbosity=0)
    for given, text in [
        (max, '`t"max"`'),
        (np.mean, '`t"mean"`'),
        (np.sqrt, '`t"sqrt"`'),
        (rank, "`x.map(rank, return_type=r8.type_double())`"),
        (range, "`x.map(range, return_type=r8.type_double())`"),
        (lambda v: v, "`x.map(f, return_type=r8.type_double())`"),
    ]:
        assert text in raised(TypeError, x.map, given)
    assert "left out" in raised(TypeError, x.map, t"mean", return_type=r8.type_double())
    for ty in (float, "double", r8.type_vec(r8.type_vec(r8.type_double()))):
        assert "return_type" in raised(TypeError, x.map, rank, return_type=ty)
    raised(TypeError, x.map, 3)
    raised(TypeError, x.map, 3, return_type=r8.type_double())


def test_map_refuses_a_text_that_does_not_fit() -> None:
    x = labs()
    for given, text in [
        ("mean", '`drop(columns="id")`'),
        ("age * 2", "`|v| age * 2`"),
        ("maen", "the nearest function is `mean`"),
        ("|col| col * @limit", "{limit}"),
        ("|col| col * limt", "The table has no column `limt`"),
    ]:
        e = raised(r8.ValidationError, x.map, Template(given))
        assert text in e
    raised(TypeError, x.map, t"mean", by="id")


def test_map_of_a_vec_gives_a_value_for_each_item(messages: list[str]) -> None:
    x = labs()
    age: r8.Vec[float] = x["age"]
    made = age.map(t".x * 2")
    assert_type(made, r8.Vec[Any])
    assert type(made) is r8.Vec and list(made) == [80.0, 143.0, 132.0]
    assert list(x["bmi"].map(t"|v| v + 1")[::2]) == [23.5, 32.0]
    assert list(x["id"].map(t"to_uppercase")) == ["A", "B", "C"]
    limit = 66
    assert list(x["age"].map(t".x > {limit}")) == [False, True, False]
    assert len(x["age"][:0].map(t"sqrt")) == 0
    assert messages == []


def test_map_of_a_vec_refuses_a_name_and_a_function() -> None:
    age = labs()["age"]
    assert '`t".x * {k}"`' in raised(r8.ValidationError, age.map, t".x * k")
    assert '`t".x * {k}"`' in raised(r8.ValidationError, age.map, t".x * @k")
    assert '`t".x * {x}"`' in raised(r8.ValidationError, age.map, t".x * x")
    assert '`t"sqrt"`' in raised(TypeError, age.map, np.sqrt)
    assert "`[rank(v) for v in x]`" in raised(TypeError, age.map, rank)
    raised(r8.ValidationError, age.map, t"to_uppercase")
    raised(r8.ValidationError, age.map, t"5")
    text = raised(r8.ValidationError, age.map, t"median")
    assert '`x.select("age").map(t"median")`' in text
    # A division of integers by 0 has no value, and one of doubles gives `Inf`.
    text = raised(r8.ValidationError, age.map, t"floor_div(1, as_integer(.x * 2) - 80)")
    assert '`t"if as_integer(.x * 2) - 80 == 0' in text
    raised(TypeError, age.map, 5)
    raised(TypeError, age.map, t"sqrt", verbosity="no")
