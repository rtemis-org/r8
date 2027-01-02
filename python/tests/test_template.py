"""A template string in the texts of r8 that Python gives: a value enters as one constant."""

import datetime
from string.templatelib import Template
from typing import Any

import numpy as np
import pytest

from rtemis import r8
from rtemis.r8 import _core


class Visits(r8.Table, namespace="template_test", open=True):
    site: r8.Vec[str] = r8.column(r8.type_character())
    age: r8.Vec[int] = r8.column(r8.type_integer())
    sbp: r8.Vec[float] = r8.column(r8.type_double())
    day: r8.Vec[datetime.date] = r8.column(r8.type_date())


def visits() -> Visits:
    make: Any = Visits
    days = [datetime.date(2026, 1, d) for d in (1, 2, 3)]
    return make(site=["a", "b", 'c"d'], age=[40, 60, 70], sbp=[110, 130, 150], day=days)


def refused(call: Any, *args: Any) -> str:
    with pytest.raises(r8.Error) as e:
        call(*args)
    text = str(e.value)
    assert "session" not in text and "value_0" not in text
    return text


a, b, limit, flag = 1, 2.5, 60, True
site, sites = 'c"d', ("a", 'c"d')
day = datetime.date(2026, 1, 2)
whole = np.int64(60)
saved = r8.rule(t"age > 50 || sbp > 140")
named = r8.rule(t"age > 50", when=t"sbp > 140")
big = 2**40
masked = np.ma.array([1, 2], mask=[False, True])
moment = np.datetime64("2026-01-01")


@pytest.mark.parametrize(
    ("given", "written"),
    [
        (t"age > {limit}", "age > 60"),
        (t"age > {whole}", "age > 60"),
        (t"age > {limit + 1} - 1", "age > 61 - 1"),
        (t"sbp > {b}", "sbp > 2.5"),
        (t"(age > 1) == {flag}", "(age > 1) == true"),
        (t"site == {site}", r'site == "c\"d"'),
        (t"site in {sites}", r'site in ["a", "c\"d"]'),
        (t"site in {list(sites)}", r'site in ["a", "c\"d"]'),
        (t"age in {np.array([40, 60])}", "age in [40, 60]"),
        (t"day >= {day}", 'day >= "2026-01-02"'),
        (t"{saved}", "age > 50 || sbp > 140"),
        (t"{saved} && age < {limit}", "(age > 50 || sbp > 140) && age < 60"),
        (
            t"if age > {limit} {{ sbp > {b} }} else {{ {flag} }}",
            "if age > 60 { sbp > 2.5 } else { true }",
        ),
    ],
)
def test_a_value_enters_as_one_constant(given: Any, written: str) -> None:
    assert r8.rule(given) == r8.rule(Template(written))
    assert repr(r8.rule(given)) == repr(r8.rule(Template(written)))
    x = visits()
    assert list(x.filter(given)["age"]) == list(x.filter(Template(written))["age"])


def test_the_items_of_a_vector_enter_as_a_list() -> None:
    x = visits()
    assert list(x.filter(t"site in {x['site'][1:]}")["age"]) == [60, 70]
    assert list(x.filter(t"age in {x['age'][:1]}")["age"]) == [40]


@pytest.mark.parametrize("doses", [[1, 2.5], (2.5, 1), [1.0, 2.5]])
def test_a_whole_number_among_doubles_is_a_double(doses: Any) -> None:
    given, written = (
        r8.rule(t"sbp in {doses}"),
        r8.rule(Template(f"sbp in {list(doses)}")),
    )
    assert given == written
    assert hash(given) == hash(written)
    assert repr(given) == repr(written)

    def declared(rule: r8.Rule) -> str | None:
        class Dose(r8.Struct, namespace="template_test", rules=rule):
            sbp: float = r8.type_double()

        return _core.declaration_hash(Dose)

    assert declared(given) == declared(written)


def test_every_text_takes_a_template_string() -> None:
    assert r8.rule(t"a > 1", when=t"b > {a}") == r8.rule(t"a > 1", when=t"b > 1")
    x = visits()
    made = x.set({"older": t"age > {limit}", "place": t"{site}"})
    assert list(made["older"]) == [False, False, True]
    assert list(made["place"]) == [site] * 3
    assert list(x.summarize({"n": t"count(age >= {limit})"})["n"]) == [2]

    class Rules(r8.Struct, namespace="template_test", rules=r8.rule(t"n < {limit}")):
        n: int = r8.type_integer()

    assert "60" in refused(lambda: Rules(n=80))


@pytest.mark.parametrize(
    ("given", "texts"),
    [
        (t"age > {limit}1", ["in `age > {limit}1`"]),
        (t"age > {limit!r}", ["`{limit!r}` must stand", "write `{limit}`"]),
        (t"sbp > {b:.2f}", ["`{b:.2f}` must stand", "write `{b}`"]),
        (t'site == "{site}"', ["`{site}` must stand outside a string"]),
        (t"age > {big}", ["-2,147,483,647 to 2,147,483,647"]),
        (t"age > {None}", ["`{None}` must hold one value", "not None"]),
        (t"age in {[[1], 2]}", ["a list that holds a list of 1 element"]),
        (t"age in {[1, None]}", ["`{[1, None]}` must hold", "a list that holds None"]),
        (t"age in {masked}", ["a list that holds an object of class `MaskedConstant`"]),
        (t"day == {moment}", ["not an object of class `datetime64`"]),
        (t"{named}", ["`{named}` must hold a rule without `when`"]),
        (t"age > {limit} && sbp > @b", ['write `t"age > {limit} && sbp > {b}"`']),
        (t"age > @limit", ['write `t"age > {limit}"`']),
        (t"age > {{limit}}", ['write `t"age > {limit}"`']),
        (t"age > val(limit)", ['write it as in `t"sbp > {limit}"`']),
    ],
)
def test_a_refusal_writes_the_correction(given: Any, texts: list[str]) -> None:
    for call in (r8.rule, visits().filter):
        said = refused(call, given)
        assert all(text in said for text in texts), said


def test_a_name_of_no_column_can_be_a_variable() -> None:
    with pytest.raises(r8.ColumnNotFoundError, match=r"`t\"\.\.\. \{limit\} \.\.\.\"`"):
        visits().filter(t"age > limit")


def test_a_message_writes_the_constant() -> None:
    x = visits()
    make: Any = Visits
    y = make(site=["a"], age=[1], sbp=[1], day=[day]).select(["site", "age"])
    joined = x.join(y, by="site", suffix_y="_y")
    said = refused(joined.filter, t"age_y < {limit}")
    assert '`t"age_y < 60 ?? false"`' in said


def test_skip_missing_takes_a_logical_value() -> None:
    def rule_of(flag: str) -> Template:
        return Template(f"mean(age{flag}) > 1")

    skips = r8.rule(rule_of(", skip_missing = true"))
    assert r8.rule(t"mean(age, skip_missing = {flag}) > 1") == skips
    assert r8.rule(t"mean(age, skip_missing = {not flag}) > 1") == r8.rule(rule_of(""))
    assert r8.rule(rule_of(", skip_missing = false")) == r8.rule(rule_of(""))
    said = refused(r8.rule, t"mean(age, skip_missing = {limit}) > 1")
    assert "must be `true` or `false`, not `60`" in said
    said = refused(r8.rule, t"mean(age, skip_missing = flag) > 1")
    assert 'write `t"mean(age, skip_missing = {flag}) > 1"`' in said


def test_a_value_can_stand_twice() -> None:
    assert r8.rule(t"age == {limit} || sbp > {limit}") == r8.rule(
        t"age == 60 || sbp > 60"
    )


def test_a_message_shortens_a_long_value() -> None:
    x = visits()
    sites, text = [f"site {i}" for i in range(100_000)], "north" * 20_000
    y = x.set({"k": ["a", None, "b"]})
    first, second = (
        refused(y.filter, t"k in {sites}"),
        refused(y.filter, t"k == {text}"),
    )
    assert '`k in ["site 0", "site 1", "site 2", "site 3", "site 4", ...]` is' in first
    assert "`?? false` at the end of the condition" in first
    assert len(first) < 600 and len(second) < 600
    assert len(refused(x.filter, t"site in {text}")) < 600
    assert len(refused(x.filter, t"age in {sites}")) < 600


@pytest.mark.parametrize(
    ("text", "suggested"),
    [
        ("age > 60", '`t"age > 60"`'),
        ("if age > 60 { 1 } else { 2 }", '`t"if age > 60 {{ 1 }} else {{ 2 }}"`'),
        ("age > {limit}", '`t"age > {limit}"`'),
        ("age", "`col.age`"),
        ("body mass", '`t"body mass"`'),
    ],
)
def test_a_plain_string_is_no_expression(text: str, suggested: str) -> None:
    x: Any = visits()
    rule: Any = r8.rule
    for call in (
        lambda: x.filter(text),
        lambda: x.set({"made": text}),
        lambda: x.summarize({"made": text}),
        lambda: x.pivot("site", aggregates={"made": text}),
        lambda: rule(text),
        lambda: rule(t"age > 1", when=text),
    ):
        with pytest.raises(TypeError) as e:
            call()
        refusal: Any = e.value
        assert refusal.code == "expression_form"
        assert suggested in str(refusal)


def test_a_plain_string_is_no_function() -> None:
    x: Any = visits().select("age", verbosity=0)
    for call in (lambda: x.map("mean"), lambda: x["age"].map("mean")):
        with pytest.raises(TypeError, match=r'`t"mean"`'):
            call()
    with pytest.raises(TypeError, match="function of Python"):
        x.map(3)


def test_the_suggested_string_gives_the_text() -> None:
    x: Any = visits()
    place = {"site": "north"}
    with pytest.raises(TypeError) as e:
        x.set(place)
    suggested = str(e.value).split("`")[-2]
    assert list(x.set({"place": eval(suggested)})["place"]) == ["north"] * 3
