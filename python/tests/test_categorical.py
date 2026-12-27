"""`Categorical` and `Ordinal`, the values of a factor, and `Level`, the item of an
`Ordinal`, by which Python's own `max()` and `sorted()` follow the levels."""

import bisect
import copy
import heapq
import json
import logging
import operator
import pickle
from collections.abc import Sequence
from pathlib import Path
from typing import Any, assert_type

import numpy as np
import pytest

from rtemis import r8

ARMS = ["placebo", "drug"]
# The alphabet gives critical, mild, severe.
STAGES = ["mild", "severe", "critical"]


class Visit(r8.Struct, namespace="labels_test"):
    arm: r8.Categorical = r8.type_factor(ARMS)
    stage: r8.Ordinal = r8.type_factor(STAGES, ordered=True)
    site: r8.Categorical | None = r8.field(
        r8.optional(r8.type_factor_open()), default=None
    )


class Visits(r8.Table, namespace="labels_test", open=True):
    arm: r8.Categorical = r8.column(r8.type_factor(ARMS))
    stage: r8.Ordinal = r8.column(r8.type_factor(STAGES, ordered=True))


def categorical() -> r8.Categorical:
    return r8.Categorical(["drug", "placebo", "drug"], levels=ARMS)


def ordinal() -> r8.Ordinal:
    return r8.Ordinal(["severe", "mild", "critical", "mild"], levels=STAGES)


def visits() -> Visits:
    return Visits(arm=categorical(), stage=ordinal()[:3])


def code_of(error: type[Exception], f: Any, *args: Any) -> tuple[str, str]:
    with pytest.raises(error) as e:
        f(*args)
    return getattr(e.value, "code", ""), str(e.value)


@pytest.mark.parametrize("make", [categorical, ordinal])
def test_labels_are_an_immutable_sequence(make: Any) -> None:
    x = make()
    items = list(x)
    is_sequence = isinstance(make(), Sequence)
    assert is_sequence and len(x) == len(items) and x
    assert [x[i] for i in range(-len(x), 0)] == items and list(reversed(x)) == items[
        ::-1
    ]
    assert type(x[1:]) is type(x) and list(x[1:]) == items[1:]
    assert list(x[::-2]) == items[::-2] and x[1:].levels == x.levels
    assert items[0] in x and "none" not in x
    assert x.index(items[1]) == 1 and x.count(items[1]) == items.count(items[1])
    assert copy.copy(x) is x and copy.deepcopy(x) is x
    assert eval(repr(x), dict(vars(r8))) == x
    with pytest.raises(IndexError):
        x[len(x)]
    with pytest.raises(TypeError):
        x["0"]
    with pytest.raises(AttributeError):
        x.levels = ()


def test_levels_and_codes_from_0() -> None:
    x = categorical()
    assert x.levels == ("placebo", "drug") and list(x.codes) == [1, 0, 1]
    assert np.asarray(x.codes).dtype == np.int32
    assert x.codes is x.codes
    assert all(x.levels[c] == label for c, label in zip(x.codes, x, strict=True))
    assert_type(x[0], str)
    assert type(x[0]) is str and x[0] is x[2]


def test_a_long_value_shows_its_first_labels_and_levels() -> None:
    texts = [str(i) for i in range(20)]
    text = repr(r8.Categorical(texts, levels=texts))
    assert text.count("... 14 more]") == 2


def test_equal_values_hold_the_same_labels_of_the_same_levels() -> None:
    x = categorical()
    assert x == categorical() and hash(x) == hash(categorical())
    assert x != x[1:] and x != r8.Categorical(list(x), levels=ARMS[::-1])
    assert x != r8.Categorical(list(x), levels=[*ARMS, "other"])
    ordered = r8.Ordinal(list(x), levels=ARMS)
    assert x != ordered and hash(x) != hash(ordered)
    assert x != visits()
    others: list[Any] = ["drug", list(x), tuple(x), np.zeros(3), 1]
    for other in others:
        for equal in (operator.eq, operator.ne):
            code, text = code_of(TypeError, equal, x, other)
            assert code == "labels_equality" and type(other).__name__ in text
    # The suggested comparison gives an answer for each label.
    code = code_of(TypeError, operator.eq, x, "drug")[1].split("`")[-2]
    assert eval(code, {"x": x}) == [True, False, True]


@pytest.mark.parametrize("name", ["lt", "le", "gt", "ge"])
def test_two_values_have_no_order(name: str) -> None:
    for x in (categorical(), ordinal()):
        code, text = code_of(TypeError, getattr(operator, name), x, x)
        assert code == "labels_operator" and type(x).__name__ in text
    given = {"x": ordinal(), "y": ordinal()[::-1]}
    code = code_of(TypeError, getattr(operator, name), *given.values())[1].split("`")[
        -2
    ]
    order = getattr(operator, name)
    assert eval(code, dict(given)) == [
        order(a, b) for a, b in zip(*given.values(), strict=True)
    ]


def test_an_array_holds_the_codes_or_the_labels() -> None:
    for read in (np.asarray, np.array):
        code, text = code_of(TypeError, read, ordinal())
        assert code == "labels_array"
        for call in text.split("`")[3::2]:
            assert len(eval(call, {"np": np, "x": ordinal()})) == 4


def test_the_order_of_an_ordinal_is_that_of_its_levels() -> None:
    x = ordinal()
    assert_type(max(x), r8.Level)
    assert max(x) == "critical" and min(x) == "mild"
    assert sorted(x) == ["mild", "mild", "severe", "critical"]
    assert sorted(x, reverse=True) == ["critical", "severe", "mild", "mild"]
    assert heapq.nlargest(2, x) == ["critical", "severe"]
    assert bisect.bisect(sorted(x), x[0]) == 3
    assert max(zip(x, range(4), strict=True)) == ("critical", 2)
    assert x[0] > x[1] and x[1] <= x[3] and x[1] >= x[3] and not x[1] < x[3]
    # A categorical value has the order of texts alone.
    assert max(r8.Categorical(list(x), levels=STAGES)) == "severe"


def test_a_level_compares_with_a_text_that_names_one() -> None:
    severe = ordinal()[0]
    assert severe > "mild" and "mild" < severe and "critical" > severe
    assert max(severe, "critical") == max("critical", severe) == "critical"
    for f in (lambda: severe < "worse", lambda: "worse" < severe):
        code, text = code_of(ValueError, f)
        assert code == "level_unknown"
        assert '"mild", "severe", or "critical", not with "worse"' in text
    other = r8.Ordinal(["mild"], levels=["severe", "mild"])[0]
    assert code_of(TypeError, operator.lt, severe, other)[0] == "levels_differ"
    assert other == "mild" == ordinal()[1]
    with pytest.raises(TypeError, match="'<' not supported"):
        severe < 1  # type: ignore[operator]  # ty: ignore  # noqa: B015


def test_a_level_is_a_text_elsewhere() -> None:
    x = ordinal()[0]
    assert isinstance(x, str) and x == "severe" and hash(x) == hash("severe")
    assert repr(x) == "'severe'" and {"severe": 1}[x] == 1
    assert json.dumps({x: [x]}) == '{"severe": ["severe"]}'
    assert type(str(x)) is type(f"{x}") is type(x.upper()) is str
    with pytest.raises(AttributeError):
        x.other = 1  # type: ignore[attr-defined]  # ty: ignore
    for y in [copy.copy(x), copy.deepcopy(x)] + [
        pickle.loads(pickle.dumps(x, p)) for p in range(pickle.HIGHEST_PROTOCOL + 1)
    ]:
        assert type(y) is r8.Level and y == x and "mild" < y < "critical"
    assert r8.Level("b", ["b", "a"]) < "a"
    code, text = code_of(ValueError, r8.Level, "c", ["b", "a"])
    assert code == "level_unknown" and '"b" or "a", not "c"' in text


def test_the_constructor_checks_labels_and_levels() -> None:
    _, text = code_of(r8.ValidationError, r8.Categorical, ["drgu"], ARMS)
    assert "`labels[0]`" in text and 'with "drug"' in text
    for labels in ["drug", 1, [1], [None], ordinal(), {"levels": ["a"], "codes": [1]}]:
        with pytest.raises(r8.ValidationError, match="labels"):
            r8.Categorical(labels, ARMS)  # type: ignore[arg-type]  # ty: ignore
    levels: list[Any] = [[], ["a", "a"], [1], None]
    for given in levels:
        with pytest.raises(r8.DeclarationError, match="levels"):
            r8.Categorical([], given)
    assert list(r8.Ordinal(labels=(), levels=("a",))) == []


def test_a_field_holds_labels(caplog: pytest.LogCaptureFixture) -> None:
    with caplog.at_level(logging.INFO, "rtemis.r8"):
        x = Visit(arm=categorical(), stage=ordinal())
        assert not caplog.records
        # A list of labels is stored as levels, which a message states.
        y = Visit(arm=["drug", "placebo", "drug"], stage=list(ordinal()))
    assert "texts stored as levels" in caplog.text
    assert x == y and x.site is None
    assert_type(x.arm, r8.Categorical)
    assert_type(x.stage, r8.Ordinal)
    assert x.arm == categorical() and max(x.stage) == "critical"
    assert repr(x.arm) in repr(x)
    assert copy.replace(x, arm=x.arm[:1]).arm == categorical()[:1]
    assert r8.from_json(Visit, r8.to_json(x)) == x


def test_a_field_refuses_other_labels() -> None:
    def text(**fields: Any) -> str:
        good: dict[str, Any] = {"arm": categorical(), "stage": ordinal()}
        return code_of(r8.ValidationError, lambda: Visit(**good | fields))[1]

    assert "`arm[1]`" in text(arm=["drug", "x"])
    assert "`arm[0]`" in text(arm=[1]) and "an `int`" in text(arm=[1])
    assert "a `str` that holds a lone surrogate" in text(arm=["drug", "\ud800"])
    assert "a sequence of labels" in text(arm="drug")
    assert "in this order" in text(arm=r8.Categorical(["drug"], levels=ARMS[::-1]))
    assert "ordered factor" in text(arm=r8.Ordinal(["drug"], levels=ARMS))
    assert "ordered factor" in text(stage=r8.Categorical(["mild"], levels=STAGES))


def test_an_open_factor_takes_the_object_alone() -> None:
    site = r8.Categorical(["b"], levels=["b", "a"])
    x = Visit(arm=categorical(), stage=ordinal(), site=site)
    assert x.site == site
    others: list[Any] = [["b"], {"levels": ["b"], "codes": [1]}]
    for other in others:
        with pytest.raises(r8.ValidationError, match=r"an `r8\.Categorical`, as"):
            Visit(arm=categorical(), stage=ordinal(), site=other)


def test_a_column_holds_labels() -> None:
    x = visits()
    assert x["arm"] == x[Visits.arm] == categorical()
    assert_type(x[Visits.arm], r8.Categorical)
    assert_type(x[Visits.stage], r8.Ordinal)
    assert max(x[Visits.stage]) == "critical"
    assert Visits(arm=list(categorical()), stage=list(ordinal()[:3])) == x
    assert x.filter('arm == "drug"')["arm"] == categorical()[::2]
    assert list(x.sort("stage")[Visits.stage]) == STAGES
    assert x.set({"arm": ["drug"] * 3})["arm"] == r8.Categorical(["drug"] * 3, ARMS)
    with pytest.raises(r8.ValidationError, match=r"`arm\[1\]`"):
        x.set({"arm": ["drug", "x", "drug"]})
    # A column that the class does not declare keeps the levels too.
    site = r8.Categorical(["b", "a", "b"], levels=["b", "a"])
    assert x.set({"site": site})["site"] == site
    typed = x.set({"site": list(site)}, types={"site": r8.type_factor(["b", "a"])})
    assert typed["site"] == site


def test_labels_are_read_from_a_file(tmp_path: Path) -> None:
    for x in (Visit(arm=categorical(), stage=ordinal()), visits()):
        r8.write(x, tmp_path / "x.r8d", overwrite=True)
        assert r8.read(tmp_path / "x.r8d") == x


@pytest.mark.parametrize(
    ("annotation", "ty", "expected"),
    [
        ("r8.Vec[str]", 'r8.type_factor(["a"])', "r8.Categorical"),
        ("r8.Ordinal", 'r8.type_factor(["a"])', "r8.Categorical"),
        ("r8.Categorical", "r8.type_factor_open(ordered=True)", "r8.Ordinal"),
    ],
)
def test_the_annotation_names_the_class(
    annotation: str, ty: str, expected: str
) -> None:
    for base, value in [("Struct", ty), ("Table", f"r8.column({ty})")]:
        code = f'class A(r8.{base}, namespace="demo"):\n    a: {annotation} = {value}'
        with pytest.raises(r8.DeclarationError) as e:
            exec(code, {"r8": r8, "__name__": "__main__"})  # noqa: S102
        assert f"must be `{expected}`, not `{annotation}`" in str(e.value)


def test_a_vector_of_factors_is_not_built() -> None:
    code = """class A(r8.Struct, namespace="demo"):
    a: r8.Vec[r8.Categorical] = r8.type_vec(r8.type_factor(["a"]))"""
    with pytest.raises(NotImplementedError, match="python_unbuilt"):
        exec(code, {"r8": r8, "__name__": "__main__"})  # noqa: S102
