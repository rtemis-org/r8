"""`Vec`, the items of a vector field: a sequence with equality and a hash, whose
arithmetic belongs to an array."""

import copy
import operator
import random
from collections.abc import Callable, Sequence
from datetime import UTC, datetime
from typing import Any

import numpy as np
import pytest

from rtemis import r8


class Inner(r8.Struct, namespace="vec_test"):
    a: int = r8.type_integer()


class Holder(r8.Struct, namespace="vec_test"):
    doubles: r8.Vec[float | r8.Missing] = r8.field(
        r8.type_vec(r8.type_double(allow_missing=True)), default=[]
    )
    integers: r8.Vec[int] = r8.field(r8.type_vec(r8.type_integer()), default=[])
    logicals: r8.Vec[bool] = r8.field(r8.type_vec(r8.type_logical()), default=[])
    texts: r8.Vec[str] = r8.field(r8.type_vec(r8.type_character()), default=[])
    instants: r8.Vec[datetime] = r8.field(r8.type_vec(r8.type_posixct()), default=[])
    nested: r8.Vec[r8.Vec[float]] = r8.field(
        r8.type_vec(r8.type_vec(r8.type_double())), default=[]
    )
    inner: r8.Vec[Inner] = r8.field(r8.type_vec(Inner), default=[])


ITEMS: dict[str, list[Any]] = {
    "doubles": [0.5, -1.0, 3.25, 0.5],
    "integers": [3, 1, 2147483647, 3],
    "logicals": [True, False, False, True],
    "texts": ["a", "", "é", "a"],
    "instants": [datetime(2026, 1, d, tzinfo=UTC) for d in (1, 2, 3, 1)],
    "nested": [[1.0], [], [2.0, 3.0], [1.0]],
    "inner": [Inner(a=1), Inner(a=2), Inner(a=3), Inner(a=1)],
}


def vec(name: str, items: Any = None) -> Any:
    return getattr(Holder(**{name: ITEMS[name] if items is None else items}), name)


def plain(x: Any) -> Any:
    return [plain(i) for i in x] if isinstance(x, r8.Vec) else x


@pytest.mark.parametrize("name", ITEMS)
def test_a_vec_is_a_sequence(name: str) -> None:
    x, items = vec(name), ITEMS[name]
    assert isinstance(x, Sequence)
    assert len(x) == 4 and bool(x) and not bool(vec(name, []))
    assert plain(x) == items
    assert [plain(i) for i in reversed(x)] == items[::-1]
    assert x.count(x[0]) == 2 and x.index(x[0]) == 0 and x.index(x[0], 1) == 3
    assert x[1] in x
    with pytest.raises(ValueError):
        x.index(x[1], 3)
    match x:
        case [first, *rest]:
            assert len(rest) == 3 and first == x[0]
        case _:
            pytest.fail("no sequence")


@pytest.mark.parametrize("name", ITEMS)
def test_each_slice_is_that_of_a_list(name: str) -> None:
    x, items = vec(name), ITEMS[name]
    bounds = [None, *range(-6, 7)]
    for start in bounds:
        for stop in bounds:
            for step in (None, 1, 2, 3, -1, -2, -5):
                at = slice(start, stop, step)
                assert plain(x[at]) == items[at], at
    # A slice of a slice.
    assert plain(x[1:][::-1][1:]) == items[1:][::-1][1:]
    with pytest.raises(ValueError):
        _ = x[::0]


@pytest.mark.parametrize(
    "at", [[0, 1], np.array([0, 1]), np.array([True] * 4), "a", 1.0]
)
def test_an_index_of_another_class_is_refused(at: Any) -> None:
    with pytest.raises(TypeError):
        _ = vec("doubles")[at]


@pytest.mark.parametrize("name", ITEMS)
def test_equal_vectors_have_one_hash(name: str) -> None:
    x, y = vec(name), vec(name)
    assert x is not y and x == y and hash(x) == hash(y)
    assert not operator.ne(x, y)
    assert x[:0] != x and x[:3] == y[:3] and hash(x[:3]) == hash(y[:3])
    assert x[:1] == x[3:] and hash(x[:1]) == hash(x[3:])
    assert x[:2] != x[2:]
    assert len({x, y, x[:2]}) == 2
    assert copy.copy(x) is x and copy.deepcopy(x) is x


def test_the_equality_of_numbers() -> None:
    assert vec("doubles", [0.0]) == vec("doubles", [-0.0])
    nan = vec("doubles", [float("nan")])
    assert nan == vec("doubles", [-float("nan")]) and nan != vec("doubles", [1.0])
    assert vec("doubles", [1.0]) != vec("integers", [1])
    assert vec("texts") != None and vec("texts") != "a"


@pytest.mark.parametrize(
    ("other", "fix"),
    [
        ([0.5], r"list\(x\) == \.\.\."),
        ((0.5,), r"tuple\(x\) == \.\.\."),
        (np.array([0.5]), r"np\.asarray\(x\) == \.\.\."),
        (np.float32(0.5), r"np\.asarray"),
        (0.5, r"np\.asarray"),
        (True, r"np\.asarray"),
    ],
)
def test_an_equality_of_two_meanings_is_refused(other: Any, fix: str) -> None:
    x = vec("doubles")
    for compare in (operator.eq, operator.ne):
        for a, b in [(x, other), (other, x)]:
            with pytest.raises(TypeError, match=fix) as e:
                compare(a, b)
            assert getattr(e.value, "code", None) == "vec_equality"


OPERATORS: list[Callable[[Any, Any], Any]] = [
    operator.add,
    operator.sub,
    operator.mul,
    operator.truediv,
    operator.floordiv,
    operator.mod,
    operator.matmul,
    operator.pow,
    operator.lt,
    operator.le,
    operator.gt,
    operator.ge,
]


@pytest.mark.parametrize("of", OPERATORS)
@pytest.mark.parametrize("other", [2, 0.5, np.arange(4), [1.0], None])
def test_an_operator_is_refused(of: Callable[[Any, Any], Any], other: Any) -> None:
    x = vec("integers")
    for a, b in [(x, other), (other, x), (x, x)]:
        with pytest.raises(TypeError, match=r"np\.asarray\(x\)") as e:
            of(a, b)
        assert getattr(e.value, "code", None) == "vec_operator"
    with pytest.raises(TypeError, match=r"list\(x\)"):
        of(vec("texts"), other)


def test_the_message_of_an_operator_shows_its_side() -> None:
    x = vec("doubles")
    with pytest.raises(TypeError, match=r"`np\.asarray\(x\) - \.\.\.`"):
        x - 1
    with pytest.raises(TypeError, match=r"`\.\.\. - np\.asarray\(x\)`"):
        1 - x


def test_an_array_computes() -> None:
    x = vec("doubles")
    assert list(np.asarray(x) * 2) == [1.0, -2.0, 6.5, 1.0]
    assert np.mean(x) == sum(x) / 4
    assert np.asarray(vec("integers")).dtype == np.int32
    assert list(np.array(x[::2])) == [0.5, 3.25]


def test_a_vec_is_not_called() -> None:
    with pytest.raises(TypeError):
        r8.Vec([1.0])  # ty: ignore[too-many-positional-arguments]


def test_a_long_vector() -> None:
    items = [random.Random(1).random() for _ in range(3)] * 30_000
    x = vec("doubles", items)
    assert plain(x[::-7]) == items[::-7]
    assert x == vec("doubles", np.array(items))
    assert repr(x).endswith("... 89,994 more])")
