"""A value of a struct: its construction, its fields, its changed copy, its equality,
and the messages of what a call converts."""

import copy
import inspect
import logging
import pickle
import subprocess
import sys
from datetime import UTC, date, datetime, timedelta, timezone
from types import GenericAlias
from typing import Any
from zoneinfo import ZoneInfo

import numpy as np
import pytest

from rtemis import r8


class Kernel(r8.Struct, namespace="value_test"):
    name: str = r8.type_character(values=["rbf", "linear"])
    gamma: float = r8.field(r8.type_double(min=0), default=1)


class GBM(
    r8.Struct,
    namespace="value_test",
    rules=r8.rule("learning_rate <= 0.5", when="n_trees > 1000", id="RATE"),
):
    n_trees: int = r8.field(r8.type_integer(min=1), default=100)
    learning_rate: float = r8.type_double(exclusive_min=0)
    weights: r8.Vec[float] | None = r8.field(
        r8.optional(r8.type_vec(r8.type_double(min=0))), default=None
    )
    kernel: Kernel | None = r8.field(r8.optional(Kernel), default=None)
    lambda_: float = r8.field(r8.type_double(), default=0)


class Scalars(r8.Struct, namespace="value_test"):
    logical: bool = r8.type_logical()
    integer: int = r8.type_integer()
    position: int = r8.type_position()
    double: float | r8.Missing = r8.type_double(allow_missing=True)
    text: str = r8.type_character()
    raw: bytes = r8.type_raw()
    day: date = r8.type_date()
    civil: datetime = r8.type_civil_datetime()
    zoned: datetime = r8.type_posixct(zone="America/New_York")
    unset: datetime = r8.type_posixct()


class Vectors(r8.Struct, namespace="value_test"):
    logicals: r8.Vec[bool] = r8.type_vec(r8.type_logical())
    texts: r8.Vec[str] = r8.type_vec(r8.type_character())
    days: r8.Vec[date] = r8.type_vec(r8.type_date())
    nested: r8.Vec[r8.Vec[float]] = r8.type_vec(r8.type_vec(r8.type_double()))
    kernels: r8.Vec[Kernel] = r8.type_vec(Kernel)


# The classes without their signatures, for the calls that a type checker reports: an
# array or a list for an optional vector, and the calls that R8 refuses.
gbm: Any = GBM
scalars: Any = Scalars
vectors: Any = Vectors

SCALARS: dict[str, Any] = {
    "logical": True,
    "integer": -2147483647,
    "position": 0,
    "double": 0.1,
    "text": "é\n",
    "raw": b"\x00\xff",
    "day": date(2026, 12, 25),
    "civil": datetime(2026, 12, 25, 1, 2, 3, 4),
    "zoned": datetime(2026, 7, 1, 12, tzinfo=ZoneInfo("America/New_York")),
    "unset": datetime(2026, 7, 1, 12, tzinfo=UTC),
}

VECTORS: dict[str, Any] = {
    "logicals": [True, False],
    "texts": ["a", ""],
    "days": [date(1, 1, 1), date(9999, 12, 31)],
    "nested": [[1.0], [], [2.0, 3.0]],
    "kernels": [Kernel(name="rbf")],
}


def refused(call: Any) -> r8.ValidationError:
    with pytest.raises(r8.ValidationError) as e:
        call()
    return e.value


def test_a_call_makes_a_value_with_its_defaults() -> None:
    x = gbm(learning_rate=0.1)
    assert isinstance(x, GBM) and isinstance(x, r8.Struct)
    assert (x.n_trees, x.learning_rate, x.weights, x.kernel) == (100, 0.1, None, None)
    assert (
        repr(x)
        == "GBM(n_trees=100, learning_rate=0.1, weights=None, kernel=None, lambda_=0.0)"
    )


def test_each_scalar_reads_as_it_was_given() -> None:
    x = scalars(**SCALARS)
    for name, given in SCALARS.items():
        read = getattr(x, name)
        assert read == given and type(read) is type(given), name
    assert str(x.zoned.tzinfo) == "America/New_York"
    assert eval(repr(x.text)) == "é\n"


@pytest.mark.parametrize("given", [float("nan"), float("inf"), float("-inf"), -0.0])
def test_a_double_of_no_ordinary_number(given: float) -> None:
    assert repr(scalars(**{**SCALARS, "double": given}).double) == repr(given)


class Dose(r8.Struct, namespace="value_test"):
    amount: float = r8.type_double(min=0, exclusive_max=float("inf"))


@pytest.mark.parametrize(
    ("given", "code"), [(float("nan"), "nan_value"), (float("inf"), "above_max")]
)
def test_a_double_that_its_type_refuses(given: float, code: str) -> None:
    with pytest.raises(r8.ValidationError) as e:
        Dose(amount=given)
    assert [p["code"] for p in e.value.problems] == [code]


def test_each_vector_reads_as_a_vec() -> None:
    x = vectors(**VECTORS)
    for name in ("logicals", "texts", "days", "kernels"):
        read = getattr(x, name)
        assert type(read) is r8.Vec and list(read) == VECTORS[name], name
    assert [list(v) for v in x.nested] == VECTORS["nested"]
    assert repr(x.nested) == "Vec([Vec([1.0]), Vec([]), Vec([2.0, 3.0])])"
    assert list(x.nested[1:][1]) == [2.0, 3.0]
    assert vectors(**{name: getattr(x, name) for name in VECTORS}) == x
    # A range of the items of another value.
    assert len(copy.replace(x, nested=x.nested[1:]).nested) == 2


def test_no_array_holds_a_vector_of_vectors() -> None:
    x = vectors(**VECTORS)
    with pytest.raises(BufferError, match=r"list\(column\)"):
        memoryview(x.nested)


def test_a_long_vec_shows_its_first_items() -> None:
    x = gbm(learning_rate=0.1, weights=[1.0] * 1000)
    assert repr(x.weights) == "Vec([1.0, 1.0, 1.0, 1.0, 1.0, 1.0, ... 994 more])"


def test_a_vector_shares_its_cells() -> None:
    x = gbm(learning_rate=0.1, weights=np.arange(4.0))
    y = gbm(learning_rate=0.2, weights=x.weights)
    a, b = np.asarray(x.weights), np.asarray(y.weights)
    assert np.shares_memory(a, b) and not a.flags.writeable


def test_an_array_that_changes_leaves_the_value() -> None:
    given = np.arange(3.0)
    x = gbm(learning_rate=0.1, weights=given)
    given[0] = 9
    assert x.weights is not None and x.weights[0] == 0


def test_a_value_within_a_value() -> None:
    kernel = Kernel(name="rbf")
    x = gbm(learning_rate=0.1, kernel=kernel)
    assert x.kernel == kernel and type(x.kernel) is Kernel
    del kernel
    assert x.kernel is not None and x.kernel.gamma == 1


@pytest.mark.parametrize(
    ("members", "code", "path"),
    [
        ({"n_trees": 0}, "below_min", "/n_trees"),
        ({"n_trees": 2.5}, "not_integer", "/n_trees"),
        ({"n_trees": 2**70}, "out_of_range", "/n_trees"),
        ({"n_trees": True}, "type_mismatch", "/n_trees"),
        ({"n_trees": None}, "missing_value", "/n_trees"),
        ({"learning_rate": "0.1"}, "type_mismatch", "/learning_rate"),
        ({"weights": [1.0, "a"]}, "type_mismatch", "/weights/1"),
        ({"weights": [1.0, -1]}, "below_min", "/weights/1"),
        ({"weights": 1.0}, "type_mismatch", "/weights"),
        ({"kernel": {"name": "rbf"}}, "type_mismatch", "/kernel"),
        ({"kernel": gbm(learning_rate=1)}, "type_mismatch", "/kernel"),
        ({"kernel": object()}, "type_mismatch", "/kernel"),
        ({"n_tree": 3}, "unknown_field", "/n_tree"),
        ({"lambda_": 1, "lambda": 1}, "unknown_field", "/lambda_"),
    ],
)
def test_a_refused_field(members: dict[str, Any], code: str, path: str) -> None:
    e = refused(lambda: gbm(**{"learning_rate": 0.1, **members}))
    assert [(p["code"], p["path"]) for p in e.problems] == [(code, path)]
    assert e.code == code and "value_test::GBM" in str(e)
    # A changed copy refuses the same.
    x = gbm(learning_rate=0.1)
    e = refused(lambda: copy.replace(x, **members))
    assert [(p["code"], p["path"]) for p in e.problems] == [(code, path)]


def test_every_problem_is_stated() -> None:
    e = refused(lambda: gbm(n_trees=0, foo=1))
    assert {p["code"] for p in e.problems} == {
        "below_min",
        "unknown_field",
        "missing_field",
    }
    assert isinstance(e, r8.Error) and isinstance(e, ValueError)


def test_a_rule_of_the_class() -> None:
    e = refused(lambda: gbm(n_trees=2000, learning_rate=0.6))
    assert e.problems[0]["rule"] == "RATE"
    assert "n_trees = 2000" in str(e)
    x = gbm(n_trees=2000, learning_rate=0.5)
    assert refused(lambda: copy.replace(x, learning_rate=1)).code == "rule_violation"
    assert copy.replace(x, learning_rate=1, n_trees=5).learning_rate == 1


def test_an_object_that_holds_itself_is_refused() -> None:
    weights: list[Any] = []
    weights.append(weights)
    assert refused(lambda: gbm(learning_rate=0.1, weights=weights)).code == "too_deep"


def test_a_field_named_by_a_keyword() -> None:
    by_name: dict[str, Any] = {"lambda": 2.0}
    assert gbm(learning_rate=0.1, **by_name) == gbm(learning_rate=0.1, lambda_=2.0)


def test_a_call_that_names_no_field() -> None:
    with pytest.raises(TypeError, match=r"write `GBM\(n_trees=\.\.\., ") as e:
        gbm(3, 0.1)
    assert getattr(e.value, "code", None) == "fields_unnamed"
    with pytest.raises(TypeError, match="class_undeclared"):
        r8.Struct()


def test_a_value_never_changes() -> None:
    x: Any = gbm(learning_rate=0.1)
    with pytest.raises(AttributeError, match=r"copy\.replace\(x, n_trees=\.\.\.\)"):
        x.n_trees = 3
    with pytest.raises(AttributeError, match="value_immutable"):
        del x.lambda_
    with pytest.raises(AttributeError):
        x.other = 3
    assert not hasattr(x, "__dict__")
    assert copy.copy(x) is x and copy.deepcopy(x) is x


def test_a_changed_copy() -> None:
    x = gbm(learning_rate=0.1, weights=[1.0, 2.0])
    y = copy.replace(x, learning_rate=0.2)
    assert (x.learning_rate, y.learning_rate) == (0.1, 0.2)
    assert np.shares_memory(np.asarray(x.weights), np.asarray(y.weights))
    assert copy.replace(x) == x
    assert copy.replace(x, weights=None).weights is None


def test_equality() -> None:
    x = gbm(learning_rate=0.1, weights=[1.0])
    assert x == gbm(learning_rate=0.1, weights=np.array([1.0]))
    assert x != gbm(learning_rate=0.2, weights=[1.0])
    assert x != Kernel(name="rbf") and x != 3
    with pytest.raises(TypeError, match="unhashable"):
        hash(x)
    with pytest.raises(TypeError, match="pickle"):
        pickle.dumps(x)


def test_the_signature_of_a_class() -> None:
    parts = inspect.signature(GBM).parameters
    assert list(parts) == ["n_trees", "learning_rate", "weights", "kernel", "lambda_"]
    assert parts["n_trees"].default == 100 and parts["weights"].default is None
    assert parts["learning_rate"].default is inspect.Parameter.empty
    assert parts["n_trees"].annotation is int


def test_a_numpy_number_is_one_value(capsys: pytest.CaptureFixture[str]) -> None:
    x = gbm(learning_rate=np.float32(0.5), n_trees=np.arange(5)[3])
    assert (x.learning_rate, x.n_trees) == (0.5, 3)
    assert type(x.n_trees) is int
    assert capsys.readouterr().err == ""


def declare_inner(minimum: int) -> Any:
    class Inner(r8.Struct, namespace="value_test"):
        a: int = r8.type_integer(min=minimum)

    return Inner


def test_a_value_keeps_the_type_that_checked_it() -> None:
    first = declare_inner(0)
    x = first(a=1)
    same = declare_inner(0)
    assert isinstance(x, same) and x == same(a=1)
    assert copy.replace(x, a=2).a == 2
    later = declare_inner(5)
    assert not isinstance(x, later) and x != later(a=5)
    assert x.a == 1 and repr(x) == "Inner(a=1)"
    assert refused(lambda: later(a=1)).code == "below_min"


def test_an_annotation_of_an_earlier_class_is_refused() -> None:
    first = declare_inner(0)
    declare_inner(5)
    for annotation, ty in [
        (first, first),
        (first | None, r8.optional(first)),
        (GenericAlias(r8.Vec, first), r8.type_vec(first)),
    ]:
        body = {"__module__": __name__, "__annotations__": {"a": annotation}, "a": ty}
        if ty is first:
            del body["a"]
        with pytest.raises(r8.DeclarationError, match="class_outdated"):
            type(r8.Struct)("Outer", (r8.Struct,), body, namespace="value_test")


class Handler(logging.Handler):
    def __init__(self) -> None:
        super().__init__()
        self.records: list[logging.LogRecord] = []

    def emit(self, record: logging.LogRecord) -> None:
        self.records.append(record)


def test_a_change_of_form_is_one_record_of_the_logger() -> None:
    logger, handler = logging.getLogger("rtemis.r8"), Handler()
    logger.addHandler(handler)
    logger.setLevel(logging.INFO)
    try:
        gbm(learning_rate=1, weights=np.arange(3), n_trees=5.0)
        gbm(learning_rate=1, weights=[1, 2.5])
        gbm(learning_rate=0.1)
    finally:
        logger.removeHandler(handler)
        logger.setLevel(logging.NOTSET)
    first, *others = handler.records
    changes = getattr(first, "r8_changes", None)
    assert changes == [
        {"code": "stored_as_integer", "path": "/n_trees", "count": 1},
        {"code": "stored_as_double", "path": "/weights", "count": 3},
    ]
    assert first.levelno == logging.INFO and "value_test::GBM" in first.getMessage()
    assert len(others) == 0, [r.getMessage() for r in others]


SCRIPT = """
import logging, sys
from rtemis import r8

class A(r8.Struct, namespace="demo"):
    n: int = r8.type_integer()
    x: r8.Vec[float] = r8.type_vec(r8.type_double())

{before}
A(n=1.0, x=[1.0])
A(n=2.0, x=[1.0])
"""


@pytest.mark.parametrize(
    ("before", "count"),
    [
        ("", 1),
        ("logging.getLogger('rtemis.r8').setLevel(logging.WARNING)", 0),
        ("logging.basicConfig(level=logging.INFO)", 2),
        ("logging.basicConfig()", 0),
    ],
)
def test_a_script_without_a_handler_prints_each_change_once(
    before: str, count: int
) -> None:
    code = SCRIPT.format(before=before)
    run = subprocess.run(
        [sys.executable, "-c", code], capture_output=True, text=True, check=True
    )
    assert run.stderr.count("stored_as_integer") == count, run.stderr


def test_an_instant_of_another_zone() -> None:
    given = datetime(2026, 7, 1, 12, tzinfo=timezone(timedelta(hours=2)))
    assert refused(lambda: scalars(**{**SCALARS, "zoned": given})).problems


@pytest.mark.parametrize("zone", ["Asia/Tokyo", "UTC", None])
def test_the_suggested_call_gives_a_date_time_the_zone(zone: str | None) -> None:
    class Slot(r8.Struct, namespace="test"):
        at: r8.Vec[datetime] = r8.type_vec(r8.type_posixct(zone=zone))

    t = datetime(2026, 1, 1, tzinfo=ZoneInfo("Europe/Athens"))
    text = str(refused(lambda: Slot(at=[t])))
    code = text.split("for a date-time `t`, `")[1].split("`")[0]
    names = {"t": t, "ZoneInfo": ZoneInfo, "timezone": timezone}
    given = eval(code, names)
    assert given == t and list(Slot(at=[given]).at) == [given], text
