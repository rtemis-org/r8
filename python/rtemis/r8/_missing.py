"""The missing value of a column, of labels, of a `Vec`, and of a field."""

from numbers import Real
from typing import Any, Never, Self, TypeIs, final

from rtemis.r8 import _core


@final
class Missing:
    """The missing value of a column, of labels, of a `Vec`, or of a field, which prints
    as `missing`.

    `r8.is_missing(x)` tests for it. It equals itself alone, and a copy of it and a pickle
    are the object itself. An operator of arithmetic or of an order raises `TypeError`,
    and so does `r8.missing` as a condition. `None` in a field is an absent value; as an
    item of a column that is given, it is the missing value.
    """

    __module__ = "rtemis.r8"
    __slots__ = ()
    _object: Self | None = None

    def __new__(cls) -> Self:
        if cls._object is None:
            cls._object = super().__new__(cls)
        return cls._object

    def __repr__(self) -> str:
        return "missing"

    def __reduce__(self) -> str:
        """The name of the object in its module, by which a copy and a pickle give the
        object itself."""
        return "missing"

    def __bool__(self) -> Never:  # noqa: PLE0304
        _core.refuse_missing(None)


def _refusal(operator: str) -> Any:
    def refuse(*_: object) -> Never:
        _core.refuse_missing(operator)

    return refuse


# `==` and `hash()` are those of the object: `r8.missing` equals itself alone.
for _name, _operator in {
    "__lt__": "<",
    "__le__": "<=",
    "__gt__": ">",
    "__ge__": ">=",
    "__neg__": "-",
    "__pos__": "+",
    "__abs__": "abs()",
    "__invert__": "~",
    "__add__": "+",
    "__radd__": "+",
    "__sub__": "-",
    "__rsub__": "-",
    "__mul__": "*",
    "__rmul__": "*",
    "__truediv__": "/",
    "__rtruediv__": "/",
    "__floordiv__": "//",
    "__rfloordiv__": "//",
    "__mod__": "%",
    "__rmod__": "%",
    "__divmod__": "divmod()",
    "__rdivmod__": "divmod()",
    "__pow__": "**",
    "__rpow__": "**",
    "__matmul__": "@",
    "__rmatmul__": "@",
    "__lshift__": "<<",
    "__rlshift__": "<<",
    "__rshift__": ">>",
    "__rrshift__": ">>",
    "__and__": "&",
    "__rand__": "&",
    "__or__": "|",
    "__ror__": "|",
    "__xor__": "^",
    "__rxor__": "^",
}.items():
    setattr(Missing, _name, _refusal(_operator))

missing = Missing()


def is_missing(x: object) -> TypeIs[Missing]:
    """Whether the value `x` is missing: `r8.missing`, or a `NaN` of `float` or of `numpy`.

    A missing item of a column, of labels, or of a `Vec`, and a missing field of a single
    value, read as `r8.missing`, and so does a `NaN`::

        known = [v for v in visits["bmi"] if not r8.is_missing(v)]

    `None` and every other single value give `False`. A list, a tuple, an array, a `Vec`,
    and labels raise `TypeError`: the test is of one value.
    """
    several = isinstance(x, (list, tuple, _core.Vec, _core.Labels))
    if several or getattr(x, "ndim", 0):
        _core.refuse_missing_items(type(x).__name__)
    # `NaN` is the one number that differs from itself.
    return x is missing or (isinstance(x, Real) and bool(x != x))  # noqa: PLR0124


# A traceback and `help()` name the function by the module that exports it.
is_missing.__module__ = "rtemis.r8"
