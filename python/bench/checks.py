"""The checks of a GBM and a Wide20 in Python, with R8's semantics.

A double field holds a finite `float`, and an `int` converts; an integer field
holds an `int` of 32 bits, and a whole `float` converts; a `bool` is no number.
The dataclass with checks and attrs call them, and pydantic and msgspec call
those of an array and the rules.
"""

import re
from math import isfinite
from typing import Any

import numpy as np

INT_MAX = 2**31 - 1
OBJECTIVE = r"^(regression|binary|multiclass)$"
_objective = re.compile(OBJECTIVE).search


def fail(name: str, what: str) -> Any:
    raise ValueError(f"`{name}` {what}")


def fraction(name: str, x: Any) -> float:
    """A double above 0 and at most 1."""
    if type(x) is int:
        x = float(x)
    if type(x) is not float:
        fail(name, "is not a number")
    if not 0.0 < x <= 1.0:
        fail(name, "is not above 0 and at most 1")
    return x


def unit(name: str, x: Any) -> float:
    """A double from 0 to 1."""
    if type(x) is int:
        x = float(x)
    if type(x) is not float:
        fail(name, "is not a number")
    if not 0.0 <= x <= 1.0:
        fail(name, "is not from 0 to 1")
    return x


def integer(name: str, x: Any, low: int = -INT_MAX, high: int = INT_MAX) -> int:
    if type(x) is float and x.is_integer():
        x = int(x)
    if type(x) is not int:
        fail(name, "is not a whole number")
    if not low <= x <= high:
        fail(name, f"is not from {low} to {high}")
    return x


def objective(name: str, x: Any) -> str:
    if type(x) is not str:
        fail(name, "is not a string")
    if not _objective(x):
        fail(name, "does not match its pattern")
    return x


def logical(name: str, x: Any) -> bool:
    if type(x) is not bool:
        fail(name, "is not a bool")
    return x


def doubles_array(name: str, x: np.ndarray) -> np.ndarray:
    if x.ndim != 1 or x.dtype.kind not in "fi":
        fail(name, "is not an array of numbers of one dimension")
    if x.size and not (np.isfinite(x).all() and x.min() >= 0):
        fail(name, "holds a number that is not finite or is below 0")
    return x


def integers_array(name: str, x: np.ndarray) -> np.ndarray:
    if x.ndim != 1 or x.dtype.kind != "i":
        fail(name, "is not an array of integers of one dimension")
    if x.size and not (x.min() >= 1 and x.max() <= INT_MAX):
        fail(name, f"holds a number that is not from 1 to {INT_MAX}")
    return x


def doubles(name: str, x: Any) -> Any:
    """A vector of finite doubles of at least 0, a list or an array."""
    if type(x) is np.ndarray:
        return doubles_array(name, x)
    if type(x) is not list:
        fail(name, "is not a list")
    kinds = set(map(type, x))
    if not kinds <= {float, int}:
        fail(name, "holds an item that is not a number")
    if int in kinds:
        x = list(map(float, x))
    if x and not (all(map(isfinite, x)) and min(x) >= 0):
        fail(name, "holds a number that is not finite or is below 0")
    return x


def integers(name: str, x: Any) -> Any:
    """A vector of 32-bit integers of at least 1, a list or an array."""
    if type(x) is np.ndarray:
        return integers_array(name, x)
    if type(x) is not list:
        fail(name, "is not a list")
    kinds = set(map(type, x))
    if not kinds <= {int, float}:
        fail(name, "holds an item that is not a number")
    if float in kinds:
        x = [integer(name, i) for i in x]
    if x and not (min(x) >= 1 and max(x) <= INT_MAX):
        fail(name, f"holds a number that is not from 1 to {INT_MAX}")
    return x


def rules(objective: str, n_trees: int, num_class: Any, rounds: Any) -> None:
    """The two rules of a GBM."""
    if rounds is not None and not rounds < n_trees:
        fail("early_stopping_rounds", "is not below n_trees")
    if (objective == "multiclass") != (num_class is not None):
        fail("num_class", "is present exactly when the objective is multiclass")


def optional(check: Any) -> Any:
    return lambda name, x: None if x is None else check(name, x)


def from_1(name: str, x: Any) -> int:
    return integer(name, x, 1)


# The check of each field of a GBM, in declaration order.
GBM = {
    "learning_rate": fraction,
    "subsample": fraction,
    "colsample": fraction,
    "n_trees": from_1,
    "max_depth": lambda name, x: integer(name, x, 1, 32),
    "objective": objective,
    "num_class": optional(lambda name, x: integer(name, x, 2)),
    "early_stopping_rounds": optional(from_1),
    "seed": optional(integer),
    "verbose": logical,
    "weights": doubles,
    "feature_idx": integers,
}
WIDE = tuple(f"f{i}" for i in range(1, 21))
