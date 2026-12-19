"""msgspec: `convert()`, which checks; a constructor call checks the rules alone."""

from typing import Annotated

import checks
import numpy as np
from checks import INT_MAX, WIDE
from msgspec import Meta, Struct, convert, defstruct
from msgspec.structs import asdict

NOTES = (
    "Stops at the first problem. `GBM(...)` checks the rules and no field, and "
    "`x.n_trees = -1` checks nothing, so `construct`, `validate`, and `copy` make a "
    "dictionary and call `convert()` on it, which builds a new value, and no checked "
    "write in place exists. Copies a list and keeps an array as given. The rules and "
    "the checks of an array run in Python. Does not check a default."
)

Fraction = Annotated[float, Meta(gt=0, le=1)]
From1 = Annotated[int, Meta(ge=1, le=INT_MAX)]


class Scalars(Struct, kw_only=True, forbid_unknown_fields=True):
    learning_rate: Fraction
    subsample: Fraction
    colsample: Fraction
    n_trees: From1
    max_depth: Annotated[int, Meta(ge=1, le=32)]
    objective: Annotated[str, Meta(pattern=checks.OBJECTIVE)]
    num_class: Annotated[int, Meta(ge=2, le=INT_MAX)] | None = None
    early_stopping_rounds: From1 | None = None
    seed: Annotated[int, Meta(ge=-INT_MAX, le=INT_MAX)] | None = None
    verbose: bool

    def __post_init__(self):
        checks.rules(
            self.objective, self.n_trees, self.num_class, self.early_stopping_rounds
        )


class GBMList(Scalars, kw_only=True):
    # The greatest finite double as a bound refuses an infinity.
    weights: list[Annotated[float, Meta(ge=0, le=1.7976931348623157e308)]]
    feature_idx: list[From1]


class GBMNumpy(Scalars, kw_only=True):
    weights: np.ndarray
    feature_idx: np.ndarray

    def __post_init__(self):
        checks.doubles_array("weights", self.weights)
        checks.integers_array("feature_idx", self.feature_idx)
        Scalars.__post_init__(self)


WideStruct = defstruct(
    "Wide20",
    [(n, Annotated[float, Meta(ge=0, le=1)], 0.1) for n in WIDE],
    kw_only=True,
    forbid_unknown_fields=True,
)


def GBM(**fields):
    return convert(fields, GBMList)


def GBMArray(**fields):
    return convert(fields, GBMNumpy)


def Wide20(**fields):
    return convert(fields, WideStruct)


USES = {"convert": convert, "asdict": asdict}
# The call of `convert()` in place of a constructor's.
CALL = "convert(dict({}), T)"
CLASSES = {"GBM": GBMList, "GBMArray": GBMNumpy, "Wide20": WideStruct}
WRITE = None
WRITE_WIDE = None
COPY = "convert({**asdict(x), 'n_trees': 200}, T)"
VALIDATE = "convert(asdict(x), T)"
