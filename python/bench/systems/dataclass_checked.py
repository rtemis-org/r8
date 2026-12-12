"""A dataclass whose checks are written by hand (`checks.py`)."""

from dataclasses import dataclass, make_dataclass, replace
from typing import Any

import checks
from checks import WIDE

NOTES = (
    "Stops at the first problem. Keeps a list and an array as given. A checked write "
    "is the method `set()`; `x.n_trees = -1` is not checked."
)


@dataclass(slots=True, kw_only=True)
class GBM:
    learning_rate: float
    subsample: float
    colsample: float
    n_trees: int
    max_depth: int
    objective: str
    num_class: int | None = None
    early_stopping_rounds: int | None = None
    seed: int | None = None
    verbose: bool
    weights: list[float]
    feature_idx: list[int]

    def validate(self):
        for name, check in checks.GBM.items():
            value = getattr(self, name)
            held = check(name, value)
            if held is not value:
                setattr(self, name, held)
        checks.rules(
            self.objective, self.n_trees, self.num_class, self.early_stopping_rounds
        )

    __post_init__ = validate

    def set(self, name, value):
        held: dict[str, Any] = {
            "objective": self.objective,
            "n_trees": self.n_trees,
            "num_class": self.num_class,
            "early_stopping_rounds": self.early_stopping_rounds,
        }
        value = checks.GBM[name](name, value)
        if name in held:
            held[name] = value
            checks.rules(*held.values())
        setattr(self, name, value)


def _validate_wide(self):
    for name in WIDE:
        value = getattr(self, name)
        held = checks.unit(name, value)
        if held is not value:
            setattr(self, name, held)


def _set_wide(self, name, value):
    setattr(self, name, checks.unit(name, value))


GBMArray = GBM
Wide20 = make_dataclass(
    "Wide20",
    [(n, float, 0.1) for n in WIDE],
    slots=True,
    kw_only=True,
    namespace={"__post_init__": _validate_wide, "set": _set_wide},
)
USES = {"replace": replace}
WRITE = 'x.set("n_trees", 200)'
WRITE_WIDE = 'w.set("f1", 0.5)'
COPY = "replace(x, n_trees=200)"
VALIDATE = "x.validate()"
