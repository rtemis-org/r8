"""A dataclass without checks: the least that a value of Python costs."""

from dataclasses import dataclass, make_dataclass, replace

from checks import WIDE

NOTES = "Checks nothing."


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


GBMArray = GBM
Wide20 = make_dataclass(
    "Wide20", [(n, float, 0.1) for n in WIDE], slots=True, kw_only=True
)
USES = {"replace": replace}
WRITE = "x.n_trees = 200"
WRITE_WIDE = "w.f1 = 0.5"
COPY = "replace(x, n_trees=200)"
VALIDATE = None
