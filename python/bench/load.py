"""The systems of the benchmark, by name, and the values that each is given."""

import importlib
from types import SimpleNamespace
from typing import Any

import numpy as np

# The module of each system in `systems/`.
SYSTEMS = {
    "dataclass, no checks": "dataclass_plain",
    "dataclass, checks by hand": "dataclass_checked",
    "attrs": "attrs_checked",
    "pydantic": "pydantic_strict",
    "msgspec": "msgspec_convert",
    "R8": "r8",
}
SCALARS: dict[str, Any] = {
    "learning_rate": 0.1,
    "subsample": 0.8,
    "colsample": 0.9,
    "n_trees": 500,
    "max_depth": 6,
    "objective": "multiclass",
    "num_class": 3,
    "early_stopping_rounds": 20,
    "seed": 2026,
    "verbose": False,
}
# The forms of a GBM's vectors.
FORMS = ("list", "float64+int32", "float64+int64")


def vectors(form: str, n: int) -> dict:
    """The weights and the feature indices of a GBM, `n` of each."""
    weights = [0.5 + i / n for i in range(n)]
    index = list(range(1, n + 1))
    if form != "list":
        weights = np.array(weights)
        index = np.array(index, dtype=form.split("+")[1])
    return {"weights": weights, "feature_idx": index}


def load(name: str) -> SimpleNamespace:
    """The types and the statements of the system `name`."""
    m = importlib.import_module(f"systems.{SYSTEMS[name]}")
    s = SimpleNamespace(**{k: v for k, v in vars(m).items() if not k.startswith("_")})
    s.CALL = getattr(m, "CALL", "T({})")
    s.CLASSES = getattr(m, "CLASSES", None) or {
        k: getattr(s, k) for k in ("GBM", "GBMArray", "Wide20")
    }
    return s
