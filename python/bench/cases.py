"""What each system accepts: one change of a valid GBM a case, and R8's answer.

The benchmark prints the cases in which a system differs from R8, beside its
timings. `python cases.py` prints them alone.
"""

import numpy as np
from load import SCALARS, SYSTEMS, load, vectors

NAN, INF = float("nan"), float("inf")
MASKED = np.ma.array([1.0, 2.0], mask=[True, False])
# The case, the fields that it changes, and whether R8 accepts the value.
CASES = [
    ("a valid value", {}, True),
    ("an int for a double", {"learning_rate": 1}, True),
    ("a bool for a double", {"learning_rate": True}, False),
    ("a str for a double", {"learning_rate": "0.1"}, False),
    ("a double at its open bound", {"learning_rate": 0.0}, False),
    ("a double above its bound", {"learning_rate": 1.5}, False),
    ("NaN", {"learning_rate": NAN}, False),
    ("a whole float for an integer", {"n_trees": 500.0}, True),
    ("a fraction for an integer", {"n_trees": 500.5}, False),
    ("a bool for an integer", {"seed": True}, False),
    ("a str for an integer", {"n_trees": "500"}, False),
    ("an integer below its bound", {"max_depth": 0}, False),
    ("an integer above its bound", {"max_depth": 33}, False),
    ("an integer beyond 32 bits", {"seed": 2**31}, False),
    ("None for a required field", {"n_trees": None}, False),
    ("None for an option", {"seed": None}, True),
    ("a string outside its pattern", {"objective": "ranking"}, False),
    (
        "a string whose pattern a newline follows",
        {"objective": "regression\n", "num_class": None},
        False,
    ),
    ("an int for a bool", {"verbose": 0}, False),
    ("an empty vector", {"weights": []}, True),
    ("ints in a vector of doubles", {"weights": [1, 2]}, True),
    ("an int that a double holds", {"weights": [2**54]}, True),
    ("an int that no double holds", {"weights": [2**53 + 1]}, False),
    ("an infinity in a vector", {"weights": [1.0, INF]}, False),
    ("a number below its bound in a vector", {"weights": [1.0, -1.0]}, False),
    ("a str in a vector", {"weights": [1.0, "2"]}, False),
    ("None in a vector", {"weights": [1.0, None]}, False),
    ("whole floats in a vector of integers", {"feature_idx": [1.0, 2.0]}, True),
    ("the first rule broken", {"early_stopping_rounds": 500}, False),
    ("the second rule broken", {"num_class": None}, False),
    ("an unknown field", {"trees": 5}, False),
]
ARRAYS = [
    ("arrays", {}, True),
    ("arrays: NaN", {"weights": np.array([1.0, NAN])}, False),
    ("arrays: below the bound", {"weights": np.array([1.0, -1.0])}, False),
    ("arrays: integers below the bound", {"feature_idx": np.array([0, 1])}, False),
    ("arrays: beyond 32 bits", {"feature_idx": np.array([1, 2**31])}, False),
    (
        "arrays: the least integer of 32 bits",
        {"feature_idx": np.array([-(2**31)], "i4")},
        False,
    ),
    ("arrays: two dimensions", {"weights": np.ones((2, 2))}, False),
    ("arrays: a masked cell", {"weights": MASKED}, False),
]


def accepts(f, *args, **kwargs) -> bool:
    try:
        f(*args, **kwargs)
    except Exception:  # noqa: BLE001 (each library raises a class of its own)
        return False
    return True


def differences(name: str) -> list[str]:
    """The cases in which the system `name` differs from R8."""
    s = load(name)
    out = []
    for form, make, cases in (("list", s.GBM, CASES), (None, s.GBMArray, ARRAYS)):
        valid = SCALARS | vectors(form or "float64+int64", 3)
        for case, change, accepted in cases:
            got = accepts(make, **(valid | change))
            if got != accepted:
                out.append(f"{'accepts' if got else 'refuses'} {case}")
    valid = SCALARS | vectors("list", 3)
    x = s.GBM(**valid)
    if accepts(setattr, x, "n_trees", -1):
        out.append("accepts `x.n_trees = -1`")
    x = s.GBM(**valid)
    if accepts(setattr, x, "n_trees", 10):
        out.append("accepts `x.n_trees = 10`, which breaks a rule")
    elif x.n_trees == 10:
        out.append("refuses `x.n_trees = 10`, which breaks a rule, and keeps the 10")
    x = s.GBM(**valid)
    if accepts(lambda: x.weights.append(-1.0)):
        out.append("accepts `x.weights.append(-1.0)`")
    given = SCALARS | vectors("list", 3)
    x = s.GBM(**given)
    given["weights"].append(-1.0)
    if len(x.weights) != 3:
        out.append("changes with the list that it was given")
    given = SCALARS | vectors("float64+int32", 3)
    x = s.GBMArray(**given)
    given["weights"][0] = -1.0
    if x.weights[0] < 0:
        out.append("changes with the array that it was given")
    return out


if __name__ == "__main__":
    for name in SYSTEMS:
        print(name)
        for d in differences(name):
            print("   ", d)
