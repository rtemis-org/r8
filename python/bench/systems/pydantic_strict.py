"""pydantic in strict mode, with assignment checked."""

from typing import Annotated, Any

import checks
import numpy as np
from checks import INT_MAX, WIDE
from pydantic import (
    AfterValidator,
    BaseModel,
    ConfigDict,
    Field,
    create_model,
    model_validator,
)

NOTES = (
    "Lists the problems of every field, and stops at the first rule broken, which it "
    "checks where every field is valid. Copies a list and keeps an array as given. The "
    "rules and the checks of an array run in Python. Does not check a default. "
    "`validate` and `copy` build a new model from the fields, since `model_copy()` "
    "checks nothing."
)

CONFIG = ConfigDict(
    strict=True,
    extra="forbid",
    validate_assignment=True,
    allow_inf_nan=False,
    arbitrary_types_allowed=True,
)
Fraction = Annotated[float, Field(gt=0, le=1)]
From1 = Annotated[int, Field(ge=1, le=INT_MAX)]


class Scalars(BaseModel):
    model_config = CONFIG
    learning_rate: Fraction
    subsample: Fraction
    colsample: Fraction
    n_trees: From1
    max_depth: Annotated[int, Field(ge=1, le=32)]
    objective: Annotated[str, Field(pattern=checks.OBJECTIVE)]
    num_class: Annotated[int, Field(ge=2, le=INT_MAX)] | None = None
    early_stopping_rounds: From1 | None = None
    seed: Annotated[int, Field(ge=-INT_MAX, le=INT_MAX)] | None = None
    verbose: bool

    @model_validator(mode="after")
    def rules(self):
        checks.rules(
            self.objective, self.n_trees, self.num_class, self.early_stopping_rounds
        )
        return self


class GBM(Scalars):
    weights: list[Annotated[float, Field(ge=0)]]
    feature_idx: list[From1]


class GBMArray(Scalars):
    weights: Annotated[
        np.ndarray, AfterValidator(lambda x: checks.doubles_array("weights", x))
    ]
    feature_idx: Annotated[
        np.ndarray, AfterValidator(lambda x: checks.integers_array("feature_idx", x))
    ]


_wide: dict[str, Any] = {n: (Annotated[float, Field(ge=0, le=1)], 0.1) for n in WIDE}
Wide20 = create_model("Wide20", __config__=CONFIG, **_wide)
USES = {}
WRITE = "x.n_trees = 200"
WRITE_WIDE = "w.f1 = 0.5"
COPY = "GBM(**{**x.__dict__, 'n_trees': 200})"
VALIDATE = "GBM.model_validate(x.__dict__)"
