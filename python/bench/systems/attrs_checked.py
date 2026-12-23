"""attrs: converters and validators, at construction and at assignment."""

import attrs
import checks
from attrs import define, evolve, field, make_class, setters, validators
from checks import INT_MAX, WIDE

NOTES = (
    "Stops at the first problem. Keeps a list and an array as given. The vectors are "
    "checked by `checks.py`, whole, which is faster than `deep_iterable()`."
)


def as_double(x):
    return float(x) if type(x) is int else x


def as_integer(x):
    return int(x) if type(x) is float and x.is_integer() else x


def of(kind):
    """A value of the class `kind`, and not of a subclass, as `bool` of `int`."""

    def check(instance, attribute, value):
        if type(value) is not kind:
            raise TypeError(f"`{attribute.name}` is not of the class `{kind.__name__}`")

    return check


def rules(instance, attribute, value):
    """The rules, with the field `attribute` as `value`."""
    held = {
        "objective": instance.objective,
        "n_trees": instance.n_trees,
        "num_class": instance.num_class,
        "early_stopping_rounds": instance.early_stopping_rounds,
    }
    if attribute.name in held:
        held[attribute.name] = value
        checks.rules(*held.values())
    return value


gt, ge, le = validators.gt, validators.ge, validators.le


def fraction():
    return field(converter=as_double, validator=[of(float), gt(0), le(1)])


def integer(low, high=INT_MAX, **default):
    check = [of(int), ge(low), le(high)]
    if default:
        check = validators.optional(check)
    return field(converter=as_integer, validator=check, **default)


def whole(check):
    """The converter that is the check `check` of a whole vector."""

    def convert(x, f):
        return check(f.name, x)

    return attrs.Converter(convert, takes_field=True)


@define(kw_only=True, on_setattr=[setters.convert, setters.validate, rules])
class GBM:
    learning_rate: float = fraction()
    subsample: float = fraction()
    colsample: float = fraction()
    n_trees: int = integer(1)
    max_depth: int = integer(1, 32)
    objective: str = field(validator=[of(str), validators.matches_re(checks.OBJECTIVE)])
    num_class: int | None = integer(2, default=None)
    early_stopping_rounds: int | None = integer(1, default=None)
    seed: int | None = integer(-INT_MAX, default=None)
    verbose: bool = field(validator=of(bool))
    weights: list[float] = field(converter=whole(checks.doubles))
    feature_idx: list[int] = field(converter=whole(checks.integers))

    def __attrs_post_init__(self):
        checks.rules(
            self.objective, self.n_trees, self.num_class, self.early_stopping_rounds
        )


def validate(x):
    attrs.validate(x)
    checks.doubles("weights", x.weights)
    checks.integers("feature_idx", x.feature_idx)
    x.__attrs_post_init__()


GBMArray = GBM
Wide20 = make_class(
    "Wide20",
    {
        n: field(default=0.1, converter=as_double, validator=[of(float), ge(0), le(1)])
        for n in WIDE
    },
    kw_only=True,
    slots=True,
    on_setattr=[setters.convert, setters.validate],
)
USES = {"evolve": evolve, "validate": validate}
WRITE = "x.n_trees = 200"
WRITE_WIDE = "w.f1 = 0.5"
COPY = "evolve(x, n_trees=200)"
VALIDATE = "validate(x)"
