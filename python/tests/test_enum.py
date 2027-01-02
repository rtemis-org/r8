"""An enum: its class statement, the values of its variants, a field that takes them,
and what each refuses."""

import copy
import inspect
import sys
import types
from collections.abc import Callable, Iterator
from pathlib import Path
from typing import Any, final

import pytest

from rtemis import r8


class Region(r8.Struct, namespace="enum_test"):
    start: int = r8.type_integer(min=0)
    end: int = r8.type_integer(min=0)


class Kernel(r8.Enum, namespace="enum_test", description="A kernel"):
    @final
    class Linear(r8.Variant): ...

    @final
    class Rbf(r8.Variant, description="Radial", rules=r8.rule(t"gamma < 10", id="G")):
        gamma: float = r8.field(r8.type_double(exclusive_min=0), default=1.0)

    type Value = Linear | Rbf


class Place(r8.Enum, namespace="enum_test"):
    @final
    class Nowhere(r8.Variant): ...

    Within = Region
    type Value = Nowhere | Region


class Svm(r8.Struct, namespace="enum_test"):
    cost: float = r8.type_double(min=0)
    kernel: Kernel.Value = r8.field(default=Kernel.Linear())
    place: Place.Value | None


@pytest.fixture
def module() -> Iterator[types.ModuleType]:
    """A module of a script, which belongs to no package."""
    m = types.ModuleType("script_of_enum_test")
    vars(m).update(r8=r8, Region=Region)
    sys.modules[m.__name__] = m
    yield m
    del sys.modules[m.__name__]


def raised(kind: type[Exception], code: str, f: Callable[..., Any], *a: Any) -> str:
    with pytest.raises(kind, match=code) as e:
        f(*a)
    return str(e.value)


def refused(module: types.ModuleType, code: str, statement: str) -> str:
    return raised(r8.DeclarationError, code, exec, statement, vars(module))


def test_a_variant_makes_a_value_of_the_enum() -> None:
    k = Kernel.Rbf(gamma=0.5)
    assert repr(k) == "Kernel.Rbf(gamma=0.5)" and k.gamma == 0.5
    assert repr(Kernel.Linear()) == "Kernel.Linear()"
    assert Kernel.Rbf() == Kernel.Rbf(gamma=1.0) != k
    assert Kernel.Linear() == Kernel.Linear() != k
    assert isinstance(k, Kernel) and isinstance(k, Kernel.Rbf)
    assert not isinstance(k, Kernel.Linear) and not isinstance(k, Place)
    assert isinstance(k, r8.Variant) and not isinstance(k, r8.Struct)
    assert issubclass(Kernel.Rbf, Kernel) and issubclass(Kernel, r8.Enum)
    with pytest.raises(TypeError):
        isinstance(k, Kernel.Value)  # type: ignore[arg-type]


def test_a_match_statement_reads_a_variant() -> None:
    def gamma(k: Kernel.Value) -> float | None:
        match k:
            case Kernel.Linear():
                return None
            case Kernel.Rbf(gamma=gamma):
                return gamma

    assert gamma(Kernel.Rbf(gamma=2)) == 2.0 and gamma(Kernel.Linear()) is None


def test_a_value_is_checked_and_does_not_change() -> None:
    text = raised(r8.ValidationError, "below_min", lambda: Kernel.Rbf(gamma=0))
    assert "Kernel" in text and "Rbf" in text
    assert "`G`" in raised(
        r8.ValidationError, "rule_violation", lambda: Kernel.Rbf(gamma=11)
    )
    k = Kernel.Rbf(gamma=0.5)
    assert copy.replace(k, gamma=2) == Kernel.Rbf(gamma=2)
    raised(r8.ValidationError, "below_min", lambda: copy.replace(k, gamma=-1))
    text = raised(AttributeError, "value_immutable", setattr, k, "gamma", 1.0)
    assert "`Kernel.Rbf`" in text
    text = raised(TypeError, "fields_unnamed", Kernel.Rbf, 1.0)
    assert "write `Kernel.Rbf(gamma=...)`" in text
    for variant in (Kernel.Linear, Kernel.Rbf):
        raised(r8.ValidationError, "unknown_field", lambda v=variant: v(sigma=1))


def test_a_variant_of_an_enum_without_fields_takes_none(
    module: types.ModuleType,
) -> None:
    code = """
class Side(r8.Enum, namespace="enum_test"):
    class Left(r8.Variant): ...
    class Right(r8.Variant): ...
    type Value = Left | Right
"""
    exec(code, vars(module))  # noqa: S102
    left = vars(module)["Side"].Left
    assert repr(left()) == "Side.Left()" and left() != vars(module)["Side"].Right()
    raised(r8.ValidationError, "unknown_field", lambda: left(x=1))


def test_a_field_takes_each_variant() -> None:
    svm = Svm(cost=1)  # ty: ignore[missing-argument]
    assert svm.kernel == Kernel.Linear() and svm.place is None
    svm = copy.replace(svm, kernel=Kernel.Rbf(gamma=3))
    assert repr(svm) == "Svm(cost=1.0, kernel=Kernel.Rbf(gamma=3.0), place=None)"
    assert type(svm.kernel) is Kernel.Rbf
    raised(r8.ValidationError, "type_mismatch", lambda: Svm(cost=1, kernel=1))  # type: ignore
    text = raised(
        r8.ValidationError,
        "type_mismatch",
        lambda: Svm(cost=1, kernel=Region(start=1, end=2)),  # type: ignore
    )
    assert "enum_test::Kernel" in text


def test_a_newtype_variant_is_its_struct() -> None:
    region = Region(start=1, end=2)
    assert Place.Within is Region and isinstance(region, Place)
    svm = Svm(cost=1, place=region)
    assert type(svm.place) is Region and svm.place == region
    assert Svm(cost=1, place=Place.Nowhere()) != svm
    assert Svm(cost=1, place=svm.place) == svm


def test_a_vector_holds_values_of_an_enum(module: types.ModuleType) -> None:
    vars(module).update(Kernel=Kernel, Place=Place)
    code = """
class Grid(r8.Struct, namespace="enum_test"):
    kernels: r8.Vec[Kernel.Value] = r8.type_vec(Kernel)
    places: r8.Vec[Place.Value] = r8.type_vec(Place)
"""
    exec(code, vars(module))  # noqa: S102
    kernels = [Kernel.Linear(), Kernel.Rbf(gamma=2)]
    places = [Region(start=0, end=1), Place.Nowhere()]
    grid = vars(module)["Grid"](kernels=kernels, places=places)
    assert list(grid.kernels) == kernels and list(grid.places) == places


def test_a_file_holds_a_variant(tmp_path: Path) -> None:
    svm = Svm(cost=1, kernel=Kernel.Rbf(gamma=0.5), place=Region(start=1, end=2))
    for x in (Kernel.Linear(), Kernel.Rbf(gamma=0.5), svm):
        r8.write(x, tmp_path / "x.r8d", overwrite=True)
        back = r8.read(tmp_path / "x.r8d")
        assert type(back) is type(x) and back == x


@pytest.mark.parametrize(
    "annotation", ["Kernel", "Kernel.Rbf", "Kernel.Linear | Kernel.Rbf"]
)
def test_an_annotation_names_value(module: types.ModuleType, annotation: str) -> None:
    vars(module)["Kernel"] = Kernel
    code = f"""
class A(r8.Struct, namespace="enum_test"):
    k: {annotation}
"""
    text = refused(module, "field_annotation", code)
    assert "The annotation of `A.k` must be `Kernel.Value`, not `" in text


ENUM = """
class A(r8.Enum, namespace="enum_test"{header}):
    class X(r8.Variant): ...
    class Y(r8.Variant):
        a: int = r8.type_integer()
    {value}
"""


@pytest.mark.parametrize(
    ("value", "said"),
    [
        ("", "must state `Value`"),
        ("type Value = X", "must be the union of all"),
        ("type Value = X | Y | Region", "must be the union of all"),
        ("type Value = X | Z", "must be the union of all"),
        ("Value = 1", "must be the union of all"),
    ],
)
def test_value_is_the_union_of_the_variants(
    module: types.ModuleType, value: str, said: str
) -> None:
    text = refused(module, "enum_union", ENUM.format(header="", value=value))
    assert said in text and "write `type Value = X | Y`" in text


def test_the_class_statement_is_refused(module: types.ModuleType) -> None:
    whole = ENUM.format(header="", value="type Value = X | Y")
    exec(whole, vars(module))  # noqa: S102
    raised(TypeError, "enum_called", vars(module)["A"])
    text = raised(TypeError, "class_undeclared", r8.Enum)
    assert "call a variant" in text
    text = raised(TypeError, "class_undeclared", r8.Variant)
    assert "within the class of an enum" in text
    refused(module, "enum_extended", "class B(A): ...")
    refused(module, "enum_extended", "class C:\n    class B(A.X): ...")
    refused(module, "variant_outside", "class X(r8.Variant): ...")
    refused(module, "variant_outside", "def f():\n    class X(r8.Variant): ...\nf()")
    refused(module, "enum_empty", 'class B(r8.Enum, namespace="enum_test"): ...')
    refused(module, "class_namespace_missing", "class B(r8.Enum):\n    X = Region")
    two = whole.replace("class Y", "class Value").replace("    type Value = X | Y", "")
    refused(module, "name_reserved", two)
    tag = whole.format().replace('_test"', '_test", tag="a"')
    refused(module, "field_is_tag|tag", tag)
    twice = whole.replace("class X(r8.Variant): ...", "X = Region\n    Z = Region")
    refused(module, "duplicate", twice)


def test_a_statement_that_runs_again_reads_earlier_values(
    module: types.ModuleType,
) -> None:
    whole = ENUM.format(header="", value="type Value = X | Y")
    exec(whole, vars(module))  # noqa: S102
    first = vars(module)["A"].Y(a=1)
    exec(whole, vars(module))  # noqa: S102
    again = vars(module)["A"]
    assert isinstance(first, again) and isinstance(first, again.Y)
    assert first == again.Y(a=1)


def test_a_notebook_shows_an_enum_and_its_variants() -> None:
    enum: Any = Kernel
    variant: Any = Kernel.Rbf
    assert "enum_test::Kernel" in enum._repr_html_()
    assert "gamma" in variant._repr_html_()
    assert "gamma" in Kernel.Rbf()._repr_html_()
    assert "gamma: float = 1.0" in str(inspect.signature(Kernel.Rbf))
