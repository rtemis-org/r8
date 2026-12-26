"""The class statement of a struct: what it declares, what it refuses, and its second
run."""

import datetime
import sys
import types
from collections.abc import Iterator
from datetime import date
from typing import Any, ClassVar

import pytest

from rtemis import r8

GBM = """
class GBM(r8.Struct, namespace="demo", rules=r8.rule("learning_rate <= 0.5", id="RATE")):
    n_trees: int = r8.field(r8.type_integer(min=1), default=100)
    learning_rate: float = r8.type_double(exclusive_min=0)
    weights: r8.Vec[float] = r8.type_vec(r8.type_double(min=0))
"""


@pytest.fixture
def module() -> Iterator[types.ModuleType]:
    """A module of a script, which belongs to no package."""
    m = types.ModuleType("script_of_test")
    vars(m).update(r8=r8, datetime=datetime)
    sys.modules[m.__name__] = m
    yield m
    del sys.modules[m.__name__]


def run(module: types.ModuleType, code: str) -> dict[str, Any]:
    """The names of `module` after its statement `code`."""
    exec(code, vars(module))  # noqa: S102
    return vars(module)


def refused(module: types.ModuleType, code: str) -> r8.DeclarationError:
    with pytest.raises(r8.DeclarationError) as e:
        run(module, code)
    return e.value


def declaration(cls: Any) -> Any:
    return cls.__r8_declaration__


def test_a_class_declares_a_struct(module: types.ModuleType) -> None:
    gbm = run(module, GBM)["GBM"]
    assert declaration(gbm).name == "demo::GBM"
    assert issubclass(gbm, r8.Struct) and not hasattr(gbm, "n_trees")


@pytest.mark.parametrize(
    "field",
    [
        "a: bool = r8.type_logical()",
        "a: int = r8.type_integer()",
        "a: int = r8.type_position()",
        "a: float = r8.type_double()",
        "a: str = r8.type_character()",
        "a: bytes = r8.type_raw()",
        "a: datetime.date = r8.type_date()",
        "a: datetime.datetime = r8.type_posixct()",
        "a: datetime.datetime = r8.type_posixct_open()",
        "a: datetime.datetime = r8.type_civil_datetime()",
        "a: r8.Vec[r8.Vec[int]] = r8.type_vec(r8.type_vec(r8.type_integer()))",
        "a: r8.Vec[str] | None = r8.optional(r8.type_vec(r8.type_character()))",
        "a: None | r8.Vec[str] = r8.optional(r8.type_vec(r8.type_character()))",
        "a: 'int' = r8.type_integer()",
        "a: r8.Vec['int'] = r8.type_vec(r8.type_integer())",
        "a: Inner",
        "a: Inner | None",
        "a: Inner = r8.field(description='the inner one')",
        "a: r8.Vec[Inner] = r8.type_vec(Inner)",
        "a: Count = r8.type_integer()",
        "a: typing.Optional[Inner]",
    ],
)
@pytest.mark.parametrize("deferred", ["", "from __future__ import annotations\n"])
def test_an_annotation_is_the_reading_of_its_type(
    module: types.ModuleType, field: str, deferred: str
) -> None:
    before = "import typing\ntype Count = int\n"
    run(module, before + 'class Inner(r8.Struct, namespace="demo"):\n    x: int = '
        "r8.type_integer()")  # fmt: skip
    code = f'class A(r8.Struct, namespace="demo"):\n    {field}'
    assert declaration(run(module, deferred + code)["A"]).name == "demo::A"


FIELDS = [
    (
        "a: int = r8.type_double()",
        "field_annotation",
        "The annotation of `a` must be `float`, not `int`.",
    ),
    (
        "a: list[float] = r8.type_vec(r8.type_double())",
        "field_annotation",
        "The annotation of `a` must be `r8.Vec[float]`, not `list[float]`.",
    ),
    (
        "date: date = r8.type_date()",
        "field_annotation",
        "The annotation of `date` must be `datetime.date`, not `r8.type_date()`.",
    ),
    (
        "a = r8.type_integer(min=1)",
        "field_annotation_missing",
        "write `a: int = r8.type_integer(min=1)`",
    ),
    (
        "a = r8.field(r8.type_raw())",
        "field_annotation_missing",
        "write `a: bytes = r8.field(r8.type_raw(), ...)`",
    ),
    ("a: int", "field_type_missing", "write `a: int = r8.type_integer()`"),
    (
        "a: int = 5",
        "field_type_missing",
        "write `a: int = r8.field(r8.type_integer(), default=5)`",
    ),
    ("a: int = r8.field(default=5)", "field_type_missing", "default=5"),
    ("a: list = []", "field_type_missing", "write a call such as"),
    ("a: 'Undefined' = r8.type_raw()", "annotation_undefined", "`Undefined`"),
    ("a: r8.Vec['Undefined'] = r8.type_raw()", "annotation_undefined", "`Undefined`"),
    ("a: 'Undefined | None'", "annotation_undefined", "`Undefined`"),
    ("a: int = r8.field(r8.type_integer(min=1), default=0)", None, "at least 1"),
    ("a: int = r8.field(r8.type_integer(), default=None)", None, "`a`"),
    ("a: int = r8.field(r8.type_integer(), default='x')", None, "`a`"),
    ("a: int = r8.field(int)", "not_field_type", "the class `int`"),
    ("a: int = r8.field(r8.type_integer(), unit=1)", "type_mismatch", "`unit`"),
]


@pytest.mark.parametrize(("field", "code", "text"), FIELDS)
def test_a_refused_field(
    module: types.ModuleType, field: str, code: str | None, text: str
) -> None:
    run(module, "from datetime import date")
    e = refused(module, f'class A(r8.Struct, namespace="demo"):\n    {field}')
    assert text in str(e)
    assert e.code == (code or "declaration_failed")


def test_a_name_that_is_not_defined(module: types.ModuleType) -> None:
    # Python 3.13 evaluates an annotation before the class is made.
    later = sys.version_info >= (3, 14)
    with pytest.raises(r8.DeclarationError if later else NameError, match="Undefined"):
        run(module, 'class A(r8.Struct, namespace="demo"):\n    a: r8.Vec[Undefined]')


HEADERS = [
    ("", "class_namespace_missing", 'namespace="demo"'),
    (', namespace="a b"', "declaration_failed", "a b"),
    (', namespace="R8"', "namespace_owned", "`namespace=` in the class statement"),
    (', namespace="demo", version=0', "declaration_failed", "version"),
    (', namespace="demo", version="1"', "type_mismatch", "`version`"),
    (', namespace="demo", description=1', "type_mismatch", "`description`"),
    (', namespace="demo", rules="a > 1"', "class_rules", "`rules` must be a rule"),
    (', namespace="demo", rules=[1]', "class_rules", "`rules[0]` must be a rule"),
    (', namespace="demo", rules=r8.rule("b > 1")', "declaration_failed", "`b`"),
    (
        ', namespace="demo", rules=r8.rule("a == True")',
        "declaration_failed",
        "r8 writes `true`",
    ),
]


@pytest.mark.parametrize(("header", "code", "text"), HEADERS)
def test_a_refused_header(
    module: types.ModuleType, header: str, code: str, text: str
) -> None:
    e = refused(module, f"class A(r8.Struct{header}):\n    a: int = r8.type_integer()")
    assert e.code == code and text in str(e)


def test_every_problem_of_a_class_is_stated(module: types.ModuleType) -> None:
    e = refused(
        module,
        'class A(r8.Struct, namespace="demo"):\n'
        "    a: int = r8.field(r8.type_integer(min=1), default=0)\n"
        "    b: str = r8.field(r8.type_character(), default=1)",
    )
    assert "`a`" in str(e) and "`b`" in str(e)


def test_a_type_without_a_python_type_is_not_built(module: types.ModuleType) -> None:
    code = 'class A(r8.Struct, namespace="demo"):\n    a: str = r8.type_factor(["b"])'
    with pytest.raises(NotImplementedError, match="python_unbuilt"):
        run(module, code)


def test_a_field_named_by_a_keyword_takes_an_underscore(
    module: types.ModuleType,
) -> None:
    # The rule reads the field by its name in the declaration.
    code = """class A(r8.Struct, namespace="demo", rules=r8.rule("lambda > 0.0")):
    lambda_: float = r8.type_double()"""
    run(module, code)


def test_the_body_of_a_class_keeps_what_is_no_field(module: types.ModuleType) -> None:
    run(module, "from typing import ClassVar")
    a = run(module, """class A(r8.Struct, namespace="demo"):
    "The help."
    a: int = r8.type_integer()
    limit: ClassVar[int] = 3
    def double(self): return __class__""")["A"]  # fmt: skip
    assert a.__doc__ == "The help." and a.limit == 3
    assert a.double(None) is a


def test_a_second_run_of_a_class(module: types.ModuleType) -> None:
    first = run(module, GBM)["GBM"]
    value = object.__new__(first)
    second = run(module, GBM)["GBM"]
    assert first is not second and declaration(first) == declaration(second)
    assert isinstance(value, second) and issubclass(first, second)
    changed = run(module, GBM.replace("min=1", "min=2"))["GBM"]
    assert not isinstance(value, changed) and not issubclass(changed, first)
    assert isinstance(value, first) and isinstance(value, r8.Struct)
    assert not isinstance(3, second)


def test_a_change_of_an_inner_type_changes_the_outer_one(
    module: types.ModuleType,
) -> None:
    outer = '\nclass B(r8.Struct, namespace="demo"):\n    gbm: GBM'
    first = run(module, GBM + outer)["B"]
    assert declaration(run(module, GBM + outer)["B"]) == declaration(first)
    second = run(module, GBM.replace("min=1", "min=2") + outer)["B"]
    assert declaration(second) != declaration(first)


def test_a_refused_class_leaves_the_earlier_declaration(
    module: types.ModuleType,
) -> None:
    first = run(module, GBM)["GBM"]
    refused(module, GBM.replace("default=100", "default=0"))
    assert module.GBM is first
    assert declaration(run(module, GBM)["GBM"]) == declaration(first)


@pytest.mark.parametrize(
    ("name", "namespace"),
    [
        ("regular", "regular"),
        ("regular.inner", "regular"),
        ("shared.part", None),
        ("shared.part.inner", None),
    ],
)
def test_the_namespace_is_the_top_level_regular_package(
    monkeypatch: pytest.MonkeyPatch, name: str, namespace: str | None
) -> None:
    for held, file in [
        ("regular", "/r/__init__.py"),
        ("regular.inner", "/r/inner.py"),
        ("shared", None),
        ("shared.part", "/s/part/__init__.py"),
        ("shared.part.inner", "/s/part/inner.py"),
    ]:
        m: Any = types.ModuleType(held)
        m.__file__, m.r8 = file, r8
        if not held.endswith("inner"):
            m.__path__ = []
        monkeypatch.setitem(sys.modules, held, m)
    code = "class A(r8.Struct):\n    a: int = r8.type_integer()"
    if namespace is None:
        assert refused(sys.modules[name], code).code == "class_namespace_missing"
    else:
        a = run(sys.modules[name], code)["A"]
        assert declaration(a).name == f"{namespace}::A"


def test_a_namespace_belongs_to_the_package_that_declared_it_first(
    module: types.ModuleType, monkeypatch: pytest.MonkeyPatch
) -> None:
    for name in ("one", "two"):
        m: Any = types.ModuleType(name)
        m.__file__, m.__path__, m.r8 = f"/{name}/__init__.py", [], r8
        monkeypatch.setitem(sys.modules, name, m)
    code = 'class A(r8.Struct, namespace="owned"):\n    a: int = r8.type_integer()'
    run(sys.modules["one"], code)
    e = refused(sys.modules["two"], code)
    assert e.code == "namespace_owned" and "Config/R8" not in str(e)


def test_what_is_not_built_says_so(module: types.ModuleType) -> None:
    run(module, GBM)
    for code in ["GBM(learning_rate=0.1)", "class B(GBM, namespace='demo'): ..."]:
        with pytest.raises(NotImplementedError) as e:
            run(module, code)
        assert getattr(e.value, "code", None) == "python_unbuilt"


RULES = [
    'r8.rule("learning_rate <= 0.5", id="RATE")',
    'r8.rule("a < b", when="!is_missing(a)", description="The \\"order\\".")',
    'r8.rule("k in [\\"a\\", \\"b\\"]")',
]


@pytest.mark.parametrize("code", RULES)
def test_the_code_of_a_rule_makes_the_rule(code: str) -> None:
    rule = eval(code, {"r8": r8})
    assert repr(rule) == code
    assert eval(repr(rule), {"r8": r8}) == rule
    assert hash(rule) == hash(eval(code, {"r8": r8}))
    assert rule != r8.rule("other > 1") and rule != code


@pytest.mark.parametrize(
    ("arguments", "code"),
    [
        ({"invariant": "a <"}, "rule_syntax"),
        ({"invariant": "a > 1", "when": "b >"}, "rule_syntax"),
        ({"invariant": "a and b"}, "rule_syntax"),
        ({"invariant": "a == 'x'"}, "rule_syntax"),
        ({"invariant": 1}, "type_mismatch"),
        ({"invariant": None}, "string_invalid"),
        ({"invariant": "a > 1", "id": "a b"}, "rule_id_invalid"),
        ({"invariant": "a > 1", "description": " "}, "rule_description_invalid"),
    ],
)
def test_a_refused_rule(arguments: dict[str, Any], code: str) -> None:
    with pytest.raises(r8.DeclarationError) as e:
        r8.rule(**arguments)
    assert e.value.code == code


def test_a_refused_rule_shows_its_text() -> None:
    with pytest.raises(r8.DeclarationError) as e:
        r8.rule("a > 1 and b")
    assert "write `a && b`" in str(e.value) and "in `a > 1 and b`" in str(e.value)


def test_a_value_from_outside_a_rule_is_not_built() -> None:
    with pytest.raises(NotImplementedError, match="`@limit`"):
        r8.rule("a > @limit")


class Checked(r8.Struct, namespace="demo", description="What a type checker reads"):
    """A type checker takes each call as the field's Python type."""

    n_trees: int = r8.field(r8.type_integer(min=1), default=100)
    learning_rate: float = r8.type_double(exclusive_min=0)
    weights: r8.Vec[float] = r8.type_vec(r8.type_double(min=0))
    day: date = r8.type_date()
    limit: ClassVar[int] = 3


def built_for_the_type_checker() -> None:
    x = Checked(learning_rate=0.1, weights=[1.0, 2.0], day=date(2026, 12, 25))
    weights: r8.Vec[float] = x.weights
    first: float = x.weights[0]
    del weights, first
    Checked(learning_rate="a", weights=[1.0], day=date(2026, 1, 1))  # ty: ignore[invalid-argument-type]
    Checked(weights=[1.0], day=date(2026, 1, 1))  # ty: ignore[missing-argument]
    x.learning_rate = 0.2  # ty: ignore[invalid-assignment]


def test_the_stub_declares_the_functions_of_types() -> None:
    """Each function of `_types.py` takes in the stub the parameters that it takes, in
    their order, with their defaults."""
    import ast
    from pathlib import Path

    from rtemis.r8 import _types

    def parameters(path: Path) -> dict[str, list[Any]]:
        out = {}
        for f in ast.parse(path.read_text(encoding="utf-8")).body:
            if isinstance(f, ast.FunctionDef) and f.name not in out:
                a = f.args
                defaults = [ast.unparse(d) if d else None for d in a.kw_defaults]
                out[f.name] = [
                    [x.arg for x in a.args],
                    [x.arg for x in a.kwonlyargs],
                    defaults,
                ]
        return out

    source = Path(_types.__file__)
    assert parameters(source) == parameters(source.with_suffix(".pyi"))
