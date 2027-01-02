"""The class statement of a struct, `class GBM(r8.Struct, namespace="demo")`.

The metaclass reads the statement: the header from the class's keywords, and each
field from its annotation and the call after `=`. The core checks the declaration
and declares it.
"""

import annotationlib
import datetime
import inspect
import keyword
import sys
from collections.abc import Callable, Sequence
from string.templatelib import Template
from types import MethodType, NoneType
from typing import (
    Any,
    ClassVar,
    ForwardRef,
    TypeAliasType,
    Union,
    dataclass_transform,
    get_args,
    get_origin,
)

from rtemis.r8 import _core, _types
from rtemis.r8._core import Categorical, Directory, Expr, File, Ordinal, Rule, Vec
from rtemis.r8._missing import Missing

_NAMES = {
    Vec: "r8.Vec",
    Categorical: "r8.Categorical",
    Ordinal: "r8.Ordinal",
    File: "r8.File",
    Missing: "r8.Missing",
    Directory: "r8.Directory",
    datetime.date: "datetime.date",
    datetime.datetime: "datetime.datetime",
}


def rule(
    invariant: Template | Expr,
    *,
    when: Template | Expr | None = None,
    description: str | None = None,
    id: str | None = None,
) -> Rule:
    """A condition that each value of a type satisfies, for `rules=` of its class.

    `invariant` is an expression of r8 over the names of the fields, such as
    `col.learning_rate <= 0.5`, and `when` the condition under which the rule applies.
    `col` of `rtemis.r8` names a field. A template string holds r8's text,
    `t"learning_rate <= {limit}"`, and takes a value of the program: a constant, a list
    of constants, or another rule. A brace of r8's `if` is then doubled. A plain string
    raises `DeclarationError`.
    A violation shows `description`, or without one the invariant. `id` names the
    rule, unique within its type.
    """
    return _core.rule(locals())


class _Undefined:
    """A name that an annotation holds and that is not defined."""

    def __init__(self, name: str) -> None:
        self.name = name


def _resolved(annotation: Any, module: str) -> Any:
    """The object that `annotation` states, or an `_Undefined`. Python gives an
    annotation as text where the module defers it or where it is a string."""
    try:
        if isinstance(annotation, str):
            return _resolved(eval(annotation, vars(sys.modules[module])), module)
        # A name that is not defined.
        if isinstance(annotation, ForwardRef):
            return _resolved(annotation.evaluate(), module)
    except NameError as e:
        return _Undefined(e.name or str(e))
    if isinstance(annotation, TypeAliasType) and annotation not in ENUMS:
        return _resolved(annotation.__value__, module)
    return annotation


# The enum of each alias `Value`, by which an annotation names the type of the enum's
# values.
ENUMS: dict[TypeAliasType, Any] = {}


def _tree(annotation: Any, module: str) -> tuple[str, Any]:
    """An annotation in the form that the core reads: its kind, with a name or with its
    parts. A class of r8 has its qualified name."""
    a = _resolved(annotation, module)
    if isinstance(a, _Undefined):
        return "undefined", a.name
    if a is None or a is NoneType:
        return "class", "None"
    if isinstance(a, TypeAliasType):
        enum = _core.annotated_class(ENUMS[a].__r8_declaration__)
        return "class", enum + ".Value"
    origin = get_origin(a)
    if origin is Union:
        return "union", [_tree(x, module) for x in get_args(a)]
    if origin is Vec:
        return "vec", [_tree(x, module) for x in get_args(a)]
    if not isinstance(a, type) or origin is not None:
        return "class", repr(a)
    if isinstance(a, DeclaredMeta):
        own = getattr(a, "__r8_declaration__", None)
        if own is not None:
            return "class", _core.annotated_class(own)
    if a.__module__ == "builtins":
        return "class", a.__name__
    return "class", _NAMES.get(a, a.__module__ + "." + a.__qualname__)


def _named(annotation: Any, module: str) -> Any:
    """The type that an annotation declares without a call: a declared class, the enum
    of an alias `Value`, or an option of one. `None` for another annotation. The core
    names `Value` where the annotation is the enum
    itself, a variant, or a union of variants."""
    a = _resolved(annotation, module)
    if isinstance(a, TypeAliasType):
        return ENUMS[a]
    if get_origin(a) is Union:
        parts = [x for x in get_args(a) if x is not NoneType]
        enums = {getattr(x, "__r8_enum__", None) for x in parts}
        if len(parts) > 1 and len(enums) == 1:
            return enums.pop()
        inner = _named(parts[0], module) if len(parts) == 1 else None
        return None if inner is None else _types.optional(inner)
    is_class = isinstance(a, type) and a is not Struct
    if is_class and hasattr(a, "__r8_enum__"):
        return a.__r8_enum__
    return a if is_class and hasattr(a, "__r8_declaration__") else None


def _annotations(namespace: dict[str, Any]) -> dict[str, Any]:
    """The annotations of the class body `namespace`, in their order. Python
    evaluates them on request, here with a mark for a name that is not defined."""
    given = namespace.get("__annotations__")
    if given is None:
        annotate = annotationlib.get_annotate_from_class_namespace(namespace)
        if annotate is not None:
            given = annotationlib.call_annotate_function(
                annotate, annotationlib.Format.FORWARDREF
            )
    return given or {}


def _is_class_variable(annotation: Any) -> bool:
    if isinstance(annotation, str):
        return annotation.startswith(("ClassVar", "typing.ClassVar"))
    return annotation is ClassVar or get_origin(annotation) is ClassVar


def members_of(namespace: dict[str, Any], call: type) -> list[dict[str, Any]]:
    """The fields or the columns of a class body, which leave `namespace`: each
    annotation, and each type or result of `call` without one."""
    module = namespace["__module__"]
    fields = []
    for name, annotation in _annotations(namespace).items():
        if _is_class_variable(annotation):
            continue
        field = _field(name, namespace.pop(name, None))
        field["annotation"] = _tree(annotation, module)
        field["named"] = _named(annotation, module)
        fields.append(field)
    typed = (_core.FieldType, call)
    fields += [_field(k, v) for k, v in namespace.items() if isinstance(v, typed)]
    return fields


def _field(name: str, value: Any) -> dict[str, Any]:
    attribute = name
    # A field named by a keyword of Python is written with an underscore after it.
    if name.endswith("_") and keyword.iskeyword(name[:-1]):
        name = name[:-1]
    return {
        "name": name,
        "attribute": attribute,
        "value": value,
        "annotation": None,
        "named": None,
    }


def package_of(module: str) -> tuple[str | None, str]:
    """The namespace that the package of `module` gives, and that package: the first
    regular package on the module's path, which gives a namespace where it is the
    top-level one. A namespace package, which several distributions share, a script,
    and a notebook give none."""
    ends = [i for i, c in enumerate(module) if c == "."] + [len(module)]
    for end in ends:
        package = module[:end]
        held = sys.modules.get(package)
        if hasattr(held, "__path__") and getattr(held, "__file__", None):
            return (package if end == ends[0] else None), package
    return None, ""


class DeclaredMeta(type):
    """A class with an r8 declaration, whose print a notebook and IPython show in place
    of the class's name. `repr()` stays Python's own."""

    def _repr_pretty_(cls, printer: Any, cycle: bool) -> None:
        own = cls.__dict__.get("__r8_declaration__")
        # Within a list or another object, the class is named alone.
        is_whole = own is not None and len(printer.stack) == 1
        printer.text(own.text() if is_whole else repr(cls))

    # A property, since the class's own attribute, by which a value shows itself,
    # precedes a method of the metaclass.
    @property
    def _repr_html_(cls) -> Callable[[], str] | None:
        own = cls.__dict__.get("__r8_declaration__")
        # IPython calls a method of a class where it is one of Python.
        return None if own is None else MethodType(lambda cls: own.html(), cls)


@dataclass_transform(
    kw_only_default=True,
    frozen_default=True,
    # `optional()` is none of them: a type checker then reads it as the field's default, and
    # a call may leave the field out.
    field_specifiers=(
        _types.field,
        _types.type_array,
        _types.type_btree_map,
        _types.type_character,
        _types.type_civil_datetime,
        _types.type_date,
        _types.type_double,
        _types.type_factor,
        _types.type_factor_open,
        _types.type_index_map,
        _types.type_integer,
        _types.type_logical,
        _types.type_matrix,
        _types.type_position,
        _types.type_posixct,
        _types.type_posixct_open,
        _types.type_raw,
        _types.type_semi_structured,
        _types.type_sparse_matrix,
        _types.type_vec,
    ),
)
class StructMeta(DeclaredMeta):
    """The class of each struct, which declares it."""

    __r8_declaration__: _core.Declaration

    def __new__(
        meta,
        name: str,
        bases: tuple[type, ...],
        body: dict[str, Any],
        /,
        *,
        namespace: str | None = None,
        description: str = "",
        rules: Rule | Sequence[Rule] = (),
        version: int = 1,
    ) -> StructMeta:
        body = dict(body)
        body.setdefault("__slots__", ())
        if _core.Value in bases:
            return super().__new__(meta, name, bases, body)
        for base in bases:
            if isinstance(base, StructMeta) and base is not Struct:
                _core.refuse_subclass(name, base.__name__, False)
        header = {"description": description, "rules": rules, "version": version}
        if namespace is not None:
            header["namespace"] = namespace
        fields = members_of(body, _core.Field)
        declaration = _core.declare_struct(
            name, header, fields, *package_of(body["__module__"])
        )
        body["__r8_declaration__"] = declaration
        body.update(_core.members(declaration))
        made = super().__new__(meta, name, bases, body)
        _core.hold_class(made)
        return made

    @property
    def __signature__(cls) -> inspect.Signature:
        """The fields as keyword arguments, which `help()` and an editor show."""
        own = cls.__dict__.get("__r8_declaration__")
        types = inspect.get_annotations(cls)
        required = inspect.Parameter.empty
        parts = [
            inspect.Parameter(
                name,
                inspect.Parameter.KEYWORD_ONLY,
                default=required if default is ... else default,
                annotation=types.get(name, required),
            )
            for name, default in ([] if own is None else own.defaults)
        ]
        return inspect.Signature(parts)

    # A class statement that runs again, as a cell of a notebook does, makes another
    # class. Values of the earlier one are values of it where both declare the same.
    def __instancecheck__(cls, instance: Any) -> bool:
        return cls.__subclasscheck__(type(instance))

    def __subclasscheck__(cls, subclass: type) -> bool:
        if super().__subclasscheck__(subclass):
            return True
        own = cls.__dict__.get("__r8_declaration__")
        return own is not None and own == getattr(subclass, "__r8_declaration__", None)


class Struct(_core.Value, metaclass=StructMeta):
    """The base of a declared struct.

    A class of it declares a type, each field an annotation and the call of its r8
    type::

        class GBM(r8.Struct, namespace="demo", rules=r8.rule(col.learning_rate <= 0.5)):
            n_trees: int = r8.field(r8.type_integer(min=1), default=100)
            learning_rate: float = r8.type_double(exclusive_min=0)

    The keywords of the class are its `namespace`, its `description`, its `rules`,
    one or a list, and its `version`. The namespace is by default the package of the
    module, and a script or a notebook states it. A field of a declared class is the
    annotation alone, `kernel: Kernel`. A field named by a keyword of Python takes an
    underscore, `lambda_`, and is `lambda` in the declaration.

    A call of the class makes a value, which is checked whole and never changes::

        gbm = GBM(learning_rate=0.1)
        slower = copy.replace(gbm, learning_rate=0.05)

    A call that gives a value outside the declaration raises `ValidationError`, which
    names each problem.

    `==` of two values is whether both are of one type and hold equal fields. Two missing
    values are equal, and so are two `nan`; `nan` and a missing value differ.
    """


def class_of(declaration: _core.Declaration) -> StructMeta:
    """The class of a struct that a file declares and no class statement of the session
    does."""
    namespace, _, name = declaration.name.partition("::")
    body = {
        "__slots__": (),
        "__module__": namespace,
        **_core.members(declaration),
        "__r8_declaration__": declaration,
    }
    made = type.__new__(StructMeta, name, (Struct,), body)
    _core.hold_class(made)
    return made


# `isinstance(x, Sequence)` holds, and a match statement takes `[first, *rest]`.
Sequence.register(Vec)
Sequence.register(Categorical)
Sequence.register(Ordinal)

# A traceback and `help()` name each object by the module that exports it.
Struct.__module__ = rule.__module__ = "rtemis.r8"
