"""The class statement of an enum, `class Kernel(r8.Enum, namespace="demo")`.

The class of each variant stands within the class of its enum, so Python runs its
statement first. The metaclass of a variant keeps what the statement says, and that of the
enum declares all of them at once and completes their classes.
"""

from collections.abc import Sequence
from typing import Any, Never, TypeAliasType, Union, dataclass_transform, get_args

from rtemis.r8 import _core, _struct, _types
from rtemis.r8._core import Rule


@dataclass_transform(
    kw_only_default=True,
    frozen_default=True,
    field_specifiers=(
        _types.field,
        _types.optional,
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
class VariantMeta(_struct.StructMeta):
    """The class of each variant, which its enum declares."""

    __r8_variant__: dict[str, Any]
    __r8_enum__: "EnumMeta"

    # Type checkers refuse `Self` in a metaclass.
    def __new__(  # noqa: PYI034
        meta,
        name: str,
        bases: tuple[type, ...],
        body: dict[str, Any],
        /,
        *,
        description: str = "",
        rules: Rule | Sequence[Rule] = (),
    ) -> "VariantMeta":
        body = dict(body)
        body.setdefault("__slots__", ())
        stated: dict[str, Any] = {"name": name, "of": None}
        if _core.Value not in bases:
            for base in bases:
                if isinstance(base, VariantMeta) and base is not Variant:
                    _core.refuse_extension(name, base.__name__, True)
            outer = body["__qualname__"].rpartition(".")[0]
            if not outer or outer.endswith("<locals>"):
                _core.refuse_variant(name)
            stated["header"] = {"description": description, "rules": rules}
            stated["fields"] = _struct.members_of(body, _core.Field)
        body["__r8_variant__"] = stated
        return type.__new__(meta, name, bases, body)


class Variant(_core.Value, metaclass=VariantMeta):
    """The base of a variant of an enum, within the class of the enum (`Enum`).

    Its fields are declared as those of a `Struct`, and a variant without fields has the
    body `...`. The keywords of the class are its `description` and its `rules`. A call
    of the class makes a value of the enum::

        Kernel.Rbf(gamma=0.5)
    """


class EnumMeta(_struct.DeclaredMeta):
    """The class of each enum, which declares it with its variants."""

    __r8_declaration__: _core.Declaration

    # Type checkers refuse `Self` in a metaclass.
    def __new__(  # noqa: PYI034
        meta,
        name: str,
        bases: tuple[type, ...],
        body: dict[str, Any],
        /,
        *,
        namespace: str | None = None,
        description: str = "",
        version: int = 1,
        tag: str = "type",
    ) -> "EnumMeta":
        if not bases:
            return super().__new__(meta, name, bases, body)
        for base in bases:
            if isinstance(base, EnumMeta) and base is not Enum:
                _core.refuse_extension(name, base.__name__, False)
        header = {"description": description, "version": version, "tag": tag}
        if namespace is not None:
            header["namespace"] = namespace
        held = {k: x for k, x in body.items() if _is_variant(k, x)}
        value = body.get("Value")
        declaration, variants = _core.declare_enum(
            name,
            header,
            [_stated(k, x) for k, x in held.items()],
            None if value is None else _parts(value) == set(held.values()),
            *_struct.package_of(body["__module__"]),
        )
        made = super().__new__(
            meta, name, bases, {**body, "__r8_declaration__": declaration}
        )
        _complete(made, held, variants)
        if isinstance(value, TypeAliasType):
            _struct.ENUMS[value] = made
        return made

    def __call__(cls, *args: Any, **members: Any) -> Never:
        """Refused: a variant makes the values."""
        _core.refuse_enum_call(cls.__dict__.get("__r8_declaration__"))

    # A value of each variant, and of a struct that a variant holds, is a value of the
    # enum.
    def __instancecheck__(cls, instance: Any) -> bool:
        return cls.__subclasscheck__(type(instance))

    def __subclasscheck__(cls, subclass: type) -> bool:
        if super().__subclasscheck__(subclass):
            return True
        own = cls.__dict__.get("__r8_declaration__")
        other = getattr(subclass, "__r8_declaration__", None)
        if own is None:
            return isinstance(subclass, VariantMeta) and subclass is not Variant
        return isinstance(other, _core.Declaration) and own.holds(other)


def _is_variant(name: str, x: Any) -> bool:
    """Whether the attribute `name` of an enum's body is a variant: a class of `Variant`
    of that name, or a declared class, which a newtype variant holds."""
    if isinstance(x, VariantMeta):
        return x.__name__ == name and x is not Variant
    return isinstance(x, _struct.DeclaredMeta) and hasattr(x, "__r8_declaration__")


def _stated(name: str, x: Any) -> dict[str, Any]:
    if isinstance(x, VariantMeta):
        return x.__r8_variant__
    return {"name": name, "header": {}, "fields": [], "of": x}


def _parts(value: Any) -> set[Any]:
    """The classes that the alias `Value` joins."""
    try:
        given = value.__value__ if isinstance(value, TypeAliasType) else value
    except NameError:
        return set()
    return set(get_args(given)) or {given}


def _complete(
    enum: EnumMeta,
    variants: dict[str, Any],
    declarations: list[_core.Declaration | None],
) -> None:
    """Gives the class of each variant its declaration, its fields, and its enum."""
    for made, own in zip(variants.values(), declarations, strict=True):
        if own is None:
            continue
        for name, member in _core.members(own).items():
            setattr(made, name, member)
        made.__r8_declaration__ = own
        made.__r8_enum__ = enum
        _core.hold_class(made)


class Enum(metaclass=EnumMeta):
    """The base of a declared enum, whose value is one of several variants.

    A class of it holds a class of `Variant` for each variant, and ends with the alias
    `Value`, the union of all of them::

        class Kernel(r8.Enum, namespace="demo"):
            @final
            class Linear(r8.Variant): ...

            @final
            class Rbf(r8.Variant):
                gamma: float = r8.type_double(exclusive_min=0)

            type Value = Linear | Rbf

    `Kernel.Value` annotates a field or a parameter that takes any variant, and a match
    statement reads one::

        match kernel:
            case Kernel.Linear():
                ...
            case Kernel.Rbf(gamma=gamma):
                ...

    An attribute that is a class of `Struct`, `Region = GRanges`, is a variant that holds
    a value of that struct, and such a value is itself one of the enum. The keywords of
    the class are its `namespace`, its `description`, its `version`, and its `tag`, the
    member that names the variant in a JSON document.
    """

    __slots__ = ()


def class_of(
    declaration: _core.Declaration,
    names: list[str],
    variants: list[_core.Declaration | type],
) -> EnumMeta:
    """The class of an enum that a file declares and no class statement of the session
    does, with the class of each variant, or of the struct that it holds."""
    module, _, name = declaration.name.partition("::")
    held: dict[str, Any] = {}
    for own, x in zip(names, variants, strict=True):
        if isinstance(x, type):
            held[own] = x
            continue
        body = {
            "__slots__": (),
            "__module__": module,
            "__qualname__": x.qualname,
            "__r8_variant__": {},
        }
        held[own] = type.__new__(VariantMeta, own, (Variant,), body)
    union: Any = Union[tuple(held.values())]  # noqa: UP007
    Value = TypeAliasType("Value", union)  # noqa: UP040
    body = {
        "__slots__": (),
        "__module__": module,
        **held,
        "Value": Value,
        "__r8_declaration__": declaration,
    }
    made = type.__new__(EnumMeta, name, (Enum,), body)
    own_variants = [None if isinstance(x, type) else x for x in variants]
    _complete(made, held, own_variants)
    _struct.ENUMS[Value] = made
    return made


# A traceback and `help()` name each object by the module that exports it.
Enum.__module__ = Variant.__module__ = "rtemis.r8"
