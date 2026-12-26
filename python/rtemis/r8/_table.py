"""The class statement of a table, `class Visits(r8.Table, namespace="demo")`.

The metaclass reads the statement as that of a struct reads its own (`_struct.py`): the
header from the class's keywords, and each column from its annotation and the call after
`=`. The core checks the declaration and declares it.
"""

import inspect
from collections.abc import Sequence
from typing import Any, Self, dataclass_transform

from rtemis.r8 import _core, _struct, _types
from rtemis.r8._core import Rule


@dataclass_transform(
    kw_only_default=True,
    frozen_default=True,
    eq_default=False,
    field_specifiers=(_types.column,),
)
class TableMeta(_struct.DeclaredMeta):
    """The class of each table type, which declares it."""

    __r8_declaration__: _core.TableDeclaration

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
        rules: Rule | Sequence[Rule] = (),
        version: int = 1,
        open: bool = False,
    ) -> "TableMeta":
        body = dict(body)
        body.setdefault("__slots__", ())
        if _core.TableValue in bases:
            return super().__new__(meta, name, bases, body)
        for base in bases:
            if isinstance(base, TableMeta) and base is not Table:
                _core.refuse_subclass(name, base.__name__, True)
        header = {
            "description": description,
            "rules": rules,
            "version": version,
            "open": open,
        }
        if namespace is not None:
            header["namespace"] = namespace
        columns = _struct.members_of(body, _core.Column)
        declaration = _core.declare_table(
            name, header, columns, *_struct.package_of(body["__module__"])
        )
        body["__r8_declaration__"] = declaration
        made = super().__new__(meta, name, bases, body)
        _core.hold_class(made)
        return made

    @property
    def __signature__(cls) -> inspect.Signature:
        """The columns as keyword arguments, which `help()` and an editor show. A column
        that a table can lack has the default `...`."""
        own = cls.__dict__.get("__r8_declaration__")
        types = inspect.get_annotations(cls)
        empty = inspect.Parameter.empty
        parts = [
            inspect.Parameter(
                name,
                inspect.Parameter.KEYWORD_ONLY,
                default=empty if required else ...,
                annotation=types.get(name, empty),
            )
            for name, required in ([] if own is None else own.required)
            if name.isidentifier()
        ]
        return inspect.Signature(parts)

    # A class statement that runs again makes another class of the same declaration.
    def __instancecheck__(cls, instance: Any) -> bool:
        return cls.__subclasscheck__(type(instance))

    def __subclasscheck__(cls, subclass: type) -> bool:
        if super().__subclasscheck__(subclass):
            return True
        own = cls.__dict__.get("__r8_declaration__")
        return own is not None and own == getattr(subclass, "__r8_declaration__", None)


class Table(_core.TableValue, metaclass=TableMeta):
    """The base of a declared table type.

    A class of it declares a table type, each column an annotation and the call of
    `r8.column()` with the type of its cells::

        class Visits(r8.Table, namespace="demo", rules=r8.rule("end >= start")):
            patient: r8.Vec[str] = r8.column(r8.type_character(), unique=True)
            start: r8.Vec[float] = r8.column(r8.type_double(), unit="days")
            end: r8.Vec[float] = r8.column(r8.type_double(), unit="days")

    The keywords of the class are its `namespace`, its `description`, its `rules`, which
    each row satisfies, its `version`, and `open`, whether a table can have other
    columns. The namespace is by default the package of the module, and a script or a
    notebook states it.

    A call of the class makes a table of sequences or arrays of one length. It is checked
    whole and never changes, and a name in brackets reads a column::

        visits = Visits(patient=["a", "b"], start=[0.0, 1.5], end=[2.0, 4.0])
        visits["start"][0]

    A method such as `filter()` makes a table of another and leaves its own as it is.
    An expression, such as the condition of `filter()`, is a text of r8, which names the
    columns.

    A call that gives a table outside the declaration raises `ValidationError`, which
    names each problem.
    """

    # A table has columns and rows, and is no sequence of either.
    __iter__ = None

    def filter(
        self, rule: str, *, n_threads: int | None = None, verbosity: int = 1
    ) -> Self:
        """The rows where the condition `rule` is true::

            visits.filter('end - start > 2 && patient != "b"')

        A row where the condition is missing is left out. A column whose name is no word
        stands in backticks: ``"`mean sbp` > 140"``. A name that no column has raises
        `ColumnNotFoundError`.

        `n_threads` is the number of threads that the work may use, by default a number
        that r8 chooses. The messages of the call go to the logger `rtemis.r8`, and are
        printed where the application has configured no handler; with `verbosity=0` there
        are none.
        """
        return _core.table_verb(
            self, "filter", rule=rule, n_threads=n_threads, verbosity=verbosity
        )

    def select(self, columns: str | Sequence[str], *, verbosity: int = 1) -> "Table":
        """The columns named, those that the class declares first::

            visits.select(["patient", "start"])

        Without a column that the class requires, the result is of the type `R8::Raven`,
        which takes any columns. A rule that reads a column left out does not hold for
        it, which a message says; with `verbosity=0` there is none.
        """
        return _core.table_verb(self, "select", columns=columns, verbosity=verbosity)

    def drop(self, columns: str | Sequence[str], *, verbosity: int = 1) -> "Table":
        """The table without the columns named::

            visits.drop("end")

        Its type and its messages are those of `select()`.
        """
        return _core.table_verb(self, "drop", columns=columns, verbosity=verbosity)

    def sort(
        self,
        by: str | Sequence[str],
        *,
        descending: str | Sequence[str] | None = None,
        n_threads: int | None = None,
        verbosity: int = 1,
    ) -> Self:
        """The rows in the order of the columns `by`; the first decides, and each next
        one orders the rows that tie::

            visits.sort(["start", "patient"], descending="start")

        `descending` names the columns of `by` that descend. Rows that tie in every
        column keep their order, and missing values come last. `n_threads` is the number
        of threads that the work may use, and `verbosity=0` silences the messages.
        """
        return _core.table_verb(
            self,
            "sort",
            by=by,
            descending=descending,
            n_threads=n_threads,
            verbosity=verbosity,
        )

    def rename(
        self,
        from_: str | Sequence[str],
        to: str | Sequence[str] = (),
        /,
        *,
        verbosity: int = 1,
    ) -> Self:
        """The table whose column `from_` has the name `to`; two lists rename several
        columns, pair by pair::

            visits.rename("comment", "note")

        A column that the class requires keeps its name. A column that takes a declared
        name takes the declared type, and its values are checked. `verbosity=0` silences
        the messages.
        """
        names: dict[str, Any] = {"from": from_, "to": to}
        return _core.table_verb(self, "rename", **names, verbosity=verbosity)


def class_of(declaration: _core.TableDeclaration) -> TableMeta:
    """The class of a table type that a file declares and no class statement of the
    session does."""
    namespace, _, name = declaration.name.partition("::")
    body = {
        "__slots__": (),
        "__module__": namespace,
        "__r8_declaration__": declaration,
    }
    made = type.__new__(TableMeta, name, (Table,), body)
    _core.hold_class(made)
    return made


# A traceback and `help()` name the class by the module that exports it.
Table.__module__ = "rtemis.r8"
