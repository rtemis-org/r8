import os
from collections.abc import Buffer, Iterator, Sequence
from datetime import timedelta
from typing import Any, ClassVar, Literal, Never, Self, SupportsIndex, final, overload

class R8Error(ValueError):
    """A refusal of R8's core, with its stable code in `code`."""

    code: str

# An expression and a column type, in the form of the IR's JSON.
type Expression = dict[str, Any]
type ColumnType = dict[str, Any]
type How = Literal["left", "inner", "right", "full", "semi", "anti"]
type Relationship = Literal["many_to_one", "one_to_one", "one_to_many", "many_to_many"]
# The table of an operation, and its messages, each its `code` and its `message`.
type Made = tuple[Table, list[dict[str, str]]]

@final
class FieldType:
    """The type of a field, a column, or an argument, which a `type_*()` function
    gives.

    Two types are equal where they declare the same values. A type is immutable and
    hashable, and `repr()` gives the call that makes it."""

    def __hash__(self) -> int: ...

def field_type(function: str, arguments: dict[str, Any], /) -> FieldType: ...

@final
class Rule:
    """A rule of a declared type, which `r8.rule()` gives.

    Two rules are equal where they state one condition with one description and one
    ID. A rule is immutable and hashable, and `repr()` gives the call that makes it."""

    def __hash__(self) -> int: ...

@final
class Field:
    """What `r8.field()` states of a field."""

@final
class Column:
    """What `r8.column()` states of a column."""

@final
class Declaration:
    """The declaration of a class: its qualified name, and the hash of what it
    declares. Two declarations are equal where both are."""

    @property
    def name(self) -> str: ...
    @property
    def qualname(self) -> str: ...
    @property
    def defaults(self) -> list[tuple[str, Any]]: ...
    def text(self) -> str: ...
    def html(self) -> str: ...
    def holds(self, other: Declaration, /) -> bool: ...
    def __hash__(self) -> int: ...

def rule(arguments: dict[str, Any], /) -> Rule: ...
def field(arguments: dict[str, Any], /) -> Field: ...
def column(arguments: dict[str, Any], /) -> Column: ...
def declare_struct(
    name: str,
    header: dict[str, Any],
    fields: list[dict[str, Any]],
    namespace: str | None,
    package: str,
) -> Declaration: ...
def declare_table(
    name: str,
    header: dict[str, Any],
    columns: list[dict[str, Any]],
    namespace: str | None,
    package: str,
) -> TableDeclaration: ...
def declare_enum(
    name: str,
    header: dict[str, Any],
    variants: list[dict[str, Any]],
    value: bool | None,
    namespace: str | None,
    package: str,
) -> tuple[Declaration, list[Declaration | None]]: ...
def refuse_enum_call(declaration: Declaration | None = None, /) -> Never: ...
def refuse_extension(name: str, parent: str, variant: bool, /) -> Never: ...
def refuse_variant(name: str, /) -> Never: ...
def refuse_subclass(name: str, parent: str, table: bool) -> Never: ...
def annotated_class(declaration: Declaration | TableDeclaration, /) -> str: ...
def members(declaration: Declaration, /) -> dict[str, Any]: ...
def hold_class(class_: type, /) -> None: ...

class Value:
    """A value of a struct or of a variant, the base of `r8.Struct` and of
    `r8.Variant`."""

    def __new__(cls, *args: Any, **members: Any) -> Self: ...
    def __eq__(self, other: object, /) -> bool: ...
    __hash__: ClassVar[None]  # type: ignore[assignment]
    def __copy__(self) -> Self: ...
    def __deepcopy__(self, memo: Any, /) -> Self: ...
    def __replace__(self, /, **changes: Any) -> Self: ...
    def _repr_html_(self) -> str: ...

@final
class TableDeclaration:
    """The declaration of a class of `r8.Table`: its qualified name, and the hash of
    what it declares. Two declarations are equal where both are."""

    @property
    def name(self) -> str: ...
    @property
    def required(self) -> list[tuple[str, bool]]: ...
    @property
    def keys(self) -> dict[str, Any]: ...
    def text(self) -> str: ...
    def html(self) -> str: ...
    def __hash__(self) -> int: ...

class TableValue:
    """A table of a declared type, the base of `r8.Table`."""

    def __new__(cls, *args: Any, **columns: Any) -> Self: ...
    @property
    def rows(self) -> int: ...
    @property
    def names(self) -> list[str]: ...
    @overload
    def __getitem__(self, name: str, /) -> Vec[Any]: ...
    # The key of a column, `Visits.age`, which its annotation types as a `Vec`.
    @overload
    def __getitem__[T](self, name: Vec[T], /) -> Vec[T]: ...
    def _repr_html_(self) -> str: ...
    def __eq__(self, other: object, /) -> bool: ...
    __hash__: ClassVar[None]  # type: ignore[assignment]
    def __copy__(self) -> Self: ...
    def __deepcopy__(self, memo: Any, /) -> Self: ...

@final
class Vec[T](Sequence[T]):
    """The items of a vector field or of a column: an immutable sequence, whose
    missing items read `None`.

    `==` compares two of them, and a list, a tuple, an array, or a number raises
    `TypeError`. `np.asarray(x)` reads numbers without a copy, integers in 32 bits, for
    arithmetic, which a `Vec` has not."""

    def __len__(self) -> int: ...
    @overload
    def __getitem__(self, index: SupportsIndex, /) -> T: ...
    @overload
    def __getitem__(self, index: slice, /) -> Vec[T]: ...
    def __iter__(self) -> Iterator[T]: ...
    def __hash__(self) -> int: ...
    def __copy__(self) -> Self: ...
    def __deepcopy__(self, memo: Any, /) -> Self: ...
    # Of a field of a class, for type checkers alone: the field is given as any
    # sequence and reads as a `Vec`.
    def __get__(self, instance: object, owner: type | None = None, /) -> Self: ...
    def __set__(
        self, instance: object, value: Sequence[T] | Vec[T] | Buffer, /
    ) -> None: ...
    def __buffer__(self, flags: int, /) -> memoryview: ...
    def __array__(self, dtype: Any = None, copy: bool | None = None) -> Any: ...

@final
class Table:
    """A table of a declared type in the memory of the core."""

    @property
    def type(self) -> str: ...
    @property
    def rows(self) -> int: ...
    @property
    def names(self) -> list[str]: ...
    def column(self, name: str) -> Vec[Any]: ...
    def take(self, rows: Sequence[int]) -> Made: ...
    def index(self, rows: Sequence[int], columns: Sequence[str]) -> Made: ...
    def select(self, columns: Sequence[str]) -> Made: ...
    def drop(self, columns: Sequence[str]) -> Made: ...
    def filter(self, rule: Expression) -> Made: ...
    def sort(self, by: Sequence[str], *, descending: Sequence[str] = ()) -> Made: ...
    def deduplicate(self, by: Sequence[str] | None = None) -> Made: ...
    def pairwise_cor(
        self,
        columns: Sequence[str],
        *,
        coefficient: str = "pearson",
        skip_missing: bool = False,
    ) -> Made: ...
    def rename(self, old: Sequence[str], new: Sequence[str]) -> Made: ...
    def convert(
        self, type: str, *, reorder_levels: bool = False, convert_zones: bool = False
    ) -> Made: ...
    @staticmethod
    def bind(tables: Sequence[Table]) -> Made: ...
    def assign(
        self,
        columns: Sequence[tuple[str, Any, ColumnType | None]],
        *,
        by: Sequence[str] = (),
        memory_limit: float | None = None,
    ) -> Made: ...
    def summarize(
        self,
        aggregates: Sequence[tuple[str, Expression, ColumnType | None]],
        *,
        by: Sequence[str] = (),
        memory_limit: float | None = None,
    ) -> Made: ...
    def pivot(
        self,
        names_from: str,
        *,
        values_from: Sequence[str] | None = None,
        aggregates: Sequence[tuple[str, Expression, ColumnType | None]] | None = None,
        by: Sequence[str] | None = None,
        separator: str = "_",
        fill: Any = None,
        max_columns: int = ...,
        memory_limit: float | None = None,
    ) -> Made: ...
    def unpivot(
        self,
        columns: Sequence[str] | dict[str, Sequence[str]],
        *,
        names_to: str = "name",
        values_to: str | None = None,
        labels: Sequence[str] | None = None,
        drop_missing: bool = False,
        row_order: Literal["row_major", "column_major"] | None = None,
        memory_limit: float | None = None,
    ) -> Made: ...
    def join(
        self,
        y: Table,
        *,
        by: Sequence[str] | None = None,
        by_y: Sequence[str] | None = None,
        how: How | None = None,
        relationship: Relationship | None = None,
        must_match: Literal["none", "x", "y", "both"] | None = None,
        suffix_y: str | None = None,
        memory_limit: float | None = None,
    ) -> Made: ...
    def join_asof(
        self,
        y: Table,
        asof: str,
        *,
        asof_y: str | None = None,
        search_direction: Literal["backward", "forward"] | None = None,
        allow_exact_matches: bool = True,
        max_distance: float | timedelta | None = None,
        by: Sequence[str] | None = None,
        by_y: Sequence[str] | None = None,
        how: How | None = None,
        relationship: Relationship | None = None,
        must_match: Literal["none", "x", "y", "both"] | None = None,
        suffix_y: str | None = None,
        memory_limit: float | None = None,
    ) -> Made: ...
    def join_overlap(
        self,
        y: Table,
        *,
        bounds: Literal["[]", "[)", "(]", "()"] | None = None,
        point: str | None = None,
        point_y: str | None = None,
        endpoints: Sequence[str] | None = None,
        endpoints_y: Sequence[str] | None = None,
        by: Sequence[str] | None = None,
        by_y: Sequence[str] | None = None,
        how: How | None = None,
        relationship: Relationship | None = None,
        must_match: Literal["none", "x", "y", "both"] | None = None,
        suffix_y: str | None = None,
        memory_limit: float | None = None,
    ) -> Made: ...

@final
class Declarations:
    """The declarations of IR documents, and the operations on their values."""

    def __new__(cls, documents: Sequence[str]) -> Declarations: ...
    def check(
        self,
        type: str,
        value: Any,
        *,
        reorder_levels: bool = False,
        round_to_microsecond: bool = False,
        convert_zones: bool = False,
        drop_members: bool = False,
    ) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]: ...
    def table(
        self,
        type: str,
        value: Any,
        *,
        reorder_levels: bool = False,
        round_to_microsecond: bool = False,
        convert_zones: bool = False,
    ) -> tuple[Table, list[dict[str, Any]]]: ...
    def canonical(self, type: str, value: Any) -> str: ...
    def document(self, type: str, value: Any) -> str: ...
    def hash(self, type: str, value: Any) -> str: ...
    def write_r8d(self, type: str, value: Any) -> bytes: ...

def bind_tables(tables: Any, /, **arguments: Any) -> Any: ...
def messages_without_suggestion() -> list[str]: ...
def refuse_arguments(
    function: str,
    parameters: Sequence[str],
    keyword: Sequence[str],
    named: Sequence[tuple[str, Any]],
) -> Never: ...
def table_verb(x: Any, verb: str, /, **arguments: Any) -> Any: ...
def read(file: str | os.PathLike[str], columns: str | Sequence[str] | None) -> Any: ...
def write(x: Any, file: str | os.PathLike[str], overwrite: bool) -> None: ...
def expose(x: Any, name: str) -> Any: ...
def write_document(x: Any, declarations: bool, sensitive: str) -> str: ...
def read_document(type: Any, json: str, declaration: str) -> Any: ...
def type_schema(type: Any) -> str: ...
def content_hash(x: object) -> str | None: ...
def declaration_hash(x: object) -> str | None: ...
def check_declarations(json: str) -> list[dict[str, str]]: ...
def ir_same(original: Sequence[str], written: Sequence[str]) -> bool | None: ...
def math_library(
    name: Literal["platform", "portable"] | None = None,
) -> Literal["platform", "portable"]: ...
def read_r8d(bytes: bytes) -> tuple[str, Any, Declarations]: ...
