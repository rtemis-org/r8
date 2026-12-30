"""The functions that declare the type of a field, a column, or an argument, and
`field()` and `column()`.

Each function gives its arguments by name, `locals()`, to the core, which checks them
and builds the type. `_types.pyi` states each function to type checkers, for which the
call of a type is a value of the field.
"""

from collections.abc import Buffer, Sequence
from typing import Any

from rtemis.r8 import _core
from rtemis.r8._core import Column, Field, FieldType, field_type

# An argument that takes a list takes one value as well, and an array of numbers.
type Strings = str | Sequence[str]
type Integers = int | Sequence[int] | Buffer
type Numbers = float | Sequence[float] | Buffer


def type_logical(*, allow_missing: bool = False) -> FieldType:
    """One value, `True` or `False`.

    With `allow_missing`, the value can be `r8.missing`.
    """
    return field_type("R8::type_logical", locals())


def type_integer(
    *,
    min: int | None = None,
    max: int | None = None,
    values: Integers | None = None,
    whole_doubles: bool = False,
    allow_missing: bool = False,
) -> FieldType:
    """One integer from -2147483647 to 2147483647.

    `min` and `max` are the smallest and the largest admitted value, and `values`
    the admitted values. With `whole_doubles`, a `float` of a whole number is stored
    as an integer without a message.
    With `allow_missing`, the value can be `r8.missing`.
    """
    return field_type("R8::type_integer", locals())


def type_position(*, allow_missing: bool = False) -> FieldType:
    """The position of an element in a sequence, counted from 0 in Python and from 1
    in R.

    The type takes no bounds; a rule bounds a position by a count.
    With `allow_missing`, the value can be `r8.missing`.
    """
    return field_type("R8::type_position", locals())


def type_double(
    *,
    min: float | None = None,
    max: float | None = None,
    exclusive_min: float | None = None,
    exclusive_max: float | None = None,
    values: Numbers | None = None,
    integers: bool = False,
    allow_missing: bool = False,
) -> FieldType:
    """One number within the bounds.

    `min` and `max` are admitted values, and a value lies above `exclusive_min` and
    below `exclusive_max`. Each side takes one bound. The bounds admit or exclude
    the infinities: `type_double(min=0)` admits `inf`, and
    `type_double(min=0, exclusive_max=float("inf"))` does not. `nan` is a missing value,
    which `allow_missing` admits. `values` lists the admitted values. With
    `integers`, an array of integers is stored as doubles without a message.
    With `allow_missing`, the value can be `r8.missing` or `nan`, which keeps its reason
    in the table and reads as `r8.missing`.
    """
    return field_type("R8::type_double", locals())


def type_character(
    *,
    pattern: str | None = None,
    values: Strings | None = None,
    allow_missing: bool = False,
) -> FieldType:
    """One string without U+0000.

    `pattern` is a regular expression in the syntax of Rust's `regex`, which matches
    a part of the string unless it states `^` and `$`. `values` lists the admitted
    strings.
    With `allow_missing`, the value can be `r8.missing`.
    """
    return field_type("R8::type_character", locals())


def type_raw() -> FieldType:
    """Bytes."""
    return field_type("R8::type_raw", {})


def type_date(*, allow_missing: bool = False) -> FieldType:
    """One calendar date from 0000-01-01 to 9999-12-31.

    With `allow_missing`, the value can be `r8.missing`.
    """
    return field_type("R8::type_date", locals())


def type_posixct(
    *,
    zone: str | None = None,
    round_to_microsecond: bool = False,
    allow_missing: bool = False,
) -> FieldType:
    """One instant, in whole microseconds, of the time zone `zone`.

    `zone` is a name of the IANA time zone database, such as "America/New_York", and
    is part of the type; without it, the zone is unset. With `round_to_microsecond`,
    an instant between two microseconds is read as the nearest one without a message.
    With `allow_missing`, the value can be `r8.missing`.
    """
    return field_type("R8::type_posixct", locals())


def type_posixct_open(
    *, round_to_microsecond: bool = False, allow_missing: bool = False
) -> FieldType:
    """One instant of any time zone, which keeps its zone.

    Equality and the hash compare the instants without their zones. A JSON document
    states the zone beside the instant, which it writes in UTC.
    `round_to_microsecond` is that of `type_posixct()`.
    With `allow_missing`, the value can be `r8.missing`.
    """
    return field_type("R8::type_posixct_open", locals())


def type_civil_datetime(*, allow_missing: bool = False) -> FieldType:
    """One calendar date and time of day without a time zone, in whole microseconds.

    With `allow_missing`, the value can be `r8.missing`.
    """
    return field_type("R8::type_civil_datetime", locals())


def type_factor(
    levels: Strings, *, ordered: bool = False, allow_missing: bool = False
) -> FieldType:
    """A list of categorical values of the levels `levels`.

    The levels, in their order, and `ordered` are part of the type. A field or a column of
    it reads as an `r8.Categorical`, and with `ordered` as an `r8.Ordinal`, whose levels are
    given from the lowest. It takes a list of labels too.
    With `allow_missing`, a label can be `r8.missing`.
    """
    return field_type("R8::type_factor", locals())


def type_factor_open(
    *, ordered: bool = False, allow_missing: bool = False
) -> FieldType:
    """A list of categorical values whose levels each value carries: an `r8.Categorical`,
    or an `r8.Ordinal` with `ordered`. A list of labels is refused, since it states no
    levels.
    With `allow_missing`, a label can be `r8.missing`.
    """
    return field_type("R8::type_factor_open", locals())


def type_file(
    *, format: str | None = None, secondary_files: Strings | None = None
) -> FieldType:
    """One file, an `r8.File`, which `r8.File("s1.bam")` reads.

    `format` is the format that its contents or its name must state, such as `"bam"`,
    `"vcf.gz"`, or `"csv"`. `secondary_files` holds the endings of the files that must
    have been read with it: `".bai"` for `s1.bam.bai` beside `s1.bam`, and `"^.dict"`
    for `genome.dict` beside `genome.fa`. A path is refused with the call that reads it.
    """
    return field_type("R8::type_file", locals())


def type_directory(*, must_contain: Strings | None = None) -> FieldType:
    """One directory, an `r8.Directory`, which `r8.Directory("quant")` reads.

    `must_contain` holds the paths of the files and the directories that must be in it,
    relative to it, such as `"logs/run.txt"`.
    """
    return field_type("R8::type_directory", locals())


def type_semi_structured() -> FieldType:
    """A value without a declared type: `None`, `True` or `False`, an integer, a
    double, a string, a list, or a dictionary of such values."""
    return field_type("R8::type_semi_structured", {})


def type_vec(
    type: FieldType,
    *,
    min_length: int | None = None,
    max_length: int | None = None,
    unique: bool = False,
) -> FieldType:
    """A list of values of the type `type`.

    `min_length` and `max_length` are the fewest and the most elements. With `unique`,
    the elements are distinct.
    """
    return field_type("R8::type_vec", locals())


def type_btree_map(type: FieldType, *, keys: FieldType | None = None) -> FieldType:
    """A map from strings to values of the type `type`, sorted by key.

    `keys` is a `type_character()` that each key satisfies.
    """
    return field_type("R8::type_btree_map", locals())


def type_index_map(type: FieldType, *, keys: FieldType | None = None) -> FieldType:
    """A map from strings to values of the type `type`, whose order is part of the
    value.

    `keys` is a `type_character()` that each key satisfies.
    """
    return field_type("R8::type_index_map", locals())


def type_matrix(
    type: FieldType, *, nrow: int | None = None, ncol: int | None = None
) -> FieldType:
    """A dense matrix of the scalar type `type`, of `nrow` rows and `ncol` columns
    where they are given."""
    return field_type("R8::type_matrix", locals())


def type_array(type: FieldType, *, dim: Integers | None = None) -> FieldType:
    """A dense array of the scalar type `type`, of the dimensions `dim` where they are
    given."""
    return field_type("R8::type_array", locals())


def type_sparse_matrix(
    type: FieldType | None = None,
    *,
    nrow: int | None = None,
    ncol: int | None = None,
) -> FieldType:
    """A sparse matrix in compressed column form, of `type_double()` unless `type` is
    given."""
    if type is None:
        type = type_double()
    return field_type("R8::type_sparse_matrix", locals())


def optional(type: FieldType) -> FieldType:
    """A value of the type `type`, or `None`.

    `None` is the absent value: that of a field or an argument which a call leaves out.
    A missing value, `r8.missing`, is one that the type admits by `allow_missing=True` in
    its own call. A column, an element of an array, and a value of a map are never absent,
    and take no type of `optional()`.
    """
    return field_type("R8::optional", locals())


def field(
    type: FieldType | None = None,
    *,
    default: Any = ...,
    description: str = "",
    unit: str | None = None,
    sensitive: bool = False,
) -> Field:
    """A field of a class of `r8.Struct` that states more than its type.

    A value that leaves the field out holds `default`, which the type checks where
    the class is declared; without it, the field is required. `description` says what
    the field holds, and `unit` its unit, such as "mg/L". The value of a `sensitive`
    field is withheld from messages and prints, and `expose()` alone reads it. A field
    of a declared class takes its type from its annotation, and `type` is left out.
    """
    return _core.field(locals())


def column(
    type: FieldType,
    *,
    name: str | None = None,
    description: str = "",
    unit: str | None = None,
    sensitive: bool = False,
    unique: bool = False,
    required: bool = True,
) -> Column:
    """A column of a class of `r8.Table`, whose cells are of the type `type`.

    `name` is the column's name where the attribute is another, such as `"mean sbp"`.
    `description` says what the column holds, and `unit` its unit, such as "mg/L". The
    cells of a `sensitive` column are withheld from messages, prints, and reads of the
    column; the `.r8d` file holds them. No two cells of a `unique` column are equal. A table can lack a column with `required=False`.
    """
    return _core.column(locals())
