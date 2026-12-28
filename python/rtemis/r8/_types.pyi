"""The functions of `_types.py` as a type checker reads them: the call of a type is a
value of the field that it declares, so that `n: int = r8.type_integer()` and
`r8.type_vec(r8.type_double())` at `r8.Vec[float]` are accepted, and a declared class
stands for its values. mypy and pyright report an annotation that differs from its type;
ty leaves it to the class statement, which refuses it. A type whose values have no Python
type yet is `Any`, and so is an enum, whose values `Kernel.Value` annotates.
"""

from collections.abc import Buffer, Sequence
from datetime import date, datetime
from typing import Any, Literal, overload

from rtemis.r8._core import Categorical, Directory, File, Ordinal, Vec
from rtemis.r8._enum import EnumMeta
from rtemis.r8._missing import Missing

type Strings = str | Sequence[str]
type Integers = int | Sequence[int] | Buffer
type Numbers = float | Sequence[float] | Buffer

@overload
def type_logical(*, allow_missing: Literal[False] = False) -> bool: ...
@overload
def type_logical(*, allow_missing: Literal[True]) -> bool | Missing: ...
@overload
def type_integer(
    *,
    min: int | None = None,
    max: int | None = None,
    values: Integers | None = None,
    whole_doubles: bool = False,
    allow_missing: Literal[False] = False,
) -> int: ...
@overload
def type_integer(
    *,
    min: int | None = None,
    max: int | None = None,
    values: Integers | None = None,
    whole_doubles: bool = False,
    allow_missing: Literal[True],
) -> int | Missing: ...
@overload
def type_position(*, allow_missing: Literal[False] = False) -> int: ...
@overload
def type_position(*, allow_missing: Literal[True]) -> int | Missing: ...
@overload
def type_double(
    *,
    min: float | None = None,
    max: float | None = None,
    exclusive_min: float | None = None,
    exclusive_max: float | None = None,
    values: Numbers | None = None,
    integers: bool = False,
    allow_missing: Literal[False] = False,
) -> float: ...
@overload
def type_double(
    *,
    min: float | None = None,
    max: float | None = None,
    exclusive_min: float | None = None,
    exclusive_max: float | None = None,
    values: Numbers | None = None,
    integers: bool = False,
    allow_missing: Literal[True],
) -> float | Missing: ...
@overload
def type_character(
    *,
    pattern: str | None = None,
    values: Strings | None = None,
    allow_missing: Literal[False] = False,
) -> str: ...
@overload
def type_character(
    *,
    pattern: str | None = None,
    values: Strings | None = None,
    allow_missing: Literal[True],
) -> str | Missing: ...
def type_raw() -> bytes: ...
@overload
def type_date(*, allow_missing: Literal[False] = False) -> date: ...
@overload
def type_date(*, allow_missing: Literal[True]) -> date | Missing: ...
@overload
def type_posixct(
    *,
    zone: str | None = None,
    round_to_microsecond: bool = False,
    allow_missing: Literal[False] = False,
) -> datetime: ...
@overload
def type_posixct(
    *,
    zone: str | None = None,
    round_to_microsecond: bool = False,
    allow_missing: Literal[True],
) -> datetime | Missing: ...
@overload
def type_posixct_open(
    *, round_to_microsecond: bool = False, allow_missing: Literal[False] = False
) -> datetime: ...
@overload
def type_posixct_open(
    *, round_to_microsecond: bool = False, allow_missing: Literal[True]
) -> datetime | Missing: ...
@overload
def type_civil_datetime(*, allow_missing: Literal[False] = False) -> datetime: ...
@overload
def type_civil_datetime(*, allow_missing: Literal[True]) -> datetime | Missing: ...
@overload
def type_factor(
    levels: Strings, *, ordered: Literal[False] = False, allow_missing: bool = False
) -> Categorical: ...
@overload
def type_factor(
    levels: Strings, *, ordered: Literal[True], allow_missing: bool = False
) -> Ordinal: ...
@overload
def type_factor_open(
    *, ordered: Literal[False] = False, allow_missing: bool = False
) -> Categorical: ...
@overload
def type_factor_open(
    *, ordered: Literal[True], allow_missing: bool = False
) -> Ordinal: ...
def type_file(
    *, format: str | None = None, secondary_files: Strings | None = None
) -> File: ...
def type_directory(*, must_contain: Strings | None = None) -> Directory: ...
def type_semi_structured() -> Any: ...
@overload
def type_vec(
    type: EnumMeta,
    *,
    min_length: int | None = None,
    max_length: int | None = None,
    unique: bool = False,
) -> Vec[Any]: ...
@overload
def type_vec[T](
    type: type[T],
    *,
    min_length: int | None = None,
    max_length: int | None = None,
    unique: bool = False,
) -> Vec[T]: ...
@overload
def type_vec[T](
    type: T,
    *,
    min_length: int | None = None,
    max_length: int | None = None,
    unique: bool = False,
) -> Vec[T]: ...
def type_btree_map(type: Any, *, keys: str | None = None) -> Any: ...
def type_index_map(type: Any, *, keys: str | None = None) -> Any: ...
def type_matrix(
    type: Any, *, nrow: int | None = None, ncol: int | None = None
) -> Any: ...
def type_array(type: Any, *, dim: Integers | None = None) -> Any: ...
def type_sparse_matrix(
    type: Any = None,
    *,
    nrow: int | None = None,
    ncol: int | None = None,
) -> Any: ...
@overload
def optional(type: EnumMeta) -> Any: ...
@overload
def optional[T](type: type[T]) -> T | None: ...
@overload
def optional[T](type: T) -> T | None: ...
@overload
def field(
    type: EnumMeta,
    *,
    default: Any = ...,
    description: str = "",
    unit: str | None = None,
    sensitive: bool = False,
) -> Any: ...
@overload
def field[T](
    type: type[T],
    *,
    default: Any = ...,
    description: str = "",
    unit: str | None = None,
    sensitive: bool = False,
) -> T: ...
@overload
def field[T](
    type: T,
    *,
    default: Any = ...,
    description: str = "",
    unit: str | None = None,
    sensitive: bool = False,
) -> T: ...
@overload
def field(
    type: None = None,
    *,
    default: Any = ...,
    description: str = "",
    unit: str | None = None,
    sensitive: bool = False,
) -> Any: ...
@overload
def column(
    type: EnumMeta,
    *,
    name: str | None = None,
    description: str = "",
    unit: str | None = None,
    sensitive: bool = False,
    unique: bool = False,
    required: bool = True,
) -> Vec[Any]: ...
@overload
def column[T: Categorical | Ordinal](  # pyright: ignore[reportOverlappingOverload]
    type: T,
    *,
    name: str | None = None,
    description: str = "",
    unit: str | None = None,
    sensitive: bool = False,
    unique: bool = False,
    required: bool = True,
) -> T: ...
@overload
def column[T](
    type: type[T],
    *,
    name: str | None = None,
    description: str = "",
    unit: str | None = None,
    sensitive: bool = False,
    unique: bool = False,
    required: bool = True,
) -> Vec[T]: ...
@overload
def column[T](
    type: T,
    *,
    name: str | None = None,
    description: str = "",
    unit: str | None = None,
    sensitive: bool = False,
    unique: bool = False,
    required: bool = True,
) -> Vec[T]: ...
