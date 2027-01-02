"""The files that `r8` reads and writes: the `.r8d` files of values and tables, and table
files. R and the r8 shell read and write them as well."""

import os
from collections.abc import Mapping, Sequence
from string.templatelib import Template
from typing import Any, Literal, overload

from rtemis.r8 import _core
from rtemis.r8._core import Expr
from rtemis.r8._enum import Variant
from rtemis.r8._struct import Struct
from rtemis.r8._table import Table, refusing

type InferTypes = Literal["strict", "smart", "none"]
type TableFormat = Literal["csv", "tsv", "parquet"]
type Encoding = Literal["UTF-8", "latin1", "windows-1252"]


def read(
    file: str | os.PathLike[str], *, columns: str | Sequence[str] | None = None
) -> Any:
    """The value or the table of the `.r8d` file `file`, checked whole.

    It is of the class that declares its type as the file does. Where no class
    statement of the session does, the class is one that `read()` makes from the
    declaration in the file, and the message of the read says so::

        gbm = r8.read("model.r8d")

    `columns` names the columns of a table to read, in their order; the cells of the
    others are not read. A table that lacks a column that its type requires is of the
    type `R8::Raven`, which takes any columns, and a rule that reads a column left out
    does not hold for it, which a message says::

        doses = r8.read("visits.r8d", columns=["patient", "dose"])

    `~` at the start of a path is the home directory. A path of no file raises
    `FileNotFoundError`, a damaged file `DocumentError`, and a file whose value is
    outside its declaration `ValidationError`.
    """
    return _core.read(file, columns)


def write(
    x: Struct | Variant | Table,
    file: str | os.PathLike[str],
    *,
    overwrite: bool = False,
) -> None:
    """Writes the value or the table `x` with its declaration as the `.r8d` file `file`.

    A file at that path stays as it is, and `FileExistsError` is raised, unless
    `overwrite` is true. The file is written whole or not at all. The content of a
    `sensitive` field or column is in the file::

        r8.write(gbm, "model.r8d")
    """
    _core.write(x, file, overwrite)


@overload
def read_table(
    file: str | os.PathLike[str],
    type: None = None,
    *,
    columns: str | Sequence[str] | None = None,
    filter: str | Template | Expr | None = None,
    infer_types: InferTypes | None = None,
    missing_strings: str | Sequence[str] | None = None,
    missing_strings_in: Mapping[str, str | Sequence[str]] | None = None,
    missing_if_quoted: bool = True,
    format: TableFormat | None = None,
    header: bool | None = None,
    delimiter: str | None = None,
    encoding: Encoding | None = None,
    time_zone: str | None = None,
    descriptor: bool | str | os.PathLike[str] = True,
    memory_limit: float | None = None,
    verbosity: int = 1,
) -> Table: ...
@overload
def read_table[T: Table](
    file: str | os.PathLike[str],
    type: type[T],
    *,
    columns: str | Sequence[str] | None = None,
    filter: str | Template | Expr | None = None,
    infer_types: InferTypes | None = None,
    missing_strings: str | Sequence[str] | None = None,
    missing_strings_in: Mapping[str, str | Sequence[str]] | None = None,
    missing_if_quoted: bool = True,
    format: TableFormat | None = None,
    header: bool | None = None,
    delimiter: str | None = None,
    encoding: Encoding | None = None,
    time_zone: str | None = None,
    descriptor: bool | str | os.PathLike[str] = True,
    memory_limit: float | None = None,
    verbosity: int = 1,
) -> T: ...
@refusing
def read_table(
    file: str | os.PathLike[str],
    type: Any = None,
    *,
    columns: str | Sequence[str] | None = None,
    filter: str | Template | Expr | None = None,
    infer_types: InferTypes | None = None,
    missing_strings: str | Sequence[str] | None = None,
    missing_strings_in: Mapping[str, str | Sequence[str]] | None = None,
    missing_if_quoted: bool = True,
    format: TableFormat | None = None,
    header: bool | None = None,
    delimiter: str | None = None,
    encoding: Encoding | None = None,
    time_zone: str | None = None,
    descriptor: bool | str | os.PathLike[str] = True,
    memory_limit: float | None = None,
    verbosity: int = 1,
) -> Any:
    """The table of the CSV, TSV, or Parquet file `file`, every cell of it::

        labs = r8.read_table("labs.csv")
        labs = r8.read_table("labs.csv", Labs)

    With `type`, a class of `r8.Table`, each cell is read as the type of its column, and
    the table is checked whole. Without it, or for a column that the class does not
    declare, `infer_types` decides: "strict", the default, gives a column the type that
    every cell has, "smart" the one that samples of the cells show, and "none" text. A
    cell that does not read raises `ValidationError`, which lists the first of each column.

    `columns` names the columns to read, in their order, and `filter` is a condition as
    `Table.filter()` takes it, over any column of the file::

        r8.read_table("labs.csv", columns=["id", "crp"], filter="crp > 3")

    A cell is missing where it is empty or `NA`, or one of `missing_strings`, which takes
    the place of both; `missing_strings_in={"age": "-99"}` gives further texts for a column.
    With `missing_if_quoted=False`, a quoted cell of a column of text is a text.

    `format` is taken from the name of the file. For a CSV or TSV file, `delimiter` and
    `header`, whether the first line holds the names of the columns, are found from the
    first lines, and a file that leaves one of them open is refused with the call to
    write; `encoding` is "UTF-8" unless stated. Date-times without an offset are civil date-times, or with `time_zone`,
    such as "America/New_York", the instants of that zone.

    A file that `write_table()` wrote with a descriptor gives the table that it
    describes. `descriptor=False` reads the cells alone, and a path names another descriptor.

    `memory_limit` is the bytes that the call may take, and `verbosity=0` silences the
    messages. A path of no file raises `FileNotFoundError`, and a file whose text is damaged
    `DocumentError`.
    """
    return _core.read_table(
        file,
        type,
        columns=columns,
        filter=filter,
        infer_types=infer_types,
        missing_strings=missing_strings,
        missing_strings_in=missing_strings_in,
        missing_if_quoted=missing_if_quoted,
        format=format,
        header=header,
        delimiter=delimiter,
        encoding=encoding,
        time_zone=time_zone,
        descriptor=descriptor,
        memory_limit=memory_limit,
        verbosity=verbosity,
    )


@refusing
def write_table(
    x: Table,
    file: str | os.PathLike[str],
    *,
    format: TableFormat | None = None,
    delimiter: str | None = None,
    descriptor: bool = False,
    overwrite: bool = False,
    verbosity: int = 1,
) -> None:
    """Writes the cells of the table `x` as the CSV, TSV, or Parquet file `file`::

        r8.write_table(labs, "labs.csv")
        r8.write_table(labs, "labs.parquet")

    The name of the file gives the format, or `format` does, and `delimiter` stands between
    the cells of a CSV file in place of a comma. In a CSV or TSV file, a missing cell is
    empty, an instant is written in UTC, and a label as its text.

    The cells hold no unit and no rule. `descriptor=True` writes them with the types, in
    `labs.csv.r8h` beside `labs.csv` or within the Parquet file, so that `read_table()`
    gives the table written. A table with a column marked as sensitive is refused; `write()`
    writes it as a `.r8d` file.

    A file at that path stays as it is, and `FileExistsError` is raised, unless `overwrite`
    is true. The file is written whole or not at all. `verbosity=0` silences the messages.
    """
    _core.write_table(
        x,
        file,
        format=format,
        delimiter=delimiter,
        descriptor=descriptor,
        overwrite=overwrite,
        verbosity=verbosity,
    )


# A traceback and `help()` name each function by the module that exports it.
read.__module__ = read_table.__module__ = "rtemis.r8"
write.__module__ = write_table.__module__ = "rtemis.r8"
