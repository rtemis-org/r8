"""The `.r8d` files of values and tables, which R and the r8 shell read and write as well."""

import os
from collections.abc import Sequence
from typing import Any

from rtemis.r8 import _core
from rtemis.r8._enum import Variant
from rtemis.r8._struct import Struct
from rtemis.r8._table import Table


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


# A traceback and `help()` name each function by the module that exports it.
read.__module__ = write.__module__ = "rtemis.r8"
