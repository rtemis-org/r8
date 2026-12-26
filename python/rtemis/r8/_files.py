"""The `.r8d` files of values, which R and the r8 shell read and write as well."""

import os
from typing import Any

from rtemis.r8 import _core
from rtemis.r8._struct import Struct


def read(file: str | os.PathLike[str]) -> Any:
    """The value of the `.r8d` file `file`, checked whole.

    The value is of the class that declares its type as the file does. Where no class
    statement of the session does, it is of a class that `read()` makes from the
    declaration in the file, and the message of the read says so::

        gbm = r8.read("model.r8d")

    `~` at the start of a path is the home directory. A path of no file raises
    `FileNotFoundError`, a damaged file `DocumentError`, and a file whose value is
    outside its declaration `ValidationError`.
    """
    return _core.read(file)


def write(x: Struct, file: str | os.PathLike[str], *, overwrite: bool = False) -> None:
    """Writes the value `x` with its declaration as the `.r8d` file `file`.

    A file at that path stays as it is, and `FileExistsError` is raised, unless
    `overwrite` is true. The file is written whole or not at all. The content of a
    `sensitive` field is in the file::

        r8.write(gbm, "model.r8d")
    """
    _core.write(x, file, overwrite)


# A traceback and `help()` name each function by the module that exports it.
read.__module__ = write.__module__ = "rtemis.r8"
