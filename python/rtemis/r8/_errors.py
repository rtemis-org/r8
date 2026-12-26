"""The exceptions of the package."""

from typing import Any


class Error(Exception):
    """An error of R8, with its stable code in `code`."""

    code: str


class DeclarationError(Error, TypeError):
    """A declaration that R8 refuses, such as a type of a pattern that does not
    compile."""


class ValidationError(Error, ValueError):
    """A value that R8 refuses, such as a field outside the bounds of its type.

    `problems` lists each problem as a dictionary: its `code`, its `path` as a JSON
    Pointer, its `message`, and its `suggestion` where there is one.
    """

    problems: list[dict[str, Any]]


class DocumentError(Error, ValueError):
    """A file that R8 does not read: a damaged one, one of another format, or one that a
    later version wrote.

    A path of no file raises `FileNotFoundError`.
    """


# A traceback names each class by the module that exports it.
for _class in (Error, DeclarationError, DocumentError, ValidationError):
    _class.__module__ = "rtemis.r8"
