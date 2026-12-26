"""The JSON documents of values, tables, and types, which R and the r8 shell share."""

from typing import Literal, overload

from rtemis.r8 import _core
from rtemis.r8._enum import Enum, Variant
from rtemis.r8._struct import Struct
from rtemis.r8._table import Table


def to_json(
    x: Struct | Variant | Table | type[Struct | Enum | Table],
    *,
    declarations: bool = False,
    sensitive: Literal["refuse", "write"] = "refuse",
) -> str:
    """The JSON document of `x`, which `from_json()` reads back.

    A value or a table gives its type under `"$type"`, the versions and the hashes of the
    declarations that it was made under, and its fields or columns::

        text = r8.to_json(gbm)

    A class gives its declaration, an IR document. `to_json_schema()` gives the standard
    JSON Schema of a class.

    With `declarations=True` the document of a value holds the declarations as well, so
    that `from_json()` can say what differs after a class changes.

    JSON is plain text, and a value with a `sensitive` field at any depth raises
    `ValueError`; `sensitive="write"` puts the content of such fields into the document. A
    table with a sensitive column has no JSON document, and `write()` keeps it as a `.r8d`
    file.
    """
    return _core.write_document(x, declarations, sensitive)


@overload
def from_json[T: Struct | Table](
    type: type[T],
    json: str,
    *,
    declaration: Literal["registered", "any"] = ...,
) -> T: ...
@overload
def from_json(
    type: type[Enum],
    json: str,
    *,
    declaration: Literal["registered", "any"] = ...,
) -> Struct | Variant: ...
def from_json(
    type: type[Struct | Enum | Table],
    json: str,
    *,
    declaration: Literal["registered", "any"] = "registered",
) -> Struct | Variant | Table:
    """The value or the table of the class `type` in the JSON document `json`, checked whole.

    A field that the document leaves out takes its default. A value outside its
    declaration raises `ValidationError`, and a text that is no document and a document of
    another type raise `DocumentError`::

        gbm = r8.from_json(GBM, text)

    A document written under another declaration of the class raises `DocumentError`,
    unless it holds its declarations and its fields mean the same. `declaration="any"`
    reads it under the declaration of the class. A document written by hand needs
    `"$type"` and `"$types"`, and can leave out `"$declarations"`.
    """
    return _core.read_document(type, json, declaration)


def to_json_schema(type: type[Struct | Enum | Table]) -> str:
    """The JSON Schema (draft 2020-12) of the documents of the class `type`, as text.

    A program that reads or writes the documents without R8 checks them by it::

        schema = json.loads(r8.to_json_schema(GBM))

    Rules between fields that JSON Schema does not state are annotations under `"x-r8"`.
    """
    return _core.type_schema(type)


# A traceback and `help()` name each function by the module that exports it.
for _function in (to_json, from_json, to_json_schema):
    _function.__module__ = "rtemis.r8"
