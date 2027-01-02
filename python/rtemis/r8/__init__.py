"""Python binding of the R8 type system.

A class of `Struct` declares a type of values, a class of `Enum` a type whose values are
of several variants, and a class of `Table` a type of tables.
Their fields and columns take their types from `type_double()` and the other functions of
types, and a call of the class makes a value or a table. The Rust core checks each
declaration, each value, and each table. The module `rtemis.r8._core` holds the
operations of the core over Python's objects.
"""

from rtemis.r8._core import (
    Categorical,
    Directory,
    Expr,
    FieldType,
    File,
    FileContents,
    Ordinal,
    Rule,
    Vec,
)
from rtemis.r8._enum import Enum, Variant
from rtemis.r8._errors import (
    ColumnNotFoundError,
    DeclarationError,
    DocumentError,
    Error,
    ValidationError,
)
from rtemis.r8._expr import col
from rtemis.r8._files import read, read_table, write, write_table
from rtemis.r8._json import from_json, to_json, to_json_schema
from rtemis.r8._level import Level
from rtemis.r8._missing import Missing, is_missing, missing
from rtemis.r8._sensitive import expose
from rtemis.r8._struct import Struct, rule
from rtemis.r8._table import Table, bind, convert
from rtemis.r8._types import (
    column,
    field,
    optional,
    type_array,
    type_btree_map,
    type_character,
    type_civil_datetime,
    type_date,
    type_directory,
    type_double,
    type_factor,
    type_factor_open,
    type_file,
    type_index_map,
    type_integer,
    type_logical,
    type_matrix,
    type_position,
    type_posixct,
    type_posixct_open,
    type_raw,
    type_semi_structured,
    type_sparse_matrix,
    type_vec,
)

__all__ = [
    "Categorical",
    "ColumnNotFoundError",
    "DeclarationError",
    "Directory",
    "DocumentError",
    "Enum",
    "Error",
    "Expr",
    "FieldType",
    "File",
    "FileContents",
    "Level",
    "Missing",
    "Ordinal",
    "Rule",
    "Struct",
    "Table",
    "ValidationError",
    "Variant",
    "Vec",
    "bind",
    "col",
    "column",
    "convert",
    "expose",
    "field",
    "from_json",
    "is_missing",
    "missing",
    "optional",
    "read",
    "read_table",
    "rule",
    "to_json",
    "to_json_schema",
    "type_array",
    "type_btree_map",
    "type_character",
    "type_civil_datetime",
    "type_date",
    "type_directory",
    "type_double",
    "type_factor",
    "type_factor_open",
    "type_file",
    "type_index_map",
    "type_integer",
    "type_logical",
    "type_matrix",
    "type_position",
    "type_posixct",
    "type_posixct_open",
    "type_raw",
    "type_semi_structured",
    "type_sparse_matrix",
    "type_vec",
    "write",
    "write_table",
]
