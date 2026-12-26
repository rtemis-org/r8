"""Python binding of the R8 type system.

A class of `Struct` declares a type, whose fields take their types from `type_double()`
and the other functions of types, and a call of the class makes a value. The Rust core
checks each declaration and each value. The module `rtemis.r8._core` holds the
operations of the core over Python's objects.
"""

from rtemis.r8._core import FieldType, Rule, Vec
from rtemis.r8._errors import DeclarationError, DocumentError, Error, ValidationError
from rtemis.r8._files import read, write
from rtemis.r8._struct import Struct, rule
from rtemis.r8._types import (
    field,
    optional,
    type_array,
    type_btree_map,
    type_character,
    type_civil_datetime,
    type_date,
    type_double,
    type_factor,
    type_factor_open,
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
    "DeclarationError",
    "DocumentError",
    "Error",
    "FieldType",
    "Rule",
    "Struct",
    "ValidationError",
    "Vec",
    "field",
    "optional",
    "read",
    "rule",
    "type_array",
    "type_btree_map",
    "type_character",
    "type_civil_datetime",
    "type_date",
    "type_double",
    "type_factor",
    "type_factor_open",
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
]
