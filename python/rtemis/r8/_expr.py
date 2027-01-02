"""`col`, by whose attributes a program names the columns of an expression, and the types of
what an expression takes."""

from collections.abc import Buffer, Sequence
from datetime import date
from typing import SupportsIndex

from rtemis.r8 import _core
from rtemis.r8._core import Expr

type Constant = bool | float | str | date | SupportsIndex | Buffer | Sequence[Constant]
type Operand = Expr | Constant

col = _core.columns()
