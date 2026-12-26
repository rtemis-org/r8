"""The read of a sensitive field."""

from typing import Any

from rtemis.r8 import _core
from rtemis.r8._enum import Variant
from rtemis.r8._struct import Struct


def expose(x: Struct | Variant, name: str) -> Any:
    """The content of the sensitive field `name` of the value `x`.

    A field declared with `sensitive=True` shows as `<sensitive>` in prints and messages,
    and a read of it as an attribute is refused. This call reads it, and what it returns
    is a plain object, which prints show::

        token = r8.expose(login, "token")

    `name` is the name of a sensitive field; that of another field raises `ValueError`.
    The mark keeps content out of prints, messages, and logs. It is no control of access.
    """
    return _core.expose(x, name)


# A traceback and `help()` name the function by the module that exports it.
expose.__module__ = "rtemis.r8"
