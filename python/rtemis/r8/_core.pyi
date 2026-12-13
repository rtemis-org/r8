from collections.abc import Sequence
from typing import Any, Literal, final

class R8Error(ValueError):
    """A refusal of R8's core, with its stable code in `code`."""

    code: str

@final
class Declarations:
    """The declarations of IR documents, and the operations on their values."""

    def __new__(cls, documents: Sequence[str]) -> Declarations: ...
    def check(
        self,
        type: str,
        value: Any,
        *,
        reorder_levels: bool = False,
        round_to_microsecond: bool = False,
        drop_members: bool = False,
        sort_names: bool = False,
    ) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]: ...
    def canonical(self, type: str, value: Any) -> str: ...
    def document(self, type: str, value: Any) -> str: ...
    def hash(self, type: str, value: Any) -> str: ...
    def write_r8d(self, type: str, value: Any) -> bytes: ...

def check_declarations(json: str) -> list[dict[str, str]]: ...
def ir_same(original: Sequence[str], written: Sequence[str]) -> bool | None: ...
def math_library(
    name: Literal["platform", "portable"] | None = None,
) -> Literal["platform", "portable"]: ...
def read_r8d(bytes: bytes) -> tuple[str, Any, Declarations]: ...
