"""An item of an `r8.Ordinal`."""

from collections.abc import Sequence
from typing import Any, Self, final

from rtemis.r8 import _core


@final
class Level(str):
    """A label of an `r8.Ordinal`: a `str` that compares by the order of the levels.

    With the levels "mild", "severe", and "critical", in this order, `x[0] < "severe"` is
    true for "mild" alone, and `max(x)` is "critical" where a label is. The other text of a
    comparison is an item of the same levels or names one of them; any other text raises
    `ValueError`, and an item of other levels `TypeError`.

    `==` and the hash are those of the text. `str(x[0])`, an f-string, and a method such as
    `upper()` give a plain `str`, which compares by the alphabet.
    """

    __module__ = "rtemis.r8"
    __slots__ = ("_levels", "_rank")
    _levels: tuple[str, ...]
    _rank: int

    def __new__(cls, label: str, levels: Sequence[str]) -> Self:
        text, levels = str(label), tuple(levels)
        if text not in levels:
            _core.refuse_level(text, levels, True)
        return cls._at(text, levels, levels.index(text))

    @classmethod
    def _at(cls, text: str, levels: tuple[str, ...], rank: int) -> Self:
        """The item of the level `text`, the one at the position `rank` of `levels`."""
        x = str.__new__(cls, text)
        x._levels = levels
        x._rank = rank
        return x

    def _rank_of(self, other: object) -> int | None:
        """The position of the level that `other` names; `None` for an object that is no
        text."""
        if type(other) is Level:
            if other._levels is self._levels or other._levels == self._levels:
                return other._rank
            _core.refuse_levels()
        if not isinstance(other, str):
            return None
        text = str(other)
        if text not in self._levels:
            _core.refuse_level(text, self._levels, False)
        return self._levels.index(text)

    def __lt__(self, other: str) -> bool:
        rank = self._rank_of(other)
        return NotImplemented if rank is None else self._rank < rank

    def __le__(self, other: str) -> bool:
        rank = self._rank_of(other)
        return NotImplemented if rank is None else self._rank <= rank

    def __gt__(self, other: str) -> bool:
        rank = self._rank_of(other)
        return NotImplemented if rank is None else self._rank > rank

    def __ge__(self, other: str) -> bool:
        rank = self._rank_of(other)
        return NotImplemented if rank is None else self._rank >= rank

    def __reduce__(self) -> tuple[Any, ...]:
        return Level, (str(self), self._levels)
