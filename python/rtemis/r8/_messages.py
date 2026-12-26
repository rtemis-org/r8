"""The messages of a call that changes the form of a value it is given, such as an
array of integers that a field stores as doubles.

Each call gives one record of level `INFO` to the logger `rtemis.r8`, whose
`r8_changes` lists the changes, each its `code`, its `path`, and its `count`. Where the
application has configured no handler, R8 prints the message to the standard error,
once for each type and kind of change in a run. A level above `INFO` of the logger turns
the messages off.
"""

import logging
import sys
from typing import Any

_logger = logging.getLogger("rtemis.r8")


def run_that_prints() -> int | None:
    """The run whose messages R8 prints itself: the count of a cell of IPython, and 0 in
    a script. `None` where the logger has a handler or its level is above `INFO`."""
    if _logger.hasHandlers() or _logger.level > logging.INFO:
        return None
    ipython = sys.modules.get("IPython")
    shell = None if ipython is None else ipython.get_ipython()
    return getattr(shell, "execution_count", 0)


def report(text: str, changes: list[dict[str, Any]], prints: bool) -> None:
    """Gives the message `text` of `changes` to the logger, or prints it."""
    if prints:
        print(text, file=sys.stderr)
    else:
        _logger.info("%s", text, extra={"r8_changes": changes})
