"""The check of the exceptions that R8's module raises during the tests.

Rule `core-decides-host-converts`: an exception that a function or a method of
`rtemis.r8._core` raises is an `R8Error` whose `code` is the core's code of
the refusal, and whose text the core words. Python's monitoring of execution
(`sys.monitoring`) watches each call of the module's functions, its type
`Declarations`, and its methods, and the exception that such a call raises in
the frame that made it; an exception that Python code raised inside the call,
such as an export's `__buffer__()`, passes. An exception of another class, or
without a code, is recorded once for each function, class, and message, the
numbers and the quoted names of its first line written `N`, `"x"`, and
`` `x` ``, with its test. The session fails at its end with each one that
`conditions-without-code.tsv` does not list. The list only shrinks (`just
check-host-wording` in r8), and it is empty at the release of 0.7.0.
spec: R8/cleanup#the-check-of-conditions-in-the-tests
"""

import re
import sys
from pathlib import Path

import pytest

from rtemis.r8 import _core

MODULE = "rtemis.r8._core"
LISTED = Path(__file__).with_name("conditions-without-code.tsv")
CODE = re.compile(r"[a-z][a-z0-9_]*")
monitoring = sys.monitoring
# A tool ID that Python assigns to no tool of its own.
TOOL = 3

pending: dict[int, str] = {}
found: dict[str, str] = {}
test = {"id": ""}


def r8_name(callable: object) -> str | None:
    """The qualified name of `callable` where it is a function, a type, or a
    method of R8's module, and `None` otherwise."""
    module = getattr(callable, "__module__", None)
    if module is None:
        # A method: its descriptor names its type, and a bound method its
        # instance.
        owner = getattr(callable, "__objclass__", None)
        if owner is None and hasattr(callable, "__self__"):
            owner = type(callable.__self__)
        module = getattr(owner, "__module__", None)
    if module != MODULE:
        return None
    return getattr(callable, "__qualname__", None) or getattr(callable, "__name__", "?")


def on_call(code, offset, callable, arg0):
    """Watches the calls of R8's module; every other call site is left."""
    return None if r8_name(callable) else monitoring.DISABLE


def on_c_raise(code, offset, callable, arg0):
    """Marks the frame of `code`, whose call of R8's module raised."""
    name = r8_name(callable)
    if name:
        pending[id(code)] = name


def pattern(text: str) -> str:
    """The first line of `text`, its numbers and quoted names generalized."""
    first = text.split("\n", 1)[0]
    first = re.sub(r"`[^`]*`", "`x`", first)
    first = re.sub(r'"[^"]*"', '"x"', first)
    return re.sub(r"\b[0-9]+(\.[0-9]+)?\b", "N", first)


def on_raise(code, offset, exception):
    """Checks the exception of a call of R8's module in the frame that made
    the call."""
    name = pending.pop(id(code), None)
    if name is None:
        return
    # An exception that Python code raised inside R8's call, such as an
    # export's `__buffer__()`, passes through R8 unchanged: its traceback
    # holds that code's frame.
    tb = exception.__traceback__
    while tb is not None:
        if tb.tb_frame.f_code is not code:
            return
        tb = tb.tb_next
    if isinstance(exception, _core.R8Error) and CODE.fullmatch(
        str(getattr(exception, "code", ""))
    ):
        return
    key = f"{name}\t{type(exception).__name__}\t{pattern(str(exception))}"
    found.setdefault(key, test["id"])


def listed() -> set[str]:
    """The keys that `conditions-without-code.tsv` lists."""
    if not LISTED.exists():
        return set()
    lines = LISTED.read_text(encoding="utf-8").splitlines()
    return {x for x in lines if x and not x.startswith("#")}


def pytest_sessionstart(session: pytest.Session) -> None:
    monitoring.use_tool_id(TOOL, "R8's check of conditions")
    monitoring.register_callback(TOOL, monitoring.events.CALL, on_call)
    monitoring.register_callback(TOOL, monitoring.events.C_RAISE, on_c_raise)
    monitoring.register_callback(TOOL, monitoring.events.RAISE, on_raise)
    monitoring.set_events(TOOL, monitoring.events.CALL | monitoring.events.RAISE)


@pytest.fixture(autouse=True)
def running_test(request: pytest.FixtureRequest) -> None:
    """Names the test that is running, for each condition that it records."""
    test["id"] = request.node.nodeid


def pytest_sessionfinish(session: pytest.Session, exitstatus: int) -> None:
    monitoring.set_events(TOOL, 0)
    monitoring.free_tool_id(TOOL)
    keys = sorted(set(found) - listed())
    if not keys:
        return
    lines = "\n".join(f"  {k}\n    in {found[k]}" for k in keys)
    sys.stderr.write(
        f"\n{len(keys)} exceptions of R8 without a code of the core, which "
        "conditions-without-code.tsv does not list (function, class, and "
        f"message):\n{lines}\n"
    )
    session.exitstatus = pytest.ExitCode.TESTS_FAILED
