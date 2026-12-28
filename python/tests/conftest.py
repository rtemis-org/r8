"""The check of the exceptions that R8's module raises during the tests.

The Rust core words every refusal: an exception that a function or a method of
`rtemis.r8._core` raises has the core's code of the refusal as its `code`, and a text
that the core words. Python's monitoring of execution
(`sys.monitoring`) watches each call of the module's functions, its type
`Declarations`, and its methods, and the exception that such a call raises in
the frame that made it; an exception that Python code raised inside the call,
such as an export's `__buffer__()`, passes. An exception without a code is recorded once for each function, class, and message, the
numbers and the quoted names of its first line written `N`, `"x"`, and
`` `x` ``, with its test. The session fails at its end with each one that
`conditions-without-code.tsv` does not list. The list only shrinks
(`just check-host-wording` in r8), and it is empty at the release of 0.7.0.

A message that ends without a suggestion, because the calls that the core suggests are of
functions that Python lacks, is recorded by the core of a debug build. The session fails
at its end with each one that `messages-without-suggestion.tsv` does not list. The core of
a debug build also records each suggestion that a message gives, and the session fails
where one names a call `r8.name()` of a function that the package lacks, or a call
`x.name()` of a method that no object of a user has. A bare name, such as `mean()`, can be
of r8's text, and is not looked up.

The session also writes the report of the runner of the conformance corpus
(`test_corpus.py`): one line of JSON for each case, its suite, `id`, `op`, and
`status`, `passed`, `failed`, or `skipped`, with the reason of a skip, to
`target/conformance/python/rtemis-r8.jsonl` at the root of the repository
(`conformance/README.md`, "Hosts and reports"). A case that runs in two forms
fails where either fails, and is skipped where both skip.
"""

import copy
import datetime
import json
import os
import re
import sys
from pathlib import Path
from typing import Any

import numpy as np
import pytest

from rtemis import r8
from rtemis.r8 import _core

MODULE = "rtemis.r8._core"
LISTED = Path(__file__).with_name("conditions-without-code.tsv")
UNSUGGESTED = Path(__file__).with_name("messages-without-suggestion.tsv")
CODE = re.compile(r"[a-z][a-z0-9_]*")
monitoring = sys.monitoring
# A tool ID that Python assigns to no tool of its own.
TOOL = 3

pending: dict[int, str] = {}
found: dict[str, str] = {}
test = {"id": ""}
# The report of the corpus's cases, by `<suite>:<id>`, in the order of their
# first run.
corpus: dict[str, dict[str, Any]] = {}
REPORT = (
    Path(__file__).parents[2] / "target" / "conformance" / "python" / "rtemis-r8.jsonl"
)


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
    if CODE.fullmatch(str(getattr(exception, "code", ""))):
        return
    key = f"{name}\t{type(exception).__name__}\t{pattern(str(exception))}"
    found.setdefault(key, test["id"])


def listed(file: Path) -> set[str]:
    """The keys that `file` lists, one on each line without a `#`."""
    if not file.exists():
        return set()
    lines = file.read_text(encoding="utf-8").splitlines()
    return {x for x in lines if x and not x.startswith("#")}


def pytest_sessionstart(session: pytest.Session) -> None:
    monitoring.use_tool_id(TOOL, "R8's check of conditions")
    monitoring.register_callback(TOOL, monitoring.events.CALL, on_call)
    monitoring.register_callback(TOOL, monitoring.events.C_RAISE, on_c_raise)
    monitoring.register_callback(TOOL, monitoring.events.RAISE, on_raise)
    monitoring.set_events(TOOL, monitoring.events.CALL | monitoring.events.RAISE)


@pytest.fixture(scope="session", autouse=True)
def data_folder(tmp_path_factory: pytest.TempPathFactory) -> None:
    """Keeps the hashes of files in a folder of the tests, not in the user's own."""
    os.environ["R8_DATA_DIR"] = str(tmp_path_factory.mktemp("data"))


@pytest.fixture(autouse=True)
def running_test(request: pytest.FixtureRequest) -> None:
    """Names the test that is running, for each condition that it records."""
    test["id"] = request.node.nodeid


@pytest.hookimpl(wrapper=True)
def pytest_runtest_makereport(item: pytest.Item, call: pytest.CallInfo) -> Any:
    """Counts the outcome of a run of a case of the corpus, the parameter
    `case` of `test_corpus.py`: its call, or the setup that skips or fails it,
    with the reason of a skip."""
    report = yield
    callspec = getattr(item, "callspec", None)
    case = callspec.params.get("case") if callspec is not None else None
    if case is None or (report.when != "call" and report.passed):
        return report
    runs = corpus.setdefault(
        case.name,
        {
            "suite": case.suite,
            "id": case.body["id"],
            "op": case.body["op"],
            "passed": 0,
            "skipped": 0,
            "failed": 0,
        },
    )
    runs[report.outcome] += 1
    if report.skipped:
        longrepr = report.longrepr
        reason = longrepr[2] if isinstance(longrepr, tuple) else str(longrepr)
        # pytest writes a skip's reason after "Skipped: ".
        runs["reason"] = reason.removeprefix("Skipped: ")
    return report


def corpus_line(runs: dict[str, Any]) -> dict[str, Any]:
    """The report's line of a case from the counts of its runs: `failed` where
    a run failed, `skipped` where every run skipped, and `passed` otherwise."""
    line = {k: runs[k] for k in ("suite", "id", "op")}
    if runs["failed"]:
        line["status"] = "failed"
    elif runs["skipped"] and not runs["passed"]:
        line["status"] = "skipped"
        line["reason"] = runs["reason"]
    else:
        line["status"] = "passed"
    return line


def unknown_calls(suggestions: list[str]) -> dict[str, str]:
    """The calls that `suggestions` name and Python lacks, each with a suggestion. A text
    within quotes, which can be r8's, is passed over."""
    objects: tuple[object, ...] = (
        *(r8.Table, r8.Struct, r8.Vec, r8.Categorical, r8.Ordinal, r8.Rule),
        *(copy, datetime.datetime, datetime.timedelta, np, np.ndarray),
    )
    unknown: dict[str, str] = {}
    for text in suggestions:
        code = re.sub(r'"(\\.|[^"\\])*"', '""', text)
        for owner, name in re.findall(r"\b([a-z]\w*)\.(\w+)\(", code):
            places = (r8,) if owner == "r8" else objects
            if not any(hasattr(x, name) for x in places):
                unknown.setdefault(f"{owner}.{name}()", text)
        # The core's name of `allow_missing`.
        if re.search(r"\bna=", code):
            unknown.setdefault("na=", text)
    return unknown


def pytest_sessionfinish(session: pytest.Session, exitstatus: int) -> None:
    if corpus:
        REPORT.parent.mkdir(parents=True, exist_ok=True)
        lines = (json.dumps(corpus_line(runs)) + "\n" for runs in corpus.values())
        REPORT.write_text("".join(lines), encoding="utf-8")
    monitoring.set_events(TOOL, 0)
    monitoring.free_tool_id(TOOL)
    # A release build of the module records no message.
    recorded = _core.messages_without_suggestion()
    if new := sorted(set(recorded) - listed(UNSUGGESTED)):
        lines = "\n".join(f"  {k}" for k in new)
        sys.stderr.write(
            f"\n{len(new)} messages of R8 whose suggestions Python cannot run, which "
            "messages-without-suggestion.tsv does not list (code, and functions "
            f"suggested):\n{lines}\n"
        )
        session.exitstatus = pytest.ExitCode.TESTS_FAILED
    if new := unknown_calls(_core.suggestions_given()):
        lines = "\n".join(f"  {k}\n    in {text}" for k, text in new.items())
        sys.stderr.write(
            f"\n{len(new)} calls that the suggestions of R8 name and Python lacks:\n"
            f"{lines}\n"
        )
        session.exitstatus = pytest.ExitCode.TESTS_FAILED
    keys = sorted(set(found) - listed(LISTED))
    if not keys:
        return
    lines = "\n".join(f"  {k}\n    in {found[k]}" for k in keys)
    sys.stderr.write(
        f"\n{len(keys)} exceptions of R8 without a code of the core, which "
        "conditions-without-code.tsv does not list (function, class, and "
        f"message):\n{lines}\n"
    )
    session.exitstatus = pytest.ExitCode.TESTS_FAILED
