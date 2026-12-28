"""What Jupyter and IPython show of a value, a table, and a class.

IPython calls `_repr_html_()` of an object, and of a class where it is a method of
Python, and `_repr_pretty_(printer, cycle)` of the class of the object.
"""

import json
import queue
import re
import sys
from collections.abc import Callable
from html import unescape
from types import MethodType, SimpleNamespace
from typing import Any, cast

import pytest

from rtemis import r8
from rtemis.r8._viewer import question

FORGED = "<script>alert(1)</script>"
SHOWN = "&lt;script&gt;alert(1)&lt;/script&gt;"


class Key(r8.Struct, namespace="notebook_test", description=FORGED):
    label: str = r8.type_character()
    token: str = r8.field(r8.type_character(), sensitive=True)


class Keys(r8.Table, namespace="notebook_test", rules=r8.rule("n > 0")):
    label: r8.Vec[str] = r8.column(r8.type_character(), name=FORGED)
    token: r8.Vec[str] = r8.column(r8.type_character(), sensitive=True)
    n: r8.Vec[int] = r8.column(r8.type_integer())


KEY = Key(label=FORGED, token="hunter2")
KEYS = Keys(label=[FORGED, "b"], token=["hunter2", "x"], n=[1, 2])


class Printer:
    """The two parts of IPython's printer that a class reads."""

    def __init__(self, depth: int) -> None:
        self.stack = list(range(depth))
        self.shown = ""

    def text(self, text: str) -> None:
        self.shown += text


def text_of(html: str) -> str:
    return unescape(re.sub("<[^>]*>", "", html))


def pretty(x: Any, depth: int = 1) -> str:
    printer = Printer(depth)
    type(x)._repr_pretty_(x, printer, False)
    return printer.shown


@pytest.mark.parametrize("x", [KEY, KEYS, Key, Keys], ids=str)
def test_html_escapes_each_text_and_withholds_what_is_sensitive(x: Any) -> None:
    shown = x._repr_html_()
    assert SHOWN in shown
    assert "<script" not in shown and "hunter2" not in shown


def test_the_html_of_a_value_and_of_a_table() -> None:
    value, table = KEY._repr_html_(), KEYS._repr_html_()
    assert value.startswith('<pre class="r8"') and "&lt;sensitive&gt;" in value
    assert "&lt;sensitive&gt;" in table
    # The lines of the box join, and it holds what `repr()` prints in 80 characters.
    assert table.startswith(
        '<pre class="r8" style="line-height:normal;white-space:pre;overflow-x:auto">'
    )
    assert text_of(table) == repr(KEYS)


def test_a_long_table_shows_its_first_and_last_rows() -> None:
    n = 1000
    long = Keys(label=["a"] * n, token=["b"] * n, n=range(1, n + 1))
    shown = text_of(long._repr_html_())
    assert (
        "│     0 │" in shown and "│   999 │" in shown and "990 rows not shown" in shown
    )


def test_a_class_shows_its_declaration() -> None:
    text = pretty(Key)
    assert text.startswith("<r8 struct notebook_test::Key v1>")
    assert FORGED in text and "token" in text
    text = pretty(Keys)
    assert text.startswith("<r8 table type notebook_test::Keys v1>")
    assert "n > 0" in text


def test_a_class_within_another_object_is_named() -> None:
    assert pretty(Key, depth=2) == repr(Key)
    assert repr(Key) == "<class 'test_notebook.Key'>"


def test_ipython_finds_the_html_of_a_class() -> None:
    assert isinstance(Key._repr_html_, MethodType)
    for base in (r8.Struct, r8.Table):
        assert not isinstance(getattr(base, "_repr_html_", None), MethodType)
        assert pretty(base) == repr(base)


class Comm:
    """A comm of ipykernel, whose other end is the test."""

    def __init__(self) -> None:
        self.told: queue.SimpleQueue[dict[str, Any]] = queue.SimpleQueue()
        self.closed: dict[str, Any] | None = None

    def send(self, data: dict[str, Any]) -> None:
        self.told.put(data)

    def close(self, data: dict[str, Any]) -> None:
        self.closed = data

    def on_msg(self, take: Callable[[dict[str, Any]], None]) -> None:
        self.take = take

    def on_close(self, take: Callable[[dict[str, Any]], None]) -> None:
        self.end = take

    def ask(self, method: str, **params: Any) -> Any:
        question = {"id": 7, "method": method, "params": params}
        self.take({"content": {"data": question}})
        answer = self.told.get(timeout=20)
        # The rows of a sort may come before the answer to its question.
        if "arranged" in answer:
            self.told.put(answer)
            answer = self.told.get(timeout=20)
        assert answer["id"] == 7
        return answer["result"]


class Shell:
    """The parts of a notebook's shell of IPython that a viewer uses."""

    def __init__(self, **names: Any) -> None:
        self.user_ns = names
        self.kernel = self.comm_manager = self.display_pub = self
        self.shown: list[tuple[dict[str, Any], dict[str, Any]]] = []

    def register_target(self, target: str, connect: Callable[..., None]) -> None:
        assert target == "r8.table"
        self.connect = connect

    def publish(self, data: dict[str, Any], metadata: dict[str, Any]) -> None:
        self.shown.append((data, metadata))

    def open(self, output: int) -> Comm:
        comm = Comm()
        self.connect(comm, {"content": {"data": {"output": output}}})
        return comm


@pytest.fixture
def shell(monkeypatch: pytest.MonkeyPatch) -> Shell:
    shell = Shell(_1=KEYS, keys=KEYS)
    module = SimpleNamespace(get_ipython=lambda: shell)
    monkeypatch.setitem(sys.modules, "IPython", module)
    return shell


ALL = {"rows": [0, 10], "columns": [0, 10]}


def view(shell: Shell, x: r8.Table) -> tuple[int, str]:
    x.view()
    data, metadata = shell.shown[-1]
    assert data["text/html"] == x._repr_html_()
    return metadata["r8"]["view"], metadata["r8"]["text"]


def test_view_outside_a_notebook_is_refused() -> None:
    with pytest.raises(RuntimeError, match="notebook") as refused:
        KEYS.view()
    assert getattr(refused.value, "code", None) == "no_notebook"


def test_a_viewer_pages_and_sorts(shell: Shell) -> None:
    output, text = view(shell, KEYS)
    assert text == "keys"
    comm = shell.open(output)
    opened = {"output": output, "text": "keys", "plain_filter": "n > 10"}
    assert comm.told.get(timeout=20) == {"opened": opened}
    page = comm.ask("r8/page", **ALL)
    assert page["line"] == "notebook_test::Keys, 2 rows × 3 columns"
    assert page["first_row_number"] == 0
    label, token, n = page["columns"]
    assert (label["cells"], n["cells"]) == ([FORGED, "b"], ["1", "2"])
    assert token["sensitive"] is True and "hunter2" not in str(page)

    by = [{"name": "n", "descending": True}, {"name": FORGED, "descending": False}]
    assert comm.ask("r8/arrange", request=1, condition=None, by=by) == 1
    rows = comm.told.get(timeout=20)["arranged"]
    assert (rows["rows"], rows["by"], rows["message"]) == (2, by, "")
    statement = f"keys.sort(by=['n', '{FORGED}'], descending='n')"
    assert rows["statement"].replace('"', "'") == statement
    page = comm.ask("r8/page", **ALL)
    assert (page["numbers"], page["columns"][2]["cells"]) == ([1, 0], ["2", "1"])
    assert "light" in comm.ask("r8/role_styles")["missing"]
    assert comm.ask("r8/condition", text="n > 1", cursor=0) is None

    comm.end({})
    assert comm.ask("r8/page", **ALL) is None
    gone = shell.open(output)
    assert gone.closed is not None
    assert gone.closed["message"].startswith(
        "The session does not hold the table of this tab."
    )


class Visits(r8.Table, namespace="notebook_test", open=True):
    site: r8.Vec[str] = r8.column(r8.type_character())


VISITS = cast(Any, Visits)(site=["b", "a", "b", "a"], age=[40, None, 72, 65])


def test_a_viewer_filters_as_the_call_does(shell: Shell) -> None:
    shell.user_ns = {"visits": VISITS}
    comm = shell.open(view(shell, VISITS)[0])
    assert comm.told.get(timeout=20)["opened"]["plain_filter"] == "age > 10"

    def arrange(request: int, condition: str, by: list[dict[str, Any]]) -> Any:
        comm.ask("r8/arrange", request=request, condition=condition, by=by)
        return comm.told.get(timeout=20)["arranged"]

    by = [{"name": "age", "descending": False}]
    rows = arrange(1, " age > 60 ", by)
    assert (rows["rows"], rows["total"]) == (2, 4)
    assert comm.ask("r8/page", **ALL)["numbers"] == [3, 2]
    assert rows["statement"] == 'visits.filter("age > 60").sort(by="age")'
    made = eval(rows["statement"], {"visits": VISITS})
    assert list(made["age"]) == [65, 72]
    # The missing age is stated, as `filter()` states it.
    missing = "1 of 4 rows was left out because `age` is missing in it.\n"
    assert rows["message"].startswith(missing)
    rows = arrange(2, 'site == "a"', [])
    assert (rows["rows"], rows["message"]) == (2, "")
    assert eval(rows["statement"], {"visits": VISITS}).rows == 2

    # A refusal leaves the rows that the tab shows.
    for request, condition, said in [
        (3, "agee > 60", "`agee`"),
        (4, "age >", "filter"),
        (5, "age > @limit", "write the value itself in the filter, such as"),
        (6, "age", "age"),
    ]:
        rows = arrange(request, condition, [])
        assert (rows["rows"], rows["statement"]) == (None, None)
        assert said in rows["message"] and "template" not in rows["message"]
        assert comm.ask("r8/page", **ALL)["numbers"] == [1, 3]

    # A new table of the name drops a filter that does not fit it.
    shell.user_ns = {"visits": (fewer := VISITS.select("site"))}
    comm = shell.open(view(shell, fewer)[0])
    assert comm.told.get(timeout=20)["opened"]["plain_filter"] == ""
    comm.ask("r8/arrange", request=1, condition="age > 60", by=[], is_new=True)
    rows = comm.told.get(timeout=20)["arranged"]
    assert (rows["rows"], rows["condition"]) == (4, None)
    assert rows["message"].startswith("The filter was turned off: it does not fit")


def test_a_table_without_a_name_has_no_statement(shell: Shell) -> None:
    output, text = view(shell, KEYS.sort("n", descending="n"))
    assert text == "notebook_test::Keys"
    assert view(shell, KEYS.select("n"))[1] == "table"
    comm = shell.open(output)
    comm.told.get(timeout=20)
    comm.ask("r8/arrange", request=1, by=[{"name": "n"}])
    rows = comm.told.get(timeout=20)["arranged"]
    assert (rows["rows"], rows["statement"]) == (2, None)


def test_a_new_table_of_a_name_takes_the_order_that_it_can(shell: Shell) -> None:
    first, _ = view(shell, KEYS)
    shell.user_ns = {"keys": (fewer := KEYS.select("n"))}
    output, text = view(shell, fewer)
    assert (text, shell.open(first).closed is None) == ("keys", False)
    comm = shell.open(output)
    comm.told.get(timeout=20)
    by = [{"name": "token", "descending": False}, {"name": "n", "descending": False}]
    comm.ask("r8/arrange", request=1, by=by, is_new=True)
    rows = comm.told.get(timeout=20)["arranged"]
    assert rows["by"] == by[1:]
    assert "has no column `token`" in rows["message"]


def test_vs_code_asks_by_code(shell: Shell) -> None:
    output, _ = view(shell, KEYS)

    def ask(method: str, **params: Any) -> Any:
        question(json.dumps({"method": method, "params": params}))
        return shell.shown[-1][0]["application/json"]

    assert ask("r8/open", output=output)["text"] == "keys"
    by = [{"name": "n", "descending": True}]
    assert ask("r8/arrange", output=output, request=1, by=by)["rows"] == 2
    assert ask("r8/page", output=output, **ALL)["numbers"] == [1, 0]
    rows = ask("r8/arrange", output=output, request=2, condition="n > 1", by=[])
    assert (rows["rows"], rows["total"]) == (1, 2)
    assert ask("r8/close", output=output) is None
    assert ask("r8/arrange", output=output, request=3, by=by) is None
    assert "message" in ask("r8/open", output=output)
