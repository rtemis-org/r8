"""The viewers of tables in a notebook: a tab beside it, which `Table.view()` opens.

The extension `@rtemis/r8-viewer` of JupyterLab and Notebook, which the distribution
installs, opens a tab for an output whose metadata hold `{"r8": {"view": 1}}`. The tab opens
a comm of the target `r8.table` with `{"output": 1}`, and hears `{"opened": ...}`. It asks
`{"id": 1, "method": "r8/page", "params": {...}}`, whose answer is `{"id": 1, "result": ...}`,
and hears `{"arranged": ...}` once the rows of a filter and a sort are found.

VS Code lets an extension run code and nothing else, so r8's extension runs `question()`, whose
output is the answer.
"""

import json
import queue
import sys
from collections.abc import Callable
from typing import Any

from rtemis.r8 import _core

type Hearer = Callable[[dict[str, Any]], object]


class Viewers:
    """The viewers of the notebook whose shell of IPython is `shell`."""

    def __init__(self, shell: Any) -> None:
        self._shell = shell
        self._tables = _core.Viewers(self._arranged)
        # The number of the table of each title.
        self._opened: dict[str, int] = {}
        self._hearers: dict[int, Hearer] = {}
        shell.kernel.comm_manager.register_target("r8.table", self._connect)

    def show(self, x: _core.TableValue) -> None:
        """Prints `x` with the metadata by which a front end opens its viewer. The table
        takes the place of the last one of its title."""
        names = (n for n, held in self._shell.user_ns.items() if held is x)
        name = next((n for n in names if not n.startswith("_")), None)
        output, text = self._tables.keep(x, name)
        self._close(self._opened.get(text))
        self._opened[text] = output
        self._shell.display_pub.publish(
            data={"text/plain": repr(x), "text/html": x._repr_html_()},
            metadata={"r8": {"view": output, "text": text}},
        )

    def ask(self, method: str, params: dict[str, Any], hearer: Hearer) -> Any:
        """The answer to a question of a viewer. `hearer` hears of the rows of a filter and a
        sort."""
        output = params.get("output", 0)
        if method == "r8/open":
            texts = (text for text, n in self._opened.items() if n == output)
            text = next(texts, None)
            if text is None:
                return {"message": _core.table_not_held()}
            example = self._tables.example(output)
            return {"output": output, "text": text, "plain_filter": example or ""}
        if method == "r8/close":
            self._close(output)
            return None
        if method == "r8/arrange":
            self._hearers[output] = hearer
        return self._tables.ask(output, method, params)

    def _close(self, output: int | None) -> None:
        if output is not None:
            self._tables.close(output)
            self._hearers.pop(output, None)
            self._opened = {t: n for t, n in self._opened.items() if n != output}

    def _arranged(self, told: dict[str, Any]) -> None:
        hearer = self._hearers.get(told["output"])
        if hearer is not None:
            hearer(told)

    def _connect(self, comm: Any, message: dict[str, Any]) -> None:
        """Takes the comm that a tab opens."""
        output = message["content"]["data"].get("output", 0)
        opened = self.ask("r8/open", {"output": output}, comm.send)
        if "message" in opened:
            comm.close(opened)
            return

        def answer(message: dict[str, Any]) -> None:
            of = message["content"]["data"]
            params = {**of["params"], "output": output}
            result = self.ask(
                of["method"], params, lambda told: comm.send({"arranged": told})
            )
            comm.send({"id": of["id"], "result": result})

        comm.on_msg(answer)
        comm.on_close(lambda _: self._close(output))
        comm.send({"opened": opened})

    def answer(self, text: str) -> None:
        """Gives the answer to `{"method": ..., "params": ...}` as an output of JSON. That of
        a filter and a sort comes once its rows are found."""
        of = json.loads(text)
        rows: queue.SimpleQueue[dict[str, Any]] = queue.SimpleQueue()
        found = self.ask(of["method"], of["params"], rows.put)
        if of["method"] == "r8/arrange" and found is not None:
            found = rows.get()
        self._shell.display_pub.publish(data={"application/json": found}, metadata={})


_viewers: Viewers | None = None


def _here() -> Viewers | None:
    """The viewers of this session, or `None` outside a notebook."""
    global _viewers
    ipython = sys.modules.get("IPython")
    shell = None if ipython is None else ipython.get_ipython()
    if getattr(shell, "kernel", None) is None:
        return None
    if _viewers is None or _viewers._shell is not shell:
        _viewers = Viewers(shell)
    return _viewers


def view(x: _core.TableValue) -> None:
    """Shows `x` in a viewer."""
    here = _here()
    if here is None:
        _core.refuse_view()
    here.show(x)


def question(text: str) -> None:
    """Answers r8's extension of VS Code."""
    here = _here()
    if here is not None:
        here.answer(text)
