"""Each cell of the notebooks of `examples/` gives the output that the notebook holds.

The cells run in order in one namespace, without Jupyter. A cell that is refused has
Jupyter's tag `raises-exception`.
"""

import ast
import json
from pathlib import Path
from typing import Any

import pytest

NOTEBOOKS = sorted((Path(__file__).parent.parent / "examples").glob("*.ipynb"))


def run(source: str, names: dict[str, Any]) -> str | None:
    """Runs a cell; the `repr()` of its last expression, as Jupyter shows it."""
    body = ast.parse(source).body
    last = body.pop() if body and isinstance(body[-1], ast.Expr) else None
    exec(compile(ast.Module(body, []), "<cell>", "exec"), names)  # noqa: S102
    if not isinstance(last, ast.Expr):
        return None
    value = eval(compile(ast.Expression(last.value), "<cell>", "eval"), names)
    return None if value is None else repr(value)


def test_the_examples_have_notebooks() -> None:
    assert NOTEBOOKS


@pytest.mark.parametrize("path", NOTEBOOKS, ids=lambda p: p.stem)
def test_a_notebook_holds_the_output_of_its_cells(
    path: Path,
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    caplog: pytest.LogCaptureFixture,
) -> None:
    monkeypatch.chdir(tmp_path)
    # Jupyter shows the messages on stderr; under pytest the logger has a handler.
    caplog.set_level("INFO", logger="rtemis.r8")
    names: dict[str, Any] = {"__name__": "__main__"}
    for cell in json.loads(path.read_text(encoding="utf-8"))["cells"]:
        if cell["cell_type"] != "code":
            continue
        source = "".join(cell["source"])
        held = {"result": None, "error": None, "stream": ""}
        for output in cell["outputs"]:
            match output["output_type"]:
                case "execute_result":
                    held["result"] = "".join(output["data"]["text/plain"])
                case "error":
                    held["error"] = (output["ename"], output["evalue"])
                case "stream":
                    held["stream"] += "".join(output["text"])
        found: dict[str, Any] = {"result": None, "error": None}
        if "raises-exception" in cell["metadata"].get("tags", []):
            with pytest.raises(Exception) as e:
                run(source, names)
            found["error"] = (type(e.value).__name__, str(e.value))
        else:
            found["result"] = run(source, names)
        found["stream"] = "".join(f"{m}\n" for m in caplog.messages)
        caplog.clear()
        assert found == held, source
