#!/usr/bin/env python3
"""The tests of check-hosts.py, over a corpus of one case and two hosts."""

import importlib.util
import json
import tempfile
from contextlib import redirect_stdout
from io import StringIO
from pathlib import Path

SCRIPT = Path(__file__).with_name("check-hosts.py")
spec = importlib.util.spec_from_file_location("check_hosts", SCRIPT)
check = importlib.util.module_from_spec(spec)
spec.loader.exec_module(check)


def outcome(status: str | None, file: bytes | None) -> tuple[int, str]:
    """The exit code and the text for R's `status` and `file` of the case, beside a
    file `b"a"` of the core's table."""
    with tempfile.TemporaryDirectory() as root:
        check.CORPUS, check.OUT = Path(root, "conformance"), Path(root, "out")
        runner = {"runs": ["take"], "skips": {}}
        rust, r = {"rtemis-r8-table": runner}, {"R8": runner}
        hosts = {"hosts": {"rust": {"runners": rust}, "R": {"runners": r}}}
        suite = {"cases": [{"id": "x", "op": "take", "expect": {"value": {}}}]}
        texts = {"conformance/hosts.json": hosts, "conformance/table/take.json": suite}
        for at, passed, cells in (("rtemis-r8-table", "passed", b"a"), ("R8", status, file)):
            if passed:
                line = {"suite": "table/take.json", "id": "x", "status": passed}
                texts[f"out/{at}/report.jsonl"] = line
            if cells:
                path = Path(root, "out", at, "table-take", "x.r8d")
                path.parent.mkdir(parents=True)
                path.write_bytes(cells)
        for name, text in texts.items():
            path = Path(root, name)
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(json.dumps(text))
        with redirect_stdout(StringIO()) as out:
            code = check.main([])
        return code, out.getvalue()


for status, file, code, says in [
    ("passed", b"a", 0, "1 tables of 1 compared"),
    ("passed", b"b", 1, "the files of table/take:x differ"),
    ("passed", None, 1, "R: no file of the table of table/take:x"),
    ("failed", b"a", 1, "R, R8: table/take:x failed"),
    ("skipped", None, 0, "0 tables of 1 compared"),
    (None, None, 1, "R, R8: table/take:x not run"),
]:
    got, text = outcome(status, file)
    assert got == code and says in text, (status, file, got, text)
