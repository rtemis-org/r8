#!/usr/bin/env python3
"""Tests of tools/audit.py: the findings of each tool's result, a result that
is none, and what passes and fails. Run from the repository root; the recipe
`audit` of the justfile runs it first.
"""

import importlib.util
from pathlib import Path

spec = importlib.util.spec_from_file_location(
    "audit", Path(__file__).with_name("audit.py")
)
assert spec is not None and spec.loader is not None
tool = importlib.util.module_from_spec(spec)
spec.loader.exec_module(tool)

p = {"name": "p", "version": "1.0"}
advisory = {"id": "RUSTSEC-1", "aliases": ["CVE-1"], "title": "Overflow"}
found = {
    "vulnerabilities": {"list": [{"advisory": advisory, "package": p}]},
    "warnings": {
        "unmaintained": [
            {"advisory": {"id": "RUSTSEC-2", "title": "Old"}, "package": p}
        ],
        "yanked": [{"advisory": None, "package": p}],
    },
}
broken, old, yanked = tool.cargo(found)
assert broken == (["RUSTSEC-1", "CVE-1"], "p 1.0", "Overflow", None)
assert old[3] == "unmaintained" and yanked[3] == "yanked"

via = [{"url": "https://github.com/advisories/GHSA-1", "title": "Pollution"}, "q"]
assert list(tool.npm({"vulnerabilities": {"p": {"via": via, "range": "<2"}}})) == [
    (["GHSA-1"], "p <2", "Pollution", None)
]
vuln = {"id": "PYSEC-1", "aliases": [], "description": "Leak\nmore"}
assert list(tool.pip({"dependencies": [{**p, "vulns": [vuln]}]})) == [
    (["PYSEC-1"], "p 1.0", "Leak", None)
]


def refused(call):
    try:
        call()
    except (tool.Unaudited, SystemExit) as e:
        return str(e)
    raise AssertionError("must be refused")


assert refused(lambda: list(tool.npm({"message": "no network"}))) == "no network"
assert "skipped" in refused(
    lambda: list(tool.pip({"dependencies": [{"name": "p", "skip_reason": "skipped"}]}))
)
assert "not installed" in refused(lambda: tool.run(["no-such-tool-of-r8"]))
assert refused(lambda: tool.run(["git", "no-such-command"])) != ""

# A vulnerability fails, a notice passes, and an accepted vulnerability passes
# by any of its IDs.
assert not tool.report({"a": [broken]}, {})[1]
assert tool.report({"a": [old, yanked], "b": []}, {})[1]
entry = tool.accepted("# comment\nCVE-1\t2026-12-25\tIt is not reached.\n")
assert tool.report({"a": [broken]}, entry)[1]
# An entry that no lock meets fails, and so do a lock that was not audited and
# an entry without a reason.
assert not tool.report({"a": [old]}, entry)[1]
lines, passes = tool.report({"a": tool.Unaudited("no network")}, {})
assert not passes and "no network" in lines[0]
assert "a reason" in refused(lambda: tool.accepted("CVE-1\t2026-12-25"))
print("tools/audit.py: the tests pass")
