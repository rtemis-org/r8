#!/usr/bin/env python3
"""Tests of tools/check-private-names.py: the lines that name a private
document or path, the lines that pass, and the problems of files under
allowances, one of them unused. The cases of files run in a temporary
directory. Run from the repository root; the recipe `check-private-names` of
the justfile runs it first.
"""

import importlib.util
import os
import sys
import tempfile
from pathlib import Path

module = importlib.util.spec_from_file_location(
    "check_private_names", Path(__file__).with_name("check-private-names.py")
)
assert module is not None and module.loader is not None
guard = importlib.util.module_from_spec(module)
module.loader.exec_module(guard)

FOUND = [
    "/// Gives the rows. spec: R8/raven#rows",
    "/// Gives the rows. spec:",
    "/// R8/raven#rows",
    "#' (`spec: R8/raven#rows`)",
    "# spec: rule nothing-silent",
    "# Held out (spec: ecosystem/agent-skills)",
    '"description": "The rows.\\nspec:\\nR8/raven#rows"',
    "// under the rule `nothing-silent`",
    "/// as R8/raven/spec.md states",
    "//! 5% of the copy (`notes.md` of the plan)",
    "# see decisions.md",
    "# the tables go into the spec repository",
    "// [decided] kept",
    "/// Kept, PC-12.",
    '/// Kept (decision 2026-11-28, "Kept")',
    "# R8's decisions, 2026-12-09",
    "path = '/Users/name/data'",
    "cd /home/name/data",
    "# ~/Code/r8",
    '"$HOME/Skills/tools"',
    "# ~/Library/Mobile Documents",
    "# the copy in iCloud",
]

PASSES = [
    "/// The plan of the call.",
    "fn head(spec: &FunctionSpec) -> Head {",
    "    pub(crate) spec: Vec<Spec>,",
    "    spec: ImplSpec,",
    "    f(spec:",
    '"""msgspec: `convert()`, which checks."""',
    "Config/R8/namespace: bench",
    'so=$(ls "$lib"/R8/libs/R8.so)',
    "<https://docs.rtemis.org/r/r8/table-types.html#base-types>",
    "[a file](https://github.com/rtemis-org/r8/blob/devel/r/tests/scenarios.md)",
    "# the rule `a < 10L`",
    "/// a rule bounds it (`in_bounds()`)",
    "~/.cargo/bin",
]


def main() -> int:
    failed = 0
    for line in FOUND:
        if not guard.private_names(line):
            print(f"test-check-private-names: {line!r} passes")
            failed += 1
    for line in PASSES:
        if found := guard.private_names(line):
            print(f"test-check-private-names: {line!r} gives {found}")
            failed += 1
    start = Path.cwd()
    with tempfile.TemporaryDirectory() as tmp:
        os.chdir(tmp)
        try:
            Path("a.R").write_text("x <- 1\n# spec: R8/raven#rows\n", encoding="utf-8")
            Path("b.R").write_text("y <- 2\n", encoding="utf-8")
            Path("c.bin").write_bytes(b"\xff\xfe/Users/name")
            files = ["a.R", "b.R", "c.bin", "absent.R"]
            plain = guard.check(files, [])
            allowed = guard.check(files, [("a.R", "raven", "a case")])
            unused = guard.check(files, [("a.R", "", "a case"), ("b.R", "", "a case")])
        finally:
            os.chdir(start)
    cases = [
        (
            plain and all(p.startswith("a.R:2: ") for p in plain),
            "a private name",
            plain,
        ),
        (allowed == [], "an allowed line", allowed),
        (
            len(unused) == 1 and unused[0].startswith("b.R: "),
            "an unused allowance",
            unused,
        ),
    ]
    for holds, what, got in cases:
        if not holds:
            print(f"test-check-private-names: the case of {what} gives {got}")
            failed += 1
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
