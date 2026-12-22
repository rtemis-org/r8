#!/usr/bin/env python3
"""Tests of tools/check-json.py: the result of a check against the
allowances, the document files, which are not counted and name their document,
the allowances that `--lower` writes, each line's comment kept, the raises that
need a mark, the floors read from the committed versions, and the lines of Rust
that use JSON.
A case of `main()` runs on an allowance file in a temporary directory, on
given counts and floors, in place of the repository's; the floors are read
from a repository in a temporary directory. Run from the repository root; the
recipe `check-json` of the justfile runs it first.
spec: R8/cleanup#the-guard-of-json
"""

import contextlib
import importlib.util
import io
import os
import subprocess
import sys
import tempfile
from pathlib import Path

spec = importlib.util.spec_from_file_location(
    "check_json", Path(__file__).with_name("check-json.py")
)
assert spec is not None and spec.loader is not None
guard = importlib.util.module_from_spec(spec)
spec.loader.exec_module(guard)

NOTE = "# raised 2026-12-13: A reason"


# The floors of the cases of `main()`: r/R/a.R's allowance of 9 is a raise.
FLOORS = ({"r/R/a.R": 8, "r/R/b.R": 5}, 13)


def run(allow: str, counts: dict[str, int], argv: list[str]) -> tuple[int, str, str]:
    """The exit status of the guard on the allowance file `allow`, the counts
    `counts`, and the floors `FLOORS`, what it prints, and the allowance file
    after the run."""
    saved = guard.ALLOW, guard.counts, guard.floors
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "json-allow.tsv"
        path.write_text(guard.HEADER + allow, encoding="utf-8")
        guard.ALLOW = path
        guard.counts = lambda: dict(counts)
        guard.floors = lambda: FLOORS
        out = io.StringIO()
        try:
            with contextlib.redirect_stdout(out):
                status = guard.main(argv)
        finally:
            guard.ALLOW, guard.counts, guard.floors = saved
        written = path.read_text(encoding="utf-8")
    return status, out.getvalue(), written.removeprefix(guard.HEADER)


def main() -> int:
    marked = f"9\tr/R/a.R  {NOTE}\n5\tr/R/b.R\n"
    unmarked = "9\tr/R/a.R\n5\tr/R/b.R\n"
    document = f"document\tr/R/d.R  # JSON Schema\n{marked}"
    unnamed = f"document\tr/R/d.R\n{marked}"
    held = {"r/R/a.R": 9, "r/R/b.R": 5}
    cases = [
        # Every count at its allowance passes, and the file is unchanged.
        ("at", marked, {"r/R/a.R": 9, "r/R/b.R": 5}, [], 0, marked),
        # A count under its allowance passes and asks for `--lower`.
        ("under", marked, {"r/R/a.R": 9, "r/R/b.R": 3}, [], 0, marked),
        # `--lower` lowers a value and keeps each line's comment.
        (
            "lower",
            marked,
            {"r/R/a.R": 9, "r/R/b.R": 3},
            ["--lower"],
            0,
            f"9\tr/R/a.R  {NOTE}\n3\tr/R/b.R\n",
        ),
        (
            "lower a marked line",
            marked,
            {"r/R/a.R": 7, "r/R/b.R": 5},
            ["--lower"],
            0,
            f"7\tr/R/a.R  {NOTE}\n5\tr/R/b.R\n",
        ),
        # `--lower` drops a file whose count is 0.
        ("drop", marked, {"r/R/a.R": 9}, ["--lower"], 0, f"9\tr/R/a.R  {NOTE}\n"),
        # A count above its allowance fails, and `--lower` leaves the
        # allowance as it is.
        ("over", marked, {"r/R/a.R": 10, "r/R/b.R": 5}, [], 1, marked),
        ("over, lower", marked, {"r/R/a.R": 10, "r/R/b.R": 5}, ["--lower"], 1, marked),
        # A file without an allowance that uses JSON fails.
        ("absent", marked, {"r/R/a.R": 9, "r/R/b.R": 5, "r/R/c.R": 1}, [], 1, marked),
        # A document file is not counted, and `--lower` keeps its line.
        ("document", document, {**held, "r/R/d.R": 80}, ["--lower"], 0, document),
        # A document file whose line names no document fails.
        ("unnamed", unnamed, {**held, "r/R/d.R": 80}, [], 1, unnamed),
        # A document file that uses no JSON passes, and `--lower` drops it.
        ("unused", document, held, [], 0, document),
        ("unused, lower", document, held, ["--lower"], 0, marked),
        # A raise above the committed floor without a mark fails.
        ("unmarked", unmarked, {"r/R/a.R": 9, "r/R/b.R": 5}, [], 1, unmarked),
    ]
    failed = 0
    for name, allow, counts, argv, want_status, want_allow in cases:
        status, out, written = run(allow, counts, argv)
        if status != want_status or written != want_allow:
            print(
                f"test-check-json: case {name!r} exits {status}, not {want_status},"
                f" and writes {written!r}, not {want_allow!r}:\n{out}"
            )
            failed += 1
    failed += raises() + committed() + rust_lines() + r_lines()
    return 1 if failed else 0


def r_lines() -> int:
    """The cases of `R_JSON` for the crossings of the functions of table files:
    a call of `.raise()`, which passes a record's JSON text, its definition,
    and `.raise_record()`, which takes no JSON."""
    cases = [
        ('    .raise(res[["record"]])', True),
        ("  .raise(io_record(.key, facts), data = data)", True),
        ('    facts[["received"]] <- .received_json(facts[["received"]])', True),
        (".raise <- function(record, data = list()) {", False),
        ("  .raise_record(x)", False),
    ]
    failed = 0
    for line, want in cases:
        got = bool(guard.R_JSON.search(line))
        if got != want:
            print(f"test-check-json: the R line {line!r} gives {got}, not {want}")
            failed += 1
    return failed


def rust_lines() -> int:
    """The cases of `rust_line_uses_json()`: the calls and declarations of
    `to_value()` and `from_value()` that use JSON, and R's readers of that
    name; the calls and declarations of `from_json()` and `to_json()`, and
    not R8's exports `r8_to_json()` and `r8from_json()`; and a map of JSON
    values."""
    cases = [
        ("let v: Value = serde_json::from_value(x)?;", True),
        ("let d = crate::ir::json::test_support::from_value(v, &l);", True),
        ("let v = from_value(x)?;", True),
        ("None => Cow::Owned(l.to_value().to_string()),", True),
        ("fn to_value(self) -> Value;", True),
        ("pub fn to_value(&self) -> Value {", True),
        (".map(|(k, x)| (k.as_str().into(), Tree::from_value(x)))", True),
        ("let mut t = Tree::from_value(v);", True),
        ("let hx = Held::from_value(x).map_err(|e| refusal(e, x))?;", False),
        ("unsafe { T::from_value(x) }", False),
        ("unsafe fn from_value(x: SEXP) -> Result<Self>;", False),
        ("unsafe fn from_value(x: #api::sys::SEXP) -> #api::Result<Self> {", False),
        ("let mut columns = List::from_values([", False),
        ("Ok(record_json(&record))", True),
        ("fn record_json(d: &rtemis_r8::diagnostic::Diagnostic) -> String {", True),
        ("let record = d.record(&s);", False),
        ("let d = Diagnostic::from_json(&v)?;", True),
        ("pub fn from_json_text(text: &str) -> Result<Self, String> {", True),
        ("received_of(x).to_json()", True),
        ("pub fn to_json(&self, s: &dyn Syntax) -> Value {", True),
        ("fn r8_to_json(x: Robj) -> Result<Robj> {", False),
        ("let x = r8from_json(text);", False),
        ("pub rest: Map<String, Value>,", True),
        ("fn members(&self) -> serde_json::Map<String, Value> {", True),
        ("let m: HashMap<String, Value> = h;", False),
    ]
    failed = 0
    for line, want in cases:
        got = guard.rust_line_uses_json(line)
        if got != want:
            print(f"test-check-json: the line {line!r} gives {got}, not {want}")
            failed += 1
    return failed


def raises() -> int:
    """The cases of `unraised()`: the files whose allowance rises above the
    committed floors without a mark."""
    floor = {"r/R/a.R": 8, "r/R/b.R": 5, "r/R/d.R": 0}
    a = "r/R/a.R"
    c = "r/R/c.R"
    d = "r/R/d.R"
    held = {"r/R/a.R": 8, "r/R/b.R": 5}
    cases = [
        # Every allowance at its floor, or under it.
        (held, {}, 13, []),
        ({**held, a: 6}, {}, 13, []),
        # An allowance above its floor needs a mark.
        ({**held, a: 9}, {}, 13, [a]),
        ({**held, a: 9}, {a: NOTE}, 13, []),
        # A comment other than a mark is no mark.
        ({**held, a: 9}, {a: "# a note"}, 13, [a]),
        # A file without a floor, a file moved, takes its allowance while the
        # total holds; above the total's floor, it needs a mark.
        ({a: 8, c: 5}, {}, 13, []),
        ({**held, c: 1}, {}, 13, [c]),
        ({**held, c: 1}, {c: NOTE}, 13, []),
        # A file that left a committed version holds the floor 0.
        ({a: 7, "r/R/b.R": 5, d: 1}, {}, 13, [d]),
        # Before the first committed version, every allowance is a first one.
        ({**held, a: 50, c: 1}, {}, None, []),
    ]
    failed = 0
    for i, (allow, notes, total, want) in enumerate(cases):
        got = [p for p, _, _ in guard.unraised(allow, notes, floor, total)]
        if got != want:
            print(f"test-check-json: raise case {i + 1} gives {got}, not {want}")
            failed += 1
    return failed


def committed() -> int:
    """The floors that `floors()` reads from the committed versions of the
    allowance file, in a repository in a temporary directory."""
    versions = [
        "9\tr/R/a.R\n5\tr/R/b.R\n",
        "8\tr/R/a.R\n5\tr/R/b.R\n2\tr/R/c.R\n",
        "8\tr/R/a.R\n2\tr/R/c.R\n",
        f"9\tr/R/a.R  {NOTE}\n2\tr/R/c.R\n",
        # A version that lists a file as `document` holds the floor 0 for it.
        f"document\tr/R/c.R  # JSON Schema\n9\tr/R/a.R  {NOTE}\n",
    ]
    want = ({"r/R/a.R": 8, "r/R/b.R": 0, "r/R/c.R": 0}, 9)
    env = {
        **os.environ,
        "GIT_AUTHOR_NAME": "test",
        "GIT_AUTHOR_EMAIL": "test@example.invalid",
        "GIT_COMMITTER_NAME": "test",
        "GIT_COMMITTER_EMAIL": "test@example.invalid",
    }
    here = Path.cwd()
    with tempfile.TemporaryDirectory() as tmp:
        git = ["git", "-C", tmp, "-c", "commit.gpgsign=false"]
        subprocess.run([*git, "init", "-q"], check=True, env=env)
        (Path(tmp) / "tools").mkdir()
        for i, text in enumerate(versions):
            (Path(tmp) / "tools/json-allow.tsv").write_text(text, encoding="utf-8")
            subprocess.run([*git, "add", "tools"], check=True, env=env)
            subprocess.run(
                [*git, "commit", "-q", "--no-verify", "-m", f"v{i}"],
                check=True,
                env=env,
            )
        os.chdir(tmp)
        try:
            got = guard.floors()
        finally:
            os.chdir(here)
    if got != want:
        print(f"test-check-json: the committed floors are {got}, not {want}")
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
