#!/usr/bin/env python3
"""Checks that no tracked file names a private document or a private path.

The repository is public, and the project's specs, plans, logs, and decisions
are private: a file states a behavior itself, without a reference to them.
`PATTERNS` lists what the check reads as a private name: a reference to a spec
or to a rule by its ID, a private document, a dated decision, and a path under
a home directory or in iCloud. A reference wrapped over two lines is found by
its first or its second line. The check reads each file that git tracks and
that holds UTF-8 text, prints each private name with its file and line, and
exits with status 1 where it finds one. `ALLOWED` lists the lines that pass,
each with its reason; an entry that no line needs fails the check.

Run from the repository root; `tools/test-check-private-names.py` tests the
check.
"""

import re
import subprocess
import sys
from pathlib import Path

PATTERNS = [
    (
        "a reference to a spec",
        re.compile(r"spec:(?:\s|\\n)*`?(?:R8/|rule\b|[a-z-]+/[a-z-]+)"),
    ),
    ("a reference to a spec", re.compile(r"(?://[/!]?|#'?)(?:.*[\s(`])?spec:\s*$")),
    ("a reference to a spec", re.compile(r"(?:\b|\\n)R8/[\w/-]+(?:#|\.md\b)")),
    ("a private rule", re.compile(r"\b[Rr]ule `?[a-z0-9]+(?:-[a-z0-9]+)+\b")),
    (
        "a private document",
        re.compile(r"\b(?:build-log|decisions|notes|plan|rules|spec)\.md\b"),
    ),
    ("a private repository", re.compile(r"\bspec repository\b")),
    ("a private decision", re.compile(r"\[decided\]|\bPC-\d+\b")),
    ("a private decision", re.compile(r"\bdecisions?,? \(?\d{4}-\d\d-\d\d\b")),
    ("a home directory", re.compile(r"/(?:Users|home)/")),
    (
        "a home directory",
        re.compile(r"(?:~|\$HOME|\$\{HOME\})/(?:Code|Docs|Skills|Web)\b"),
    ),
    ("iCloud", re.compile(r"\bi[Cc]loud\b|Mobile Documents")),
]

# The files that hold private names: the file, a text of each line that passes,
# empty for every line of the file, and the reason.
ALLOWED = [
    ("tools/check-private-names.py", "", "the patterns of the check"),
    ("tools/test-check-private-names.py", "", "the cases of the check"),
    (
        "r/tools/cran-scan.R",
        "grepl(",
        "the pattern by which the scan finds a home directory in R code",
    ),
]


def private_names(line: str) -> list[tuple[str, str]]:
    """The private names of `line`, each as what it is and its text."""
    return [
        (what, m.group(0).strip()) for what, p in PATTERNS for m in p.finditer(line)
    ]


def tracked() -> list[str]:
    """The files that git tracks."""
    out = subprocess.run(
        ["git", "ls-files", "-z"], check=True, capture_output=True, text=True
    )
    return [f for f in out.stdout.split("\0") if f]


def check(files: list[str], allowed: list[tuple[str, str, str]]) -> list[str]:
    """The problems of `files` under the allowances `allowed`, one line each."""
    problems = []
    used = set()
    for name in files:
        try:
            text = Path(name).read_text(encoding="utf-8")
        except (FileNotFoundError, IsADirectoryError, UnicodeDecodeError):
            continue
        for i, line in enumerate(text.split("\n"), 1):
            found = private_names(line)
            if not found:
                continue
            passes = [
                k
                for k, (f, part, _) in enumerate(allowed)
                if f == name and part in line
            ]
            used.update(passes)
            if not passes:
                problems += [f"{name}:{i}: {what}: {t}" for what, t in found]
    problems += [
        f"{f}: its allowance ({reason}) passes no line: remove it"
        for k, (f, _, reason) in enumerate(allowed)
        if k not in used
    ]
    return problems


def main() -> int:
    files = tracked()
    problems = check(files, ALLOWED)
    for p in problems:
        print(f"check-private-names: {p}")
    if problems:
        print(
            "check-private-names: state the behavior itself, without the private name"
        )
        return 1
    print(f"check-private-names: {len(files)} files name no private document or path")
    return 0


if __name__ == "__main__":
    sys.exit(main())
