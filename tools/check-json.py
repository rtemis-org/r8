#!/usr/bin/env python3
"""Checks that JSON stays within R8's exports.

JSON is R8's codec of exports alone: documents, schemas, and files that leave
R8 for a reader that needs JSON. The IR, identity (hashes and comparisons),
in-memory state, and the crossings between hosts and packages are typed.
This check counts, in each source file of the crates, the bindings, and the R
packages, the lines that use JSON, and compares each count with its allowance
in tools/json-allow.tsv: a file over its allowance, or a file without one that
uses JSON, fails. Comment lines and test modules are not counted.

The allowances only fall. After a change removes uses of JSON, `--lower`
writes each file's lower count and drops the files at zero; it never raises
an allowance. A new export that needs JSON states its file in
tools/json-allow.tsv by hand. Run from the repository root.
spec: R8/cleanup#the-guard-of-json
"""

import re
import sys
from pathlib import Path

ALLOW = Path("tools/json-allow.tsv")

RUST_ROOTS = [
    "rust/crates/rtemis-r8/src",
    "rust/crates/rtemis-r8-io/src",
    "rust/crates/rtemis-r8-macros/src",
    "rust/crates/rtemis-r8-api/src",
    "r/src/rust/src",
    "r-io/src/rust/src",
    "python/src",
]
R_ROOTS = ["r/R", "r-io/R"]

RUST_JSON = re.compile(
    r"serde_json|json!\s*\(|\bcanonical_text\b|\btext_hash\b"
    r"|\bto_value\s*\(|\bfrom_value\s*\("
    r"|\bValue::(?:Null|Bool|Number|String|Array|Object)\b"
)
R_JSON = re.compile(
    r"jsonlite|\bfromJSON\b|\btoJSON\b|\br8_\w*json\w*|\bjson_ir\b"
    r"|\.received_json\b|\b\w+_json\s*\("
)
TEST_ATTR = re.compile(r"^#\[cfg\(test\)\]\s*$")
MOD_LINE = re.compile(r"^(?:pub(?:\([^)]*\))?\s+)?mod\s+\w+\s*\{")


def rust_count(path: Path) -> int:
    """Lines of `path` that use JSON, outside comments and a top-level test module."""
    lines = path.read_text(encoding="utf-8").splitlines()
    n = 0
    for i, line in enumerate(lines):
        if TEST_ATTR.match(line):
            rest = [x for x in lines[i + 1 :] if x.strip()]
            if rest and MOD_LINE.match(rest[0]):
                break
        stripped = line.lstrip()
        if stripped.startswith("//"):
            continue
        if RUST_JSON.search(line):
            n += 1
    return n


def r_count(path: Path) -> int:
    """Lines of `path` that use JSON, outside comments."""
    n = 0
    for line in path.read_text(encoding="utf-8").splitlines():
        if line.lstrip().startswith("#"):
            continue
        if R_JSON.search(line):
            n += 1
    return n


def counts() -> dict[str, int]:
    """Each source file's count of lines that use JSON, for the files with any."""
    out: dict[str, int] = {}
    for root in RUST_ROOTS:
        for p in sorted(Path(root).rglob("*.rs")):
            if p.name == "tests.rs" or "tests" in p.parts[len(Path(root).parts) :]:
                continue
            n = rust_count(p)
            if n:
                out[p.as_posix()] = n
    for root in R_ROOTS:
        for p in sorted(Path(root).glob("*.R")):
            n = r_count(p)
            if n:
                out[p.as_posix()] = n
    return out


def read_allow() -> dict[str, int]:
    """The allowance of each file, from tools/json-allow.tsv."""
    out: dict[str, int] = {}
    for line in ALLOW.read_text(encoding="utf-8").splitlines():
        line = line.split("#", 1)[0].strip()
        if not line:
            continue
        n, path = line.split("\t", 1)
        out[path] = int(n)
    return out


HEADER = """\
# The allowance of lines that use JSON in each source file (tools/check-json.py).
# Allowances only fall: `just check-json --lower` writes the lower counts after
# a change removes uses of JSON. A file absent here uses no JSON.
"""


def write_allow(allow: dict[str, int]) -> None:
    """Writes the allowances, one file a line, in the order of the paths."""
    body = "".join(f"{n}\t{p}\n" for p, n in sorted(allow.items()) if n)
    ALLOW.write_text(HEADER + body, encoding="utf-8")


def main(argv: list[str]) -> int:
    now = counts()
    allow = read_allow()
    over = {p: (n, allow.get(p, 0)) for p, n in now.items() if n > allow.get(p, 0)}
    under = {p: (now.get(p, 0), n) for p, n in allow.items() if now.get(p, 0) < n}
    if "--lower" in argv:
        for p, (n, _) in under.items():
            allow[p] = n
        write_allow(allow)
        print(f"check-json: lowered {len(under)} allowances")
        under = {}
    for p, (n, a) in sorted(over.items()):
        print(f"check-json: {p} uses JSON on {n} lines, over its allowance of {a}")
    for p, (n, a) in sorted(under.items()):
        print(
            f"check-json: {p} uses JSON on {n} lines, under its allowance of {a}: run `just check-json --lower`"
        )
    total = sum(now.values())
    print(f"check-json: {total} lines in {len(now)} files use JSON")
    return 1 if over else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
