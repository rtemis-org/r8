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
an allowance. A raise is the user's decision, written in tools/json-allow.tsv
by hand: its line ends `# raised YYYY-MM-DD: <decision title>`, and an
allowance above the lowest value that every committed version of the file has
held since the file appeared there fails without one. A file absent from every
committed version, such as a file moved, takes its allowance without a raise
while the total of the allowances is at most the lowest total of a committed
version. Run from the repository root; `tools/test-check-json.py` tests the
lower and the raises.
spec: R8/cleanup#the-guard-of-json
"""

import re
import subprocess
import sys
from pathlib import Path

ALLOW = Path("tools/json-allow.tsv")
RAISED = re.compile(r"#\s*raised \d{4}-\d{2}-\d{2}: \S")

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

# `record_json()` of R8.io's binding writes a record that crosses into R8 as
# JSON text, counted until R8.io's merge into R8 (spec: R8/cleanup#the-guard-of-json).
# A call or a declaration of `from_json()`, `from_json_text()`, or
# `to_json()`, and a map of JSON values, `Map<String, Value>`, count as well:
# each reads or writes JSON through a method or an imported type.
RUST_JSON = re.compile(
    r"serde_json|json!\s*\(|\bcanonical_text\b|\btext_hash\b"
    r"|\bValue::(?:Null|Bool|Number|String|Array|Object)\b|\brecord_json\b"
    r"|\bfrom_json(?:_text)?\s*\(|\bto_json\s*\("
    r"|\bMap<\s*String\s*,\s*(?:serde_json::)?Value\s*>"
)
# A call of `to_value()` or `from_value()`, with its qualifier in group 1: a
# type (`Held::`, `Tree::`) or the keyword of a declaration (`fn`).
VALUE_FN = re.compile(r"(\b[A-Z]\w*::|\bfn\s+)?\b(?:to|from)_value\s*\(")
# The types whose `from_value()` reads an R object, a `SEXP`: `Held` of R's
# binding (`r/src/rust/src/table.rs`) and `RustStored` of `rtemis-r8-api`,
# called as `T::from_value()`.
R_READERS = ("Held::", "T::")
# R8.io's call of `R8::.raise()` passes a record's JSON text, counted until
# R8.io's merge into R8 (spec: R8/cleanup#the-guard-of-json).
R_JSON = re.compile(
    r"jsonlite|\bfromJSON\b|\btoJSON\b|\br8_\w*json\w*|\bjson_ir\b"
    r"|\.received_json\b|\b\w+_json\s*\(|\bR8::\.raise\s*\("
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
        if rust_line_uses_json(line):
            n += 1
    return n


def rust_line_uses_json(line: str) -> bool:
    """Whether a line of Rust uses JSON: a pattern of `RUST_JSON`, or a call
    or a declaration of `to_value()` or `from_value()` other than R's readers,
    a call qualified by a type of `R_READERS` and a declaration that takes a
    `SEXP`."""
    if RUST_JSON.search(line):
        return True
    for m in VALUE_FN.finditer(line):
        qualifier = m.group(1)
        if qualifier in R_READERS:
            continue
        if qualifier and qualifier.startswith("fn") and "SEXP" in line:
            continue
        return True
    return False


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


def read_allow() -> tuple[dict[str, int], dict[str, str]]:
    """The allowance of each file, from tools/json-allow.tsv, and the comment
    that ends its line, such as the mark of a raise."""
    return parse_allow(ALLOW.read_text(encoding="utf-8"))


def parse_allow(text: str) -> tuple[dict[str, int], dict[str, str]]:
    """The allowance of each file in the text of an allowance file, and the
    comment that ends its line."""
    out: dict[str, int] = {}
    notes: dict[str, str] = {}
    for line in text.splitlines():
        entry, _, note = line.partition("#")
        entry = entry.strip()
        if not entry:
            continue
        n, path = entry.split("\t", 1)
        out[path] = int(n)
        if note:
            notes[path] = "#" + note
    return out, notes


HEADER = """\
# The allowance of lines that use JSON in each source file (tools/check-json.py).
# Allowances only fall: `just check-json --lower` writes the lower counts after
# a change removes uses of JSON. A raise is the user's decision, on a line that
# ends `# raised YYYY-MM-DD: <decision title>`. A file absent here uses no JSON.
"""


def write_allow(allow: dict[str, int], notes: dict[str, str]) -> None:
    """Writes the allowances, one file a line, in the order of the paths, each
    with the comment that ends its line."""
    body = "".join(
        f"{n}\t{p}" + (f"  {notes[p]}" if p in notes else "") + "\n"
        for p, n in sorted(allow.items())
        if n
    )
    ALLOW.write_text(HEADER + body, encoding="utf-8")


def floors() -> tuple[dict[str, int], int | None]:
    """For each file, the lowest allowance that the committed versions of
    tools/json-allow.tsv have held since it appeared, a version without it
    after it appeared holding 0; and the lowest total of the allowances of a
    committed version, `None` before the first one. The versions are read
    through one `git cat-file --batch`."""
    path = ALLOW.as_posix()
    revs = subprocess.run(
        ["git", "log", "--format=%H", "--reverse", "--", path],
        check=False,
        capture_output=True,
        text=True,
    ).stdout.split()
    data = subprocess.run(
        ["git", "cat-file", "--batch"],
        input="".join(f"{rev}:{path}\n" for rev in revs).encode(),
        check=True,
        capture_output=True,
    ).stdout
    out: dict[str, int] = {}
    total: int | None = None
    at = 0
    for _ in revs:
        end = data.index(b"\n", at)
        header = data[at:end].decode()
        at = end + 1
        if header.endswith("missing"):
            continue
        size = int(header.split()[2])
        allow, _ = parse_allow(data[at : at + size].decode("utf-8"))
        at += size + 1
        for p, n in out.items():
            out[p] = min(n, allow.get(p, 0))
        for p, n in allow.items():
            out.setdefault(p, n)
        total = min(
            sum(allow.values()), total if total is not None else sum(allow.values())
        )
    return out, total


def unraised(
    allow: dict[str, int],
    notes: dict[str, str],
    floor: dict[str, int],
    total_floor: int | None,
) -> list[tuple[str, int, int | None]]:
    """Each allowance of `allow` that rises above `floor`, the lowest values of
    the committed versions, without a line that ends `# raised YYYY-MM-DD:
    <decision title>` in `notes`: its file, its allowance, and its floor. A
    file without a floor takes its allowance while the total of `allow` is at
    most `total_floor`, so that a file moves without a raise. Before the first
    committed version, every allowance is a first one."""
    if total_floor is None:
        return []
    holds = sum(allow.values()) <= total_floor
    out: list[tuple[str, int, int | None]] = []
    for p, a in sorted(allow.items()):
        raised = a > floor[p] if p in floor else a > 0 and not holds
        if raised and not RAISED.search(notes.get(p, "")):
            out.append((p, a, floor.get(p)))
    return out


def main(argv: list[str]) -> int:
    now = counts()
    allow, notes = read_allow()
    over = {p: (n, allow.get(p, 0)) for p, n in now.items() if n > allow.get(p, 0)}
    under = {p: (now.get(p, 0), n) for p, n in allow.items() if now.get(p, 0) < n}
    if "--lower" in argv:
        for p, (n, _) in under.items():
            allow[p] = n
        write_allow(allow, notes)
        print(f"check-json: lowered {len(under)} allowances")
        under = {}
    failed = bool(over)
    for p, a, base in unraised(allow, notes, *floors()):
        was = (
            f"its lowest committed allowance of {base}"
            if base is not None
            else "no committed allowance while the total is above its lowest committed total"
        )
        print(
            f"check-json: the allowance {a} of {p} is above {was}, "
            "without `# raised YYYY-MM-DD: <decision title>`"
        )
        failed = True
    for p, (n, a) in sorted(over.items()):
        print(f"check-json: {p} uses JSON on {n} lines, over its allowance of {a}")
    for p, (n, a) in sorted(under.items()):
        print(
            f"check-json: {p} uses JSON on {n} lines, under its allowance of {a}: run `just check-json --lower`"
        )
    total = sum(now.values())
    print(f"check-json: {total} lines in {len(now)} files use JSON")
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
