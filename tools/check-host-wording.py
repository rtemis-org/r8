#!/usr/bin/env python3
"""Checks that the hosts of R8's core word nothing and decide nothing new.

The Rust core infers, counts, validates, applies rules, and words every message
and error; R and Python capture arguments, convert host objects, dispatch on
the host's classes, and print what the core worded. This check counts, in each
source file of a host, the lines of host code that hold wording:

- a formatter call, such as `format!`, `.join(`, `paste0(`, or an f-string;
- a string literal of two or more words, the second in lowercase;
- a raise outside the host's one bridge file, such as `Error::Other(`,
  `Rf_error`, `stop(`, or `raise`;
- a code or a key of the core's catalog of messages, as a string literal or
  in brackets inside one;
- in R, the argument `closing =` of a record, the closings that R's callers
  give, other than `closing = NULL` and `closing = closing`.

A line of R code that holds the text of a declaration of R8's own, and no
wording, counts as a description instead: a string literal that stands as the
argument `description` of a declaring call (`DECLARING`, or `list()` inside a
declared list of declarations, `DECLARATION_LISTS`), or as an element of a
declared list of descriptions (`NAME_DESCRIPTIONS <- list(...)`), directly or
as an argument of a `paste()` or `paste0()` of literals alone. A description
that holds a code of the catalog is wording, and so is a line that reads a
list of descriptions anywhere other than as the argument `description` of a
declaring call.

A line counts once, whatever it holds. Comments, documentation, and tests are
not counted. Each file's count is compared with its allowance in
tools/host-wording-allow.tsv, and each file's lines of descriptions with its
allowance `<file>:descriptions`, and each host's totals of these counts, of
its raises, and of its lines with a code, with theirs;
and each host's list of the conditions without a code that its tests admit
(`conditions-without-code.tsv`) holds an allowance of its entries. A file or
a total over its allowance, or a file without one that holds wording, fails.

The allowances only fall. `--lower` writes each lower count and drops the files
at zero; it never raises an allowance. A raise is written by hand on a line
that ends `# raised YYYY-MM-DD: <reason>`, which the orchestrating session or
the user approves: an allowance above the lowest value that every committed
version of the file has held since the key appeared fails without one. A file
absent from every committed version, such as a file moved, takes its allowance
without a raise while its host's total of that count holds, and a list of
conditions takes its first allowance in the version that adds it. `--report`
prints each host's counts, its lines of code among them, beside those of the
branch `main`, and `--show <file>...` each line of wording and of descriptions
of the files with its signals.

R8.io's helper of the check of conditions is R8's with its second line
`# ::R8.io::` (`HELPER`, `HELPER_COPY`), which `just copy-helper` in `r-io/`
writes; a copy that differs fails, with its first line that differs. Run from
the repository root; `tools/test-check-host-wording.py` tests its raises and
the comparison of the copy.
spec: R8/cleanup#the-guard-of-the-hosts
"""

import re
import subprocess
import sys
from dataclasses import dataclass, field
from pathlib import Path

ALLOW = Path("tools/host-wording-allow.tsv")
CATALOG = Path("rust/crates/rtemis-r8/src/diagnostic/catalog.rs")
# The lists of the conditions without a code that each host's tests admit,
# whose entries only fall as well.
LISTS = [
    "r/tests/testthat/conditions-without-code.tsv",
    "r-io/tests/testthat/conditions-without-code.tsv",
    "python/tests/conditions-without-code.tsv",
]


@dataclass(frozen=True)
class Host:
    """A root of host code: its directory, the glob of its files, its
    language, and its bridge file, whose raises are not counted."""

    root: str
    glob: str
    lang: str
    bridge: str | None


HOSTS = [
    Host("r/R", "*.R", "r", "r/R/utils.R"),
    Host("r-io/R", "*.R", "r", "r-io/R/utils.R"),
    Host("r/src/rust/src", "**/*.rs", "rust", "r/src/rust/src/diagnostic.rs"),
    Host("r-io/src/rust/src", "**/*.rs", "rust", None),
    Host("python/src", "**/*.rs", "rust", "python/src/lib.rs"),
    Host("python/rtemis", "**/*.py", "python", None),
    Host("r/src", "*.c", "c", None),
]

FORMATTER = {
    "rust": re.compile(
        r"\b(?:format|write|writeln|concat|format_args|include_str)!\s*[\(\[{]"
        r"|\.push_str\s*\(|\.join\s*\("
    ),
    "r": re.compile(
        r"\b(?:paste|paste0|sprintf|gettextf|format|formatC|toString|sQuote|dQuote"
        r"|readRDS|system\.file)\s*\(|\bcli::|\bglue\b"
    ),
    "python": re.compile(r"\.format\s*\(|\.join\s*\("),
    "c": re.compile(r"\b(?:snprintf|sprintf|vsnprintf|strcat|strncat)\s*\("),
}
RAISE = {
    "rust": re.compile(
        r"\bError::Other\s*\(|\bthrow_r_error\b|\bRf_error\b|\bnew_err\s*\("
    ),
    "r": re.compile(
        r"(?<![\w.])(?:stop|warning|message|signalCondition|simpleError|simpleWarning"
        r"|simpleMessage|simpleCondition)\s*\("
    ),
    "python": re.compile(r"\braise\b"),
    "c": re.compile(r"\bRf_(?:error|errorcall|warning|warningcall)\s*\("),
}
# The argument `closing =` of a record in R, other than the default and the
# argument passed on (spec: R8/cleanup#the-guard-of-the-hosts).
CLOSING = re.compile(r"\bclosing\s*=\s*(?!NULL\b|closing\b)\S")
# Two or more words of letters, the second in lowercase.
WORDED = re.compile(r"[A-Za-z]+\s+[a-z]+")
BRACKETED = re.compile(r"\[([a-z][a-z0-9_]*)\]")
FUNCTION = {
    "rust": re.compile(r"\bfn\s+\w+"),
    "r": re.compile(r"<-\s*function\s*\("),
    "python": re.compile(r"^\s*(?:async\s+)?def\s"),
    "c": re.compile(r"^[A-Za-z_][\w\s\*]*\b\w+\s*\([^;]*\)\s*\{?\s*$"),
}
BRANCH = re.compile(r"\b(?:if|match|switch|for)\b")
TEST_ATTR = re.compile(r"^#\[cfg\(test\)\]\s*$")
MOD_LINE = re.compile(r"^(?:pub(?:\([^)]*\))?\s+)?mod\s+\w+\s*\{")
WRAPPER = re.compile(
    r"^(?:NULL|[A-Za-z_.][\w.]* <- function\(.*\) (?:invisible\()?\.Call\(wrap__\w+(?:, .*)?\)\)?)$"
)
RAISED = re.compile(r"#\s*raised \d{4}-\d{2}-\d{2}: \S")
# R8's functions that declare a function, an argument, a generic, a method of
# a trait, a type, or a column: the argument `description` of each holds the
# text of the declaration.
DECLARING = {
    "arg",
    "column",
    "generic",
    "new_struct",
    "new_table_type",
    "trait_method",
}
# The top-level lists of declarations of R8's own functions and traits, whose
# `list()` entries carry the argument `description`.
DECLARATION_LISTS = {"OWN_FUNCTIONS", "FROM_IR"}
# A top-level list of descriptions, each element the text of a declaration.
DESCRIPTION_LIST = re.compile(r"^[A-Z][A-Z0-9_]*_DESCRIPTIONS$")
# The tokens of a line of R code whose strings the lexer blanked to `""`.
R_TOKEN = re.compile(
    r'""|`[^`]*`|(?:[A-Za-z_.][\w.]*:::?)?[A-Za-z_.][\w.]*|<<-|<-|->|==|!=|<=|>=|\S'
)


@dataclass
class Line:
    """One line of source: its code with strings blanked and comments removed,
    and the contents of the string literals on it."""

    code: str = ""
    strings: list[str] = field(default_factory=list)
    ids: list[int] = field(default_factory=list)
    formatted: bool = False
    doc: bool = False


# A run of characters of code that starts no comment, string, or line.
PLAIN = {
    "rust": re.compile(r"(?:[^\n\"'/rb]|[rb](?![#\"]|r[#\"]))+"),
    "r": re.compile(r"(?:[^\n\"'#`rR]|[rR](?![\"']))+"),
    "python": re.compile(r"(?:[^\n\"'#rRbBfFuU]|[rRbBfFuU](?![rRbBfFuU]?[\"']))+"),
    "c": re.compile(r"[^\n\"'/]+"),
}
# A run of characters inside a block comment that ends no comment or line.
COMMENT_PLAIN = re.compile(r"[^\n*/]+")


def lex(text: str, lang: str) -> list[Line]:
    """The lines of `text`, each with its code and its string literals."""
    lines = [Line()]
    i, n = 0, len(text)
    literal = 0  # the number of the next string literal
    depth = 0  # Rust's nested block comments
    block = False  # C's block comments
    plain = PLAIN[lang]
    while i < n:
        ch = text[i]
        cur = lines[-1]
        if ch == "\n":
            lines.append(Line())
            i += 1
            continue
        m = (COMMENT_PLAIN if depth or block else plain).match(text, i)
        if m:
            if not (depth or block):
                cur.code += m.group()
            i = m.end()
            continue
        if depth:
            if text.startswith("*/", i):
                depth -= 1
                i += 2
            elif text.startswith("/*", i):
                depth += 1
                i += 2
            else:
                i += 1
            continue
        if block:
            if text.startswith("*/", i):
                block = False
                i += 2
            else:
                i += 1
            continue
        if lang in ("rust", "c") and text.startswith("//", i):
            j = text.find("\n", i)
            i = n if j < 0 else j
            continue
        if lang == "rust" and text.startswith("/*", i):
            depth = 1
            i += 2
            continue
        if lang == "c" and text.startswith("/*", i):
            block = True
            i += 2
            continue
        if lang in ("r", "python") and ch == "#":
            j = text.find("\n", i)
            i = n if j < 0 else j
            continue
        # String literals.
        quote = None
        raw_hashes = None
        triple = False
        formatted = False
        if lang == "rust":
            m = re.match(r"b?r(#*)\"", text[i:])
            if m and (i == 0 or not (text[i - 1].isalnum() or text[i - 1] == "_")):
                raw_hashes = m.group(1)
                i += m.end()
                quote = '"'
            elif ch == '"' or (ch == "b" and text.startswith('b"', i)):
                i += 2 if ch == "b" else 1
                quote = '"'
            elif ch == "'":
                # A character literal, or a lifetime.
                if text.startswith("'\\", i):
                    j = text.find("'", i + 3)
                    cur.code += "' '"
                    i = j + 1 if j > 0 else n
                    continue
                if i + 2 < n and text[i + 2] == "'":
                    cur.code += "' '"
                    i += 3
                    continue
                cur.code += ch
                i += 1
                continue
        elif lang == "r":
            m = re.match(r"[rR](['\"])(-*)([\(\[{])", text[i:])
            if m and (i == 0 or not (text[i - 1].isalnum() or text[i - 1] in "._")):
                close = (
                    {"(": ")", "[": "]", "{": "}"}[m.group(3)] + m.group(2) + m.group(1)
                )
                j = text.find(close, i + m.end())
                j = n if j < 0 else j
                add_string(lines, text[i + m.end() : j], False, literal=literal)
                literal += 1
                lines[-1].code += '""'
                i = j + len(close)
                continue
            if ch in "\"'":
                quote = ch
                i += 1
            elif ch == "`":
                j = text.find("`", i + 1)
                j = n if j < 0 else j
                cur.code += text[i : j + 1]
                i = j + 1
                continue
        elif lang == "python":
            m = re.match(r"([rRbBfFuU]{0,2})('''|\"\"\"|'|\")", text[i:])
            if m and (i == 0 or not (text[i - 1].isalnum() or text[i - 1] == "_")):
                formatted = "f" in m.group(1).lower()
                quote = m.group(2)
                triple = len(quote) == 3
                i += m.end()
        elif lang == "c":
            if ch == '"':
                quote = '"'
                i += 1
            elif ch == "'":
                j = i + 1
                while j < n and text[j] != "'":
                    j += 2 if text[j] == "\\" else 1
                cur.code += "' '"
                i = j + 1
                continue
        if quote is None:
            cur.code += ch
            i += 1
            continue
        # The body of a string, which may span lines.
        stmt_start = not lines[-1].code.strip()
        body = []
        stop = re.compile("[^\\\\\n" + re.escape(quote[0]) + "]+")
        while i < n:
            m = stop.match(text, i)
            if m:
                body.append(m.group())
                i = m.end()
                continue
            if raw_hashes is not None:
                close = '"' + raw_hashes
                if text.startswith(close, i):
                    i += len(close)
                    break
            elif text.startswith(quote, i):
                i += len(quote)
                break
            elif text[i] == "\\" and raw_hashes is None:
                body.append(text[i : i + 2])
                i += 2
                continue
            body.append(text[i])
            i += 1
        content = "".join(body)
        doc = lang == "python" and triple and stmt_start
        add_string(lines, content, formatted, doc, literal)
        literal += 1
        lines[-1].code += '""'
    return lines


def add_string(
    lines: list[Line],
    content: str,
    formatted: bool,
    doc: bool = False,
    literal: int = -1,
) -> None:
    """Adds the string `content`, the string literal numbered `literal`, to the
    current line and, for each newline in it, to a further line."""
    parts = content.split("\n")
    for k, part in enumerate(parts):
        if k:
            lines.append(Line())
        ln = lines[-1]
        if doc:
            ln.doc = True
            continue
        ln.strings.append(part)
        ln.ids.append(literal)
        ln.formatted = ln.formatted or formatted


@dataclass
class Count:
    """The counts of one file or one host."""

    wording: int = 0
    descriptions: int = 0
    lines: int = 0
    raises: int = 0
    codes: int = 0
    functions: int = 0
    branches: int = 0

    def add(self, o: "Count") -> None:
        for k in vars(self):
            setattr(self, k, getattr(self, k) + getattr(o, k))


@dataclass
class Frame:
    """An open call or bracket of R code: the function called, or the
    bracket; the argument being given; the name that a top-level
    `NAME <- list(` assigns; and, for a `paste()`, whether it holds literals
    alone, its literals, and where its name stands."""

    name: str
    arg: str | None = None
    assigned: str | None = None
    plain: bool = True
    literals: list[int] = field(default_factory=list)
    at: tuple[int, int, int] = (0, 0, 0)


@dataclass
class Described:
    """The descriptions of a file of R code: the numbers of the string literals
    that are descriptions, the spans of the names of the `paste()` calls of
    descriptions by line, and the lines that read a list of descriptions
    outside a description."""

    literals: set[int] = field(default_factory=set)
    pastes: dict[int, list[tuple[int, int]]] = field(default_factory=dict)
    reads: set[int] = field(default_factory=set)


def call_name(token: str) -> str:
    """The function that the token `token` names: R8's functions without
    `R8::`, another package's with its prefix."""
    token = token.strip("`")
    pkg, sep, name = token.partition("::")
    if not sep:
        return token
    return name.lstrip(":") if pkg == "R8" else token


def is_name(token: str) -> bool:
    return token[0].isalpha() or token[0] in "._`"


def described(lines: list[Line]) -> Described:
    """The descriptions of the R code of `lines`. A string literal is a
    description where it stands as the argument `description` of a declaring
    call or as an element of a top-level list of descriptions; so is each
    literal of a `paste()` of literals alone that stands there. A line reads
    a list of descriptions where it names one other than as the argument
    `description` of a declaring call."""
    out = Described()
    toks = [
        (li, m.start(), m.group())
        for li, ln in enumerate(lines)
        for m in R_TOKEN.finditer(ln.code)
    ]
    stack: list[Frame] = []
    literal = 0

    def declares(k: int) -> bool:
        f = stack[k]
        if f.arg != "description":
            return False
        if f.name in DECLARING:
            return True
        return f.name == "list" and any(
            g.assigned in DECLARATION_LISTS for g in stack[: k + 1]
        )

    def describes(k: int) -> bool:
        f = stack[k]
        listed = k == 0 and f.name == "list" and f.assigned is not None
        return (listed and bool(DESCRIPTION_LIST.match(f.assigned or ""))) or declares(
            k
        )

    for j, (li, col, tok) in enumerate(toks):
        before = toks[j - 1][2] if j else ""
        top = stack[-1] if stack else None
        pasting = top is not None and top.name in ("paste", "paste0")
        if tok == '""':
            if pasting and top is not None:
                top.literals.append(literal)
            elif stack and describes(len(stack) - 1):
                out.literals.add(literal)
            literal += 1
        elif tok in ("(", "[", "{"):
            if pasting and top is not None:
                top.plain = False
            name = (
                call_name(before) if tok == "(" and before and is_name(before) else tok
            )
            f = Frame(name)
            if tok == "(" and before and is_name(before):
                f.at = (toks[j - 1][0], toks[j - 1][1], toks[j - 1][1] + len(before))
            if (
                name == "list"
                and not stack
                and j >= 3
                and toks[j - 2][2] in ("<-", "=")
                and is_name(toks[j - 3][2])
            ):
                f.assigned = toks[j - 3][2]
            stack.append(f)
        elif tok in (")", "]", "}"):
            if not stack:
                continue
            f = stack.pop()
            if (
                f.name in ("paste", "paste0")
                and f.plain
                and stack
                and describes(len(stack) - 1)
            ):
                out.literals.update(f.literals)
                line, start, end = f.at
                out.pastes.setdefault(line, []).append((start, end))
        elif tok == ",":
            if top is not None:
                top.arg = None
        elif tok == "=":
            if top is not None and before and is_name(before):
                top.arg = before
        elif is_name(tok):
            if (
                pasting
                and top is not None
                and tok not in ("sep", "collapse", "paste", "paste0")
            ):
                top.plain = False
            if DESCRIPTION_LIST.match(tok):
                after = toks[j + 1][2] if j + 1 < len(toks) else ""
                k = len(stack) - 1
                while k >= 0 and stack[k].name == "[":
                    k -= 1
                defined = not stack and after == "<-"
                if not defined and not (k >= 0 and declares(k)):
                    out.reads.add(li)
    return out


def catalog_codes(text: str) -> set[str]:
    """The codes and keys of the catalog: each entry's code, the key of each
    warning and information (`warn_`, `info_`), and each key of a record. An
    entry's arguments are read on one line or on several, as rustfmt wraps a
    long one."""
    codes: set[str] = set()
    for code, severity in re.findall(
        r'^\s+record\(\s*"([a-z0-9_]+)",\s*[\w:]+,\s*Severity::(\w+)',
        text,
        re.MULTILINE,
    ):
        codes.add(code)
        if severity == "Warning":
            codes.add("warn_" + code)
        if severity == "Info":
            codes.add("info_" + code)
    codes.update(re.findall(r'^\s+\(\s*"([a-z0-9_]+)",', text, re.MULTILINE))
    return codes


def count_text(
    text: str, path: str, host: Host, codes: set[str], show: bool = False
) -> Count:
    """The counts of the source `text` of the file `path` of the host `host`;
    with `show`, each line of wording is printed with its number and its
    signals."""
    lines = lex(text, host.lang)
    source = text.split("\n")
    if host.lang == "rust":
        for k, ln in enumerate(lines):
            if TEST_ATTR.match(ln.code.strip()):
                rest = [x.code.strip() for x in lines[k + 1 :] if x.code.strip()]
                if rest and MOD_LINE.match(rest[0]):
                    lines = lines[:k]
                    break
    c = Count()
    bridge = path == host.bridge
    found = described(lines) if host.lang == "r" else Described()
    for at, ln in enumerate(lines):
        code = ln.code.strip()
        if not code and not ln.strings:
            continue
        c.lines += 1
        # The names of the `paste()` calls of descriptions are no formatter.
        text_code = ln.code
        for start, end in sorted(found.pastes.get(at, []), reverse=True):
            text_code = text_code[:start] + " " * (end - start) + text_code[end:]
        own = [x for x, i in zip(ln.strings, ln.ids) if i not in found.literals]
        told = [x for x, i in zip(ln.strings, ln.ids) if i in found.literals]
        is_raise = not bridge and bool(RAISE[host.lang].search(ln.code))
        is_format = ln.formatted or bool(FORMATTER[host.lang].search(text_code))
        is_worded = any(WORDED.search(x) for x in own)
        is_code = any(
            (x in codes and "_" in x) or any(b in codes for b in BRACKETED.findall(x))
            for x in ln.strings
        )
        is_read = at in found.reads
        is_closing = host.lang == "r" and bool(CLOSING.search(ln.code))
        is_wording = (
            is_raise or is_format or is_worded or is_code or is_read or is_closing
        )
        is_description = not is_wording and any(x.strip() for x in told)
        c.raises += is_raise
        c.codes += is_code
        c.wording += is_wording
        c.descriptions += is_description
        if show and (is_wording or is_description):
            signals = [
                x
                for x, on in [
                    ("raise", is_raise),
                    ("formatter", is_format),
                    ("worded", is_worded),
                    ("code", is_code),
                    ("read of descriptions", is_read),
                    ("closing", is_closing),
                    ("description", is_description),
                ]
                if on
            ]
            print(f"{path}:{at + 1}: {','.join(signals)}: {source[at].strip()}")
        c.functions += bool(FUNCTION[host.lang].search(ln.code))
        c.branches += len(BRANCH.findall(ln.code))
    return c


def excluded(path: str, text: str) -> bool:
    """Whether the file `path` is outside the count: a test, or R's generated
    wrappers while each line of code has a wrapper's shape."""
    parts = Path(path).parts
    if Path(path).name == "tests.rs" or "tests" in parts:
        return True
    if Path(path).name == "extendr-wrappers.R":
        code = [
            x.strip()
            for x in text.splitlines()
            if x.strip() and not x.lstrip().startswith("#")
        ]
        return all(WRAPPER.match(x) for x in code)
    return False


def host_files(host: Host, names: list[str]) -> list[str]:
    """The files of `names` under the host `host`, by its glob."""
    root = Path(host.root)
    out = []
    for name in names:
        p = Path(name)
        try:
            rel = p.relative_to(root)
        except ValueError:
            continue
        if host.glob.startswith("**"):
            ok = p.suffix == Path(host.glob).suffix
        else:
            ok = len(rel.parts) == 1 and p.match(host.glob)
        if ok:
            out.append(name)
    return sorted(out)


def counts(read, names: list[str]) -> tuple[dict[str, Count], dict[str, Count]]:
    """Each file's counts and each host's totals, from the files `names` that
    `read` gives."""
    codes = catalog_codes(read(CATALOG.as_posix()) or "")
    files: dict[str, Count] = {}
    hosts: dict[str, Count] = {}
    for host in HOSTS:
        total = Count()
        for name in host_files(host, names):
            text = read(name)
            if text is None or excluded(name, text):
                continue
            c = count_text(text, name, host, codes)
            files[name] = c
            total.add(c)
        hosts[host.root] = total
    return files, hosts


def tree_names() -> list[str]:
    """The files of the working tree that git tracks or would track."""
    out = subprocess.run(
        ["git", "ls-files", "--cached", "--others", "--exclude-standard"],
        capture_output=True,
        text=True,
        check=True,
    ).stdout.split("\n")
    return [x for x in out if x and Path(x).exists()]


def read_tree(name: str) -> str | None:
    try:
        return Path(name).read_text(encoding="utf-8")
    except (OSError, UnicodeDecodeError):
        return None


class Revision:
    """The files of a commit, read through one `git cat-file --batch`."""

    def __init__(self, rev: str):
        self.rev = rev
        self.proc = subprocess.Popen(
            ["git", "cat-file", "--batch"],
            stdin=subprocess.PIPE,
            stdout=subprocess.PIPE,
        )

    def names(self) -> list[str]:
        out = subprocess.run(
            ["git", "ls-tree", "-r", "--name-only", self.rev],
            capture_output=True,
            text=True,
            check=True,
        ).stdout
        return [x for x in out.split("\n") if x]

    def read(self, name: str) -> str | None:
        assert self.proc.stdin and self.proc.stdout
        self.proc.stdin.write(f"{self.rev}:{name}\n".encode())
        self.proc.stdin.flush()
        header = self.proc.stdout.readline().decode()
        if header.endswith("missing\n"):
            return None
        size = int(header.split()[2])
        data = self.proc.stdout.read(size)
        self.proc.stdout.read(1)
        try:
            return data.decode("utf-8")
        except UnicodeDecodeError:
            return None

    def close(self) -> None:
        if self.proc.stdin:
            self.proc.stdin.close()
        self.proc.wait()


# The totals of a host that have an allowance.
MEASURES = ("wording", "descriptions", "raises", "codes")
# R8's helper of the check of conditions, R8.io's copy of it, and the copy's
# second line.
HELPER = "r/tests/testthat/helper-conditions.R"
HELPER_COPY = "r-io/tests/testthat/helper-conditions.R"
COPY_LINE = "# ::R8.io::"
# The prefixes of the keys of totals, which stay in the allowances at 0.
TOTALS = ("host:", "core:", "list:")


def copy_differs(source: str, copy: str) -> int | None:
    """The first line, counted from 1, at which `copy` differs from `source`
    with its second line `COPY_LINE`, or `None` where it is that copy."""
    want = source.splitlines()
    want[1:2] = [COPY_LINE]
    got = copy.splitlines()
    for k, (a, b) in enumerate(zip(want, got), start=1):
        if a != b:
            return k
    if len(want) != len(got):
        return min(len(want), len(got)) + 1
    return None


def listed(path: str) -> int:
    """The entries of the list of conditions without a code at `path`."""
    text = read_tree(path) or ""
    return sum(1 for x in text.splitlines() if x.strip() and not x.startswith("#"))


def keys_of(files: dict[str, Count], hosts: dict[str, Count]) -> dict[str, int]:
    """The allowance keys and their counts: each file's wording and
    descriptions, each host's totals, and the entries of each list of
    conditions without a code."""
    out = {p: c.wording for p, c in files.items() if c.wording}
    for p, c in files.items():
        if c.descriptions:
            out[f"{p}:descriptions"] = c.descriptions
    for root, c in hosts.items():
        for m in MEASURES:
            out[f"host:{root}:{m}"] = getattr(c, m)
    for path in LISTS:
        out[f"list:{path}"] = listed(path)
    return out


def parse_allow(text: str) -> tuple[dict[str, int], dict[str, str]]:
    """The allowances of a text of tools/host-wording-allow.tsv, and the
    comment of each line that has one."""
    allow: dict[str, int] = {}
    notes: dict[str, str] = {}
    for line in text.splitlines():
        body, _, note = line.partition("#")
        body = body.strip()
        if not body:
            continue
        n, key = body.split("\t", 1)
        allow[key.strip()] = int(n)
        if note.strip():
            notes[key.strip()] = "#" + note.rstrip()
    return allow, notes


HEADER = """\
# The allowances of tools/check-host-wording.py: each file's lines of wording in
# host code and its lines of descriptions (`<file>:descriptions`), each host's
# totals of wording, descriptions, raises, and lines with a code of the catalog,
# and the entries of each list of conditions without a code. Allowances only
# fall: `just check-host-wording --lower` writes the lower counts. A raise is a
# line that ends `# raised YYYY-MM-DD: <reason>`. A file absent here holds no
# wording and no descriptions.
"""


def write_allow(allow: dict[str, int], notes: dict[str, str]) -> None:
    """Writes the allowances: the totals first, then one file a line, in the
    order of the paths."""
    totals = sorted(k for k in allow if k.startswith(TOTALS))
    paths = sorted(k for k in allow if k not in totals and allow[k])
    body = ""
    for k in totals + paths:
        note = f"  {notes[k]}" if k in notes else ""
        body += f"{allow[k]}\t{k}{note}\n"
    ALLOW.write_text(HEADER + body, encoding="utf-8")


def floors() -> dict[str, int]:
    """For each key, the lowest allowance that the committed versions of
    tools/host-wording-allow.tsv have held since it appeared, a version
    without it after it appeared holding 0. A list of conditions absent from a
    commit sets no floor in that commit: its allowance of 0 counts no entries."""
    revs = subprocess.run(
        ["git", "log", "--format=%H", "--reverse", "--", ALLOW.as_posix()],
        check=False,
        capture_output=True,
        text=True,
    ).stdout.split()
    out: dict[str, int] = {}
    if not revs:
        return out
    batch = Revision("HEAD")
    try:
        for rev in revs:
            batch.rev = rev
            text = batch.read(ALLOW.as_posix())
            if text is None:
                continue
            allow, _ = parse_allow(text)
            absent = {f"list:{x}" for x in LISTS if batch.read(x) is None}
            for k, v in out.items():
                if k not in absent:
                    out[k] = min(v, allow.get(k, 0))
            for k, v in allow.items():
                if k not in absent:
                    out.setdefault(k, v)
    finally:
        batch.close()
    return out


def unraised(
    allow: dict[str, int], notes: dict[str, str], floor: dict[str, int]
) -> list[tuple[str, int, int | None]]:
    """Each allowance of `allow` that rises above `floor`, the lowest values of
    the committed versions, without a line that ends `# raised YYYY-MM-DD:
    <reason>` in `notes`: its key, its allowance, and its floor. A key
    that `floor` holds rises above its floor. A list of conditions without a
    floor takes its first allowance, and a total without one rises above 0. A
    file's key without a floor takes its allowance while its host's total of
    the same count is at most its floor, so that a file moves without a raise
    and the raise of one count leaves another's keys as they are. Before the
    first committed version, every allowance is a first one."""
    out: list[tuple[str, int, int | None]] = []
    if not floor:
        return out

    def total_holds(key: str) -> bool:
        path, _, measure = key.partition(":")
        host = next((h for h in HOSTS if host_files(h, [path])), None)
        if host is None:
            return False
        total = f"host:{host.root}:{measure or 'wording'}"
        return allow.get(total, 0) <= floor.get(total, allow.get(total, 0))

    for k, a in sorted(allow.items()):
        if k in floor:
            raised = a > floor[k]
        elif k.startswith("list:"):
            raised = False
        elif k.startswith(TOTALS):
            raised = a > 0
        else:
            raised = not total_holds(k)
        if raised and not RAISED.search(notes.get(k, "")):
            out.append((k, a, floor.get(k)))
    return out


def report(files: dict[str, Count], hosts: dict[str, Count]) -> None:
    """Prints each host's counts beside those of the branch `main`."""
    have_main = (
        subprocess.run(
            ["git", "rev-parse", "--verify", "--quiet", "main"],
            check=False,
            capture_output=True,
        ).returncode
        == 0
    )
    base_hosts: dict[str, Count] = {}
    if have_main:
        rev = Revision("main")
        try:
            _, base_hosts = counts(rev.read, rev.names())
        finally:
            rev.close()
    cols = (
        "lines",
        "functions",
        "branches",
        "wording",
        "descriptions",
        "raises",
        "codes",
    )
    print("| Host | " + " | ".join(c.capitalize() for c in cols) + " |")
    print("|---|" + "---|" * len(cols))
    for root, c in hosts.items():
        cells = []
        for col in cols:
            v = getattr(c, col)
            b = base_hosts.get(root)
            cells.append(f"{v:,} ({v - getattr(b, col):+,})" if b else f"{v:,}")
        print(f"| `{root}` | " + " | ".join(cells) + " |")
    if have_main:
        print("\nIn parentheses: the change against `main`.")


def show(paths: list[str]) -> None:
    """Prints each line of wording and of descriptions of the files `paths`."""
    codes = catalog_codes(read_tree(CATALOG.as_posix()) or "")
    for path in paths:
        host = next((h for h in HOSTS if host_files(h, [path])), None)
        text = read_tree(path)
        if host is None or text is None:
            print(f"check-host-wording: {path} is no file of host code")
            continue
        count_text(text, path, host, codes, show=True)


def main(argv: list[str]) -> int:
    if argv[:1] == ["--show"]:
        show(argv[1:])
        return 0
    files, hosts = counts(read_tree, tree_names())
    if "--report" in argv:
        report(files, hosts)
        return 0
    counted = keys_of(files, hosts)
    text = ALLOW.read_text(encoding="utf-8") if ALLOW.exists() else ""
    allow, notes = parse_allow(text)
    if "--write" in argv and not allow:
        write_allow(counted, {})
        print(f"check-host-wording: wrote {len(counted)} first allowances")
        return 0
    over = {k: (n, allow.get(k, 0)) for k, n in counted.items() if n > allow.get(k, 0)}
    under = {
        k: (counted.get(k, 0), n) for k, n in allow.items() if counted.get(k, 0) < n
    }
    if "--lower" in argv:
        for k, (n, _) in under.items():
            allow[k] = n
            if k not in counted:
                del allow[k]
                notes.pop(k, None)
        write_allow(allow, notes)
        print(f"check-host-wording: lowered {len(under)} allowances")
        under = {}
    failed = bool(over)
    for k, a, base in unraised(allow, notes, floors()):
        was = "no allowance" if base is None else f"{base}"
        print(
            f"check-host-wording: the allowance {a} of {k} is above its committed {was} "
            "without `# raised YYYY-MM-DD: <reason>`"
        )
        failed = True
    source, copy = read_tree(HELPER), read_tree(HELPER_COPY)
    line = copy_differs(source, copy) if source and copy else None
    if line is not None:
        print(
            f"check-host-wording: {HELPER_COPY} differs from {HELPER} at line {line}: "
            "run `just copy-helper` in r-io/"
        )
        failed = True
    for k, (n, a) in sorted(over.items()):
        what = "holds" if not k.startswith(TOTALS) else "counts"
        print(f"check-host-wording: {k} {what} {n}, over its allowance of {a}")
    for k, (n, a) in sorted(under.items()):
        print(
            f"check-host-wording: {k} counts {n}, under its allowance of {a}: "
            "run `just check-host-wording --lower`"
        )
    total = sum(c.wording for c in hosts.values())
    print(
        f"check-host-wording: {total} lines of wording in {sum(1 for c in files.values() if c.wording)} "
        "files of host code"
    )
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
