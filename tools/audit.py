#!/usr/bin/env python3
"""Checks every locked dependency of the repository against the published
security advisories.

Each lock that git tracks is read by the tool of its language: `Cargo.lock` by
cargo-audit (RustSec), `package-lock.json` by `npm audit`, and `uv.lock` by
pip-audit, which uv exports to and runs. A vulnerability fails the check. A
notice of RustSec, such as an unmaintained or a yanked crate, is printed and
does not fail. A tool that is absent, or that cannot read its advisories, fails
the check with its message.

tools/advisories-accepted.tsv lists the advisories that a maintainer accepts:
the ID, the date YYYY-MM-DD, and the reason, separated by tabs. An entry that
no lock meets fails, so that the list holds what is in use.
"""

import json
import re
import subprocess
import sys
import tempfile
from pathlib import Path

ACCEPTED = Path(__file__).with_name("advisories-accepted.tsv")
PIP_AUDIT = "pip-audit==2.10.1"


class Unaudited(Exception):
    """A lock that no tool read against its advisories, with the reason."""


def run(command, cwd="."):
    """The JSON that `command` prints; a finding gives a status other than 0."""
    try:
        done = subprocess.run(
            command, cwd=cwd, capture_output=True, text=True, check=False
        )
    except FileNotFoundError:
        raise Unaudited(f"`{command[0]}` is not installed") from None
    try:
        return json.loads(done.stdout)
    except json.JSONDecodeError:
        lines = done.stderr.strip().splitlines() or [f"`{command[0]}` printed no JSON"]
        # The last error is the one that a traceback ends with.
        errors = [x for x in lines if re.match(r"error:|[\w.]+Error:", x)]
        raise Unaudited((errors or lines)[-1]) from None


# Each reader gives (IDs, package, title, notice) for each finding, where `IDs`
# holds the advisory's own ID and then its aliases, and `notice` is `None` for
# a vulnerability.


def cargo(found):
    """The findings of cargo-audit."""
    for v in found["vulnerabilities"]["list"]:
        a = v["advisory"]
        yield [a["id"], *a["aliases"]], package(v["package"]), a["title"], None
    for kind, warnings in found["warnings"].items():
        for w in warnings:
            a = w.get("advisory") or {"id": kind, "title": "withdrawn from crates.io"}
            yield [a["id"]], package(w["package"]), a["title"], kind


def npm(found):
    """The findings of `npm audit`."""
    if "vulnerabilities" not in found:
        raise Unaudited(found.get("message", "`npm audit` gave no result"))
    for name, v in found["vulnerabilities"].items():
        # A text names another package of the list, whose advisory it is.
        for a in (a for a in v["via"] if isinstance(a, dict)):
            yield (
                [a["url"].rsplit("/", 1)[-1]],
                f"{name} {v['range']}",
                a["title"],
                None,
            )


def pip(found):
    """The findings of pip-audit."""
    for d in found["dependencies"]:
        if "skip_reason" in d:
            raise Unaudited(f"{d['name']}: {d['skip_reason']}")
        for v in d["vulns"]:
            title = v["description"].split("\n")[0][:100]
            yield [v["id"], *v["aliases"]], package(d), title, None


def package(p):
    return f"{p['name']} {p['version']}"


def audit(lock):
    """The findings of the lock at `lock`."""
    if lock.name == "Cargo.lock":
        return list(cargo(run(["cargo-audit", "audit", "--json", "--file", str(lock)])))
    if lock.name == "package-lock.json":
        return list(
            npm(run(["npm", "audit", "--package-lock-only", "--json"], lock.parent))
        )
    # The cache of each run is its own: an answer of an earlier run would stand
    # for the advisories where they cannot be reached.
    with tempfile.TemporaryDirectory() as t:
        export = [
            "uv",
            "export",
            "--quiet",
            "--frozen",
            "--all-groups",
            "--no-emit-project",
        ]
        done = subprocess.run(
            [*export, "-o", f"{t}/locked.txt"],
            cwd=lock.parent,
            capture_output=True,
            text=True,
            check=False,
        )
        if done.returncode != 0:
            raise Unaudited(done.stderr.strip())
        options = [
            "--no-deps",
            "--disable-pip",
            "--cache-dir",
            f"{t}/cache",
            "--format",
            "json",
        ]
        return list(pip(run(["uvx", PIP_AUDIT, "-r", f"{t}/locked.txt", *options])))


def accepted(text):
    """The accepted IDs with their reasons."""
    out = {}
    for line in text.splitlines():
        if line and not line.startswith("#"):
            m = re.fullmatch(r"(\S+)\t(\d{4}-\d\d-\d\d)\t(\S.*)", line)
            if m is None:
                sys.exit(
                    f"{ACCEPTED.name}: an entry must be an ID, a date, and a reason, separated by tabs: {line}"
                )
            out[m[1]] = f"accepted {m[2]}: {m[3]}"
    return out


def report(findings, accepted):
    """The lines to print, and whether the check passes, of the `findings` of
    each lock: a list, or the reason that it was not audited."""
    lines, met, passes = [], set(), True
    for lock, found in findings.items():
        if isinstance(found, Unaudited):
            lines.append(f"{lock}: NOT AUDITED: {found}")
            passes = False
            continue
        lines.append(f"{lock}: {'no finding' if not found else ''}".rstrip())
        for ids, name, title, notice in found:
            entry = next((i for i in ids if i in accepted), None)
            met.add(entry)
            passes &= bool(notice or entry)
            state = accepted[entry] if entry else notice or "VULNERABLE"
            lines.append(f"  {name}  {ids[0]}  {title}  [{state}]")
    for unmet in accepted.keys() - met:
        lines.append(f"{ACCEPTED.name}: no lock meets {unmet}; remove its entry")
        passes = False
    return lines, passes


def main():
    names = ["*Cargo.lock", "*package-lock.json", "*uv.lock"]
    tracked = subprocess.run(
        ["git", "ls-files", *names], capture_output=True, text=True, check=True
    )
    findings = {}
    for lock in tracked.stdout.split():
        try:
            findings[lock] = audit(Path(lock))
        except Unaudited as reason:
            findings[lock] = reason
    lines, passes = report(findings, accepted(ACCEPTED.read_text()))
    print("\n".join(lines))
    sys.exit(0 if passes else 1)


if __name__ == "__main__":
    main()
