"""Writes `python/LICENSE-RUST.txt`, the licenses of the Rust crates in the wheels of
rtemis-r8, or checks it.

A wheel holds a compiled module of R8's crates, of the crates that they depend on, and
of Rust's standard library. The file lists each crate of `python/Cargo.lock` that a build
for one of TARGETS compiles into the module, or that writes code for it, with its
license, and holds the text of each license file that the crates ship, each text once
with the crates that ship it. Cargo reads the crates from its registry, and downloads
one that the machine lacks.

Run from the repository root:

    python3 tools/rust-licenses.py          writes the file
    python3 tools/rust-licenses.py --check  fails where the file is another
"""

import json
import re
import subprocess
import sys
from pathlib import Path
from typing import Any

MANIFEST = Path("python/Cargo.toml")
OUT = Path("python/LICENSE-RUST.txt")
# The platforms of the wheels (.github/workflows/python-wheels.yml).
TARGETS = (
    "aarch64-apple-darwin",
    "x86_64-apple-darwin",
    "aarch64-unknown-linux-gnu",
    "x86_64-unknown-linux-gnu",
    "x86_64-pc-windows-msvc",
)
# The C library of zstd takes one of two licenses: BSD, in LICENSE, or the GPL, in this
# file. The wheels hold it under the first.
NOT_TAKEN = {"zstd-sys": "COPYING"}
LICENSE_FILE = re.compile(r"(licen[sc]e|copying|copyright|notice|unlicense)", re.IGNORECASE)
RULE = "-" * 72
HEAD = """\
Licenses of the Rust crates in the wheels of rtemis-r8

The compiled module `rtemis.r8._core` holds the crates of this list, and Rust's
standard library (The Rust Project contributors, MIT OR Apache-2.0). The texts of
the licenses follow the list, each with the crates that ship it.
"""


def metadata(target: str) -> dict[str, Any]:
    """`cargo metadata` of the binding for one platform."""
    command = ["cargo", "metadata", "--format-version", "1", "--locked"]
    command += ["--manifest-path", str(MANIFEST), "--filter-platform", target]
    run = subprocess.run(command, check=True, stdout=subprocess.PIPE)
    return json.loads(run.stdout)


def compiled(meta: dict[str, Any]) -> list[dict[str, Any]]:
    """The packages of crates.io that the module's build reaches by dependencies that
    are neither of a build script nor of a test."""
    packages = {p["id"]: p for p in meta["packages"]}
    nodes = {n["id"]: n for n in meta["resolve"]["nodes"]}
    seen: set[str] = set()
    left = [meta["resolve"]["root"]]
    while left:
        package = left.pop()
        if package in seen:
            continue
        seen.add(package)
        for d in nodes[package]["deps"]:
            if any(k["kind"] is None for k in d["dep_kinds"]):
                left.append(d["pkg"])
    return [packages[i] for i in seen if packages[i]["source"] is not None]


def texts(package: dict[str, Any]) -> list[str]:
    """The texts of the license files in the crate's directory and below it, such as
    that of the C library that `zstd-sys` holds."""
    root = Path(package["manifest_path"]).parent
    files = sorted(
        f
        for f in root.rglob("*")
        if f.is_file()
        and LICENSE_FILE.match(f.name)
        and f.name != NOT_TAKEN.get(package["name"])
        and f.suffix.lower() in ("", ".md", ".txt", ".apache", ".mit", ".bsd")
    )
    return [f.read_text(encoding="utf-8", errors="replace") for f in files]


def document(packages: list[dict[str, Any]]) -> str:
    """The file of `packages`. Fails where a crate ships no license text."""
    lines = [HEAD]
    shipped: dict[str, tuple[str, list[str]]] = {}
    for p in packages:
        name = f"{p['name']} {p['version']}"
        lines.append(f"{name}: {p['license']}\n    {p['repository'] or ''}".rstrip())
        found = texts(p)
        if not found:
            raise SystemExit(f"rust-licenses: {name} ships no license text")
        for text in found:
            text = "\n".join(line.rstrip() for line in text.strip().splitlines())
            _, crates = shipped.setdefault(" ".join(text.split()), (text, []))
            if name not in crates:
                crates.append(name)
    for text, crates in shipped.values():
        lines += ["", RULE, "Shipped by " + ", ".join(crates), RULE, "", text]
    return "\n".join(lines) + "\n"


def main() -> None:
    packages = {p["id"]: p for t in TARGETS for p in compiled(metadata(t))}
    made = document(sorted(packages.values(), key=lambda p: (p["name"], p["version"])))
    if "--check" not in sys.argv[1:]:
        OUT.write_text(made, encoding="utf-8")
        print(f"rust-licenses: {len(packages)} crates in {OUT}")
    elif not OUT.exists() or OUT.read_text(encoding="utf-8") != made:
        raise SystemExit(
            f"rust-licenses: {OUT} is not that of python/Cargo.lock; "
            "write it with `just licenses` in python/"
        )
    else:
        print(f"rust-licenses: {OUT} holds the {len(packages)} crates of the wheels")


if __name__ == "__main__":
    main()
