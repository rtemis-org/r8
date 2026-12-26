#!/usr/bin/env python3
"""Compares the hosts' runs of the conformance corpus.

`check-hosts.py <host>...` reads the reports that the runners of the hosts named, such
as `rust` and `R`, wrote under `target/conformance/` (`conformance/README.md`, "Hosts
and reports"). It prints a matrix of the operations by runner, each the number of cases
that passed and, after `-`, of those skipped, and exits with 1 where

- a runner reports no line for a case of an operation that `conformance/hosts.json`
  names among its `runs`, or a failure;
- a host that gives the table of a case of `conformance/table/` wrote no `.r8d` file of
  it, or the files of two hosts differ in a byte.

Run it after the runners, with no host named for every host.
"""

import json
import sys
from pathlib import Path

ROOT = Path(__file__).resolve().parents[1]
CORPUS, OUT = ROOT / "conformance", ROOT / "target" / "conformance"
# The reports of each runner, and the runners that write the table of each case.
REPORTS = {
    ("rust", "rtemis-r8"): "rtemis-r8/report.jsonl",
    ("rust", "rtemis-r8-table"): "rtemis-r8-table/report.jsonl",
    ("rust", "rtemis-r8-value"): "rtemis-r8-value/report.jsonl",
    ("rust", "rtemis-r8-io"): "rtemis-r8-io/report.jsonl",
    ("rust", "rtemis-r8-rules"): "rtemis-r8-rules/report.jsonl",
    ("R", "R8"): "R8/*.jsonl",
    ("R", "R8 files"): "R8/read.jsonl",
    ("python", "rtemis-r8"): "python/rtemis-r8.jsonl",
}
TABLES = {
    ("rust", "rtemis-r8-table"): "rtemis-r8-table",
    ("R", "R8"): "R8",
    ("python", "rtemis-r8"): "python",
}


def corpus() -> dict[str, dict]:
    """The cases by `<area>/<suite>:<id>`."""
    cases = {}
    for path in sorted(CORPUS.glob("*/*.json")):
        suite = json.loads(path.read_text(encoding="utf-8"))
        name = path.relative_to(CORPUS).with_suffix("").as_posix()
        cases |= {f"{name}:{c['id']}": c for c in suite.get("cases", [])}
    return cases


def reported(pattern: str) -> dict[str, str]:
    """The status of each case in the reports of `pattern`."""
    lines = [
        json.loads(line)
        for path in sorted(OUT.glob(pattern))
        for line in path.read_text(encoding="utf-8").splitlines()
    ]
    return {f"{x['suite'].removesuffix('.json')}:{x['id']}": x["status"] for x in lines}


def main(named: list[str]) -> int:
    hosts = json.loads((CORPUS / "hosts.json").read_text(encoding="utf-8"))["hosts"]
    unknown = set(named) - set(hosts)
    if unknown:
        print(f"`{min(unknown)}` must be a host of conformance/hosts.json")
        return 1
    cases, problems, columns, files = corpus(), [], [], {}
    for host in named or hosts:
        for runner, stated in hosts[host]["runners"].items():
            at, cells = (host, runner), {}
            status = reported(REPORTS[at])
            for key, case in cases.items():
                if case["op"] not in stated["runs"]:
                    continue
                got = status.get(key, "not run")
                cells.setdefault(case["op"], []).append(got)
                if got in ("failed", "not run"):
                    problems.append(f"{host}, {runner}: {key} {got}")
                if at in TABLES and got == "passed" and key.startswith("table/"):
                    if "value" in case["expect"]:
                        suite, name = key.split(":")
                        path = f"{suite.replace('/', '-')}/{name}.r8d"
                        files.setdefault(key, {})[host] = OUT / TABLES[at] / path
            columns.append((f"{host}:{runner}", cells))
    ops = sorted({op for _, cells in columns for op in cells})
    width = max(map(len, ops))
    print(" " * width, *(name for name, _ in columns), sep="  ")
    for op in ops:
        row = [f"{op:<{width}}"]
        for name, cells in columns:
            got = cells.get(op, [])
            passed, skipped = got.count("passed"), got.count("skipped")
            text = f"{passed}" + (f"-{skipped}" if skipped else "") if got else "."
            row.append(f"{text:>{len(name)}}")
        print(*row, sep="  ")
    compared = 0
    for key, written in files.items():
        held = {h: p.read_bytes() for h, p in written.items() if p.is_file()}
        lacking = written.keys() - held.keys()
        problems += [f"{h}: no file of the table of {key}" for h in sorted(lacking)]
        if len(set(held.values())) > 1:
            problems.append(f"{', '.join(held)}: the files of {key} differ")
        compared += len(held) > 1
    print(f"{compared} tables of {len(files)} compared across hosts by their files")
    print(*problems, sep="\n")
    return 1 if problems else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
