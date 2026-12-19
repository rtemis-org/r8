"""The tables of a run: `python report.py results/<commit>-<tier>.jsonl`."""

import json
import sys
from pathlib import Path
from statistics import median


def duration(ns: float) -> str:
    """`ns` to three digits in the unit that fits it."""
    for unit, size in (("ns", 1), ("µs", 1e3), ("ms", 1e6)):
        if ns < 999.5 * size:
            break
    x = ns / size
    return f"{x:.{0 if x >= 99.95 else 1 if x >= 9.995 else 2}f} {unit}"


def table(title: str, systems: list[str], rows: dict[str, dict[str, str]]) -> str:
    """A table of the operations `rows`, a row each, by system."""
    lines = [
        f"### {title}",
        "",
        "| | " + " | ".join(systems) + " |",
        "|---|" + "---:|" * len(systems),
    ]
    for operation, cells in rows.items():
        values = (cells.get(s, "–") for s in systems)
        lines.append(f"| {operation} | " + " | ".join(values) + " |")
    return "\n".join(lines)


def report(path: Path) -> str:
    """The tables of the results in `path`."""
    meta, *records = map(json.loads, path.read_text().splitlines())
    systems = list(meta["differences"])
    values: dict[tuple, list[float]] = {}
    units: dict[tuple, str] = {}
    for r in records:
        key = (r["type"], r["form"], r["n"], r["operation"], r["system"])
        values.setdefault(key, []).extend(r["values"])
        units[key] = r["unit"]
    groups: dict[str, dict[str, dict[str, str]]] = {}
    for key, v in values.items():
        kind, form, n, operation, system = key
        title = f"{kind}, {form}, vectors of {n:,}" if form else kind or "The loop"
        cell = duration(median(v)) if units[key] == "ns" else f"{median(v):.0f} B"
        groups.setdefault(title, {}).setdefault(operation, {})[system] = cell
    versions = ", ".join(f"{k} {v}" for k, v in meta["versions"].items())
    run = (
        f"R8 `{meta['commit']}`, prototype `{meta.get('prototype', '–')}`, "
        f"{meta['tier']}, {meta['date']}, {meta['seconds']} s, "
        f"Python {meta['python']}, {versions}, {meta['machine']}. "
        "A cell is the median of the samples of every round."
    )
    out = [
        run,
        *(table(t, systems, rows) for t, rows in groups.items()),
        "### The work of each system",
        "\n".join(
            f"- **{s}.** {meta['notes'][s]}"
            + (" Differs from R8: " + "; ".join(d) + "." if d else "")
            for s, d in meta["differences"].items()
            if s != "dataclass, no checks"
        ),
    ]
    return "\n\n".join(out)


if __name__ == "__main__":
    print(report(Path(sys.argv[1])))
