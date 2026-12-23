"""Times each system of the benchmark and prints the tables (`report.py`).

`run.py <commit> short` takes about a minute and `run.py <commit> full` about
ten. Each system runs in a fresh process in each round, and the rounds take the
systems in rotated order, so that a change of the machine's speed falls on all
of them. A sample repeats its statement until it lasts the tier's time, with the
garbage collector on. The measurements are JSON lines in `results/`.
"""

import gc
import json
import platform
import subprocess
import sys
import time
import tracemalloc
from datetime import UTC, datetime
from hashlib import sha256
from importlib.metadata import version
from pathlib import Path
from timeit import Timer

from cases import differences
from load import FORMS, SCALARS, SYSTEMS, load, vectors

RESULTS = Path(__file__).parent / "results"
# The rounds, the samples of a round, the least nanoseconds of a sample, and
# the length of the long vectors.
TIERS = {
    "short": (1, 5, 5_000_000, 100_000),
    "full": (3, 7, 20_000_000, 1_000_000),
}


def sample(statement: str, names: dict, samples: int, least: int) -> list[float]:
    """The nanoseconds of a run of `statement`, one for each sample."""
    names = names | {"gc": gc}
    timer = Timer(statement, "gc.enable()", time.perf_counter_ns, names)
    number, took = 1, timer.timeit(1)
    while took < least:
        number = max(2 * number, int(number * 1.2 * least / max(took, 1)))
        took = timer.timeit(number)
    return [timer.timeit(number) / number for _ in range(samples)]


def keywords(fields: dict) -> str:
    """The fields of a call, scalars as literals and vectors by name."""
    return ", ".join(
        f"{k}={v!r}" if k in SCALARS or k in ("f1",) else f"{k}={k}"
        for k, v in fields.items()
    )


def refusal(call: str) -> str:
    return f"try:\n    {call}\nexcept Exception:\n    pass"


def statements(s, form: str, n: int):
    """The operations on a GBM whose vectors are `n` items in `form`, each with
    its statement and the names that it reads. Each operation has a value `x` of
    its own, whose fields no other operation has changed."""
    kind = "GBM" if form == "list" else "GBMArray"
    fields = SCALARS | vectors(form, n)
    make = getattr(s, kind)
    names = s.USES | {
        "T": s.CLASSES[kind],
        "GBM": s.CLASSES[kind],
        "weights": fields["weights"],
        "feature_idx": fields["feature_idx"],
    }
    call = s.CALL.format
    operations = {
        "construct": call(keywords(fields)),
        "write": s.WRITE,
        "copy with a change": s.COPY,
        "validate": s.VALIDATE,
        "hash": "content_hash(x)" if "content_hash" in s.USES else None,
        "read a vector": "x.weights",
    }
    if n == 10 and form == "list":
        bound = keywords(fields | {"learning_rate": 1.5})
        rule = keywords(fields | {"num_class": None})
        # Python 3.15 keeps one object of each `int` up to 1024.
        operations |= {
            "read an integer of 500": "x.n_trees",
            "read an integer of 2026": "x.seed",
            "read a double": "x.learning_rate",
            "read a string": "x.objective",
            "read an item of a vector": "x.weights[3]",
            "refuse: a bound": refusal(call(bound)),
            "refuse: a rule": refusal(call(rule)),
        }
    for operation, statement in operations.items():
        if statement:
            yield operation, statement, names | {"x": make(**fields)}


def bytes_per_value(make, count: int = 2000) -> float:
    """The bytes that one more value holds, its distinct fields included."""
    make(0)
    gc.collect()
    tracemalloc.start()
    held = [None] * count
    start = tracemalloc.get_traced_memory()[0]
    for i in range(count):
        held[i] = make(i)
    gc.collect()
    traced = tracemalloc.get_traced_memory()[0] - start
    tracemalloc.stop()
    return traced / count


def distinct(i: int) -> dict:
    """The fields of the GBM `i`, whose numbers no other shares."""
    d = float(i + 1)
    return SCALARS | {
        "learning_rate": 1 / (d + 1),
        "subsample": 1 / (d + 2),
        "colsample": 1 / (d + 3),
        "n_trees": 1000 + i,
        "seed": 10_000 + i,
        "weights": [d + k / 16 for k in range(10)],
        "feature_idx": [1000 + i + k for k in range(10)],
    }


def worker(name: str, tier: str) -> None:
    """Prints the measurements of the system `name`, a JSON line each."""
    _, samples, least, long = TIERS[tier]
    s = load(name)

    def emit(kind, form, n, operation, values, unit="ns"):
        record = {"system": name, "type": kind, "form": form, "n": n}
        print(
            json.dumps(
                record | {"operation": operation, "values": values, "unit": unit}
            )
        )

    emit("", "", 0, "an empty loop", sample("pass", {}, samples, least))
    for form in FORMS:
        for n in (10, long):
            for operation, statement, names in statements(s, form, n):
                values = sample(statement, names, samples, least)
                emit("GBM", form, n, operation, values)
    names = s.USES | {"T": s.CLASSES["Wide20"], "w": s.Wide20(f1=0.5)}
    for operation, statement in {
        "construct": s.CALL.format("f1=0.5"),
        "write": s.WRITE_WIDE,
    }.items():
        if statement:
            values = sample(statement, names, samples, least)
            emit("Wide20", "", 0, operation, values)
    size = bytes_per_value(lambda i: s.GBM(**distinct(i)))
    emit("GBM", "list", 10, "memory", [size], "B")


def prototype() -> str:
    """The hash of the prototype's sources, which are those of the working tree."""
    files = sorted((Path(__file__).parent / "proto").rglob("*.*"))
    return sha256(b"".join(f.read_bytes() for f in files)).hexdigest()[:12]


def main(sha: str, tier: str) -> None:
    rounds = TIERS[tier][0]
    names = list(SYSTEMS)
    started = time.monotonic()
    lines = []
    for r in range(rounds):
        for name in names[r:] + names[:r]:
            run = subprocess.run(
                [sys.executable, __file__, "worker", name, tier],
                stdout=subprocess.PIPE,
                text=True,
                check=True,
            )
            lines += [
                json.loads(line) | {"round": r}
                for line in run.stdout.split("\n")
                if line
            ]
    meta = {
        "commit": sha,
        "prototype": prototype(),
        "tier": tier,
        "date": datetime.now(UTC).isoformat(timespec="seconds"),
        "seconds": round(time.monotonic() - started),
        "python": platform.python_version(),
        "machine": f"{platform.system()} {platform.machine()}",
        "versions": {p: version(p) for p in ("pydantic", "msgspec", "attrs", "numpy")},
        "differences": {n: differences(n) for n in names},
        "notes": {n: load(n).NOTES for n in names},
    }
    RESULTS.mkdir(exist_ok=True)
    out = RESULTS / f"{sha}-{tier}.jsonl"
    with out.open("w") as f:
        for record in [meta, *lines]:
            f.write(json.dumps(record) + "\n")
    from report import report

    print(report(out))


if __name__ == "__main__":
    if sys.argv[1] == "worker":
        worker(*sys.argv[2:])
    else:
        main(*sys.argv[1:])
