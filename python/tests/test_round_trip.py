"""The IR documents of the conformance corpus through Python's `json`.

Each set of IR documents that R8 reads, a suite's `ir` and the input of each
case of `declare`, `refine`, and `update`, written by `json.dumps` after
`json.loads` reads it, reads to the same typed IR, which every declaration
hash reads (`ir_same`). The original text of each document keeps each number
as its suite writes it (`exact`).
spec: R8/cleanup#the-json-form-of-a-number-without-a-declared-type
"""

import json
from typing import Any

from corpus import DIRECTORY

from rtemis.r8._core import ir_same


class Number(str):
    """A number of a suite, as its text."""


def exact(v: Any) -> str:
    """The JSON text of `v`, a value that `json.loads` read with each number as
    `Number`, with each number as its suite writes it."""
    if isinstance(v, Number):
        return str(v)
    if isinstance(v, dict):
        return "{" + ",".join(f"{json.dumps(k)}:{exact(x)}" for k, x in v.items()) + "}"
    if isinstance(v, list):
        return "[" + ",".join(exact(x) for x in v) + "]"
    return json.dumps(v)


def sets(suite: dict[str, Any]) -> dict[str, list[Any]]:
    """The sets of IR documents of a suite, by place: `ir`, and `case:<id>`."""

    def of(x: Any) -> list[Any]:
        return x if isinstance(x, list) else [x]

    out = {"ir": of(suite["ir"])} if "ir" in suite else {}
    for case in suite.get("cases", []):
        if case["op"] in ("declare", "refine", "update"):
            out[f"case:{case['id']}"] = of(case["input"])
    return out


def test_every_ir_document_reads_the_same_after_json_writes_it() -> None:
    read, differ = 0, []
    for path in sorted(DIRECTORY.rglob("*.json")):
        if path.name in ("corpus.schema.json", "hosts.json"):
            continue
        suite = json.loads(
            path.read_text(encoding="utf-8"), parse_float=Number, parse_int=Number
        )
        for place, docs in sets(suite).items():
            original = [exact(d) for d in docs]
            written = [json.dumps(json.loads(t)) for t in original]
            same = ir_same(original, written)
            if same is None:
                continue
            read += 1
            if not same:
                differ.append(f"{path.relative_to(DIRECTORY)} {place}")
    assert read > 100
    assert differ == []
