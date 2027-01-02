"""Runs the conformance corpus of the table operations over the table of the core.

The input of a case is Python's value of its document, which the core holds as
its own table. A result is compared by its type, its hash, and its document, or,
where the case states cells, by the cells of its document; a refusal and a
message are compared by their codes, since a case words them in R's syntax.
"""

import json
from datetime import date, timedelta
from functools import partial
from pathlib import Path
from typing import Any

import numpy as np
import pytest
from corpus import Case, Native, NotHeld, host, parsed_datetime
from test_corpus import of, skip
from test_table import declared

from rtemis.r8._core import Declarations, R8Error, Table

# The members of a document that hold no column.
MEMBERS = {"$type", "$types", "$declarations", "$ir"}
# The `.r8d` files of the result tables, which `tools/check-hosts.py` compares with
# those of the other hosts.
FILES = Path(__file__).parents[2] / "target" / "conformance" / "python"


def table(case: Case, d: Declarations, name: str, x: Any) -> Table:
    # An input in a host's form, such as cells with their zone, states its needs.
    tagged = "requires" in case.body
    try:
        x = host(x) if tagged else x
        return d.table(name, Native(case, host=tagged).root(name, x))[0]
    except NotHeld as e:
        skip(case, f"Python holds no such value: {e}")


def document(d: Declarations, t: Table) -> dict[str, Any]:
    text = json.loads(d.document(t.type, t))
    return {k: v for k, v in text.items() if k not in MEMBERS}


def codes(messages: list[dict[str, Any]]) -> list[str]:
    return [m["code"] for m in messages]


def compare(case: Case, d: Declarations, run: Any) -> None:
    """Compares the outcome of `run`, a call that gives a table and its messages,
    with the case's value or its refusal."""
    expect = case.body["expect"]
    if "refused" in expect:
        with pytest.raises(R8Error) as e:
            run()
        assert e.value.code == expect["refused"]["code"]
        return
    t, messages = run()
    want = expect["value"]
    assert (t.type, d.hash(t.type, t)) == (want["type"], want["hash"])
    assert document(d, t) == want["document"]
    assert codes(messages) == codes(expect.get("messages", []))
    file = FILES / case.suite.replace("/", "-") / f"{case.body['id']}.r8d"
    file.parent.mkdir(parents=True, exist_ok=True)
    file.write_bytes(d.write_r8d(t.type, t))


def positions(index: Any, names: list[str] | None, n: int) -> list[int]:
    """The positions from 0 that an index of R's dialect asks for among `n`."""
    x = index["$integer"] if isinstance(index, dict) else index
    if names is not None and all(isinstance(i, str) for i in x):
        return [names.index(i) for i in x]
    if any(isinstance(i, bool) for i in x):
        return [i for i, keep in enumerate(x) if keep]
    if any(i < 0 for i in x):
        return [i for i in range(n) if -(i + 1) not in x]
    return [int(i) - 1 for i in x]


@of("index")
def test_index(case: Case) -> None:
    d, options = Declarations(case.documents), case.body["options"]
    i, j = options.get("i"), options.get("j")
    t = table(case, d, case.body["type"], case.body["input"])
    rows = None if i is None else positions(i, None, t.rows)
    columns: list[str] = []
    if j is not None and all(isinstance(n, str) for n in j):
        columns = j
    elif j is not None:
        columns = [t.names[k] for k in positions(j, t.names, len(t.names))]
    if rows is None:
        compare(case, d, lambda: t.select(columns))
    elif j is None:
        compare(case, d, lambda: t.take(rows))
    else:
        compare(case, d, lambda: t.index(rows, columns))


@of(
    "take",
    "select",
    "drop",
    "sort",
    "rename",
    "set_levels",
    "rename_levels",
    "nan_to_missing",
    "omit_missing",
    "require_nonmissing",
    "convert",
    "deduplicate",
)
def test_one_table(case: Case) -> None:
    d, op, o = Declarations(case.documents), case.body["op"], case.body["options"]
    t = table(case, d, case.body["type"], case.body["input"])
    of_names = {"nan_to_missing", "omit_missing", "require_nonmissing"}
    listed = {} if op in of_names else o.get("columns", {})
    columns = listed.get("names", [t.names[k] for k in listed.get("positions", [])])
    runs = {
        "take": lambda: t.index(o["rows"], columns) if listed else t.take(o["rows"]),
        "select": lambda: t.select(columns),
        "drop": lambda: t.drop(columns),
        "sort": lambda: t.sort(o["by"], descending=o.get("descending", [])),
        "rename": lambda: t.rename(o["from"], o["to"]),
        "set_levels": lambda: t.set_levels(o["column"], o.get("levels")),
        "nan_to_missing": lambda: t.nan_to_missing(o.get("columns")),
        "omit_missing": lambda: t.omit_missing(o.get("columns")),
        "require_nonmissing": lambda: t.require_nonmissing(o.get("columns")),
        "rename_levels": lambda: t.rename_levels(o["column"], o["from"], o["to"]),
        "deduplicate": lambda: t.deduplicate(o.get("by")),
        "convert": lambda: t.convert(
            o["to"],
            reorder_levels=o.get("reorder_levels", False),
            convert_zones=o.get("convert_zones", False),
        ),
    }
    compare(case, d, runs[op])


@of("pairwise_cor")
def test_pairwise_cor(case: Case) -> None:
    d, o = Declarations(case.documents), case.body["options"]
    t = table(case, d, case.body["type"], case.body["input"])
    # The other options word the refusal in R's syntax.
    names = {"coefficient", "skip_missing"} & o.keys()
    options = {k: o[k] for k in names}
    is_nan = "NaN" in json.dumps(case.body["expect"].get("value"))

    def run() -> Any:
        made, messages = t.pairwise_cor(o["columns"], **options)
        rest = [m for m in messages if m["code"] != "calculation_nan"]
        assert is_nan or rest == messages
        return made, rest

    compare(case, d, run)


@of("bind")
def test_bind(case: Case) -> None:
    d = Declarations(case.documents)
    tables = [table(case, d, x["type"], x["document"]) for x in case.body["input"]]
    compare(case, d, lambda: Table.bind(tables))


@of("filter")
def test_filter(case: Case) -> None:
    d, expect = Declarations(case.documents), case.body["expect"]
    t = table(case, d, case.body["type"], case.body["input"])
    rule = case.body["options"]["rule"]
    if "rows" not in expect:
        with pytest.raises(R8Error) as e:
            t.filter(rule)
        assert e.value.code in {"expression_problems", "expression_no_value"}
        return
    if "undecided" in expect:
        with pytest.raises(R8Error) as e:
            t.filter(rule)
        assert e.value.code == "condition_missing"
        rule = {"??": [rule, False]}
    kept, _ = t.filter(rule)
    assert document(d, kept) == document(d, t.take(expect["rows"])[0])


def entries(listed: list[dict[str, Any]]) -> list[tuple[str, Any, Any]]:
    return [(e["name"], e["expr"], e.get("type")) for e in listed]


def labels(x: Any) -> Any:
    """The cells of a column, an open factor's by the labels of its codes."""
    if not isinstance(x, dict):
        return x
    return [None if c is None else x["levels"][c - 1] for c in x["codes"]]


def cells(case: Case, d: Declarations, run: Any, want: dict[str, Any] | None) -> None:
    """Compares the outcome of `run` with the cells `want` of each column, or with
    the case's refusal."""
    expect = case.body["expect"]
    if want is None:
        with pytest.raises(R8Error) as e:
            run()
        if "refused" in expect:
            assert e.value.code == expect["refused"]
        elif "no_value" in expect or "row_error" in expect:
            assert e.value.code == "expression_no_value"
        return
    t, messages = run()
    assert t.names == list(want)
    held = document(d, t)
    assert {k: labels(held[k]) for k in want} == want
    if "keeps_type" in expect:
        assert (t.type == case.body["type"]) == expect["keeps_type"]
    if "unique" in expect:
        facts = held.get("$facts", {})
        assert [k for k in want if facts.get(k, {}).get("unique")] == expect["unique"]
    if "messages" in expect:
        assert codes(messages) == expect["messages"]
    assert codes(messages).count("calculation_nan") == len(expect.get("nan", []))
    if case.body["op"] == "unpivot":
        assert ("unique_not_kept" in codes(messages)) == ("unique_not_kept" in expect)


def distance(x: Any) -> Any:
    if not isinstance(x, dict):
        return x
    return timedelta(**{x["unit"].replace("secs", "seconds"): x["value"]})


@of("join")
def test_join(case: Case) -> None:
    d, o = Declarations(case.documents), dict(case.body["options"])
    x = table(case, d, case.body["type"], case.body["input"]["x"])
    y = table(case, d, o.pop("type_y"), case.body["input"]["y"])
    if "max_distance" in o:
        o["max_distance"] = distance(o["max_distance"])
    ordered = {"point", "point_y", "endpoints", "endpoints_y", "bounds"}
    call = x.join
    if "asof" in o:
        call = x.join_asof
    elif ordered & o.keys():
        call = x.join_overlap
    cells(case, d, lambda: call(y, **o), case.body["expect"].get("columns"))


@of("pivot")
def test_pivot(case: Case) -> None:
    d, o = Declarations(case.documents), dict(case.body["options"])
    t = table(case, d, case.body["type"], case.body["input"])
    if "aggregates" in o:
        o["aggregates"] = entries(o["aggregates"])
    if isinstance(o.get("fill"), dict):
        o["fill"] = labels(o["fill"])[0]
    if o.get("values_from") == ["at"]:
        o["fill"] = parsed_datetime(o["fill"], "UTC", False)
    cells(case, d, lambda: t.pivot(**o), case.body["expect"].get("columns"))


@of("unpivot")
def test_unpivot(case: Case) -> None:
    d, o = Declarations(case.documents), dict(case.body["options"])
    t = table(case, d, case.body["type"], case.body["input"])
    if "groups" in o:
        o["columns"] = {g["name"]: g["columns"] for g in o.pop("groups")}
    columns = o.pop("columns")
    cells(case, d, lambda: t.unpivot(columns, **o), case.body["expect"].get("columns"))


@of("summarize", "map")
def test_summarize(case: Case) -> None:
    d, o = Declarations(case.documents), case.body["options"]
    expect = case.body["expect"]
    t = table(case, d, case.body["type"], case.body["input"])
    want = None
    if "columns" in expect:
        listed = expect.get("keys", {}) | expect["columns"]
        want = {name: c["cells"] for name, c in listed.items()}
    read = entries(o["entries"])
    cells(case, d, lambda: t.summarize(read, by=o.get("by", [])), want)


@of("assign")
def test_assign(case: Case) -> None:
    # A case describes the columns, not their cells: one row, each column of `x`
    # with a positive number and each given one with a negative number or a date;
    # a categorical column holds its first level, and a computed text is its last.
    d, name = Declarations(case.documents), case.body["type"]
    listed, given = case.body["input"]["columns"], case.body["input"]["given"]
    fixed = {c["name"] for c in case.types[name]["columns"]}
    levels = {c["name"]: c["type"].get("levels") for c in listed if "type" in c}
    x: dict[str, Any] = {
        c["name"]: levels[c["name"]][:1] if levels.get(c["name"]) else [i + 1.0]
        for i, c in enumerate(listed)
    }
    of_x = list(x.values())
    types = {c["name"]: c["type"] for c in listed if c["name"] not in fixed}
    if types:
        x |= {"$columns": types, "$order": list(types)}
    t, _ = d.table(name, {"$length": 1, **x})
    calls, cells = [], []
    for j, g in enumerate(given):
        stated = g.get("stated_type")
        if g.get("computed_type") == TEXT:
            cells.append(levels[g["name"]][-1:])
        else:
            cells.append([date(2026, 1, j + 1) if stated else -(j + 1.0)])
        calls.append((g["name"], cells[-1], stated))
    expect = case.body["expect"]
    if "errors" in expect:
        with pytest.raises(R8Error) as e:
            t.assign(calls)
        assert e.value.code == "value_problems"
        assert all(f"[{p['code']}]" in str(e.value) for p in expect["errors"])
        return
    made, _ = t.assign(calls)
    assert made.type == name
    held = document(d, made)
    for at, source in enumerate(expect["columns"]):
        column = made.names[at]
        i, j = source.get("x"), source.get("given")
        assert column == (given[j] if i is None else listed[i])["name"]
        assert list(made.column(column)) == (cells[j] if i is None else of_x[i])
        if expect["types"][at] is not None:
            kind = expect["types"][at].split(" ")[0]
            assert held["$columns"][column]["kind"] == kind
    assert len(made.names) == len(expect["columns"])


INTEGER, DOUBLE = {"kind": "integer"}, {"kind": "double"}
TEXT = {"kind": "character"}


def visits() -> Table:
    d = declared(id=INTEGER, w=DOUBLE, site=TEXT)
    x = {"$length": 4, "id": [1, 2, 3, 4], "w": [1.0, 2.0, 3.0, 5.0]}
    return d.table("p::T", x | {"site": ["a", "b", "a", "b"]})[0]


def code_of(run: Any) -> str:
    with pytest.raises(R8Error) as e:
        run()
    return e.value.code


def test_an_assignment_takes_cells_and_expressions() -> None:
    t = visits()
    minus = {"-": [{"val": ["w"]}, {"mean": [{"val": ["w"]}]}]}
    y, _ = t.assign([("w", minus, None)], by=["site"])
    assert list(y.column("w")) == [-1.0, -1.5, 1.0, 1.5]
    for w in ([4.0, 3.0, 2.0, 1.0], np.array([4.0, 3.0, 2.0, 1.0]), y.column("w")):
        assert list(t.assign([("w", w, None)])[0].column("w")) == list(w)
    # The table that the call reads stays as it is.
    assert list(t.column("w")) == [1.0, 2.0, 3.0, 5.0]


def test_an_assignment_states_a_change_of_storage() -> None:
    _, messages = visits().assign([("w", [1, 2, 3, 4], None)])
    assert codes(messages) == ["converted"]
    assert "4 integers stored as doubles" in messages[0]["message"]


def test_a_computed_column_stores_the_other_kind_of_number() -> None:
    t = visits()
    # Integers of the rows, and an integer constant, in a column of doubles.
    for value, cells in ({"val": ["id"]}, [1, 2, 3, 4]), ({"$integer": 1}, [1] * 4):
        y, messages = t.assign([("w", value, None)])
        assert list(y.column("w")) == cells
        assert "stored as doubles" in messages[0]["message"]
    # Whole constants in a column of integers, which stores no other double.
    first = {"<": [{"val": ["id"]}, 2]}
    y, messages = t.assign([("id", {"if": [first, 1.0, 0.0]}, None)])
    assert list(y.column("id")) == [1, 0, 0, 0]
    assert "stored as integers" in messages[0]["message"]
    for value in ({"if": [first, 1.5, 0.0]}, {"/": [{"val": ["id"]}, 2]}):
        assert code_of(partial(t.assign, [("id", value, None)])) == "value_problems"


def test_cells_that_make_no_column_are_refused() -> None:
    t = visits()
    assert code_of(lambda: t.assign([("w", ["a", 1, 2, 3], None)])) == "type_mismatch"
    assert code_of(lambda: t.assign([("w", [1.0], None)])) == "value_problems"


def test_an_expression_out_of_the_dialect_is_refused() -> None:
    t = visits()
    assert code_of(lambda: t.filter({"no_such": [1]})) == "expression_problems"
    assert code_of(lambda: t.filter({">": [{"val": ["zz"]}, 1]})) == (
        "expression_problems"
    )


def test_an_option_takes_the_words_that_the_core_declares() -> None:
    t = visits()
    how: Any = "outer"
    assert code_of(lambda: t.join(t, by=["id"], how=how)) == "not_in_values"
    assert code_of(lambda: t.unpivot(["w"], row_order=how)) == "not_in_values"


def test_a_call_keeps_within_its_memory_limit() -> None:
    t, n = visits(), [("n", {"count": [{"val": ["w"]}]}, None)]
    assert code_of(lambda: t.summarize(n, by=["site"], memory_limit=-1)) == "below_min"
    over = code_of(lambda: t.summarize(n, by=["site"], memory_limit=1))
    assert over == "summarize_memory"
    # Each of the others reads the limit of its own call.
    calls = {
        "pivot_memory": lambda: t.pivot("site", values_from=["w"], memory_limit=1),
        "unpivot_memory": lambda: t.unpivot(["w"], memory_limit=1),
        "join_memory": lambda: t.join(t, by=["id"], suffix_y="_y", memory_limit=1),
    }
    for code, call in calls.items():
        assert code_of(call) == code


def test_a_negative_row_counts_from_the_end() -> None:
    t = visits()
    assert list(t.take([0, -1])[0].column("id")) == [1, 4]
    with pytest.raises(R8Error, match="asks for row -5") as e:
        t.index([0, -5], ["id"])
    assert e.value.code == "index_out_of_range"
    with pytest.raises(R8Error, match="asks for row 4; the table has 4 rows") as e:
        t.take([0, 4])
    assert "whole positions from 0 to 3, or from -4 to -1" in str(e.value)


def test_a_raven_that_an_operation_gives_takes_another() -> None:
    t, _ = visits().summarize([("m", {"mean": [{"val": ["w"]}]}, None)], by=["site"])
    assert (t.type, t.names, t.rows) == ("R8::Raven", ["site", "m"], 2)
    assert list(t.sort(["m"], descending=["m"])[0].column("site")) == ["b", "a"]


def test_a_summary_names_the_group_without_a_value() -> None:
    whole = {"as_integer": [{"sum": [{"val": ["w"]}]}]}
    t = visits().assign([("w", [1.0, 2.0, 1.0, 0.5], None)])[0]
    with pytest.raises(R8Error, match='in the group `site` = "b"') as e:
        t.summarize([("n", whole, None)], by=["site"])
    assert e.value.code == "expression_no_value"


def test_an_argument_of_the_wrong_number_of_values_is_refused() -> None:
    t = visits()
    twice = code_of(lambda: t.pivot("site", values_from=["w"], fill=[1.5, 2.5]))
    assert twice == "value_problems_argument"
    assert code_of(lambda: Table.bind([])) == "value_problems_argument"


def test_a_call_that_a_message_suggests_is_pythons() -> None:
    t = visits()
    with pytest.raises(R8Error) as e:
        t.join(t, by=["id"])
    assert 'x.join(y=y, by="id", suffix_y="_y")' in str(e.value)
    with pytest.raises(
        R8Error, match="`memory_limit` admits(.|\n)*raise `memory_limit`"
    ):
        t.unpivot(["w"], memory_limit=1)
    with pytest.raises(R8Error, match="raise `max_columns`, the number"):
        t.pivot("site", values_from=["w"], max_columns=1)


def items_of(of: dict[str, Any]) -> list[Any]:
    """The items of a column as Python reads them."""
    kinds = {"double": float, "date": date.fromisoformat}
    kind = kinds.get(of["type"], lambda x: x)
    return [None if x is None else kind(x) for x in of["items"]]


@of("map_columns")
def test_map_columns(case: Case) -> None:
    given, expect = case.body["input"], case.body["expect"]
    kinds = {n: {"kind": x["type"], "allow_missing": True} for n, x in given.items()}
    x: dict[str, Any] = {n: items_of(c) for n, c in given.items()}
    x["$length"] = max((len(c) for c in x.values()), default=0)
    t = declared(**kinds).table("p::T", x)[0]
    function = case.body["options"]["function"]
    if "refused" in expect:
        with pytest.raises(R8Error) as e:
            t.map_columns(function)
        whole = {"rule_type", "rule_field"}
        code = (
            "expression_problems"
            if expect["refused"] in whole
            else "expression_no_value"
        )
        assert e.value.code == code
        return
    made, messages = t.map_columns(function)
    want = {n: items_of(c) for n, c in expect["columns"].items()}
    # `repr()` tells `nan`, which equals no number, from every other item.
    assert repr({n: list(made.column(n)) for n in made.names}) == repr(want)
    assert [[type(v) for v in made.column(n)] for n in want] == [
        [type(v) for v in c] for c in want.values()
    ]
    assert codes(messages) == ["calculation_nan"] * len(expect.get("nan", []))
