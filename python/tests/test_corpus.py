"""Runs the conformance corpus over Python's objects.

A document is built as Python's objects by its type (`corpus.Native`), twice
where it holds vectors of numbers or logicals: as lists, and as arrays of
`numpy`. The core reads both through the binding's implementation of the
value-access trait.

The runner is `rtemis-r8` of the host `python` in `conformance/hosts.json`,
which names its operations and the cases that it skips. A case that skips as
it runs fails, unless each of its `requires` is a fact of the host's
`may_skip`; `conftest.py` writes the outcome of each case to
`target/conformance/python/rtemis-r8.jsonl`.
"""

import base64
import json
from collections import Counter
from typing import Any, NoReturn

import pytest
from corpus import DIRECTORY, Case, DocumentRefused, Native, NotHeld, cases, host

from rtemis.r8._core import Declarations, R8Error, check_declarations, read_r8d

FORMS = [pytest.param(False, id="lists"), pytest.param(True, id="arrays")]

# Python's host and runner in `conformance/hosts.json`: the operations that
# the runner runs, the cases that it skips, by the reason, and the facts of a
# host's forms that Python lacks.
HOST: dict[str, Any] = json.loads((DIRECTORY / "hosts.json").read_text())["hosts"][
    "python"
]
RUNS: list[str] = HOST["runners"]["rtemis-r8"]["runs"]
OTHER_FORM: dict[str, str] = HOST["runners"]["rtemis-r8"]["skips"]
MAY_SKIP: set[str] = set(HOST["may_skip"])

# The operations that the tests of this module run, and those of
# `test_operations.py`.
OPERATIONS = {
    "declare",
    "decode",
    "canonical",
    "hash",
    "conform",
    "r8d_write",
    "r8d_read",
    "index",
    "take",
    "select",
    "drop",
    "sort",
    "deduplicate",
    "pairwise_cor",
    "rename",
    "set_levels",
    "rename_levels",
    "nan_to_missing",
    "omit_missing",
    "require_nonmissing",
    "bind",
    "convert",
    "filter",
    "join",
    "pivot",
    "unpivot",
    "summarize",
    "map",
    "map_columns",
    "assign",
}


def marks(case: Case) -> list[pytest.MarkDecorator]:
    if case.name in OTHER_FORM:
        return [pytest.mark.skip(reason=OTHER_FORM[case.name])]
    return []


def of(*operations: str) -> pytest.MarkDecorator:
    return pytest.mark.parametrize(
        "case",
        [pytest.param(c, id=c.name, marks=marks(c)) for c in cases(*operations)],
    )


def test_listed_cases_exist() -> None:
    names = {c.name for c in cases(*RUNS)}
    assert OTHER_FORM.keys() <= names


def test_the_runner_runs_the_operations_that_hosts_json_names() -> None:
    assert set(RUNS) == OPERATIONS


def skip(case: Case, reason: str) -> NoReturn:
    """Skips `case`, which Python holds in no form, where each of its `requires`
    is a fact of the host's `may_skip`; fails it otherwise, since
    `conformance/hosts.json` lists no skip of it (a listed skip skips the case
    before it runs)."""
    requires = set(case.body.get("requires", []))
    if requires and requires <= MAY_SKIP:
        pytest.skip(reason)
    pytest.fail(
        f"{case.name} skipped ({reason}), and conformance/hosts.json lists no skip"
    )


def errors(found: list[dict[str, Any]]) -> Counter:
    """Problems as a multiset of code, path, and rule."""
    return Counter(
        (e["code"], e["path"], e.get("rule", e.get("rule_index"))) for e in found
    )


def native(case: Case, arrays: bool) -> Any:
    try:
        return Native(case, arrays).root(case.body["type"], case.body["input"])
    except NotHeld as e:
        skip(case, f"Python holds no such value: {e}")


def tagged(case: Case, factors: bool = False) -> Any:
    try:
        return host(case.body["input"], factors)
    except (NotHeld, OverflowError) as e:
        skip(case, f"Python holds no such value: {e}")


@of("declare")
def test_declare(case: Case) -> None:
    text = json.dumps(case.body["input"])
    if "parse_error" in case.body["expect"]:
        with pytest.raises(R8Error) as e:
            check_declarations(text)
        assert e.value.code == "declaration_not_read"
    else:
        assert errors(check_declarations(text)) == errors(case.body["expect"]["errors"])


@pytest.mark.parametrize("arrays", FORMS)
@of("decode")
def test_decode(case: Case, arrays: bool) -> None:
    try:
        value = Native(case, arrays).root(case.body["type"], case.body["input"])
    except DocumentRefused as e:
        # The document of a file or a directory, which no object of Python stands for.
        [(code, path)] = e.problems
        [expected] = case.body["expect"]["errors"]
        assert expected["code"] == code and expected["path"].endswith(path)
        return
    except NotHeld as e:
        skip(case, f"Python holds no such value: {e}")
    found, _ = Declarations(case.documents).check(case.body["type"], value)
    assert errors(found) == errors(case.body["expect"].get("errors", []))


def test_the_compiled_rules_serve_every_value_of_their_declarations() -> None:
    # One `Declarations` for each suite, which keeps its compiled rules: each case
    # gives its own result among the others, in both orders.
    kept: dict[tuple[str, ...], Declarations] = {}
    run = [c for c in cases("decode") if c.name not in OTHER_FORM]
    checked = 0
    for case in run + run[::-1]:
        try:
            value = Native(case, False).root(case.body["type"], case.body["input"])
        except NotHeld:
            continue
        d = kept.setdefault(case.documents, Declarations(case.documents))
        found, _ = d.check(case.body["type"], value)
        assert errors(found) == errors(case.body["expect"].get("errors", [])), case.name
        checked += 1
    assert checked > 2 * len(kept)


@pytest.mark.parametrize("arrays", FORMS)
@of("canonical")
def test_canonical(case: Case, arrays: bool) -> None:
    text = Declarations(case.documents).canonical(
        case.body["type"], native(case, arrays)
    )
    assert text == case.body["expect"]["json"]


@pytest.mark.parametrize("arrays", FORMS)
@of("hash")
def test_hash(case: Case, arrays: bool) -> None:
    found = Declarations(case.documents).hash(case.body["type"], native(case, arrays))
    assert found == case.body["expect"]["hash"]


def is_table(case: Case) -> bool:
    return case.types.get(case.body["type"], {}).get("kind") == "table"


def of_tables(*operations: str) -> pytest.MarkDecorator:
    """The cases of `operations` whose type is a table."""
    listed = [c for c in cases(*operations) if is_table(c)]
    return pytest.mark.parametrize(
        "case", [pytest.param(c, id=c.name, marks=marks(c)) for c in listed]
    )


@pytest.mark.parametrize("arrays", FORMS)
@of_tables("canonical", "hash")
def test_a_table_of_the_core_reads_as_its_value(case: Case, arrays: bool) -> None:
    d, name = Declarations(case.documents), case.body["type"]
    t, _ = d.table(name, native(case, arrays))
    assert t.type == name
    if case.body["op"] == "hash":
        assert d.hash(name, t) == case.body["expect"]["hash"]
    else:
        assert d.canonical(name, t) == case.body["expect"]["json"]


@pytest.mark.parametrize("arrays", FORMS)
@of_tables("decode")
def test_a_table_of_the_core_holds_a_valid_value_alone(
    case: Case, arrays: bool
) -> None:
    d, name = Declarations(case.documents), case.body["type"]
    value = native(case, arrays)
    expected = case.body["expect"].get("errors", [])
    if expected:
        with pytest.raises(R8Error) as e:
            d.table(name, value)
        assert e.value.code in {x["code"] for x in expected}
        return
    t, _ = d.table(name, value)
    assert d.check(name, t) == ([], [])
    assert d.hash(name, t) == d.hash(name, value)
    assert d.write_r8d(name, t) == d.write_r8d(name, value)


@of("conform")
def test_conform(case: Case) -> None:
    options = {k: v for k, v in case.body.get("options", {}).items() if v}
    found, changes = Declarations(case.documents).check(
        case.body["type"], tagged(case), **options
    )
    expect = case.body["expect"]
    assert errors(found) == errors(expect.get("errors", []))
    if "changes" in expect:
        # A dictionary is Python's one form of a map, so none is converted.
        assert Counter((c["code"], c["path"], c["count"]) for c in changes) == Counter(
            (c["code"], c["path"], c.get("count"))
            for c in expect["changes"]
            if c["code"] != "stored_as_map"
        )


@of("r8d_write")
def test_r8d_write(case: Case) -> None:
    try:
        value = Native(case, host=True).named(
            case.body["type"], tagged(case, factors=True)
        )
    except NotHeld as e:
        skip(case, f"Python holds no such value: {e}")
    declarations = Declarations(case.documents)
    expect = case.body["expect"]
    if "refused" in expect:
        with pytest.raises(R8Error) as e:
            declarations.write_r8d(case.body["type"], value)
        assert e.value.code == expect["refused"]
        return
    assert declarations.hash(case.body["type"], value) == expect["hash"]
    written = declarations.write_r8d(case.body["type"], value)
    assert base64.b64encode(written).decode() == expect["bytes"]


@of("r8d_read")
def test_r8d_read(case: Case) -> None:
    file = base64.b64decode(case.body["input"]["bytes"])
    expect = case.body["expect"]
    if "refused" in expect:
        with pytest.raises(R8Error) as e:
            read_r8d(file)
        assert e.value.code == expect["refused"]
        return
    name, value, declarations = read_r8d(file)
    assert name == expect["type"]
    assert declarations.hash(name, value) == expect["hash"]
