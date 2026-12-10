"""Runs the conformance corpus over Python's objects.

A document is built as Python's objects by its type (`corpus.Native`), twice
where it holds vectors of numbers or logicals: as lists, and as arrays of
`numpy`. The core reads both through the binding's implementation of the
value-access trait.
"""

import base64
import json
from collections import Counter
from typing import Any

import pytest
from corpus import Case, Native, NotHeld, cases, host

from rtemis.r8._core import Declarations, R8Error, check_declarations, read_r8d

FORMS = [pytest.param(False, id="lists"), pytest.param(True, id="arrays")]

UNSET = "Python holds no such value: an aware `datetime` whose zone is unset"
# The cases whose input Python holds in another form, by the reason.
OTHER_FORM = {
    "decode/tables:order-absent": "a dictionary states the order of its columns",
    "conform/times:an-unset-zone-for-a-stated-zone-is-refused": UNSET,
    "conform/times:an-unset-zone-and-a-stated-one-in-a-map-are-refused": UNSET,
    "r8d/write:a-host-only-value": "Python holds no such value: an object of R",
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
    names = {c.name for c in cases("decode", "conform", "r8d_write", "r8d_read")}
    assert OTHER_FORM.keys() <= names


def errors(found: list[dict[str, Any]]) -> Counter:
    """Problems as a multiset of code, path, and rule."""
    return Counter(
        (e["code"], e["path"], e.get("rule", e.get("rule_index"))) for e in found
    )


def native(case: Case, arrays: bool) -> Any:
    try:
        return Native(case, arrays).root(case.body["type"], case.body["input"])
    except NotHeld as e:
        pytest.skip(f"Python holds no such value: {e}")


def tagged(case: Case, factors: bool = False) -> Any:
    try:
        return host(case.body["input"], factors)
    except (NotHeld, OverflowError) as e:
        pytest.skip(f"Python holds no such value: {e}")


@of("declare")
def test_declare(case: Case) -> None:
    text = json.dumps(case.body["input"])
    if "parse_error" in case.body["expect"]:
        with pytest.raises(R8Error) as e:
            check_declarations(text)
        assert e.value.code == "ir_not_read"
    else:
        assert errors(check_declarations(text)) == errors(case.body["expect"]["errors"])


@pytest.mark.parametrize("arrays", FORMS)
@of("decode")
def test_decode(case: Case, arrays: bool) -> None:
    found, _ = Declarations(case.documents).check(
        case.body["type"], native(case, arrays)
    )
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


@of("conform")
def test_conform(case: Case) -> None:
    if "name_order" in case.body.get("requires", []):
        pytest.skip("two dictionaries of one content are equal in any order")
    options = {k: v for k, v in case.body.get("options", {}).items() if v}
    if "remove_attributes" in options:
        pytest.skip("Python holds no such value: attributes")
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
        value = Native(case).named(case.body["type"], tagged(case, factors=True))
    except NotHeld as e:
        pytest.skip(f"Python holds no such value: {e}")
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
