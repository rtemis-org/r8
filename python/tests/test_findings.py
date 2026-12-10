"""The findings about the core that a value of Python shows.

Each test states the behavior that the plan asks for (`spec:
R8/python#findings`). A test marked `finding` fails until the core has the
behavior: `strict` reports the test that begins to pass, whose mark is then
removed.
"""

from datetime import UTC, datetime
from zoneinfo import ZoneInfo

import pytest
from test_objects import codes, struct, vec

from rtemis.r8._core import read_r8d

finding = pytest.mark.xfail(strict=True)

T = datetime(2026, 1, 1, tzinfo=UTC)
TOKYO, LONDON = (T.astimezone(ZoneInfo(z)) for z in ("Asia/Tokyo", "Europe/London"))


def test_one_json_value_has_one_file() -> None:
    d = struct(x={"kind": "json"})
    assert d.hash("p::S", {"x": 1}) == d.hash("p::S", {"x": 1.0})
    assert d.write_r8d("p::S", {"x": 1}) == d.write_r8d("p::S", {"x": 1.0})


def test_a_valid_factor_is_written_whatever_its_labels() -> None:
    d = struct(x={"kind": "factor", "levels": ["low", "high"], "ordered": False})
    value = {"x": ["high", "low"]}
    assert codes(d, **value) == []
    assert read_r8d(d.write_r8d("p::S", value))[1] == value


def test_zones_that_differ_in_a_map_are_refused() -> None:
    d = struct(x={"kind": "btree_map", "value": {"kind": "posixct_open"}})
    assert codes(d, x={"a": TOKYO, "b": LONDON}) == ["zones_differ"]


@finding
def test_zones_that_differ_in_a_vector_are_refused() -> None:
    assert codes(struct(x=vec(kind="posixct_open")), x=[TOKYO, LONDON]) != []


@finding
def test_a_zone_after_the_first_is_compared_with_the_type() -> None:
    d = struct(x=vec(kind="posixct", zone="Asia/Tokyo"))
    assert codes(d, x=[LONDON]) == ["zone_mismatch"]
    assert codes(d, x=[TOKYO, LONDON]) != []


@finding
def test_the_floats_among_the_ints_of_a_vector_are_reported() -> None:
    _, changes = struct(x=vec(kind="integer")).check("p::S", {"x": [1, 2.0]})
    assert [(c["code"], c["count"]) for c in changes] == [("stored_as_integer", 1)]
