"""The findings about the core that a value of Python shows.

Each test states the behavior intended of the core. A test marked `finding`
fails until the core has the behavior: `strict` reports the test that begins
to pass, whose mark is then removed.
"""

import io
import json
import struct as binary
from datetime import UTC, datetime, timedelta, timezone, tzinfo
from zoneinfo import ZoneInfo

import pytest
from test_objects import codes, struct, vec

from rtemis import r8
from rtemis.r8._core import Declarations, R8Error, read_r8d

finding = pytest.mark.xfail(strict=True)

T = datetime(2026, 1, 1, tzinfo=UTC)
TOKYO, LONDON = (T.astimezone(ZoneInfo(z)) for z in ("Asia/Tokyo", "Europe/London"))


def zone_of_key(key: str | None) -> ZoneInfo:
    """A zone nine hours ahead of UTC that names itself `key`."""
    counts = binary.pack(">4s16x6l", b"TZif", 0, 0, 0, 0, 1, 4)
    one = binary.pack(">lbb4s", 9 * 3600, 0, 0, b"JST\0")
    return ZoneInfo.from_file(io.BytesIO(counts + one), key=key)


def test_one_json_value_has_one_file() -> None:
    d = struct(x={"kind": "semi_structured"})
    a, b = {"x": {"b": 1.0, "a": [2, None]}}, {"x": {"a": [2, None], "b": 1.0}}
    assert d.hash("p::S", a) == d.hash("p::S", b)
    assert d.write_r8d("p::S", a) == d.write_r8d("p::S", b)
    # An `int` and a `float` are two values, and read back as written.
    assert d.write_r8d("p::S", {"x": 1}) != d.write_r8d("p::S", {"x": 1.0})
    read = read_r8d(d.write_r8d("p::S", a))[1]["x"]
    assert list(read) == ["a", "b"]
    assert type(read["a"][0]) is int and type(read["b"]) is float


def test_a_valid_factor_is_written_whatever_its_labels() -> None:
    d = struct(x={"kind": "factor", "levels": ["low", "high"], "ordered": False})
    value = {"x": ["high", "low"]}
    assert codes(d, **value) == []
    assert read_r8d(d.write_r8d("p::S", value))[1] == value


def test_zones_that_differ_in_a_map_are_refused() -> None:
    d = struct(x={"kind": "btree_map", "value": {"kind": "posixct_open"}})
    assert codes(d, x={"a": TOKYO, "b": LONDON}) == ["zones_differ"]


@pytest.mark.parametrize(
    "zone",
    [
        pytest.param(timezone(timedelta(hours=9)), id="an-offset"),
        pytest.param(zone_of_key("Europe/Londn"), id="a-misspelled-key"),
        pytest.param(zone_of_key(None), id="no-key"),
    ],
)
def test_a_zone_outside_the_database_is_refused(zone: tzinfo) -> None:
    t = T.astimezone(zone)
    assert codes(struct(x={"kind": "posixct_open"}), x=t) == ["zone_unknown"]
    assert codes(struct(x=vec(kind="posixct_open")), x=[t]) == ["zone_unknown"]


def test_a_declared_zone_is_a_name_of_the_database() -> None:
    with pytest.raises(R8Error, match='the nearest name is "Europe/London"'):
        struct(x={"kind": "posixct", "zone": "Europe/Londn"})


def test_zones_that_differ_in_a_vector_are_refused() -> None:
    d = struct(x=vec(kind="posixct_open"))
    for zones in ([TOKYO, LONDON], [TOKYO, T], [T, TOKYO], [T, None, TOKYO]):
        assert "zones_differ" in codes(d, x=zones)
    assert codes(d, x=[TOKYO, TOKYO]) == codes(d, x=[T, T]) == []
    d = struct(x={"kind": "btree_map", "value": {"kind": "posixct_open"}})
    assert codes(d, x={"a": TOKYO, "b": T}) == ["zones_differ"]


def test_a_zone_after_the_first_is_compared_with_the_type() -> None:
    d = struct(x=vec(kind="posixct", zone="Asia/Tokyo"))
    for zones in ([LONDON], [TOKYO, LONDON], [LONDON, TOKYO], [T], [TOKYO, T]):
        assert codes(d, x=zones) == ["zone_mismatch"]


def test_utc_fits_an_unset_zone_and_the_zone_utc() -> None:
    utc = T.astimezone(ZoneInfo("UTC"))
    for zone, fits in (("UTC", [T, utc]), (None, [T]), ("Asia/Tokyo", [TOKYO])):
        kind = {"kind": "posixct"} | ({"zone": zone} if zone else {})
        for t in (T, utc, TOKYO):
            expected = [] if any(t is x for x in fits) else ["zone_mismatch"]
            assert codes(struct(x=kind), x=t) == expected, (zone, t)
            assert codes(struct(x=vec(**kind)), x=[t]) == expected, (zone, t)


@finding
def test_the_floats_among_the_ints_of_a_vector_are_reported() -> None:
    _, changes = struct(x=vec(kind="integer")).check("p::S", {"x": [1, 2.0]})
    assert [(c["code"], c["count"]) for c in changes] == [("stored_as_integer", 1)]


def test_a_missing_value_at_a_field_with_a_default_is_kept() -> None:
    option = {"kind": "integer", "allow_missing": True}
    x = {"name": "x", "type": option, "default": 20}
    s = {"kind": "struct", "name": "S", "version": 1, "fields": [x]}
    d = Declarations([json.dumps({"$ir": 1, "namespace": "p", "types": [s]})])
    assert d.canonical("p::S", {}) == '{"x":20}'
    assert d.canonical("p::S", {"x": r8.missing}) == '{"x":null}'
    assert d.hash("p::S", {"x": r8.missing}) != d.hash("p::S", {"x": 20})
    assert read_r8d(d.write_r8d("p::S", {"x": r8.missing}))[1] == {"x": r8.missing}
