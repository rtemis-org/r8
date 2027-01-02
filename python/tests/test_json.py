"""JSON documents: `to_json()`, `from_json()`, and `to_json_schema()`."""

import datetime as dt
import json
from typing import Any, final
from zoneinfo import ZoneInfo

import pytest

from rtemis import r8

SECRET = "t-hunter2"


class Key(r8.Struct, namespace="json_test"):
    text: str = r8.field(r8.type_character(), sensitive=True)


class Fit(r8.Struct, namespace="json_test", rules=r8.rule(t"rate <= 0.5", id="RATE")):
    n: int = r8.field(r8.type_integer(min=1), default=100)
    rate: float = r8.type_double(exclusive_min=0)
    weights: r8.Vec[float | r8.Missing] = r8.type_vec(
        r8.type_double(allow_missing=True)
    )
    when: dt.date = r8.field(r8.type_date(), default=dt.date(2026, 1, 2))
    lambda_: r8.Vec[int] | None = r8.field(
        r8.optional(r8.type_vec(r8.type_integer())), default=None
    )


class Login(r8.Struct, namespace="json_test"):
    user: str = r8.type_character()
    keys: r8.Vec[Key] = r8.type_vec(Key)


class Kernel(r8.Enum, namespace="json_test"):
    @final
    class Linear(r8.Variant): ...

    @final
    class Rbf(r8.Variant):
        gamma: float = r8.type_double()

    type Value = Linear | Rbf


class Visits(
    r8.Table, namespace="json_test", rules=r8.rule(t"end >= start", id="ORDER")
):
    patient: r8.Vec[str] = r8.column(r8.type_character(), unique=True)
    start: r8.Vec[float] = r8.column(r8.type_double(), unit="days")
    end: r8.Vec[float] = r8.column(r8.type_double())
    mean_sbp: r8.Vec[int] = r8.column(
        r8.type_integer(), name="mean sbp", required=False
    )


class Patients(r8.Table, namespace="json_test"):
    mrn: r8.Vec[str] = r8.column(r8.type_character(), sensitive=True)


class Doses(r8.Table, namespace="json_test", open=True):
    dose: r8.Vec[float] = r8.column(r8.type_double(min=0), unit="mg")


FIT = Fit(rate=0.1, weights=[0.5, float("nan"), float("inf"), 1e300], lambda_=[1, 2])  # type: ignore
VISITS = Visits(
    patient=["a", "é"], start=[0.0, 1.5], end=[2.0, 4.0], mean_sbp=[120, 130]
)

# The columns beyond the declared ones, which a type checker does not know.
EXTRA: dict[str, Any] = {"smoker": [False], "day": [dt.date(2026, 1, 2)]}
DOSES = Doses(dose=[50], **EXTRA)


def refused(kind: type[Exception], code: str, call: Any) -> str:
    with pytest.raises(kind) as e:
        call()
    assert f"[{code}]" in str(e.value)
    return str(e.value)


def document(of: str, **members: Any) -> str:
    return json.dumps({"$type": of, "$types": {of: 1}, **members})


@pytest.mark.parametrize(
    ("of", "x"),
    [
        (Fit, FIT),
        (Kernel, Kernel.Linear()),
        (Kernel, Kernel.Rbf(gamma=0.5)),
        (Visits, VISITS),
        (Doses, DOSES),
        (Visits, Visits(patient=[], start=[], end=[], mean_sbp=[])),
    ],
)
def test_a_document_reads_back(of: Any, x: Any) -> None:
    for declarations in (False, True):
        text = r8.to_json(x, declarations=declarations)
        back = r8.from_json(of, text)
        assert back == x and type(back) is type(x)
        assert ("$ir" in json.loads(text)) is declarations


def test_a_document_names_its_type_and_its_fields() -> None:
    held = json.loads(r8.to_json(FIT))
    assert held["$type"] == "json_test::Fit"
    assert held["$types"] == {"json_test::Fit": 1}
    assert held["rate"] == 0.1 and held["when"] == "2026-01-02"
    assert held["lambda"] == [1, 2]
    held = json.loads(r8.to_json(VISITS))
    assert held["patient"] == ["a", "é"] and held["$length"] == 2


def test_a_document_written_by_hand_takes_the_defaults() -> None:
    x = r8.from_json(Fit, document("json_test::Fit", rate=0.1, weights=[1]))
    assert x == Fit(rate=0.1, weights=[1.0])


def test_a_class_gives_its_declaration_and_its_schema() -> None:
    held = json.loads(r8.to_json(Fit))
    assert held["namespace"] == "json_test"
    assert [t["name"] for t in held["types"]] == ["Fit"]
    assert json.loads(r8.to_json(Visits))["types"][0]["kind"] == "table"
    schema = json.loads(r8.to_json_schema(Fit))
    assert schema["$schema"] == "https://json-schema.org/draft/2020-12/schema"
    assert schema["properties"]["n"]["minimum"] == 1
    assert {"rate", "weights"} <= set(schema["required"])
    assert "json_test::Kernel" in json.loads(r8.to_json_schema(Kernel))["$defs"]
    assert "patient" in json.loads(r8.to_json_schema(Visits))["properties"]


def test_sensitive_content_is_written_by_word_alone() -> None:
    x = Login(user="ann", keys=[Key(text=SECRET)])
    for y in (x, x.keys[0]):
        text = refused(ValueError, "json_field_sensitive", lambda y=y: r8.to_json(y))
        assert SECRET not in text and "`text` of `json_test::Key`" in text
        assert '`r8.to_json(x, sensitive="write")`' in text
        assert SECRET in r8.to_json(y, sensitive="write")
    assert r8.from_json(Login, r8.to_json(x, sensitive="write")) == x
    assert "keys" in r8.to_json(Login(user="ann", keys=[]))
    # A document gives a sensitive field its content, which no message shows.
    types = {"json_test::Login": 1, "json_test::Key": 1}
    members = {"user": "ann", "keys": [{"text": 7319}]}
    held = document("json_test::Login", **{"$types": types}, **members)
    text = refused(
        r8.ValidationError, "type_mismatch", lambda: r8.from_json(Login, held)
    )
    assert "7319" not in text and "`keys[0].text`" in text


def test_a_sensitive_column_has_no_document() -> None:
    x = Patients(mrn=[SECRET])
    for word in ("refuse", "write"):
        text = refused(
            ValueError,
            "json_columns_sensitive",
            lambda w=word: r8.to_json(x, sensitive=w),
        )
        assert "`mrn`" in text and SECRET not in text and "`r8.write(" in text


@pytest.mark.parametrize(
    ("text", "code"),
    [
        (document("json_test::Fit", rate=0.1, weights=[1], z=1), "unknown_field"),
        (document("json_test::Fit", rate=0.1, weights=["a"]), "type_mismatch"),
        (document("json_test::Fit", rate=0.9, weights=[1]), "rule_violation"),
    ],
)
def test_a_value_outside_its_declaration_is_refused(text: str, code: str) -> None:
    with pytest.raises(r8.ValidationError, match="Cannot read `json_test::Fit`") as e:
        r8.from_json(Fit, text)
    assert [p["code"] for p in e.value.problems] == [code]


@pytest.mark.parametrize(
    ("text", "code"),
    [
        ("{", "document_json"),
        ("[]", "document_form"),
        ("{}", "document_form"),
        (r8.to_json(VISITS), "document_type"),
        (
            r8.to_json(Fit(rate=0.1, weights=[1])).replace('::Fit":1', '::Fit":2'),
            "version_newer",
        ),
    ],
)
def test_a_text_that_is_no_document_of_the_class_is_refused(
    text: str, code: str
) -> None:
    refused(r8.DocumentError, code, lambda: r8.from_json(Fit, text))


def test_a_document_of_another_declaration_is_refused() -> None:
    def declared(unit: str) -> Any:
        class Dose(r8.Struct, namespace="json_test"):
            x: float = r8.field(r8.type_double(), unit=unit)

        return Dose

    before = declared("mg")
    value = before(x=1.0)
    plain, whole = r8.to_json(value), r8.to_json(value, declarations=True)
    assert r8.from_json(before, plain) == value
    now = declared("g")
    text = refused(
        r8.DocumentError, "declaration_changed", lambda: r8.from_json(now, plain)
    )
    assert "r8.to_json(x, declarations=True)" in text
    assert 'r8.from_json(type, json, declaration="any")' in text
    text = refused(
        r8.DocumentError, "declaration_changed", lambda: r8.from_json(now, whole)
    )
    assert "`mg`" in text and 'declaration="any"' in text
    assert r8.from_json(now, plain, declaration="any").x == 1.0
    # The class of the earlier statement reads no document.
    with pytest.raises(r8.DeclarationError, match="declaration_changed"):
        r8.from_json(before, plain)


def test_arguments_of_another_kind_are_refused() -> None:
    f: Any = r8.from_json
    refused(TypeError, "not_type", lambda: f("Fit", "{}"))
    assert "`Fit`" in refused(TypeError, "not_type", lambda: f(FIT, "{}"))
    refused(TypeError, "not_type", lambda: f(Kernel.Rbf, "{}"))
    refused(TypeError, "not_type", lambda: r8.to_json_schema(1))  # type: ignore
    refused(TypeError, "type_mismatch", lambda: f(Fit, b"{}"))
    refused(ValueError, "not_in_values", lambda: f(Fit, "{}", declaration="all"))
    g: Any = r8.to_json
    text = refused(TypeError, "not_json", lambda: g({"a": 1}))
    assert "new_function" not in text and "`r8.Struct`" in text
    refused(TypeError, "not_json", lambda: g(Kernel.Rbf))
    refused(TypeError, "type_mismatch", lambda: g(FIT, declarations=1))
    refused(ValueError, "not_in_values", lambda: g(FIT, sensitive="redact"))
    refused(TypeError, "type_mismatch", lambda: g(FIT, sensitive=True))


class Stamps(r8.Struct, namespace="json_test"):
    one: dt.datetime = r8.type_posixct_open()
    each: r8.Vec[dt.datetime | r8.Missing] = r8.type_vec(
        r8.type_posixct_open(allow_missing=True)
    )


class Planned(r8.Struct, namespace="json_test"):
    each: r8.Vec[dt.datetime] = r8.field(
        r8.type_vec(r8.type_posixct_open()),
        default=[dt.datetime(2026, 1, 12, 9, 30, tzinfo=ZoneInfo("Europe/Oslo"))],
    )


def test_the_default_of_several_date_times_keeps_their_zone() -> None:
    of = json.dumps(
        {"$type": "json_test::Planned", "$types": {"json_test::Planned": 1}}
    )
    for x in (Planned(), r8.from_json(Planned, of)):
        assert x.each[0].isoformat() == "2026-01-12T09:30:00+01:00"


def test_a_document_keeps_the_zone_of_a_date_time_whose_type_states_none() -> None:
    athens = ZoneInfo("Europe/Athens")
    # The two times 03:30 of the night when the clocks of Athens go back.
    night = dt.datetime(2026, 10, 25, 3, 30, tzinfo=athens)
    x = Stamps(one=night, each=[night, night.replace(fold=1), r8.missing])
    document = json.loads(r8.to_json(x))
    assert document["one"] == {
        "zone": "Europe/Athens",
        "instant": "2026-10-25T00:30:00.000000Z",
    }
    assert document["each"] == {
        "zone": "Europe/Athens",
        "instants": [
            "2026-10-25T00:30:00.000000Z",
            "2026-10-25T01:30:00.000000Z",
            None,
        ],
    }
    back = r8.from_json(Stamps, json.dumps(document))
    assert back.one.isoformat() == "2026-10-25T03:30:00+03:00"
    second = back.each[1]
    assert isinstance(second, dt.datetime)
    assert second.isoformat() == "2026-10-25T03:30:00+02:00"
    assert back.each[2] is r8.missing
    document["one"] = document["one"]["instant"]
    with pytest.raises(r8.ValidationError) as e:
        r8.from_json(Stamps, json.dumps(document))
    assert [(p["code"], p["path"]) for p in e.value.problems] == [("zone_form", "/one")]
