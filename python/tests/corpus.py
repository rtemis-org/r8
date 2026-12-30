"""The conformance corpus in Python's objects.

`native()` builds the Python object of a JSON document by its type: a `date`
for a date, an aware `datetime` for a date-time, a naive one for a civil
date-time, `bytes` for a raw vector, an `int` or a `float` for a number, and
dictionaries and lists for the containers. `host()` builds the object of a
value in a host's form from its tags ("Host forms" of `conformance/README.md`).
Each raises `NotHeld` for a value that no Python object holds, whose case the
runner skips where each of its `requires` is a fact of the host's `may_skip`
in `conformance/hosts.json`, and fails otherwise (`test_corpus.py`).
"""

import base64
import json
from collections.abc import Iterator
from dataclasses import dataclass
from datetime import UTC, date, datetime, timedelta
from pathlib import Path
from typing import Any
from zoneinfo import ZoneInfo, ZoneInfoNotFoundError

import numpy as np

from rtemis import r8

DIRECTORY = Path(__file__).parents[2] / "conformance"
EPOCH = datetime(1970, 1, 1)
# The members of a document that its text holds beside the value's fields.
ENVELOPE = {"$type", "$types", "$declarations", "$ir"}


class NotHeld(Exception):
    """A value of the corpus that no Python object holds."""


class DocumentRefused(NotHeld):
    """The JSON document of a file or a directory that the read refuses, with the code and
    the path below the document of each problem."""

    def __init__(self, problems: list[dict[str, Any]]) -> None:
        super().__init__("the document of no file and no directory")
        self.problems = [
            (p["code"], p["path"].removeprefix("/value")) for p in problems
        ]


class HeldFile(r8.Struct, namespace="corpus"):
    """A file, which `held()` reads from its document."""

    value: r8.File = r8.type_file()


class HeldDirectory(r8.Struct, namespace="corpus"):
    """A directory, which `held()` reads from its document."""

    value: r8.Directory = r8.type_directory()


def held(of: type[HeldFile | HeldDirectory], x: Any) -> Any:
    """The object of the document `x`, and another value than a dictionary as it is."""
    if not isinstance(x, dict):
        return x
    name = f"corpus::{of.__name__}"
    text = json.dumps({"$type": name, "$types": {name: 1}, "value": x})
    try:
        return r8.from_json(of, text).value
    except r8.ValidationError as e:
        raise DocumentRefused(e.problems) from None


@dataclass(frozen=True)
class Case:
    """A case of the corpus, with the IR documents of its suite."""

    suite: str
    body: dict[str, Any]
    documents: tuple[str, ...]
    types: dict[str, dict[str, Any]]
    tags: dict[str, str]

    @property
    def name(self) -> str:
        return f"{self.suite}:{self.body['id']}"


def cases(*operations: str) -> Iterator[Case]:
    """The cases of `operations`, in the order of their files."""
    for path in sorted(DIRECTORY.glob("*/*.json")):
        suite = json.loads(path.read_text(encoding="utf-8"))
        if "cases" not in suite:
            continue
        ir = suite.get("ir", [])
        documents = ir if isinstance(ir, list) else [ir]
        types = {
            f"{d['namespace']}::{t['name']}": t
            for d in documents
            for t in d.get("types", [])
        }
        tags = {
            i["tag_value"]: i["target"]["name"]
            for d in documents
            for i in d.get("impls", [])
            if "tag_value" in i
        }
        texts = tuple(json.dumps(d) for d in documents)
        name = str(path.relative_to(DIRECTORY).with_suffix(""))
        for body in suite["cases"]:
            if body["op"] in operations:
                yield Case(name, body, texts, types, tags)


def parsed_date(text: Any) -> Any:
    """The `date` of a canonical date, and another value as it is."""
    if not isinstance(text, str):
        return text
    if text.startswith("0000-"):
        raise NotHeld("year 0")
    try:
        d = date.fromisoformat(text)
    except ValueError:
        raise NotHeld("a text that is no date") from None
    if d.isoformat() != text:
        raise NotHeld("a text that is no date")
    return d


def parsed_datetime(text: Any, zone: str | None, civil: bool) -> Any:
    """The `datetime` of a canonical date-time, and another value as it is."""
    if not isinstance(text, str):
        return text
    form = "%Y-%m-%dT%H:%M:%S.%f" + ("" if civil else "Z")
    try:
        t = datetime.strptime(text, form)
    except ValueError:
        raise NotHeld("a text that is no date-time") from None
    if t.strftime("%Y-") != text[:5] or len(text) != (26 if civil else 27):
        raise NotHeld("a text that is no date-time")
    if civil:
        return t
    return in_zone(t.replace(tzinfo=UTC), zone)


def in_zone(t: datetime, zone: str | None) -> datetime:
    """The instant `t` in the zone `zone`, and in UTC where it is unset."""
    if not zone:
        return t
    try:
        return t.astimezone(ZoneInfo(zone))
    except ZoneInfoNotFoundError:
        raise NotHeld("a zone outside the database") from None


def beside_zone(x: Any, member: str, kind: type) -> tuple[Any, str | None]:
    """The member `member`, `"instant"` or `"instants"`, a `kind`, of the object of a
    document that states a zone beside it, and the zone."""
    if not isinstance(x, dict) or x.keys() != {"zone", member}:
        raise NotHeld("date-times of a document that states no zone for them")
    of, zone = x[member], x["zone"]
    if not isinstance(of, kind) or not isinstance(zone, str | None):
        raise NotHeld("instants or a zone of another kind")
    if zone == "":
        raise NotHeld("a zone outside the database")
    items = of.values() if isinstance(of, dict) else of
    if zone and all(v is None for v in items):
        raise NotHeld("a zone of no date-time")
    return of, zone


def is_number(x: Any) -> bool:
    return isinstance(x, int | float) and not isinstance(x, bool)


class Native:
    """Builds the Python object of a document by its type. With `host`, the
    document is a host's form that `host()` has read, whose numbers are
    Python's own."""

    def __init__(self, case: Case, arrays: bool = False, host: bool = False) -> None:
        self.types = case.types
        self.tags = case.tags
        self.arrays = arrays
        self.host = host

    def root(self, name: str, x: Any) -> Any:
        """The object of a whole document, without its envelope."""
        if isinstance(x, dict):
            x = {k: v for k, v in x.items() if k not in ENVELOPE}
        return self.named(name, x)

    def named(self, name: str, x: Any) -> Any:
        t = self.types.get(name)
        if t is None or not isinstance(x, dict):
            return x
        match t["kind"]:
            case "struct":
                return self.members(t["fields"], x)
            case "enum":
                tag = t.get("tag", "$variant")
                for v in t["variants"]:
                    if v["name"] == x.get(tag):
                        if v["kind"] == "newtype":
                            return self.named(v["of"], x)
                        return self.members(v.get("fields", []), x)
                return x
            case "table":
                return self.table(t["columns"], x)
        return x

    def members(self, fields: list[dict[str, Any]], x: dict[str, Any]) -> Any:
        types = {f["name"]: f["type"] for f in fields}
        return {k: self.field(types[k], v) if k in types else v for k, v in x.items()}

    def table(self, columns: list[dict[str, Any]], x: dict[str, Any]) -> Any:
        types = {c["name"]: c["type"] for c in columns}
        listed = x.get("$columns")
        if isinstance(listed, dict):
            types |= {k: t for k, t in listed.items() if isinstance(t, dict)}
        return {
            k: self.sequence(types[k], v) if k in types and k[:1] != "$" else v
            for k, v in x.items()
        }

    def sequence(self, element: dict[str, Any], x: Any) -> Any:
        """A vector or a column: a list, or an array where every item is a
        number or every item a logical."""
        if element.get("kind") in ("factor", "factor_open"):
            return self.field(element, x)
        if element.get("kind") == "posixct_open" and not self.host:
            instants, zone = beside_zone(x, "instants", list)
            return self.sequence(element | {"kind": "posixct", "zone": zone}, instants)
        if not isinstance(x, list):
            return x
        items = [None if v is None else self.field(element, v) for v in x]
        if self.arrays and items:
            if element["kind"] == "double" and all(isinstance(v, float) for v in items):
                return np.array(items, dtype=np.float64)
            if element["kind"] == "integer" and all(type(v) is int for v in items):
                return np.array(items, dtype=np.int64)
            if element["kind"] == "logical" and all(isinstance(v, bool) for v in items):
                return np.array(items)
        return items

    def semi_structured(self, x: Any) -> Any:
        """A value of `type_semi_structured()` in its document form, as Python holds it: a
        number a `float`, and `{"$integer": n}` an `int`."""
        if x is None or isinstance(x, (bool, str)) or self.host:
            return x
        if is_number(x):
            return float(x)
        if isinstance(x, list):
            return [self.semi_structured(v) for v in x]
        if isinstance(x, dict):
            if list(x) == ["$integer"]:
                n = x["$integer"]
                if type(n) is not int or not -(2**31) < n < 2**31:
                    raise NotHeld("the JSON form of an integer that holds none")
                return n
            return {k: self.semi_structured(v) for k, v in x.items()}
        return x

    def field(self, t: dict[str, Any], x: Any) -> Any:
        if x is None:
            # The JSON null of a type that admits a missing value is that value, and one
            # of another type the absent value.
            within = t["inner"] if t.get("kind") == "option" else t
            return r8.missing if within.get("allow_missing") else None
        if isinstance(x, Factor):
            if t["kind"] == "factor_open":
                return {"levels": x.levels, "codes": x.codes}
            return [None if c is None else x.levels[c - 1] for c in x.codes]
        match t.get("kind"):
            case "option":
                return self.field(t["inner"], x)
            case "integer":
                whole = isinstance(x, float) and x.is_integer()
                return int(x) if whole else x
            case "double":
                if isinstance(x, str) and x in ("NaN", "Infinity", "-Infinity"):
                    return float(x)
                return float(x) if is_number(x) else x
            case "date":
                return parsed_date(x)
            case "posixct":
                return parsed_datetime(x, t.get("zone"), civil=False)
            case "posixct_open":
                if self.host:
                    return x
                instant, zone = beside_zone(x, "instant", str)
                return parsed_datetime(instant, zone, civil=False)
            case "civil_datetime":
                return parsed_datetime(x, None, civil=True)
            case "raw":
                if not isinstance(x, str):
                    return x
                try:
                    b = base64.b64decode(x, validate=True)
                except ValueError:
                    raise NotHeld("a text that is no base64") from None
                if base64.b64encode(b).decode() != x:
                    raise NotHeld("a text that is no base64")
                return b
            case "file":
                return held(HeldFile, x)
            case "directory":
                return held(HeldDirectory, x)
            case "semi_structured":
                return self.semi_structured(x)
            case "vec":
                return self.sequence(t["element"], x)
            case "btree_map":
                value = t["value"]
                if value["kind"] == "posixct_open" and not self.host:
                    x, zone = beside_zone(x, "instants", dict)
                    value = value | {"kind": "posixct", "zone": zone}
                if isinstance(x, dict):
                    return {k: self.field(value, v) for k, v in x.items()}
                return x
            case "index_map":
                return self.ordered(t, x)
            case "matrix" | "array" | "sparse_matrix":
                return self.matrix(t, x)
            case "matrix_of":
                fields = self.types.get(t["of"], {}).get("fields", [])
                return self.matrix({"element": fields[0]["type"]}, x) if fields else x
            case "table":
                return self.table(t["columns"], x) if isinstance(x, dict) else x
            case "table_of":
                fields = self.types.get(t["of"], {}).get("fields", [])
                return self.table(fields, x) if isinstance(x, dict) else x
            case "named":
                return self.named(t["name"], x)
            case "dyn" | "subtype":
                return self.concrete(x)
            case "file" | "directory":
                raise NotHeld("a file or a directory")
        return x

    def ordered(self, t: dict[str, Any], x: Any) -> Any:
        """A dictionary, where the entries are well formed and their keys
        distinct; the entries otherwise."""
        if not isinstance(x, list):
            return x
        pairs = [
            (e["name"], self.field(t["value"], e["value"]))
            for e in x
            if isinstance(e, dict)
            and e.keys() == {"name", "value"}
            and isinstance(e["name"], str)
        ]
        if len(pairs) == len(x) and len(dict(pairs)) == len(x):
            return dict(pairs)
        return x

    def matrix(self, t: dict[str, Any], x: Any) -> Any:
        if not isinstance(x, dict) or not isinstance(x.get("data"), list):
            return x
        data = self.sequence(t["element"], x["data"])
        shape = x.get("shape")
        if (
            isinstance(data, np.ndarray)
            and x.keys() == {"shape", "data"}
            and isinstance(shape, list)
            and all(type(n) is int and n >= 0 for n in shape)
            and int(np.prod(shape)) == data.size
        ):
            # The cells of a document are in column-major order; `numpy`'s
            # own order is row-major.
            return np.ascontiguousarray(data.reshape(shape, order="F"))
        return x | {"data": data}

    def concrete(self, x: Any) -> Any:
        """A `dyn()` or `subtype()` value, whose type `$type`, a tag value, or
        the name of a type gives."""
        if not isinstance(x, dict):
            return x
        if x.get("$type") in self.types:
            return self.named(x["$type"], x)
        texts = {v for v in x.values() if isinstance(v, str)}
        for value, name in self.tags.items():
            if value in texts:
                return self.named(name, x)
        for name in self.types:
            if texts & {name, name.split("::")[1]}:
                return self.named(name, x)
        return x


TAGS = {
    "$integer",
    "$double",
    "$date",
    "$datetime",
    "$civil",
    "$na",
    "$factor",
    "$map",
    "$attributes",
    "$table",
}


def each(x: Any, f: Any) -> Any:
    if isinstance(x, list):
        return [None if v is None else f(v) for v in x]
    return None if x is None else f(x)


def civil(micros: float) -> datetime:
    if micros != int(micros):
        raise NotHeld("a fraction of a microsecond")
    return EPOCH + timedelta(microseconds=int(micros))


def instant(seconds: float, zone: str | None) -> datetime:
    micros = round(seconds * 1e6)
    if not any(m / 1e6 == seconds for m in (micros, micros - 1, micros + 1)):
        raise NotHeld("a fraction of a microsecond")
    micros = next(m for m in (micros, micros - 1, micros + 1) if m / 1e6 == seconds)
    return in_zone((EPOCH + timedelta(microseconds=micros)).replace(tzinfo=UTC), zone)


@dataclass(frozen=True)
class Factor:
    """A factor of the corpus, which `Native` gives its form by its type."""

    levels: list[str]
    codes: list[int | None]


# The members of a document that hold whole numbers or declarations.
PLAIN = {"shape", "indptr", "indices", "$length", "$columns", "$facts", "$rules"}


def host(x: Any, factors: bool = False) -> Any:
    """The Python object of a value in a host's form. With `factors`, a factor
    is a `Factor`; no class of Python's library states the levels of one."""
    if isinstance(x, list):
        return [host(v, factors) for v in x]
    if is_number(x):
        # An untagged number is a double.
        return float(x)
    if not isinstance(x, dict):
        return x
    if len(x) != 1 or next(iter(x)) not in TAGS:
        return {k: plain(v) if k in PLAIN else host(v, factors) for k, v in x.items()}
    ((tag, body),) = x.items()
    match tag:
        case "$integer":
            return each(body, int)
        case "$double":
            return each(body, float)
        case "$date":
            if body.get("storage", "doubles") == "integers":
                raise NotHeld("a date stored as integers")
            return each(body["days"], lambda d: date(1970, 1, 1) + timedelta(days=d))
        case "$datetime":
            if body.get("storage", "doubles") == "integers":
                raise NotHeld("a date-time stored as integers")
            if body["zone"] and body["seconds"] == []:
                raise NotHeld("a zone of no date-time")
            return each(body["seconds"], lambda s: instant(s, body["zone"]))
        case "$civil":
            return each(body["micros"], civil)
        case "$map":
            number = int if body.get("storage") == "integers" else float
            return {
                k: number(v) if is_number(v) else host(v, factors)
                for k, v in body["entries"]
            }
        case "$na":
            raise NotHeld("a missing value of no type")
        case "$factor" if factors:
            return Factor(body["levels"], body["codes"])
        case "$factor":
            raise NotHeld("a factor that states its levels")
        case "$attributes":
            raise NotHeld("attributes")
    raise NotHeld("a table form of R")


def plain(x: Any) -> Any:
    """A value whose numbers stay as the document writes them."""
    if isinstance(x, dict) and x.keys() == {"$integer"}:
        return x["$integer"]
    return x
