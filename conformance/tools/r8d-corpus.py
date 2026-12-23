# r8d-corpus.py
# Writes the expectations of the `.r8d` suites of the conformance corpus:
# `conformance/r8d/write.json`, `conformance/r8d/read.json`, and
# `conformance/r8d/descriptor.json`. The bytes and the hashes come from a run
# of the crate's runner with `R8_PRINT_R8D=1`, which prints what it writes and
# reads; the damaged files of `read.json` are edits of the files of
# `write.json`, and the damaged descriptors of `descriptor.json` edits of its
# descriptors, each with its checksums made to match, so that each reaches the
# check that it names.
#
# Run in `rust/`, then in the repository's root:
#
#   R8_PRINT_R8D=1 cargo test -p rtemis-r8 --all-features --test conformance > /tmp/r8d.log 2>&1
#   python3 conformance/tools/r8d-corpus.py write /tmp/r8d.log
#   python3 conformance/tools/r8d-corpus.py read
#
# then the runner again, and `read /tmp/r8d.log` with its log, which fills the
# type, the hash, and the columns of each file read. Then
# `descriptor /tmp/r8d.log` with the log of a run after it: the descriptor of
# each table of `write.json`, the cells of each read by it, which give what
# `read.json` gives of the table's file, and the refusals. A file of
# `write.json` or a descriptor that the edits below name by its bytes asserts
# those bytes, so a change of the layout stops the script at the edit to
# revise.

import base64
import json
import pathlib
import re
import struct
import sys

DIR = pathlib.Path(__file__).resolve().parent.parent / "r8d"

# CRC-32C (RFC 3720, appendix B.4), by a table of the reflected polynomial.
T = []
for i in range(256):
    c = i
    for _ in range(8):
        c = (0x82F63B78 ^ (c >> 1)) if c & 1 else c >> 1
    T.append(c)


def crc(b):
    c = 0xFFFFFFFF
    for x in b:
        c = T[(c ^ x) & 0xFF] ^ (c >> 8)
    return c ^ 0xFFFFFFFF


assert crc(b"123456789") == 0xE3069283


def dump(suite, path):
    """Writes the suite `suite` to `path`, as the corpus holds its files."""
    with open(path, "w") as f:
        json.dump(suite, f, indent=2, ensure_ascii=False)
        f.write("\n")


def parts(b):
    """The first and the last byte of the footer of the file `b`, the trailer's
    20 bytes after it."""
    flen = struct.unpack("<Q", b[-20:-12])[0]
    return len(b) - 20 - flen, len(b) - 20


def footer(b):
    """The footer of the file `b`."""
    fstart, fend = parts(b)
    return b[fstart:fend]


def with_footer(b, f):
    """The file `b` with the footer `f`, and its length and checksum."""
    fstart, _ = parts(b)
    return b[:fstart] + f + struct.pack("<Q", len(f)) + struct.pack("<I", crc(f)) + b[-8:]


def edit(b, off, new):
    """The file `b` with the bytes `new` at `off`."""
    b = bytearray(b)
    b[off : off + len(new)] = new
    return bytes(b)


def rebuffer(orig, b, start, length):
    """The file `b`, whose buffer at `start` of `length` bytes differs from that
    of `orig`, with the buffer's checksum in the footer's directory."""
    old = struct.pack("<I", crc(orig[start : start + length]))
    new = struct.pack("<I", crc(b[start : start + length]))
    f = footer(b)
    assert f.count(old) == 1, (start, length)
    return with_footer(b, f.replace(old, new))


def retail(b, old, new, structs=0):
    """The file `b`, whose description ends with `old`, with `new` in its place,
    before the empty lists of ancestors of the `structs` structs of its value."""
    f = footer(b)
    lists = bytes(structs)
    assert f.endswith(old + lists), (f[-len(old) - 4 :], old)
    return with_footer(b, f[: len(f) - len(old + lists)] + new + lists)


def fill_write(log):
    """Fills the expectation of each case of `write.json` from the log `log`:
    the bytes and the hash of a file written, or the code of a refusal."""
    written, refused = {}, {}
    for line in open(log):
        line = line.strip()
        m = re.match(r'"[^"]+" "([^"]+)": (\S+) (sha256:[0-9a-f]{64})$', line)
        if m:
            written[m.group(1)] = (m.group(2), m.group(3))
            continue
        m = re.match(r'"([^"]+)": refused as (\S+): ', line)
        if m:
            refused[m.group(1)] = m.group(2)
    W = json.load(open(DIR / "write.json"))
    files = 0
    for c in W["cases"]:
        if c["id"] in written:
            b, h = written[c["id"]]
            c["expect"] = {"bytes": b, "hash": h}
            files += 1
        elif c["id"] in refused:
            c["expect"] = {"refused": refused[c["id"]]}
        else:
            sys.exit("the log holds no line of " + c["id"])
    dump(W, DIR / "write.json")
    print(f"{files} files and {len(W['cases']) - files} refusals")


def read_suite(log):
    """Writes `read.json`: each file of `write.json` read back, and the damaged
    files, each refused with its code. With the log `log`, the expectation of
    each file read back is what the run read."""
    W = json.load(open(DIR / "write.json"))
    got = {}
    if log is not None:
        for line in open(log):
            m = re.match(r'"([^"]+)": (\{.*\})$', line.strip())
            if m:
                got[m.group(1)] = json.loads(m.group(2))
    B = {c['id']: base64.b64decode(c['expect']['bytes']) for c in W['cases'] if 'bytes' in c['expect']}
    types = {c['id']: c['type'] for c in W['cases']}
    cases = []
    for c in W['cases']:
        if 'bytes' not in c['expect']:
            continue
        k = c['id']
        cases.append({"id": "read-" + k, "description": "The file of the write case `%s`, read back." % k, "op": "r8d_read",
                      "input": {"bytes": c['expect']['bytes']},
                      "expect": got.get("read-" + k, {"type": types[k], "hash": "sha256:" + "0" * 64})})
    def refuse(id_, desc, b, code):
        cases.append({"id": id_, "description": desc, "op": "r8d_read", "input": {"bytes": base64.b64encode(b).decode()}, "expect": {"refused": code}})
    visits = B['visits-of-every-kind']; ranges = B['ranges-of-open-columns']; norows = B['no-rows']; nocols = B['no-columns']
    # The file's head and buffers: the magic, the layout, the format, then the buffers from byte 16.
    refuse("not-a-file-of-r8", "Bytes without the magic of `.r8d`.", b"name,age\nann,40\n", "r8d_magic")
    refuse("a-declaration-record", "A declaration record is named as one.", b"R8D\x00\x0d\x05" + b"0.7.0" + b"\x00" * 8, "r8d_record")
    refuse("a-metadata-record", "The record of a table's metadata is named as one.", b"R8M\x00\x0d" + b"\x00" * 8, "r8d_record")
    refuse("another-layout", "A file of another layout.", edit(nocols, 8, struct.pack('<I', 3)), "r8d_version")
    refuse("another-format", "A file of another record format.", edit(nocols, 12, struct.pack('<I', 12)), "r8d_version")
    refuse("cut-short", "A file cut before the end of its trailer.", nocols[:-3], "r8d_truncated")
    refuse("head-alone", "A file of its head alone.", nocols[:16], "r8d_truncated")
    fstart, _ = parts(nocols)
    refuse("damaged-footer", "A footer that does not match its checksum.", edit(nocols, fstart, bytes([nocols[fstart] ^ 1])), "r8d_checksum")
    refuse("damaged-cells", "Cells that do not match their checksum.", edit(visits, 16, b'\x09'), "r8d_checksum")
    assert visits[129:132] == bytes([1, 2, 0])
    refuse("a-logical-of-3", "A logical byte other than 0, 1, and 2.", rebuffer(visits, edit(visits, 129, b'\x03'), 129, 3), "r8d_cells")
    refuse("a-code-outside-the-levels", "A code of a fixed factor beyond its levels.", rebuffer(visits, edit(visits, 36, struct.pack('<i', 3)), 28, 12), "r8d_cells")
    assert visits[112:117] == bytes([2, 1, ord('b'), 1, ord('a')])
    refuse("texts-out-of-order", "A dictionary of texts out of the order of first use.", rebuffer(visits, edit(visits, 117, struct.pack('<iii', 2, -2**31, 1)), 112, 17), "r8d_cells")
    refuse("a-text-unused", "A dictionary of texts with an entry that no cell uses.", rebuffer(visits, edit(visits, 117, struct.pack('<iii', 1, -2**31, 1)), 112, 17), "r8d_cells")
    refuse("a-text-twice", "A dictionary of texts that holds a text twice.", rebuffer(visits, edit(visits, 112, bytes([2, 1, ord('b'), 1, ord('b')])), 112, 17), "r8d_cells")
    refuse("a-civil-date-time-out-of-range", "A civil date-time beyond the range of a date-time.", rebuffer(visits, edit(visits, 140, struct.pack('<q', 2**60)), 132, 24), "r8d_cells")
    assert ranges[16:32] == bytes([3, 4]) + b'chr1' + bytes([4]) + b'chr2' + bytes([4]) + b'chrX'
    refuse("an-open-level-twice", "An open factor whose dictionary holds a level twice.", rebuffer(ranges, edit(ranges, 23, b'chr1'), 16, 28), "r8d_cells")
    assert ranges[44:55] == bytes([10]) + b'Asia/Tokyo'
    tokio = rebuffer(ranges, edit(ranges, 45, b'Asia/Tokio'), 44, 35)
    refuse("a-zone-outside-the-database", "An open date-time in a zone that the bundled IANA database does not name, which no value holds.", tokio, "zone_unknown")
    f = footer(norows)
    assert f.count(b'\x01\x01s\x03') == 1
    refuse("a-form-bit-outside-its-kind", "A column form with the bit of integer storage on a text column.", with_footer(norows, f.replace(b'\x01\x01s\x03', b'\x01\x01s\x13')), "r8d_footer")
    f = footer(visits)
    assert f.count(b'\x02id\x01') == 1
    refuse("a-kind-other-than-its-type", "A column of the kind double whose declared type is an integer.", with_footer(visits, f.replace(b'\x02id\x01', b'\x02id\x02')), "r8d_footer")
    # The directory: each buffer's length and checksum. The first two buffers of
    # `visits`, of 12 bytes each, stated as 8 and 16 bytes.
    f = bytearray(footer(visits))
    for start, new in ((16, 8), (28, 16)):
        at = bytes(f).index(struct.pack('<I', crc(visits[start:start + 12])))
        assert f[at - 1] == 12
        f[at - 1] = new
    refuse("a-buffer-of-another-length", "A buffer whose length does not fit its rows.", with_footer(visits, bytes(f)), "r8d_footer")
    # The description of a value: the last bytes of the footer.
    scalars = B['scalars-of-every-kind']
    f = footer(scalars)
    assert f.count(b'\x01\x02hi') == 1
    refuse("an-option-byte-of-2", "The byte of an optional value's presence other than 0 and 1.", with_footer(scalars, f.replace(b'\x01\x02hi', b'\x02\x02hi')), "r8d_cells")
    shape = B['an-enum-at-the-root']
    refuse("a-variant-beyond-the-enum", "A variant's position beyond the variants of its enum.", retail(shape, b'\x00' + struct.pack('<d', 0.5), b'\x07' + struct.pack('<d', 0.5)), "r8d_cells")
    holder = B['a-dyn-value-and-its-declaration']
    refuse("a-type-beyond-the-declarations", "A `dyn()` value whose type's position is beyond the declarations of the file.", retail(holder, b'\x01\x01\x01', b'\x01\x05\x01', 2), "r8d_cells")
    color = B['a-dyn-enum-value']
    refuse("a-declaration-no-value-reaches", "A declaration of the file that no value of the file reaches.", retail(color, b'\x01\x00\x00', b'\x00', 1), "r8d_footer")
    refuse("bytes-after-the-value", "A description with bytes after the end of its value.", retail(color, b'\x01\x00\x00', b'\x01\x00\x00\x00', 1), "r8d_footer")
    refuse("a-struct-without-its-ancestors", "A footer that ends with the description of its value, without the list of the ancestors of its struct.", with_footer(color, footer(color)[:-1]), "r8d_footer")
    fit = B['a-host-only-field-absent']
    refuse("a-host-only-value-present", "A host-only field stated as holding a value.", retail(fit, b'\x01m\x00', b'\x01m\x01', 1), "r8d_cells")
    parts_ = B['parts-in-a-vector']
    refuse("a-count-beyond-the-file", "A count of elements beyond the bytes that the description holds.", retail(parts_, b'\x02\x01a\x00\x01b\x00', b'\x7f\x01a\x00\x01b\x00', 2), "r8d_footer")
    marks = B['values-without-fields']
    refuse("an-item-byte-of-1", "The byte of an item without fields other than 0.", retail(marks, b'\x03\x00\x00\x00', b'\x03\x00\x00\x01', 2), "r8d_cells")
    grid = B['a-matrix-of-no-names']
    refuse("names-of-no-dimension", "A matrix that states names of its dimensions and holds none.", retail(grid, b'\x02\x02\x00', b'\x02\x02\x01\x00\x00', 1), "r8d_cells")
    nodes = B['nodes-of-a-recursive-type']
    refuse("a-value-too-deep", "A value that nests deeper than 100 levels.", retail(nodes, b'\x02\x00\x01\x00', b'\x01' * 60 + b'\x00', 1), "r8d_cells")
    # The semi-structured value of `composite-values`: the map of the names `a`, a map
    # `{"c": "d"}`, and `b`, a list of the integer 1, then the doubles 2.5,
    # null, 1, 0, and 1e300.
    study = B['composite-values']
    f = footer(study)
    # The ancestors of `Derived`, whose value a field of `Base` and its
    # descendants holds.
    base = b'\x05files\x04Base'
    assert f.count(b'\x01' + base) == 1
    refuse("a-descendant-without-its-ancestor", "A value of a field of a struct and its descendants, whose ancestors do not name the struct.", with_footer(study, f.replace(b'\x01' + base, b'\x00')), "r8d_footer")
    refuse("an-ancestor-twice", "A list of ancestors that names a struct twice.", with_footer(study, f.replace(b'\x01' + base, b'\x02' + base + base)), "r8d_footer")
    d = lambda x: b'\x04' + struct.pack('<d', x)
    members = b'\x12\x02\x01a\x12\x01\x01c\x05\x01d\x01b\x0c'
    assert f.count(members) == 1
    refuse("semi-structured-names-out-of-order", "The names of a map of a semi-structured value out of code-point order.", with_footer(study, f.replace(members, b'\x12\x02\x01b\x12\x01\x01c\x05\x01d\x01a\x0c')), "r8d_cells")
    zero = d(1.0) + d(0.0)
    assert f.count(zero) == 1
    refuse("a-semi-structured-negative-zero", "A double `-0` of a semi-structured value, which the file holds as `0`.", with_footer(study, f.replace(zero, d(1.0) + d(-0.0))), "r8d_cells")
    assert f.count(d(1e300)) == 1
    refuse("a-semi-structured-infinity", "An infinite double of a semi-structured value.", with_footer(study, f.replace(d(1e300), d(float('inf')))), "r8d_cells")
    inner = b'\x12\x01\x01c\x05\x01d'
    assert f.count(inner) == 1
    refuse("a-semi-structured-map-whose-only-name-is-integer", "A map of a semi-structured value whose only name is `$integer`, the JSON form of an integer.", with_footer(study, f.replace(inner, b'\x12\x01\x08$integer\x03' + struct.pack('<i', 1))), "r8d_cells")
    R = {"$corpus": 1, "description": "A `.r8d` file read by the declarations it holds: its type, the `R8V2` hash of its value, and for a table its rows and columns, each cell as the buffer holds it; every file read writes again to the same bytes, and a damaged file is refused with its code.", "cases": cases}
    dump(R, DIR / 'read.json')
    print(f'{len(cases)} read cases, {len(got)} of them filled from the log')


DESCRIPTOR = "A table's descriptor: the `.r8d` footer of a table value with a note of each column, its open levels or zone and the digest of its cells, without the cells. The descriptor of each table of `r8d/write.json`, its cells read by it into what `r8d/read.json` gives of the table's file, the cells of a reader that read into the same value, the cells that differ from those that a descriptor describes, refused with the columns that differ, and the damaged descriptors, each refused with its code."


def cells_of(value):
    """The cells of the table value `value` as a reader of a file gives them:
    `$length` and the columns, without the metadata of the value."""
    return {k: v for k, v in value.items() if k not in ("$columns", "$facts", "$rules")}


def descriptor_suite(log):
    """Writes `descriptor.json`: the descriptor of each table of `write.json`,
    with its bytes from the log `log`, and the cells of each read by it,
    which give what `read.json` gives of the table's file; then the cells
    that differ from those that a descriptor describes, and the damaged
    descriptors, each refused with its code."""
    W = json.load(open(DIR / "write.json"))
    R = {c["id"]: c["expect"] for c in json.load(open(DIR / "read.json"))["cases"]}
    tables = {t["name"] for t in W["ir"]["types"] if t["kind"] == "table"}
    got = {}
    for line in open(log):
        m = re.match(r'"([^"]+)": descriptor (\S+)$', line.strip())
        if m:
            got[m.group(1)] = m.group(2)
    by_id = {c["id"]: c for c in W["cases"]}
    write, read = [], []
    D = {}
    for c in W["cases"]:
        if c["type"].split("::")[1] not in tables or "bytes" not in c["expect"]:
            continue
        k = "describe-" + c["id"]
        b = got.get(k, "")
        D[c["id"]] = base64.b64decode(b)
        write.append({"id": k, "description": "The descriptor of the table of the write case `%s`." % c["id"], "op": "descriptor_write", "type": c["type"], "input": c["input"], "expect": {"bytes": b}})
        if "requires" in c:
            write[-1]["requires"] = c["requires"]
    # A value of a struct type, and an open factor of no levels.
    write.append({"id": "a-struct-has-no-descriptor", "description": "A value of a struct type, which no descriptor describes.", "op": "descriptor_write", "type": "files::Scalars", "input": by_id["scalars-of-every-kind"]["input"], "requires": by_id["scalars-of-every-kind"].get("requires", []), "expect": {"refused": "r8d_value"}})
    write.append({"id": "an-open-factor-of-no-levels", "description": "An open factor of no levels, which no `.r8d` file holds.", "op": "descriptor_write", "type": "files::Ranges", "input": {"$length": 0, "chrom": {"$factor": {"levels": [], "codes": []}}, "at": {"$datetime": {"seconds": [], "zone": "UTC"}}}, "requires": ["factor_levels", "zone"], "expect": {"refused": "r8d_value"}})
    if not got:
        dump({"$corpus": 1, "description": DESCRIPTOR, "ir": W["ir"], "cases": write}, DIR / "descriptor.json")
        print("no descriptor in the log: the write cases alone, to run")
        return

    def b64(b):
        return base64.b64encode(b).decode()

    def case(id_, desc, b, cells, expect, requires=None):
        c = {"id": id_, "description": desc, "op": "descriptor_read", "input": {"bytes": b64(b), "cells": cells}, "expect": expect}
        if requires:
            c["requires"] = requires
        read.append(c)

    for k, b in D.items():
        w = by_id[k]
        case("read-" + k, "The cells of the write case `%s`, read by its descriptor, give what its `.r8d` file gives." % k, b, cells_of(w["input"]), R["read-" + k], w.get("requires"))
    visits = cells_of(by_id["visits-of-every-kind"]["input"])
    ranges = cells_of(by_id["ranges-of-open-columns"]["input"])
    dates = cells_of(by_id["dates-of-integers"]["input"])
    V, G, T = D["visits-of-every-kind"], D["ranges-of-open-columns"], D["dates-of-integers"]
    # The cells of a reader: an open factor of the levels of its cells alone,
    # in another order; an open date-time in another zone; dates and
    # date-times of doubles where the value holds integers.
    r = json.loads(json.dumps(ranges))
    r["chrom"] = {"$factor": {"levels": ["chr2", "chr1"], "codes": [2, 2, 1]}}
    case("open-levels-of-the-cells", "An open factor of the levels that its cells use, in another order, reads with the levels of the descriptor, the unused one included.", G, r, R["read-ranges-of-open-columns"], ["storage", "zone", "factor_levels"])
    r = json.loads(json.dumps(ranges))
    r["chrom"] = {"$factor": {"levels": ["chr1", "chr2", "chrY"], "codes": [1, 1, 2]}}
    case("an-unused-level-of-the-cells", "An open factor with a level that no cell uses and the descriptor does not hold reads with the levels of the descriptor.", G, r, R["read-ranges-of-open-columns"], ["storage", "zone", "factor_levels"])
    r = json.loads(json.dumps(ranges))
    r["at"]["$datetime"]["zone"] = "UTC"
    case("an-open-zone-of-the-reader", "An open date-time read in another zone reads in the zone of the descriptor.", G, r, R["read-ranges-of-open-columns"], ["storage", "zone", "factor_levels"])
    d = json.loads(json.dumps(dates))
    d["d"]["$date"]["storage"] = "doubles"
    d["t"]["$datetime"]["storage"] = "doubles"
    case("doubles-of-dates-of-integers", "Dates and date-times read as doubles read in the storage of the descriptor, integers.", T, d, R["read-dates-of-integers"], ["zone"])
    # Cells that differ.
    req = by_id["visits-of-every-kind"].get("requires")
    v = json.loads(json.dumps(visits))
    v["$length"] = 2
    for x in ("id", "seen", "at", "dose", "when"):
        tag = next(iter(v[x]))
        body = v[x][tag]
        key = {"$integer": None, "$double": None, "$date": "days", "$datetime": "seconds", "$civil": "micros"}[tag]
        if key is None:
            v[x][tag] = body[:2]
        else:
            body[key] = body[key][:2]
    v["site"]["$factor"]["codes"] = v["site"]["$factor"]["codes"][:2]
    v["note"] = v["note"][:2]
    v["flag"] = v["flag"][:2]
    case("fewer-rows", "Cells of 2 rows, where the descriptor describes 3.", V, v, {"refused": "descriptor_rows"}, req)
    v = {k: visits[k] for k in ["$length", "site", "id"] + [x for x in visits if x not in ("$length", "site", "id")]}
    case("columns-in-another-order", "The columns that the descriptor describes, in another order.", V, v, {"refused": "descriptor_columns"}, req)
    v = dict(visits)
    v["arm"] = ["x", "y", "z"]
    case("a-column-it-does-not-describe", "A column beyond those that the descriptor describes.", V, v, {"refused": "descriptor_columns"}, req)
    v = {k: x for k, x in visits.items() if k != "note"}
    case("a-column-missing", "The columns that the descriptor describes, one of them missing.", V, v, {"refused": "descriptor_columns"}, req)
    v = json.loads(json.dumps(visits))
    v["dose"]["$double"][0] = 1.5
    case("a-cell-that-differs", "A cell of `dose` other than the value's.", V, v, {"refused": "descriptor_cells", "columns": ["dose"]}, req)
    v = json.loads(json.dumps(visits))
    v["dose"]["$double"][1] = 2
    v["note"][2] = "c"
    case("cells-of-two-columns", "Cells of `dose` and `note` other than the value's: the refusal names both.", V, v, {"refused": "descriptor_cells", "columns": ["dose", "note"]}, req)
    v = json.loads(json.dumps(visits))
    v["at"]["$datetime"]["seconds"][2] = 1.25
    case("a-date-time-that-differs", "A date-time other than the value's, in the descriptor's zone.", V, v, {"refused": "descriptor_cells", "columns": ["at"]}, req)
    r = json.loads(json.dumps(ranges))
    r["chrom"] = {"$factor": {"levels": ["chr1", "chr3"], "codes": [1, 1, 2]}}
    case("a-label-it-does-not-hold", "An open factor's cell whose label the descriptor's levels do not hold.", G, r, {"refused": "descriptor_cells", "columns": ["chrom"]}, ["storage", "zone", "factor_levels"])
    r = json.loads(json.dumps(ranges))
    r["chrom"] = {"$factor": {"levels": ["chr1", "chr2", "chrX"], "codes": [1, 2, 2]}}
    case("a-label-that-differs", "An open factor's cell of another of the descriptor's levels.", G, r, {"refused": "descriptor_cells", "columns": ["chrom"]}, ["storage", "zone", "factor_levels"])
    # Bytes that are no descriptor, and damaged descriptors.
    def refuse(id_, desc, b, code, cells=visits, requires=req):
        case(id_, desc, b, cells, {"refused": code}, requires)
    W_ = {c["id"]: base64.b64decode(c["expect"]["bytes"]) for c in W["cases"] if "bytes" in c["expect"]}
    refuse("a-data-file", "A `.r8d` file, which holds the cells as well.", W_["visits-of-every-kind"], "descriptor_magic")
    refuse("delimited-text", "Bytes without the magic of a descriptor.", b"id,site\n1,north\n", "descriptor_magic")
    refuse("a-declaration-record-as-descriptor", "A declaration record.", b"R8D\x00\x0d\x05" + b"0.7.0" + b"\x00" * 8, "descriptor_magic")
    refuse("descriptor-of-another-layout", "A descriptor of another layout.", edit(V, 8, struct.pack("<I", 3)), "r8d_version")
    refuse("descriptor-of-another-format", "A descriptor of another record format.", edit(V, 12, struct.pack("<I", 12)), "r8d_version")
    refuse("descriptor-cut-short", "A descriptor cut before the end of its trailer.", V[:-3], "r8d_truncated")
    refuse("descriptor-head-alone", "A descriptor of its head alone.", V[:16], "r8d_truncated")
    fstart, _ = parts(V)
    assert fstart == 16
    refuse("descriptor-damaged", "A footer that does not match its checksum.", edit(V, fstart, bytes([V[fstart] ^ 1])), "r8d_checksum")
    f = footer(V)
    refuse("bytes-before-the-footer", "Bytes between the head and the footer.", V[:16] + b"\x00" + f + struct.pack("<Q", len(f)) + struct.pack("<I", crc(f)) + V[-8:], "r8d_footer")
    assert f.count(b"\x02id\x01") == 1
    refuse("a-kind-other-than-the-type", "A column of the kind double whose declared type is an integer.", with_footer(V, f.replace(b"\x02id\x01", b"\x02id\x02")), "r8d_footer")
    refuse("a-digest-cut-short", "The digest of the last column cut short.", with_footer(V, f[:-1]), "r8d_footer")
    refuse("bytes-after-the-notes", "Bytes after the notes of the columns.", with_footer(V, f + b"\x00"), "r8d_footer")
    g = footer(G)
    levels = bytes([3, 4]) + b"chr1" + bytes([4]) + b"chr2" + bytes([4]) + b"chrX"
    assert g.count(levels) == 1
    rq = ["storage", "zone", "factor_levels"]
    refuse("a-level-twice", "An open factor's note that holds a level twice.", with_footer(G, g.replace(levels, bytes([3, 4]) + b"chr1" + bytes([4]) + b"chr1" + bytes([4]) + b"chrX")), "r8d_footer", ranges, rq)
    refuse("a-note-of-no-levels", "An open factor's note of no levels.", with_footer(G, g.replace(levels, bytes([0]))), "r8d_footer", ranges, rq)
    assert g.count(b"\x02at\x05") == 1
    refuse("a-zone-of-a-vector-of-no-zone", "An open date-time whose form states that its vector states no zone, and whose note holds a zone.", with_footer(G, g.replace(b"\x02at\x05", b"\x02at\x25")), "r8d_footer", ranges, rq)
    S = {"$corpus": 1, "description": DESCRIPTOR, "ir": W["ir"], "cases": write + read}
    dump(S, DIR / "descriptor.json")
    print(f"{len(write)} write and {len(read)} read cases")


if __name__ == "__main__":
    if len(sys.argv) < 2 or sys.argv[1] not in ("write", "read", "descriptor"):
        sys.exit("usage: r8d-corpus.py write <log> | read [log] | descriptor <log>")
    if sys.argv[1] == "write":
        fill_write(sys.argv[2])
    elif sys.argv[1] == "read":
        read_suite(sys.argv[2] if len(sys.argv) > 2 else None)
    else:
        descriptor_suite(sys.argv[2])
