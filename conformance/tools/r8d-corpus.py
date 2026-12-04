# r8d-corpus.py
# Writes the expectations of the `.r8d` suites of the conformance corpus:
# `conformance/r8d/write.json` and `conformance/r8d/read.json`. The bytes and
# the hashes come from a run of the crate's runner with `R8_PRINT_R8D=1`,
# which prints what it writes and reads; the damaged files of `read.json` are
# edits of the files of `write.json`, each with its checksums made to match,
# so that each reaches the check that it names.
#
# Run in `rust/`, then in the repository's root:
#
#   R8_PRINT_R8D=1 cargo test -p rtemis-r8 --all-features --test conformance > /tmp/r8d.log 2>&1
#   python3 conformance/tools/r8d-corpus.py write /tmp/r8d.log
#   python3 conformance/tools/r8d-corpus.py read
#
# then the runner again, and `read /tmp/r8d.log` with its log, which fills the
# type, the hash, and the columns of each file read. A file of `write.json`
# that the edits below name by its bytes asserts those bytes, so a change of
# the layout stops the script at the edit to revise.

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


def retail(b, old, new):
    """The file `b`, whose description ends with `old`, with `new` in its place."""
    f = footer(b)
    assert f.endswith(old), (f[-len(old) - 4 :], old)
    return with_footer(b, f[: len(f) - len(old)] + new)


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
    cases.append({"id": "a-zone-outside-the-database", "description": "An open date-time in a zone that the IANA database does not hold reads with its zone, as a value holds it.", "op": "r8d_read",
                  "input": {"bytes": base64.b64encode(tokio).decode()},
                  "expect": got.get("a-zone-outside-the-database", {"type": "files::Ranges", "hash": "sha256:" + "0" * 64})})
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
    refuse("a-type-beyond-the-declarations", "A `dyn()` value whose type's position is beyond the declarations of the file.", retail(holder, b'\x01\x01\x01', b'\x01\x05\x01'), "r8d_cells")
    color = B['a-dyn-enum-value']
    refuse("a-declaration-no-value-reaches", "A declaration of the file that no value of the file reaches.", retail(color, b'\x01\x00\x00', b'\x00'), "r8d_footer")
    refuse("bytes-after-the-value", "A description with bytes after the end of its value.", retail(color, b'\x01\x00\x00', b'\x01\x00\x00\x00'), "r8d_footer")
    fit = B['a-host-only-field-absent']
    refuse("a-host-only-value-present", "A host-only field stated as holding a value.", retail(fit, b'\x01m\x00', b'\x01m\x01'), "r8d_cells")
    parts_ = B['parts-in-a-vector']
    refuse("a-count-beyond-the-file", "A count of elements beyond the bytes that the description holds.", retail(parts_, b'\x02\x01a\x00\x01b\x00', b'\x7f\x01a\x00\x01b\x00'), "r8d_footer")
    grid = B['a-matrix-of-no-names']
    refuse("names-of-no-dimension", "A matrix that states names of its dimensions and holds none.", retail(grid, b'\x02\x02\x00', b'\x02\x02\x01\x00\x00'), "r8d_cells")
    nodes = B['nodes-of-a-recursive-type']
    refuse("a-value-too-deep", "A value that nests deeper than 100 levels.", retail(nodes, b'\x02\x00\x01\x00', b'\x01' * 60 + b'\x00'), "r8d_cells")
    R = {"$corpus": 1, "description": "A `.r8d` file read by the declarations it holds: its type, the `R8V1` hash of its value, and for a table its rows and columns, each cell as the buffer holds it; every file read writes again to the same bytes, and a damaged file is refused with its code.", "cases": cases}
    dump(R, DIR / 'read.json')
    print(f'{len(cases)} read cases, {len(got)} of them filled from the log')


if __name__ == "__main__":
    if len(sys.argv) < 2 or sys.argv[1] not in ("write", "read"):
        sys.exit("usage: r8d-corpus.py write <log> | read [log]")
    if sys.argv[1] == "write":
        fill_write(sys.argv[2])
    else:
        read_suite(sys.argv[2] if len(sys.argv) > 2 else None)
