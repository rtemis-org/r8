"""The worker of Python for `bench/hosts.sh`: `python -I worker.py r8|bare`.

It answers an empty call, and takes a table through the pipe, a file, or a mapped
file. The binding reads the bytes of a file into Python's objects and writes them
from these. `bare` leaves r8 out, for the start of Python alone.
"""

import mmap
import os
import resource
import struct
import sys
import tempfile
import time
from pathlib import Path

if sys.argv[1] == "r8":
    from rtemis.r8 import _core

PEAK = 1e6 if sys.platform == "darwin" else 1e3
take, give = sys.stdin.buffer, sys.stdout.buffer


def send(op: bytes, body: bytes = b"") -> None:
    """Writes a message whole."""
    give.write(op + struct.pack("=Q", len(body)))
    give.write(body)
    give.flush()


def carried(op: bytes, body: bytes) -> bytes:
    """The bytes of the table's file, whose carrier is removed."""
    if op == b"p":
        return body
    path = Path(body.decode().rsplit(" ", 1)[0])
    with path.open("rb") as file:
        if op == b"f":
            found = file.read()
        else:
            with mmap.mmap(file.fileno(), 0, access=mmap.ACCESS_READ) as cells:
                found = cells[:]
    path.unlink()
    return found


def carry(op: bytes, found: bytes, k: int) -> None:
    """Sends the bytes of a table's file the way of `op`."""
    if op == b"p":
        return send(op, found)
    path = Path(tempfile.gettempdir()) / f"r8-{os.getpid()}-{k}.r8d"
    with path.open("w+b") as file:
        if op == b"f":
            file.write(found)
        else:
            file.truncate(len(found))
            with mmap.mmap(file.fileno(), len(found)) as cells:
                cells[:] = found
    return send(op, f"{path} {len(found)}".encode())


send(b"h")
k = 0
while head := take.read(9):
    op, size = head[:1], struct.unpack("=Q", head[1:])[0]
    body = take.read(size)
    if op == b"e":
        send(b"e")
        continue
    start = time.perf_counter()
    name, value, declared = _core.read_r8d(carried(op.lower(), body))
    read, wrote = time.perf_counter() - start, 0.0
    if op.isupper():
        k += 1
        start = time.perf_counter()
        found = declared.write_r8d(name, value)
        wrote = time.perf_counter() - start
        carry(op.lower(), found, k)
    held = resource.getrusage(resource.RUSAGE_SELF).ru_maxrss / PEAK
    send(b"a", struct.pack("=3d", read * 1e3, wrote * 1e3, held))
