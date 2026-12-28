"""`r8.File` and `r8.Directory`: the read of the contents, what each object states, and
its place as a field, as an item, and in a dictionary."""

import copy
import hashlib
import io
import json
import logging
import os
import signal
import subprocess
import sys
import threading
from collections.abc import Iterator
from pathlib import Path
from typing import Any

import pytest

from rtemis import r8
from rtemis.r8 import _core


class Sample(r8.Struct, namespace="file_test"):
    name: str = r8.type_character()
    reads: r8.File = r8.type_file(secondary_files=".bai")
    others: r8.Vec[r8.File] = r8.type_vec(r8.type_file())
    run: r8.Directory | None = r8.field(
        r8.optional(r8.type_directory(must_contain=["quant.sf"])), default=None
    )


def sha256(text: str) -> str:
    return "sha256:" + hashlib.sha256(text.encode()).hexdigest()


@pytest.fixture
def place(tmp_path: Path, monkeypatch: pytest.MonkeyPatch) -> Path:
    """The working directory of the test, with files and a directory."""
    monkeypatch.chdir(tmp_path)
    for name, text in {
        "s1.txt": "ACGT",
        "s1.txt.bai": "index",
        "copy.txt": "ACGT",
        "run/quant.sf": "a",
        "run/logs/run.txt": "done",
    }.items():
        file = tmp_path / name
        file.parent.mkdir(parents=True, exist_ok=True)
        file.write_text(text)
    # The secondary file is not older than its file.
    os.utime("s1.txt", (1e9, 1e9))
    return Path.cwd()


@pytest.fixture
def messages() -> Iterator[list[str]]:
    """The messages that the logger of R8 receives."""
    out: list[str] = []

    class Handler(logging.Handler):
        def emit(self, record: logging.LogRecord) -> None:
            out.append(record.getMessage())

    logger, handler = logging.getLogger("rtemis.r8"), Handler()
    logger.addHandler(handler)
    logger.setLevel(logging.INFO)
    yield out
    logger.removeHandler(handler)
    logger.setLevel(logging.NOTSET)


def raised(kind: type[Exception], code: str, call: Any) -> str:
    with pytest.raises(kind) as e:
        call()
    assert type(e.value) is kind and getattr(e.value, "code", None) == code
    return str(e.value)


def test_a_file_states_its_contents(place: Path) -> None:
    x = r8.File("s1.txt", secondary_files=".bai")
    assert (x.basename, x.size, x.format) == ("s1.txt", 4, None)
    assert x.path == str(place / "s1.txt") and x.digest == sha256("ACGT")
    [(ending, beside)] = x.secondary_files.items()
    assert ending == ".bai" and beside.digest == sha256("index")
    assert (beside.basename, beside.size) == ("s1.txt.bai", 5)
    assert repr(x) == '<File: "s1.txt" (4 B, with .bai)>'
    assert repr(beside) == '<FileContents: "s1.txt.bai" (5 B)>'
    assert copy.copy(x) is x and copy.deepcopy(x) is x
    with pytest.raises(TypeError):
        x.secondary_files[".csi"] = beside  # type: ignore
    with pytest.raises(AttributeError):
        x.size = 1  # type: ignore


def test_a_directory_states_its_entries(place: Path) -> None:
    x = r8.Directory(place / "run")
    assert (x.basename, x.size, x.path) == ("run", 5, str(place / "run"))
    assert list(x.entries) == ["logs", "logs/run.txt", "quant.sf"]
    assert x.entries["logs"] is None
    held = x.entries["logs/run.txt"]
    assert held and (held.basename, held.digest) == ("run.txt", sha256("done"))
    assert x.entries is x.entries
    assert repr(x) == '<Directory: "run" (2 files, 5 B)>'
    assert copy.deepcopy(x) is x


def test_equal_contents_are_equal_objects(place: Path) -> None:
    x, same = r8.File("s1.txt"), r8.File("copy.txt")
    assert x == same and hash(x) == hash(same) and len({x, same}) == 1
    assert x != r8.File("s1.txt", secondary_files=[".bai"])
    assert x != "s1.txt" and x != r8.Directory("run")
    os.rename("run", "other")
    run = r8.Directory("other")
    (place / "other" / "quant.sf").write_text("b")
    assert run != r8.Directory("other")
    # The object holds the contents of its own read.
    (place / "s1.txt").write_text("TGCA")
    assert x == same and r8.File("s1.txt") != x


def test_an_object_is_a_path(place: Path) -> None:
    with open(r8.File("s1.txt")) as f:
        assert f.read() == "ACGT"
    assert sorted(os.listdir(r8.Directory("run"))) == ["logs", "quant.sf"]
    assert r8.File(r8.File("s1.txt")) == r8.File("s1.txt")


def test_the_home_directory_is_expanded(
    place: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    monkeypatch.setenv("HOME", str(place))
    assert r8.File("~/s1.txt").path == str(place / "s1.txt")


def test_a_path_that_is_not_read(place: Path) -> None:
    text = raised(FileNotFoundError, "file_missing", lambda: r8.File("nothing.txt"))
    assert f"There is no file `{place / 'nothing.txt'}`." in text
    text = raised(IsADirectoryError, "file_missing", lambda: r8.File("run"))
    assert 'write `r8.Directory("run")`' in text
    text = raised(
        NotADirectoryError, "directory_missing", lambda: r8.Directory("s1.txt")
    )
    assert 'write `r8.File("s1.txt")`' in text
    raised(FileNotFoundError, "directory_missing", lambda: r8.Directory("nothing"))
    beside = lambda: r8.File("copy.txt", secondary_files=[".bai"])
    text = raised(FileNotFoundError, "file_missing", beside)
    assert "the secondary file `.bai` of `copy.txt`" in text


def test_an_argument_that_is_refused(place: Path) -> None:
    wrong: Any = 1
    text = raised(TypeError, "type_mismatch", lambda: r8.File(wrong))
    assert "`path`" in text
    for call, what in ((r8.File, "a file"), (r8.Directory, "a directory")):
        with pytest.raises(ValueError, match=f"the path of {what}"):
            call("")
    with pytest.raises(TypeError, match="`secondary_files`"):
        r8.File("s1.txt", secondary_files=wrong)
    bad = lambda: r8.File("s1.txt", secondary_files=["bai"])
    assert '".bai"' in raised(ValueError, "secondary_file_invalid", bad)


def test_the_messages_of_a_read(place: Path, messages: list[str]) -> None:
    (place / "reads.bam").write_text("no BAM file")
    r8.File("reads.bam")
    assert len(messages) == 1 and "`bam`" in messages[0]
    r8.File("reads.bam", verbosity=0)
    assert len(messages) == 1


def test_the_verbosity_of_a_read_is_a_count(place: Path) -> None:
    for call, path in ((r8.File, "s1.txt"), (r8.Directory, "run")):
        assert call(path, verbosity=0) == call(path, verbosity=2)
        for wrong, kind in ((-1, ValueError), ("no", TypeError), (True, TypeError)):
            given: Any = wrong
            with pytest.raises(kind, match="`verbosity`"):
                call(path, verbosity=given)


@pytest.mark.skipif(sys.platform == "win32", reason="signals of POSIX")
def test_a_signal_ends_a_read(place: Path) -> None:
    with open("large.bin", "wb") as f:
        f.truncate(20 << 30)
    main = threading.main_thread().ident
    assert main
    timer = threading.Timer(0.2, signal.pthread_kill, (main, signal.SIGINT))
    timer.start()
    with pytest.raises(KeyboardInterrupt):
        r8.File("large.bin")
    timer.join()
    # The session reads on.
    assert r8.File("s1.txt").size == 4


@pytest.mark.skipif(sys.platform == "win32", reason="signals of POSIX")
def test_a_handler_of_a_signal_reads_a_file_during_a_read(place: Path) -> None:
    with open("large.bin", "wb") as f:
        f.truncate(20 << 30)
    sizes: list[int] = []

    def handler(number: int, frame: object) -> None:
        sizes.append(r8.File("s1.txt").size)
        raise TimeoutError

    earlier = signal.signal(signal.SIGALRM, handler)
    try:
        signal.setitimer(signal.ITIMER_REAL, 0.2)
        with pytest.raises(TimeoutError):
            r8.File("large.bin")
    finally:
        signal.setitimer(signal.ITIMER_REAL, 0)
        signal.signal(signal.SIGALRM, earlier)
    assert sizes == [4]


def test_a_later_session_finds_the_hash_of_a_file(tmp_path: Path) -> None:
    # A file that changed a moment ago is not kept, and this one is older.
    code = f"from rtemis import r8; print(r8.File({os.__file__!r}).digest)"
    kept = tmp_path / "hashes" / "kept"

    def session() -> tuple[str, bytes]:
        env = os.environ | {"R8_DATA_DIR": str(tmp_path)}
        run = [sys.executable, "-c", code]
        out = subprocess.run(run, env=env, capture_output=True, text=True, check=True)
        return out.stdout, kept.read_bytes()

    first = session()
    # A second read of the contents would add an entry.
    assert session() == first


@pytest.fixture
def sample(place: Path) -> Sample:
    reads = r8.File("s1.txt", secondary_files=".bai")
    others: Any = [r8.File("copy.txt"), reads]
    return Sample(name="s1", reads=reads, others=others, run=r8.Directory("run"))


def test_a_field_and_an_item_hold_the_object(sample: Sample) -> None:
    assert sample.reads == r8.File("s1.txt", secondary_files=".bai")
    assert sample.others[0].basename == "copy.txt"
    assert sample.run and sample.run.size == 5
    assert copy.replace(sample, name="s1") == sample
    assert 'reads=<File: "s1.txt" (4 B, with .bai)>' in repr(sample)
    assert "s1.txt" in sample._repr_html_()


def test_a_field_refuses_what_its_type_does_not_admit(
    sample: Sample, place: Path
) -> None:
    def refused(code: str, **given: Any) -> str:
        with pytest.raises(r8.ValidationError) as e:
            copy.replace(sample, **given)
        assert e.value.problems[0]["code"] == code
        return str(e.value)

    text = refused("type_mismatch", reads="s1.txt")
    assert 'r8.File("s1.txt", secondary_files=".bai")' in text
    text = refused("type_mismatch", run="run")
    assert 'r8.Directory("run")' in text
    refused("type_mismatch", reads=place / "s1.txt")
    refused("type_mismatch", reads=r8.Directory("run"))
    refused("type_mismatch", others=[r8.File("s1.txt"), 1])
    text = refused("secondary_file_missing", reads=r8.File("s1.txt"))
    assert "`s1.txt.bai`" in text and "read them together with `r8.File(" in text
    (place / "empty").mkdir()
    refused("directory_entry_missing", run=r8.Directory("empty"))


def test_an_r8d_file_and_a_document_hold_the_object(sample: Sample) -> None:
    r8.write(sample, "sample.r8d")
    back = r8.read("sample.r8d")
    assert type(back) is Sample and back == sample
    assert back.reads.path == sample.reads.path
    text = r8.to_json(sample)
    # A path can hold the name of a user, so a document leaves it out.
    assert "path" not in json.loads(text)["reads"]
    back = r8.from_json(Sample, text)
    assert back == sample and back.reads.path is None
    text = raised(OSError, "file_unreadable", lambda: os.fspath(back.reads))
    assert "a document without paths" in text


def test_a_file_of_another_session_opens(sample: Sample) -> None:
    # No class statement declares the type, as for the record of a run.
    file = {"kind": "file"}
    fields = [{"name": "file", "type": file, "description": ""}]
    one = {"kind": "struct", "name": "Input", "description": "", "version": 1}
    named = {"kind": "named", "name": "file_other::Input"}
    inputs = {"kind": "vec", "element": named}
    all_ = one | {
        "name": "Record",
        "fields": [{"name": "inputs", "type": inputs, "description": ""}],
    }
    types = [one | {"fields": fields}, all_]
    held = _core.Declarations(
        [json.dumps({"$ir": 1, "namespace": "file_other", "types": types})]
    )
    bytes_ = held.write_r8d("file_other::Record", {"inputs": [{"file": sample.reads}]})
    Path("record.r8d").write_bytes(bytes_)
    record = r8.read("record.r8d")
    assert record.inputs[0].file == sample.reads
    _, value, _ = _core.read_r8d(bytes_)
    assert value["inputs"][0]["file"] == sample.reads


def test_a_dictionary_holds_the_object(sample: Sample) -> None:
    of = {"kind": "btree_map", "value": {"kind": "file"}}
    one = {"kind": "struct", "name": "Files", "description": "", "version": 1}
    fields = [{"name": "files", "type": of, "description": ""}]
    held = _core.Declarations(
        [json.dumps({"$ir": 1, "namespace": "f", "types": [one | {"fields": fields}]})]
    )
    assert held.check("f::Files", {"files": {"a": sample.reads}}) == ([], [])
    found, _ = held.check("f::Files", {"files": {"a": sample.run}})
    assert [(p["code"], p["path"]) for p in found] == [("type_mismatch", "/files/a")]


def test_the_types_are_checked() -> None:
    x = r8.type_file(format="bam", secondary_files=[".csi", ".bai"])
    text = 'r8.type_file(format="bam", secondary_files=[".bai", ".csi"])'
    assert repr(x) == text
    assert repr(r8.type_directory()) == "r8.type_directory()"
    raised(
        r8.DeclarationError, "file_format_invalid", lambda: r8.type_file(format="fa")
    )
    path = lambda: r8.type_directory(must_contain="/logs")
    raised(r8.DeclarationError, "directory_path_invalid", path)
    with pytest.raises(r8.DeclarationError):

        class Wrong(r8.Struct, namespace="file_test"):
            reads: str = r8.type_file()  # type: ignore


def test_a_long_read_shows_its_line_in_a_terminal_alone(
    place: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    class Stream(io.StringIO):
        def __init__(self, terminal: bool) -> None:
            super().__init__()
            self.terminal = terminal

        def isatty(self) -> bool:
            return self.terminal

    def shown(size: int, terminal: bool, verbosity: int = 1) -> str:
        with open("large.bin", "wb") as f:
            f.truncate(size)
        stream = Stream(terminal)
        monkeypatch.setattr(sys, "stderr", stream)
        r8.File("large.bin", verbosity=verbosity)
        return stream.getvalue()

    # A line appears after half a second, in which a machine reads a size of its own.
    size = 1 << 26
    while not (text := shown(size, True)) and size < 1 << 34:
        size *= 2
    assert text.startswith("\rReading `large.bin`: ")
    # The end of the read takes the line away.
    assert text.endswith(" \r")
    assert shown(size + 1, False) == ""
    assert shown(size + 2, True, verbosity=0) == ""
