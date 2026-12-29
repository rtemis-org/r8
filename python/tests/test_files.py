"""`r8.read()` and `r8.write()`: the `.r8d` file of a value, its class after a read,
and the exceptions of a file that is not read or not written."""

import json
import logging
from collections.abc import Iterator
from pathlib import Path
from typing import Any

import pytest

from rtemis import r8
from rtemis.r8 import _core


class Kernel(r8.Struct, namespace="files_test"):
    gamma: float = r8.type_double()


class Fit(r8.Struct, namespace="files_test", description="A model"):
    n_trees: int = r8.field(r8.type_integer(min=1), default=100)
    lambda_: float = r8.type_double()
    kernel: Kernel
    weights: r8.Vec[float] = r8.field(r8.type_vec(r8.type_double()), default=[1.0])


FIT = Fit(lambda_=0.5, kernel=Kernel(gamma=2.0), weights=[0.5, 1.5])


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


def test_a_value_reads_back_as_its_class(tmp_path: Path, messages: list[str]) -> None:
    file = tmp_path / "fit.r8d"
    r8.write(FIT, file)
    assert "Wrote a value of `files_test::Fit`" in messages[0]
    size = file.stat().st_size
    assert f"{size} B" in messages[0]
    x = r8.read(str(file))
    assert messages[1].startswith(f"Read {file} as files_test::Fit.")
    assert "not registered" not in messages[1]
    assert type(x) is Fit and x == FIT
    assert type(x.kernel) is Kernel
    assert _core.content_hash(x) == _core.content_hash(FIT)


def test_the_messages_are_printed_without_a_handler(
    tmp_path: Path, capfd: pytest.CaptureFixture[str], monkeypatch: pytest.MonkeyPatch
) -> None:
    monkeypatch.setattr("rtemis.r8._messages._logger.hasHandlers", lambda: False)
    r8.write(FIT, tmp_path / "fit.r8d")
    r8.read(tmp_path / "fit.r8d")
    r8.read(tmp_path / "fit.r8d")
    err = capfd.readouterr().err
    assert err.count("Wrote ") == 1 and err.count("Read ") == 2


def test_the_home_directory_is_expanded(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, messages: list[str]
) -> None:
    monkeypatch.setenv("HOME", str(tmp_path))
    r8.write(FIT, "~/fit.r8d")
    assert (tmp_path / "fit.r8d").is_file()
    assert r8.read("~/fit.r8d") == FIT
    assert messages[1].startswith("Read ~/fit.r8d ")


def raised(
    kind: type[Exception], code: str, call: Any, *args: Any, **named: Any
) -> str:
    with pytest.raises(kind) as e:
        call(*args, **named)
    assert type(e.value) is kind
    assert getattr(e.value, "code", None) == code
    return str(e.value)


def test_a_file_is_replaced_by_request_alone(tmp_path: Path) -> None:
    file = tmp_path / "fit.r8d"
    r8.write(FIT, file)
    held = file.read_bytes()
    other = Kernel(gamma=1.0)
    text = raised(FileExistsError, "file_exists", r8.write, other, file)
    assert "overwrite=True" in text
    assert file.read_bytes() == held
    r8.write(other, file, overwrite=True)
    assert r8.read(file) == other


def test_a_file_that_is_not_read(tmp_path: Path) -> None:
    file = tmp_path / "fit.r8d"
    text = raised(FileNotFoundError, "r8d_not_file", r8.read, file)
    assert f"There is no file `{file}`." in text
    text = raised(IsADirectoryError, "r8d_not_file", r8.read, tmp_path)
    assert f"`{tmp_path}` is a directory, not a file." in text
    file.write_bytes(b"x" * 200)
    text = raised(r8.DocumentError, "r8d_magic", r8.read, file)
    assert str(file) in text
    r8.write(FIT, file, overwrite=True)
    whole = file.read_bytes()
    file.write_bytes(whole[:60])
    raised(r8.DocumentError, "r8d_truncated", r8.read, file)
    middle = len(whole) // 2
    file.write_bytes(
        whole[:middle] + bytes([whole[middle] ^ 255]) + whole[middle + 1 :]
    )
    raised(r8.DocumentError, "r8d_checksum", r8.read, file)
    assert issubclass(r8.DocumentError, r8.Error)
    assert issubclass(r8.DocumentError, ValueError)


def test_a_table_file_is_no_r8_file(tmp_path: Path) -> None:
    (tmp_path / "labs.csv").write_text("id,crp\n1,0.3\n", encoding="utf-8")
    text = raised(r8.DocumentError, "r8d_magic", r8.read, tmp_path / "labs.csv")
    assert f'r8.read_table("{tmp_path / "labs.csv"}")' in text


def test_a_file_that_is_not_written(tmp_path: Path) -> None:
    raised(OSError, "file_not_written", r8.write, FIT, tmp_path / "none" / "fit.r8d")
    raised(r8.DocumentError, "r8d_table_file", r8.write, FIT, tmp_path / "fit.csv")
    raised(r8.DocumentError, "r8d_page", r8.write, FIT, tmp_path / "fit.html")
    assert list(tmp_path.iterdir()) == []


def test_the_arguments_are_refused(tmp_path: Path) -> None:
    file = tmp_path / "fit.r8d"
    raised(TypeError, "not_value", r8.write, {"gamma": 1.0}, file)
    raised(TypeError, "type_mismatch", r8.write, FIT, file, overwrite=1)
    for x, code in (
        (5, "type_mismatch"),
        (None, "missing_value"),
        (b"fit.r8d", "type_mismatch"),
        (["fit.r8d"], "type_mismatch"),
    ):
        raised(TypeError, code, r8.read, x)
        raised(TypeError, code, r8.write, FIT, x)
    raised(ValueError, "path_empty", r8.read, "")
    assert not file.exists()


def field(name: str, ty: dict[str, Any] | str, **more: Any) -> dict[str, Any]:
    ty = {"kind": ty} if isinstance(ty, str) else ty
    return {"name": name, "type": ty, "description": "", **more}


def struct(name: str, *fields: dict[str, Any]) -> dict[str, Any]:
    return {
        "kind": "struct",
        "name": name,
        "description": "",
        "version": 1,
        "fields": list(fields),
    }


OPTION = {"kind": "option", "inner": {"kind": "double"}}
MAP = {"kind": "btree_map", "value": {"kind": "double"}}
KERNEL = {
    "kind": "enum",
    "name": "Kernel",
    "description": "",
    "version": 1,
    "tag": "kind",
    "variants": [
        {
            "name": "Rbf",
            "description": "",
            "kind": "struct",
            "fields": [field("gamma", "double")],
        }
    ],
}
DECLARED = [
    struct("Inner", field("a", "integer")),
    struct(
        "Outer",
        field("class", "character"),
        field("inner", {"kind": "named", "name": "far::Inner"}),
        field("n", {"kind": "integer", "min": 1}, default=5),
    ),
    struct(
        "Kinds",
        field("n", "integer"),
        field("arm", {"kind": "vec", "element": {"kind": "double"}}),
        field("group", MAP),
        field("groups", {"kind": "option", "inner": MAP}),
    ),
]


def far_file(path: Path, ty: str, value: Any, declared: Any = None) -> Path:
    """The file of a value whose types no class statement declares."""
    ir = {"$ir": 1, "namespace": "far", "types": declared or DECLARED}
    path.write_bytes(_core.Declarations([json.dumps(ir)]).write_r8d(ty, value))
    return path


def test_a_file_declares_the_class_of_its_value(
    tmp_path: Path, messages: list[str]
) -> None:
    value = {"class": "x", "inner": {"a": 3}, "n": 7}
    file = far_file(tmp_path / "outer.r8d", "far::Outer", value)
    x = r8.read(file)
    assert "`far::Outer` is not registered" in messages[0]
    assert isinstance(x, r8.Struct)
    assert repr(x) == "Outer(class_='x', inner=Inner(a=3), n=7)"
    assert (x.class_, x.inner.a, x.n) == ("x", 3, 7)
    made = type(x)
    assert (made.__name__, made.__module__) == ("Outer", "far")
    # The class makes and checks values, and a second read gives the same class.
    assert made(class_="x", inner=x.inner, n=7) == x
    assert made(class_="x", inner=x.inner).n == 5
    with pytest.raises(r8.ValidationError):
        made(class_="x", inner=x.inner, n=0)
    assert type(r8.read(file)) is made
    # The file written again holds the same bytes.
    r8.write(x, tmp_path / "again.r8d")
    assert (tmp_path / "again.r8d").read_bytes() == file.read_bytes()

    # A class statement of the same declaration takes the values over.
    class Inner(r8.Struct, namespace="far"):
        a: int = r8.type_integer()

    assert _core.declaration_hash(Inner) == _core.declaration_hash(type(x.inner))
    assert isinstance(x.inner, Inner)
    assert type(r8.read(file).inner) is Inner


def test_a_file_of_another_declaration(tmp_path: Path, messages: list[str]) -> None:
    file = far_file(
        tmp_path / "k.r8d",
        "far::Moved",
        {"a": 3},
        [struct("Moved", field("a", "integer"))],
    )

    class Moved(r8.Struct, namespace="far"):
        a: int = r8.type_integer()
        b: float = r8.type_double()

    x = r8.read(file)
    assert "another declaration of `far::Moved`" in messages[0]
    assert type(x) is not Moved and not isinstance(x, Moved)
    assert repr(x) == "Moved(a=3)"


def test_a_field_that_python_does_not_build(tmp_path: Path) -> None:
    value = {"n": 1, "arm": [1.0, 2.0], "group": {"a": 1.0}, "groups": None}
    x = r8.read(far_file(tmp_path / "kinds.r8d", "far::Kinds", value))
    assert x.n == 1 and list(x.arm) == [1.0, 2.0] and x.groups is None
    text = raised(NotImplementedError, "python_unbuilt", lambda: x.group)
    assert "`group`" in text
    assert "group=<" in repr(x) and "groups=None" in repr(x)
    assert type(x).__signature__ is not None
    # A changed copy keeps the field, which a call does not give.
    y = x.__replace__(n=2)
    assert y.n == 2 and y != x
    raised(
        NotImplementedError, "python_unbuilt", lambda: x.__replace__(group={"a": 1.0})
    )
    r8.write(y, tmp_path / "y.r8d")
    assert r8.read(tmp_path / "y.r8d") == y


def test_a_missing_value_is_not_read_as_none(tmp_path: Path) -> None:
    vector = {"kind": "vec", "element": {"kind": "option", "inner": {"kind": "double"}}}
    declared = [struct("Gaps", field("x", vector), field("y", OPTION, default=1.0))]
    value = {"x": [1.0, None, 3.0], "y": None}
    x = r8.read(far_file(tmp_path / "gaps.r8d", "far::Gaps", value, declared))
    assert repr(x.x) == "Vec([1.0, missing, 3.0])"
    assert x.x[0] == 1.0 and x.x[2] == 3.0
    assert list(x.x) == [1.0, r8.missing, 3.0] and x.x[1:][0] is r8.missing
    assert x == r8.read(tmp_path / "gaps.r8d")


def test_a_field_takes_and_gives_the_missing_value(tmp_path: Path) -> None:
    vector = {"kind": "vec", "element": {"kind": "double"}}
    ldl = {"kind": "option", "inner": vector}
    fields = [field("bmi", OPTION), field("ldl", ldl), field("age", "integer")]
    value = {"bmi": None, "ldl": None, "age": 1}
    file = far_file(tmp_path / "x.r8d", "far::Visit", value, [struct("Visit", *fields)])
    x: Any = r8.read(file)
    assert x.bmi is r8.missing and x.ldl is None
    assert repr(x) == "Visit(bmi=missing, ldl=None, age=1)"
    make: Any = type(x)
    assert make(bmi=r8.missing, ldl=None, age=1) == x
    # `None` is absent, which a single value is not.
    with pytest.raises(r8.ValidationError, match="give `r8.missing`"):
        make(bmi=None, ldl=None, age=1)
    assert x.__replace__(bmi=1.5).bmi == 1.5
    r8.write(x, tmp_path / "again.r8d")
    assert (tmp_path / "again.r8d").read_bytes() == file.read_bytes()
    for name, given, code in [
        ("age", r8.missing, "na_value"),
        ("ldl", r8.missing, "type_mismatch"),
        ("ldl", [1.0, r8.missing], "missing_value"),
    ]:
        named = {name: given}
        text = raised(r8.ValidationError, code, x.__replace__, **named)
        assert f"`{name}`" in text


def test_what_is_no_value_is_not_written(tmp_path: Path) -> None:
    text = raised(TypeError, "not_value", r8.write, [1], tmp_path / "x.r8d")
    assert "a table type or a struct" in text and "raven" not in text


def test_an_enum_and_a_table_that_no_class_declares_are_read(tmp_path: Path) -> None:
    table = {
        "kind": "table",
        "name": "Doses",
        "description": "",
        "version": 1,
        "columns": [field("dose", "double")],
    }
    declared = [
        KERNEL,
        table,
        struct("Holds", field("k", {"kind": "named", "name": "far::Kernel"})),
    ]
    kernel = {"kind": "Rbf", "gamma": 1.0}
    file = far_file(tmp_path / "kernel.r8d", "far::Kernel", kernel, declared)
    k = r8.read(file)
    assert repr(k) == "Kernel.Rbf(gamma=1.0)"
    assert isinstance(k, r8.Variant) and type(k).__module__ == "far"
    file = far_file(tmp_path / "holds.r8d", "far::Holds", {"k": kernel}, declared)
    x = r8.read(file)
    assert repr(x) == "Holds(k=Kernel.Rbf(gamma=1.0))"
    assert type(x.k) is type(k) and x.k == k
    file = far_file(
        tmp_path / "doses.r8d", "far::Doses", {"$length": 1, "dose": [1.0]}, declared
    )
    doses = r8.read(file)
    assert isinstance(doses, r8.Table) and type(doses).__module__ == "far"
    assert list(doses["dose"]) == [1.0]
