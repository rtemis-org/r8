"""`r8.read_table()` and `r8.write_table()`: the table of a CSV, TSV, or Parquet file, the
arguments, the messages, and the exceptions of a file that is not read or not written."""

import datetime
import gzip
import os
import shutil
import subprocess
from pathlib import Path
from typing import Any

import pytest

from rtemis import r8
from rtemis.r8 import _core

LIBRARY = os.environ.get("R8_R_LIBRARY", "")
SHELL = os.environ.get("R8_SHELL", "")

LABS = "id,crp,site\n1,0.3,a\n2,NA,b\n3,5,\n"


class Labs(
    r8.Table, namespace="read_table_test", rules=r8.rule(t"crp < 500", id="MAX")
):
    id: r8.Vec[int] = r8.column(r8.type_integer(), unique=True)
    crp: r8.Vec[float | r8.Missing] = r8.column(
        r8.type_double(min=0, allow_missing=True), unit="mg/L"
    )


@pytest.fixture
def labs(tmp_path: Path) -> Path:
    file = tmp_path / "labs.csv"
    file.write_text(LABS, encoding="utf-8")
    return file


def written(folder: Path, text: str, name: str = "labs.csv") -> Path:
    file = folder / name
    file.write_text(text, encoding="utf-8")
    return file


def cells(x: r8.Table) -> dict[str, list[Any]]:
    """The cells of each column, `None` for a missing one."""
    return {n: [None if r8.is_missing(c) else c for c in x[n]] for n in x.names}


def raised(of: type[Exception], code: str, *arguments: Any, **named: Any) -> str:
    """The message of the exception of the class `of` with the code `code` that a call of
    `read_table()` raises."""
    with pytest.raises(of) as e:
        r8.read_table(*arguments, **named)
    assert e.type is of and getattr(e.value, "code", None) == code
    return str(e.value)


def refused(of: type[Exception], code: str, *arguments: Any, **named: Any) -> str:
    """The message of the exception of the class `of` with the code `code` that a call of
    `write_table()` raises."""
    with pytest.raises(of) as e:
        r8.write_table(*arguments, **named)
    assert e.type is of and getattr(e.value, "code", None) == code
    return str(e.value)


def test_a_file_gives_the_types_that_its_cells_have(
    labs: Path, caplog: pytest.LogCaptureFixture
) -> None:
    caplog.set_level("INFO", logger="rtemis.r8")
    x = r8.read_table(labs)
    assert f"Read {labs} as a raven: 3 rows × 3 columns." in caplog.text
    caplog.clear()
    assert cells(x) == {
        "id": [1, 2, 3],
        "crp": [0.3, None, 5.0],
        "site": ["a", "b", None],
    }
    assert isinstance(x["id"][0], int) and isinstance(x["crp"][0], float)
    assert r8.read_table(str(labs), verbosity=0) == x
    assert not caplog.records


def test_a_class_checks_the_table(tmp_path: Path) -> None:
    file = written(tmp_path, "crp,id\n0.3,1\nNA,2\n")
    x = r8.read_table(file, Labs)
    assert type(x) is Labs
    assert cells(x) == {"id": [1, 2], "crp": [0.3, None]}
    file = written(tmp_path, "id,crp\n1,0.3\n2,-4\n")
    text = raised(r8.ValidationError, "below_min", file, Labs)
    assert f"Cannot read `{file}`" in text and "Received: -4" in text
    file = written(tmp_path, "id,crp\n1,900\n")
    assert "MAX" in raised(r8.ValidationError, "rule_violation", file, Labs)
    file = written(tmp_path, "id,crp\n1,<0.3\nx,3\n")
    text = raised(r8.ValidationError, "cells_unread", file, Labs)
    assert 'missing_strings_in = {"id": ["x"], "crp": ["<0.3"]}' in text
    more: dict[str, Any] = {"missing_strings_in": {"crp": "<0.3", "id": ["x"]}}
    assert "missing" in raised(r8.ValidationError, "missing_value", file, Labs, **more)
    text = raised(TypeError, "not_table_type", file, int)
    assert "a class of `r8.Table`" in text


def test_the_columns_and_the_rows_that_are_read(labs: Path) -> None:
    x = r8.read_table(labs, columns=["site", "id"], filter=t"crp > 1 ?? false")
    assert cells(x) == {"site": [None], "id": [3]}
    least = 2
    x = r8.read_table(labs, columns="id", filter=t"id >= {least}", verbosity=0)
    assert cells(x) == {"id": [2, 3]}
    text = raised(r8.ColumnNotFoundError, "unknown_column", labs, columns=["ID"])
    assert "`id`" in text
    raised(r8.ColumnNotFoundError, "expression_problems", labs, filter=t"crpp > 1")
    raised(r8.ValidationError, "rule_syntax", labs, filter=t"crp >")
    raised(r8.ValidationError, "condition_missing", labs, filter=t"crp > 1")


def test_the_strings_of_a_missing_cell(tmp_path: Path) -> None:
    file = written(tmp_path, 'code,age\n"NA",41\nNA,-9\nx,\n')
    x = r8.read_table(file, missing_strings_in={"age": "-9"}, verbosity=0)
    assert cells(x) == {"code": [None, None, "x"], "age": [41, None, None]}
    x = r8.read_table(file, missing_if_quoted=False, verbosity=0)
    assert cells(x)["code"] == ["NA", None, "x"]
    x = r8.read_table(file, missing_strings=["", "-9"], verbosity=0)
    assert cells(x) == {"code": ["NA", "NA", "x"], "age": [41, None, None]}
    text = raised(TypeError, "columns_not_dict", file, missing_strings_in="-9")
    assert 'missing_strings_in={"crp": "-9"}' in text
    raised(TypeError, "type_mismatch", file, missing_strings=-9)
    absent = {"wt": "-9"}
    raised(r8.ColumnNotFoundError, "unknown_column", file, missing_strings_in=absent)


def test_the_form_of_the_file(tmp_path: Path) -> None:
    want = {"id": [1, 2], "site": ["a", "b"]}
    semicolons = written(tmp_path, "id;site\n1;a\n2;b\n")
    assert cells(r8.read_table(semicolons, verbosity=0)) == want
    bars = written(tmp_path, "id|site\n1|a\n2|b\n", "labs.txt")
    x = r8.read_table(bars, format="csv", delimiter="|", verbosity=0)
    assert cells(x) == want
    tabs = written(tmp_path, "id\tsite\n1\ta\n2\tb\n", "labs.tsv")
    assert cells(r8.read_table(tabs, verbosity=0)) == want
    packed = tmp_path / "labs.csv.gz"
    packed.write_bytes(gzip.compress(b"id,site\n1,a\n2,b\n"))
    assert cells(r8.read_table(packed, verbosity=0)) == want
    rows = written(tmp_path, "1,2\n2,3\n3,4\n")
    text = raised(r8.DocumentError, "header_unclear", rows)
    assert "header=False" in text and "header=True" in text
    x = r8.read_table(rows, header=False, verbosity=0)
    assert cells(x) == {"x_1": [1, 2, 3], "x_2": [2, 3, 4]}
    latin = tmp_path / "latin.csv"
    latin.write_bytes("site\nRéunion\n".encode("latin1"))
    raised(r8.DocumentError, "file_unreadable", latin)
    x = r8.read_table(latin, encoding="latin1", verbosity=0)
    assert cells(x) == {"site": ["Réunion"]}


def test_the_message_of_a_read_writes_arguments_of_python(
    tmp_path: Path, caplog: pytest.LogCaptureFixture
) -> None:
    caplog.set_level("INFO", logger="rtemis.r8")
    r8.read_table(written(tmp_path, "id;crp\n1;0,3\n"))
    r8.read_table(written(tmp_path, "id,crp\n", "one.csv"))
    assert '(`delimiter=";"`)' in caplog.text
    assert "`header=False` reads the line as a row" in caplog.text


def test_the_types_that_are_inferred(tmp_path: Path) -> None:
    file = written(tmp_path, "id,when\n1,2026-01-01 10:00\n2,2026-07-01 10:00\n")
    x = r8.read_table(file, infer_types="none", verbosity=0)
    assert cells(x)["id"] == ["1", "2"]
    civil = r8.read_table(file, verbosity=0)["when"]
    assert civil[0] == datetime.datetime(2026, 1, 1, 10)
    placed = r8.read_table(file, time_zone="Europe/Oslo", verbosity=0)["when"]
    hours = [x.astimezone(datetime.UTC).hour for x in placed]
    assert hours == [9, 8]


def test_a_descriptor_gives_the_table_that_it_describes(tmp_path: Path) -> None:
    file = written(tmp_path, LABS)
    text = raised(FileNotFoundError, "file_missing", file, descriptor=tmp_path / "x")
    assert str(tmp_path / "x") in text
    assert r8.read_table(file, descriptor=False, verbosity=0).names[0] == "id"
    text = raised(TypeError, "descriptor_invalid", file, descriptor=3)
    assert "must be True, False, or the path" in text


def test_a_file_that_is_not_read(tmp_path: Path, labs: Path) -> None:
    missing = tmp_path / "none.csv"
    raised(FileNotFoundError, "file_missing", missing)
    raised(IsADirectoryError, "file_missing", tmp_path, format="csv")
    raised(ValueError, "path_empty", "")
    raised(TypeError, "type_mismatch", 3)
    text = raised(r8.ValidationError, "format_unknown", tmp_path / "labs.xlsx")
    assert 'Received: the text "labs.xlsx"' in text
    unclosed = written(tmp_path, 'a,b\n"x,1\n', "unclosed.csv")
    raised(r8.DocumentError, "file_unreadable", unclosed)
    uneven = written(tmp_path, "a,b\nx,1\ny\n", "uneven.csv")
    raised(r8.DocumentError, "lines_unequal", uneven)
    text = raised(MemoryError, "read_memory", labs, memory_limit=10)
    assert "raise `memory_limit`" in text
    if os.name == "posix" and os.getuid() != 0:
        labs.chmod(0)
        raised(OSError, "file_unreadable", labs)


def test_the_arguments_are_refused(labs: Path) -> None:
    raised(ValueError, "not_in_values", labs, encoding="utf-8")
    raised(ValueError, "not_in_values", labs, infer_types="all")
    raised(ValueError, "not_in_values", labs, format="xlsx")
    raised(TypeError, "type_mismatch", labs, header="yes")
    raised(r8.ValidationError, "delimiter_invalid", labs, delimiter=";;")
    text = raised(r8.ValidationError, "zone_unknown", labs, time_zone="Europe/Olso")
    assert "Europe/Oslo" in text
    text = raised(TypeError, "call_arguments_unmatched", labs, column="id")
    assert 'columns="id"' in text


def test_a_table_is_written_and_read(tmp_path: Path) -> None:
    rows = 'id,crp,site,late,drawn\n1,0.3,"a, b",true,2026-01-31T10:00:00Z\n2,NA,,NA,\n'
    x = r8.read_table(written(tmp_path, rows), verbosity=0)
    for name in ("copy.csv", "copy.tsv", "copy.parquet"):
        file = tmp_path / name
        r8.write_table(x, file, verbosity=0)
        y = r8.read_table(file, verbosity=0)
        assert cells(y) == cells(x), name
        text = refused(FileExistsError, "file_exists", x, file)
        assert "overwrite=True" in text
        r8.write_table(x, file, overwrite=True, verbosity=0)
    file = tmp_path / "copy.txt"
    r8.write_table(x, file, format="csv", delimiter=";", verbosity=0)
    first = file.read_text(encoding="utf-8").splitlines()[:2]
    assert first == [
        "id;crp;site;late;drawn",
        "1;0.3;a, b;TRUE;2026-01-31T10:00:00.000000Z",
    ]


@pytest.mark.parametrize("name", ["labs.csv", "labs.parquet"])
def test_a_descriptor_keeps_the_class(
    tmp_path: Path, name: str, caplog: pytest.LogCaptureFixture
) -> None:
    x = Labs(id=[1, 2], crp=[0.3, r8.missing])
    file = tmp_path / name
    caplog.set_level("INFO", logger="rtemis.r8")
    r8.write_table(x, file, descriptor=True)
    assert f"Wrote 2 rows × 2 columns to {file}" in caplog.text
    y = r8.read_table(file, verbosity=0)
    assert type(y) is Labs and y == x
    assert type(r8.read_table(file, Labs, verbosity=0)) is Labs
    raised(r8.ValidationError, "descriptor_option", file, infer_types="none")
    if name.endswith(".csv"):
        assert (tmp_path / "labs.csv.r8h").is_file()
        assert "2,\n" in file.read_text(encoding="utf-8")
        with file.open("a", encoding="utf-8") as f:
            f.write("3,1\n")
        raised(r8.DocumentError, "descriptor_rows", file)
        assert cells(r8.read_table(file, descriptor=False, verbosity=0))["id"][2] == 3


def test_a_parquet_file_of_some_columns_and_rows(tmp_path: Path) -> None:
    x = r8.read_table(written(tmp_path, LABS), verbosity=0)
    file = tmp_path / "labs.parquet"
    r8.write_table(x, file, verbosity=0)
    y = r8.read_table(file, columns=["crp"], filter=t"id >= 2", verbosity=0)
    assert cells(y) == {"crp": [None, 5.0]}
    raised(r8.ValidationError, "argument_of_delimited", file, delimiter=";")
    file.write_bytes(file.read_bytes()[:40])
    raised(r8.DocumentError, "file_unreadable", file)


def test_a_table_that_is_not_written(tmp_path: Path, labs: Path) -> None:
    class Private(r8.Table, namespace="read_table_test"):
        name: r8.Vec[str] = r8.column(r8.type_character(), sensitive=True)

    x = r8.read_table(labs, verbosity=0)
    refused(r8.ValidationError, "format_unknown", x, tmp_path / "labs.xlsx")
    refused(OSError, "file_not_written", x, tmp_path / "none" / "labs.csv")
    refused(TypeError, "not_r8_table", {"id": [1]}, tmp_path / "x.csv")
    refused(TypeError, "type_mismatch", x, tmp_path / "x.csv", descriptor="x.r8h")
    text = refused(
        r8.ValidationError,
        "columns_sensitive",
        Private(name=["Ann"]),
        tmp_path / "p.csv",
    )
    assert "Ann" not in text
    assert [f.name for f in tmp_path.iterdir()] == ["labs.csv"]


@pytest.mark.skipif(
    not (SHELL and LIBRARY and shutil.which("Rscript")),
    reason="needs the shell that R8_SHELL names and the R package R8 in R8_R_LIBRARY",
)
def test_python_the_shell_and_r_read_one_table(tmp_path: Path) -> None:
    file = written(
        tmp_path,
        "id,crp,site,seen,drawn,late\n"
        "1,0.3,a,2026-01-31,2026-01-31T10:00:00Z,true\n"
        '2,NA,"b, c",,2026-07-31T10:00:00.25Z,false\n'
        "3,5,,1969-12-31,,NA\n",
    )
    x = r8.read_table(file, verbosity=0)
    script = written(
        tmp_path,
        f'read_table("{file}") |> write("{tmp_path}/shell.r8d")\n',
        "read.r8",
    )
    code = (
        f'R8::r8write(R8::r8read_table("{file}"), "{tmp_path}/r.r8d", verbosity = 0L)'
    )
    env = os.environ | {"R_LIBS": LIBRARY}
    for command in ([SHELL, str(script)], ["Rscript", "--vanilla", "-e", code]):
        run = subprocess.run(
            command, env=env, capture_output=True, text=True, timeout=120, check=False
        )
        assert run.returncode == 0, run.stdout + run.stderr
    for host in ("shell", "r"):
        y = r8.read(tmp_path / f"{host}.r8d")
        assert type(y) is type(x) and y == x, host
        assert repr(y) == repr(x), host
        assert _core.content_hash(y) == _core.content_hash(x), host
