"""One declaration in R and in Python: one hash, files that each host reads, and one
finding on a refused value.

The R half is `hosts.R`. The test runs with the R package R8 of this checkout, in the
library that `R8_R_LIBRARY` names, and is skipped without it.
"""

import os
import re
import shutil
import subprocess
from pathlib import Path
from typing import Any, final

import pytest

from rtemis import r8
from rtemis.r8 import _core

LIBRARY = os.environ.get("R8_R_LIBRARY", "")


class GBM(
    r8.Struct,
    namespace="hosts_test",
    description="A boosted model",
    rules=r8.rule(t"learning_rate <= 0.5", id="RATE"),
):
    n_trees: int = r8.field(r8.type_integer(min=1), default=100)
    learning_rate: float = r8.type_double(exclusive_min=0)
    weights: r8.Vec[float] = r8.type_vec(r8.type_double(min=0))


class Visits(
    r8.Table, namespace="hosts_test", rules=r8.rule(t"end >= start", id="ORDER")
):
    patient: r8.Vec[str] = r8.column(r8.type_character(), unique=True)
    start: r8.Vec[float] = r8.column(r8.type_double(min=0), unit="days")
    end: r8.Vec[float] = r8.column(r8.type_double())
    mean_sbp: r8.Vec[int] = r8.column(
        r8.type_integer(), name="mean sbp", required=False
    )


class Kernel(r8.Enum, namespace="hosts_test"):
    @final
    class Linear(r8.Variant): ...

    @final
    class Rbf(r8.Variant):
        gamma: float = r8.type_double(exclusive_min=0)

    Held = GBM
    type Value = Linear | Rbf | GBM


class Fit(r8.Struct, namespace="hosts_test"):
    kernels: r8.Vec[Kernel.Value] = r8.type_vec(Kernel)


class Study(r8.Struct, namespace="hosts_test"):
    visits: Visits
    earlier: Visits | None = r8.field(default=None)
    parts: r8.Vec[Visits] = r8.type_vec(Visits)


class Patients(r8.Table, namespace="hosts_test"):
    arm: r8.Categorical = r8.column(r8.type_factor(["placebo", "drug"]))
    stage: r8.Ordinal = r8.column(r8.type_factor(["I", "II", "III"], ordered=True))


def problem(text: str) -> tuple[list[str], list[str]]:
    """The codes of the message `text`, and what each problem expected."""
    return re.findall(r"\[(\w+)\]", text), re.findall(r"Expected: (.*)", text)


@pytest.mark.skipif(
    not (LIBRARY and shutil.which("Rscript")),
    reason="needs the R package R8 in the library that R8_R_LIBRARY names",
)
def test_both_hosts_hold_one_declaration(tmp_path: Path) -> None:
    gbm = GBM(n_trees=500, learning_rate=0.1, weights=[0.5, 1.0])
    visits = Visits(
        patient=["a", "b"], start=[0.0, 1.5], end=[2.0, 4.0], mean_sbp=[120, 130]
    )
    fit = Fit(kernels=[Kernel.Linear(), Kernel.Rbf(gamma=0.5), gbm])
    study = Study(visits=visits, parts=[visits, visits])
    patients = Patients(
        arm=r8.Categorical(["drug", "placebo"], levels=["placebo", "drug"]),
        stage=r8.Ordinal(["III", "I"], levels=["I", "II", "III"]),
    )
    r8.write(patients, tmp_path / "python_patients.r8d")
    r8.write(study, tmp_path / "python_study.r8d")
    r8.write(gbm, tmp_path / "python_gbm.r8d")
    r8.write(visits, tmp_path / "python_visits.r8d")
    r8.write(fit, tmp_path / "python_fit.r8d")
    kinds: dict[str, tuple[Any, Any]] = {
        "gbm": (GBM, gbm),
        "visits": (Visits, visits),
        "fit": (Fit, fit),
        "study": (Study, study),
        "patients": (Patients, patients),
    }
    for name, (_, x) in kinds.items():
        text = r8.to_json(x, declarations=True)
        (tmp_path / f"python_{name}.json").write_text(text, encoding="utf-8")
    script = Path(__file__).with_name("hosts.R")
    run = subprocess.run(
        ["Rscript", "--vanilla", str(script), str(tmp_path)],
        env=os.environ | {"R_LIBS": LIBRARY},
        capture_output=True,
        text=True,
        timeout=120,
        check=False,
    )
    assert run.returncode == 0, run.stderr

    def lines(name: str) -> list[str]:
        return (tmp_path / name).read_text(encoding="utf-8").splitlines()

    assert lines("equal.txt") == ["TRUE"] * 5
    said = "\n".join(lines("messages.txt"))
    assert "not registered" not in said and "another declaration" not in said
    hashes = [_core.content_hash(x) for x in (gbm, visits, fit, study, patients)]
    assert lines("hashes.txt") == hashes

    # A value is of a class of this module where R declared the type alike.
    x, y = r8.read(tmp_path / "r_gbm.r8d"), r8.read(tmp_path / "r_visits.r8d")
    assert type(x) is GBM and x == gbm
    assert type(y) is Visits and y == visits
    z = r8.read(tmp_path / "r_fit.r8d")
    assert type(z) is Fit and z == fit
    held = r8.read(tmp_path / "r_study.r8d")
    assert type(held) is Study and type(held.visits) is Visits and held == study
    p = r8.read(tmp_path / "r_patients.r8d")
    assert type(p) is Patients and p == patients
    assert list(p[Patients.arm]) == ["drug", "placebo"]
    assert max(p[Patients.stage]) == "III" and p[Patients.stage].levels[0] == "I"

    # Each host reads the documents of the other, and writes the same text.
    assert lines("json_equal.txt") == ["TRUE"] * 5
    for name, (of, x) in kinds.items():
        (text,) = lines(f"r_{name}.json")
        assert text == r8.to_json(x) and r8.from_json(of, text) == x
        (schema, declared) = (tmp_path / f"r_{name}{end}" for end in (".schema", ".ir"))
        assert schema.read_text(encoding="utf-8").strip() == r8.to_json_schema(of)
        assert declared.read_text(encoding="utf-8").strip() == r8.to_json(of)

    with pytest.raises(r8.ValidationError) as e:
        GBM(n_trees=0, learning_rate=0.1, weights=[1.0])
    in_r = "\n".join(lines("refused.txt"))
    assert problem(in_r) == problem(str(e.value))
    assert "below_min" in problem(in_r)[0]
