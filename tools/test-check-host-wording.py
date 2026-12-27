#!/usr/bin/env python3
"""Tests of tools/check-host-wording.py: which allowances rise above their
committed floor without a raise note, the totals that have an allowance, and
the codes that it reads from the catalog. Run from the repository root; the recipe
`check-host-wording` of the justfile runs it first.
"""

import importlib.util
import sys
from pathlib import Path

spec = importlib.util.spec_from_file_location(
    "check_host_wording", Path(__file__).with_name("check-host-wording.py")
)
assert spec is not None and spec.loader is not None
guard = importlib.util.module_from_spec(spec)
spec.loader.exec_module(guard)

NOTE = "# raised 2026-12-12: A reason"


def keys(
    allow: dict[str, int], notes: dict[str, str], floor: dict[str, int]
) -> list[str]:
    return [k for k, _, _ in guard.unraised(allow, notes, floor)]


def main() -> int:
    floor = {
        "host:r/R:codes": 100,
        "host:r/R:wording": 10,
        "host:r/R:descriptions": 5,
        "r/R/a.R": 4,
        "r/R/a.R:descriptions": 5,
        "list:r/tests/testthat/conditions-without-code.tsv": 3,
    }
    held = dict(floor)
    cases = [
        # Every allowance at its floor.
        (held, {}, []),
        # A key above its floor needs a note.
        ({**held, "r/R/a.R": 5}, {}, ["r/R/a.R"]),
        ({**held, "r/R/a.R": 5}, {"r/R/a.R": NOTE}, []),
        # A raised total of codes leaves a new key of descriptions free while
        # the total of descriptions holds.
        (
            {**held, "host:r/R:codes": 120, "r/R/b.R:descriptions": 2},
            {"host:r/R:codes": NOTE},
            [],
        ),
        # A new key of descriptions under a raised total of descriptions
        # needs a note of its own.
        (
            {**held, "host:r/R:descriptions": 7, "r/R/b.R:descriptions": 2},
            {"host:r/R:descriptions": NOTE},
            ["r/R/b.R:descriptions"],
        ),
        # A new key of wording, a file moved, is free while wording holds.
        ({**held, "r/R/b.R": 3}, {}, []),
        (
            {**held, "r/R/b.R": 3, "host:r/R:wording": 13},
            {"host:r/R:wording": NOTE},
            ["r/R/b.R"],
        ),
        # A new total takes 0 freely and a raise above it.
        ({**held, "host:r/src:descriptions": 0}, {}, []),
        ({**held, "host:r/src:descriptions": 2}, {}, ["host:r/src:descriptions"]),
        # A list without a floor takes its first allowance; one with a floor
        # only falls.
        ({**held, "list:python/tests/conditions-without-code.tsv": 4}, {}, []),
        (
            {**held, "list:r/tests/testthat/conditions-without-code.tsv": 4},
            {},
            ["list:r/tests/testthat/conditions-without-code.tsv"],
        ),
        # Before the first committed version, every allowance is a first one.
        ({**held, "r/R/a.R": 50}, {}, []),
    ]
    failed = 0
    for i, (allow, notes, want) in enumerate(cases):
        got = keys(allow, notes, {} if i == len(cases) - 1 else floor)
        if got != want:
            print(f"test-check-host-wording: case {i + 1} gives {got}, not {want}")
            failed += 1
    # A host's lines of code have no allowance.
    totals = guard.keys_of({}, {"r/R": guard.Count(lines=9)})
    if "host:r/R:codes" not in totals or "host:r/R:lines" in totals:
        print(f"test-check-host-wording: the totals are {sorted(totals)}")
        failed += 1
    # The catalog's entries, on one line and wrapped by rustfmt.
    catalog = """
    record("calcs_none", Declaration, Severity::Error),
    record("rule_rows_rewritten", Rule, Severity::Info),
    record("unknown_item", Dispatch, Severity::Error),
    record(
        "compiled_impl_trait_unregistered",
        Declaration,
        Severity::Error,
    ),
    record("text_roles_dropped", Text, Severity::Warning),
"""
    want_codes = {
        "calcs_none",
        "rule_rows_rewritten",
        "info_rule_rows_rewritten",
        "unknown_item",
        "compiled_impl_trait_unregistered",
        "text_roles_dropped",
        "warn_text_roles_dropped",
    }
    got_codes = guard.catalog_codes(catalog)
    if got_codes != want_codes:
        print(f"test-check-host-wording: the catalog's codes are {sorted(got_codes)}")
        failed += 1
    # The closings that R passes to a record count; the default and the
    # argument passed on do not.
    closings = [
        ('    closing = res[["suggestions"]],', True),
        ('    closing = c(res[["suggestions"]], hints),', True),
        ("  closing = NULL,", False),
        ("    closing = closing,", False),
        ("    closings = x,", False),
    ]
    for line, want in closings:
        got = bool(guard.CLOSING.search(line))
        if got != want:
            print(f"test-check-host-wording: the line {line!r} gives {got}, not {want}")
            failed += 1
    # A `raise` of Python that passes on the error being handled words nothing.
    raises = [
        ('    raise ValueError("")', True),
        ("    raise error from None", True),
        ("    raise", False),
        ("    raise  ", False),
    ]
    for line, want in raises:
        got = bool(guard.RAISE["python"].search(line))
        if got != want:
            print(f"test-check-host-wording: the line {line!r} gives {got}, not {want}")
            failed += 1
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
