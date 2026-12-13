#!/usr/bin/env python3
"""Tests of tools/check-host-wording.py: which allowances rise above their
committed floor without a raise note, and the codes and the entries of text
that it reads from the catalog. Run from the repository root; the recipe
`check-host-wording` of the justfile runs it first.
spec: R8/cleanup#the-guard-of-the-hosts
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

NOTE = "# raised 2026-12-12: A decision"


def keys(
    allow: dict[str, int], notes: dict[str, str], floor: dict[str, int]
) -> list[str]:
    return [k for k, _, _ in guard.unraised(allow, notes, floor)]


def main() -> int:
    floor = {
        "host:r/R:lines": 100,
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
        # A raised total of lines leaves a new key of descriptions free while
        # the total of descriptions holds.
        (
            {**held, "host:r/R:lines": 120, "r/R/b.R:descriptions": 2},
            {"host:r/R:lines": NOTE},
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
    # The catalog's entries, on one line and wrapped by rustfmt.
    catalog = """
    error("calcs_none", Declaration),
    error(
        "a_text_entry_of_a_long_code",
        Declaration,
    ),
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
        "a_text_entry_of_a_long_code",
        "unknown_item",
        "compiled_impl_trait_unregistered",
        "text_roles_dropped",
        "warn_text_roles_dropped",
    }
    got_codes = guard.catalog_codes(catalog)
    if got_codes != want_codes:
        print(f"test-check-host-wording: the catalog's codes are {sorted(got_codes)}")
        failed += 1
    if guard.text_entries(catalog) != 2:
        print(f"test-check-host-wording: {guard.text_entries(catalog)} entries of text")
        failed += 1
    return 1 if failed else 0


if __name__ == "__main__":
    sys.exit(main())
