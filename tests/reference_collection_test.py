"""Which tests an installed wheel's ``--without-ots-reference`` run deselects.

The decision is per test and per parametrized case: only a case that runs OTS
for a year the package does not ship (2024 or later) is deselected. A test that
computes OTS's shipped years stays in the wheel's run, even in a module that
uses the reference elsewhere.
"""

import subprocess
import sys
from pathlib import Path

import pytest

from tests.fixtures.reference_collection_probe import COLLECTED, PREFIX

ROOT = Path(__file__).resolve().parent.parent

EXPLICIT = "tests/explicit_ots_graph_only_test.py::"
CHILD = "tests/child_tax_credit_test.py::"
NY = "tests/ots_ny_worksheet_exit_test.py::"
SHIPPED_YEAR_TESTS = [
    *(
        f"{EXPLICIT}test_explicit_ots_computes_the_years_it_ships[{year}]"
        for year in range(2018, 2024)
    ),
    EXPLICIT
    + "test_ots_backend_evaluate_refuses_graph_only_years_and_computes_its_own",
    *(
        f"{CHILD}test_ots_applies_no_federal_credit_before_2023[{year}]"
        for year in range(2018, 2023)
    ),
    CHILD + "test_ots_2023_applies_the_credit",
    NY + "test_2021_worksheet_intervals_end_where_ots_and_the_form_part",
    NY + "test_ots_computes_worksheets_10_and_11_with_the_refusal_lifted[ws4-2021]",
    NY + "test_ots_computes_worksheets_10_and_11_with_the_refusal_lifted[ws14-2021]",
]
REFERENCE_YEAR_TESTS = [
    CHILD + "test_federal_total_tax_matches_derivation[s1a-2024-0kids-ots]",
    "tests/regression_test.py::test_ots_baseline[FED-2024-Single-50000]",
    NY + "test_ots_computes_worksheets_10_and_11_with_the_refusal_lifted[ws10-2024]",
]
GRAPH_CASES_OF_REFERENCE_TESTS = [
    CHILD + "test_federal_total_tax_matches_derivation[s1a-2024-0kids-graph]",
]


@pytest.fixture(scope="module")
def collection() -> tuple[set[str], set[str]]:
    """Collect the probed modules; return every node id and the reference ones."""
    files = sorted(
        {
            node.split("::")[0]
            for node in SHIPPED_YEAR_TESTS
            + REFERENCE_YEAR_TESTS
            + GRAPH_CASES_OF_REFERENCE_TESTS
        }
    )
    run = subprocess.run(
        [
            sys.executable,
            "-m",
            "pytest",
            "--collect-only",
            "-q",
            "-s",
            "-p",
            "no:cacheprovider",
            "-p",
            "no:xdist",
            "-p",
            "tests.fixtures.reference_collection_probe",
            *files,
        ],
        cwd=ROOT,
        capture_output=True,
        text=True,
        check=False,
    )
    assert run.returncode == 0, run.stdout + run.stderr
    lines = run.stdout.splitlines()
    collected = {
        line.removeprefix(COLLECTED) for line in lines if line.startswith(COLLECTED)
    }
    reference = {line.removeprefix(PREFIX) for line in lines if line.startswith(PREFIX)}
    return collected, reference


@pytest.mark.parametrize("node", SHIPPED_YEAR_TESTS)
def test_a_shipped_year_test_runs_on_the_wheel(collection, node):
    """OTS tests for 2018-2023 are never deselected from an installed wheel's run."""
    collected, reference = collection
    assert node in collected
    assert node not in reference


@pytest.mark.parametrize("node", REFERENCE_YEAR_TESTS)
def test_a_reference_year_case_is_deselected(collection, node):
    """An OTS case for 2024 or later needs the reference, so the wheel drops it."""
    collected, reference = collection
    assert node in collected
    assert node in reference


@pytest.mark.parametrize("node", GRAPH_CASES_OF_REFERENCE_TESTS)
def test_the_graph_case_of_a_reference_test_runs_on_the_wheel(collection, node):
    """A reference-year test's graph case does not need the reference."""
    collected, reference = collection
    assert node in collected
    assert node not in reference
