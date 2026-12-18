"""California Form 540 line 31 against every published Tax Table row.

Booklet line 31 (2024 and 2025): "Tax Table - If your taxable income on line 19
is $100,000 or less, use the tax table"; over $100,000 the Tax Rate Schedules
apply, with Step 4 rounding the rate product to cents and the sum to the dollar
(tenforty-tj2.20, tenforty-b72.42).

Expected amounts come only from the FTB's published tables, parsed by
scripts/parse_ca_tax_table.py into tests/fixtures/ca_tax_table (each CSV header
records the source URL, SHA-256 and retrieval date). Rows are inclusive
whole-dollar ranges; column 1 serves Single and Married/RDP Filing Separately,
column 2 Married/RDP Filing Jointly and Qualifying Surviving Spouse, column 4
Head of Household.

Taxable income is steered onto each point exactly: federal wages are $400,000,
the standard deduction applies, and a Schedule CA subtraction brings line 19
to the target. Every case asserts that taxable income first.
"""

import csv
from functools import cache
from pathlib import Path

import pytest

pytest.importorskip("tenforty.graphlib")

from tenforty.backends.graph import _load_resolved_graph
from tenforty.graphlib import FilingStatus, Runtime

pytestmark = pytest.mark.requires_graph

FIXTURES = Path(__file__).parent / "fixtures" / "ca_tax_table"
YEARS = (2024, 2025)
EXPECTED_ROWS = 1001
TABLE_CEILING = 100_000
FEDERAL_WAGES = 400_000
COLUMN = {
    "single": "single_or_mfs",
    "married_separate": "single_or_mfs",
    "married_joint": "mfj_or_qss",
    "qualifying_widow": "mfj_or_qss",
    "head_of_household": "head_of_household",
}

WAGES = "us_1040_L1a_wages"
SUBTRACTION = "ca_schedule_ca_S22_24"
STANDARD_DEDUCTION = "ca_540_StdDed"
TAXABLE_INCOME = "ca_540_L19_ca_taxable_income"
TAX = "ca_540_L31_ca_bracket_tax"


@cache
def _rows(year):
    lines = (
        (FIXTURES / f"ca_tax_table_{year}.csv").read_text(encoding="utf-8").splitlines()
    )
    reader = csv.DictReader(line for line in lines if not line.startswith("#"))
    return tuple({key: int(value) for key, value in row.items()} for row in reader)


@cache
def _runtime(year, status):
    runtime = Runtime(_load_resolved_graph(year), FilingStatus.from_str(status))
    runtime.set(WAGES, FEDERAL_WAGES)
    return runtime


def _tax_at(year, status, taxable_income):
    runtime = _runtime(year, status)
    standard = runtime.eval(STANDARD_DEDUCTION)
    runtime.set(SUBTRACTION, FEDERAL_WAGES - standard - taxable_income)
    assert runtime.eval(TAXABLE_INCOME) == taxable_income
    return runtime.eval(TAX)


@pytest.mark.parametrize("year", YEARS)
def test_fixture_is_the_whole_table(year):
    """The parsed table covers 1 to 100,000 in contiguous whole-dollar rows."""
    rows = _rows(year)
    assert len(rows) == EXPECTED_ROWS
    assert rows[0]["at_least"] == 1
    assert rows[-1]["but_not_over"] == TABLE_CEILING
    assert all(
        rows[i]["but_not_over"] + 1 == rows[i + 1]["at_least"]
        for i in range(len(rows) - 1)
    )


@pytest.mark.parametrize("status", sorted(COLUMN))
@pytest.mark.parametrize("year", YEARS)
def test_every_published_row(year, status):
    """Each row's first, middle and last dollar price at the printed amount."""
    mismatches = []
    for row in _rows(year):
        low, high, tax = row["at_least"], row["but_not_over"], row[COLUMN[status]]
        for point in sorted({low, (low + high) // 2, high}):
            actual = _tax_at(year, status, point)
            if actual != tax:
                mismatches.append((low, high, point, tax, actual))
    assert not mismatches, mismatches[:10]


@pytest.mark.parametrize("status", sorted(COLUMN))
@pytest.mark.parametrize("year", YEARS)
def test_zero_taxable_income_has_no_tax(year, status):
    """Below the first row ($1 to $50 is $0) nothing is owed."""
    assert _tax_at(year, status, 0) == 0


@pytest.mark.parametrize(
    ("year", "tax"),
    [(2025, 4_768), (2024, 4_920)],
)
def test_rate_schedule_worked_example(year, tax):
    """Published worked example: Schedule Y, line 19 of $125,000.

    2025: 3,974.82 + 0.08 x 9,916 = 4,768.10, entered as 4,768; 2024:
    3,859.04 + 1,061.44 = 4,920.48, entered as 4,920 ("How to Figure Tax Using
    the Tax Rate Schedules", Steps 1-4, each year's Tax Rate Schedules page).
    """
    assert _tax_at(year, "married_joint", 125_000) == tax
