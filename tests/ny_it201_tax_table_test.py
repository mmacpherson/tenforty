"""New York IT-201 line 39 against every published New York State Tax Table row.

IT-201-I "How to calculate your New York State tax" (2024 and 2025): with New
York AGI (line 33) of $107,650 or less, taxable income (line 38) under $65,000
uses the NYS tax table and $65,000 or more the rate schedule; AGI above
$107,650 uses the tax computation worksheets (tenforty-tj2.20, tenforty-b72.4).

Expected amounts come only from the Department's published tables, parsed by
scripts/parse_ny_tax_table.py into tests/fixtures/ny_tax_table (each CSV header
records the source URL, SHA-256 and retrieval date). Rows are half-open ("at
least ... but less than"); column 1 serves Single and Married filing
separately, column 2 Married filing jointly and the qualifying surviving
spouse, column 3 Head of household.

Taxable income is steered onto each point exactly: federal wages are $100,000,
the standard deduction applies, and a New York "other subtraction" (line 31)
brings line 38 to the target, keeping New York AGI under $107,650. Every case
asserts taxable income first.
"""

import csv
from functools import cache
from pathlib import Path

import pytest

pytest.importorskip("tenforty.graphlib")

from tenforty.backends.graph import _load_resolved_graph
from tenforty.graphlib import FilingStatus, Runtime

pytestmark = pytest.mark.requires_graph

FIXTURES = Path(__file__).parent / "fixtures" / "ny_tax_table"
YEARS = (2024, 2025)
EXPECTED_ROWS = 1302
TABLE_CEILING = 65_000
FEDERAL_WAGES = 100_000
COLUMN = {
    "single": "single_or_mfs",
    "married_separate": "single_or_mfs",
    "married_joint": "mfj_or_qss",
    "qualifying_widow": "mfj_or_qss",
    "head_of_household": "head_of_household",
}

WAGES = "us_1040_L1a_wages"
SUBTRACTION = "ny_it201_L31_ny_sub_other"
STANDARD_DEDUCTION = "ny_it201_StdDed"
NY_AGI = "ny_it201_L33_ny_agi"
TAXABLE_INCOME = "ny_it201_L37_ny_taxable_income"
TAX = "ny_it201_L39_ny_bracket_tax"


@cache
def _rows(year):
    lines = (
        (FIXTURES / f"ny_tax_table_{year}.csv").read_text(encoding="utf-8").splitlines()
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
    assert runtime.eval(NY_AGI) <= 107_650
    return runtime.eval(TAX)


@pytest.mark.parametrize("year", YEARS)
def test_fixture_is_the_whole_table(year):
    """The parsed table covers 0 to 65,000 in contiguous half-open rows."""
    rows = _rows(year)
    assert len(rows) == EXPECTED_ROWS
    assert rows[0]["at_least"] == 0
    assert rows[-1]["less_than"] == TABLE_CEILING
    assert all(
        rows[i]["less_than"] == rows[i + 1]["at_least"] for i in range(len(rows) - 1)
    )


@pytest.mark.parametrize("status", sorted(COLUMN))
@pytest.mark.parametrize("year", YEARS)
def test_every_published_row(year, status):
    """Each row's first, middle and last whole dollar price at the printed amount."""
    mismatches = []
    for row in _rows(year):
        low, high, tax = row["at_least"], row["less_than"], row[COLUMN[status]]
        for point in sorted({low, (low + high) // 2, high - 1}):
            actual = _tax_at(year, status, point)
            if actual != tax:
                mismatches.append((low, high, point, tax, actual))
    assert not mismatches, mismatches[:10]


@pytest.mark.parametrize("year", YEARS)
def test_published_table_example(year):
    """The table page's worked example: joint, line 38 of $38,275, tax $1,773."""
    assert _tax_at(year, "married_joint", 38_275) == 1_773
