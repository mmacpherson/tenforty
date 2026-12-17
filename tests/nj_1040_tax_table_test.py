"""NJ-1040 line 43 against every published New Jersey Tax Table row.

Line 43 (2024 and 2025 instructions, printed p. 31): "If the income on line 42
is less than $100,000, use the Tax Table on page 54. Otherwise, calculate the
tax by using the Tax Rate Schedules on page 63." Column "1 or 3" serves Single
and MFS, column "2, 4, or 5" MFJ, HoH and QW.

Expected amounts come only from the NJ Division of Taxation booklets, parsed
by scripts/parse_nj_tax_table.py into tests/fixtures/nj_tax_table (each CSV
header records the source URL, SHA-256 and retrieval date). Rows are
"At least / But less than" and line 42 may carry cents (whole-dollar rounding
is optional, printed p. 4), so each row is checked at its first dollar, its
midpoint and its last cent.

Taxable income is steered onto each point exactly: wages put gross income far
above the filing threshold, and the explicit total-exemption input takes up
the rest.
"""

import csv
from functools import cache
from pathlib import Path

import pytest

pytest.importorskip("tenforty.graphlib")

from tenforty.backends.graph import _load_resolved_graph
from tenforty.graphlib import FilingStatus, Runtime

pytestmark = pytest.mark.requires_graph

FIXTURES = Path(__file__).parent / "fixtures" / "nj_tax_table"
YEARS = (2024, 2025)
TABLE_CEILING = 100_000
STEERING_WAGES = 300_000

WAGES = "us_1040_L1a_wages"
STATE_WAGES = "nj_1040_L15_wages"
EXEMPTION_TOTAL = "nj_1040_L30_personal_exemptions"
TAXABLE_INCOME = "nj_1040_L42_nj_taxable_income_after_property_tax"
STATE_TAX = "nj_1040_L43_nj_tax"

COLUMN = {
    "single": "single_or_mfs",
    "married_separate": "single_or_mfs",
    "married_joint": "mfj_hoh_qw",
    "head_of_household": "mfj_hoh_qw",
    "qualifying_widow": "mfj_hoh_qw",
}

# Tax Rate Schedules, printed p. 63 of both booklets (the same in 2024 and
# 2025): Table A $75,000-$500,000 x .0637 - 2,126.25; Table B
# $80,000-$150,000 x .05525 - 2,775.00. At line 42 = $100,000.
SCHEDULE_AT_CEILING = {"single_or_mfs": 4_243.75, "mfj_hoh_qw": 2_750.00}


@cache
def _rows(year, column):
    lines = (
        (FIXTURES / f"nj_tax_table_{year}.csv").read_text(encoding="utf-8").splitlines()
    )
    return tuple(
        (int(row["at_least"]), int(row["less_than"]), int(row[column]))
        for row in csv.DictReader(line for line in lines if not line.startswith("#"))
    )


@cache
def _runtime(year, status):
    runtime = Runtime(_load_resolved_graph(year), FilingStatus.from_str(status))
    runtime.set(WAGES, STEERING_WAGES)
    runtime.set(STATE_WAGES, STEERING_WAGES)
    return runtime


def _tax_at(year, status, taxable_income):
    runtime = _runtime(year, status)
    runtime.set(EXEMPTION_TOTAL, STEERING_WAGES - taxable_income)
    assert runtime.eval(TAXABLE_INCOME) == pytest.approx(taxable_income, abs=1e-9)
    return runtime.eval(STATE_TAX)


@pytest.mark.parametrize("year", YEARS)
def test_fixture_is_the_whole_table(year):
    """The parsed table covers 0 to 100,000 in $50 rows, with no gaps or overlaps."""
    for column in set(COLUMN.values()):
        rows = _rows(year, column)
        assert len(rows) == 2000
        assert rows[0][0] == 0
        assert rows[-1][1] == TABLE_CEILING
        assert all(high - low == 50 for low, high, _ in rows)
        assert all(rows[i][1] == rows[i + 1][0] for i in range(len(rows) - 1))


@pytest.mark.parametrize("status", list(COLUMN))
@pytest.mark.parametrize("year", YEARS)
def test_every_published_row(year, status):
    """Each row's first dollar, midpoint and last cent price at the printed amount."""
    mismatches = []
    for low, high, tax in _rows(year, COLUMN[status]):
        for point in (low, low + 25, high - 0.01):
            actual = _tax_at(year, status, point)
            if actual != tax:
                mismatches.append((low, high, point, tax, actual))
    assert not mismatches, mismatches[:10]


@pytest.mark.parametrize("status", list(COLUMN))
@pytest.mark.parametrize("year", YEARS)
def test_rate_schedule_applies_at_the_ceiling(year, status):
    """At $100,000 the table ends and the printed schedule applies, to the cent."""
    column = COLUMN[status]
    assert _tax_at(year, status, TABLE_CEILING) == pytest.approx(
        SCHEDULE_AT_CEILING[column], abs=1e-9
    )
    assert _tax_at(year, status, TABLE_CEILING - 0.01) == _rows(year, column)[-1][2]
