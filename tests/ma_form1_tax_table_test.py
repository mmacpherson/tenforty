"""Massachusetts Form 1 line 22 against every published tax table row.

Line 22 (2024 and 2025 instructions): "If line 21 is ... not more than
$24,000, find the proper tax by using the tax tables ... If your taxable 5.0%
income in line 21 is greater than $24,000, multiply the amount by .05." The
table prints "If your 5.0% income for the tax table is less than $10, your tax
is 0" and rows "More than / But not more than".

Expected amounts come only from the Massachusetts Income Tax Table at the 5.0%
Rate, parsed from the official instruction booklets by
scripts/parse_ma_tax_table.py into tests/fixtures/ma_tax_table (each CSV header
records the source URL, SHA-256 and page). Form entries are whole dollars
("Whole Dollar Method Required"), so each row is checked at its first, middle
and last whole dollar. Above the table the rate is checked at whole-dollar
amounts whose tax ends in exactly 50 cents, which the form rounds up.

Line 21 is steered with wages past the line 11 cap ($2,000) and the raw
lines 12-15 deduction total, on a Single return with no other income.
"""

import csv
import itertools
from functools import cache
from pathlib import Path

import pytest

pytest.importorskip("tenforty.graphlib")

from tenforty.backends.graph import _load_resolved_graph
from tenforty.graphlib import FilingStatus, Runtime

pytestmark = pytest.mark.requires_graph

FIXTURES = Path(__file__).parent / "fixtures" / "ma_tax_table"
YEARS = (2024, 2025)
TABLE_CEILING = 24_000
WAGES = 100_000
LINE_11 = 2_000
PERSONAL_EXEMPTION = 4_400


@cache
def _rows(year):
    lines = (
        (FIXTURES / f"ma_tax_table_{year}.csv").read_text(encoding="utf-8").splitlines()
    )
    rows = csv.DictReader(line for line in lines if not line.startswith("#"))
    return tuple(
        (int(row["more_than"]), int(row["not_more_than"]), int(row["tax"]))
        for row in rows
    )


@cache
def _runtime(year):
    runtime = Runtime(_load_resolved_graph(year), FilingStatus.from_str("single"))
    runtime.set("us_1040_L1a_wages", WAGES)
    return runtime


def _tax_at(year, line_21):
    runtime = _runtime(year)
    runtime.set(
        "ma_1_L16_ma_deductions", WAGES - LINE_11 - PERSONAL_EXEMPTION - line_21
    )
    assert runtime.eval("ma_1_L11_contribution_deduction") == LINE_11
    assert runtime.eval("ma_1_L21_combined_income") == line_21
    return runtime.eval("ma_1_L22_ma_base_tax")


@pytest.mark.parametrize("year", YEARS)
def test_fixture_is_the_whole_table(year):
    """The parse covers more than $9 through $24,000 with no gaps."""
    rows = _rows(year)
    assert rows[0][:2] == (9, 50)
    assert rows[-1][1] == TABLE_CEILING
    assert all(a[1] == b[0] for a, b in itertools.pairwise(rows))


@pytest.mark.parametrize("year", YEARS)
def test_every_row_at_its_first_middle_and_last_dollar(year):
    """Each printed row's tax at its first, middle and last whole dollar."""
    for more_than, not_more_than, tax in _rows(year):
        for line_21 in (more_than + 1, (more_than + not_more_than) // 2, not_more_than):
            assert _tax_at(year, line_21) == tax, (more_than, not_more_than, line_21)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("line_21", [0, 1, 9])
def test_less_than_ten_dollars_is_zero(year, line_21):
    """The printed rule: less than $10, your tax is 0."""
    assert _tax_at(year, line_21) == 0


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("line_21", [24_001, 24_010, 24_030, 50_010, 999_990])
def test_above_the_table_is_five_percent_in_whole_dollars(year, line_21):
    """Half dollars round up (24,010 x .05 = 1,200.50 -> 1,201)."""
    cents = line_21 * 5
    assert _tax_at(year, line_21) == (cents + 50) // 100
