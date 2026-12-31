"""Strict-xfail records of two OTS state defects (docs/upstream-ots-reports.md).

Each test asserts what the official form gives; it xfails while OTS departs
from it and fails the build once a release corrects it, so the fix must retire
the record. Expected values are derived by hand from the cited instructions,
with the arithmetic beside each case; neither backend produced them.
"""

import pytest

from tests.fixtures.ots_reference import evaluate_return

pytestmark = pytest.mark.requires_ots

WHOLE_DOLLAR_HALF = 0.5
OTS_PRINT_PRECISION = 0.05


@pytest.mark.xfail(
    strict=True,
    reason=(
        "OH-OTS-2025-EXEMPTION-750K: OTS OH_IT1040 2025 grants $1,900 per "
        "exemption at Ohio MAGI of $750,000 or more; docs/upstream-ots-reports.md "
        "report 25"
    ),
)
def test_ots_ohio_2025_allows_no_exemption_at_750000():
    """2025 IT 1040, Single, $750,000 of wages, one exemption, no business income.

    Line 4 table (2025 IT 1040 booklet, PDF p. 16): "$750,000 or greater ... $0", so line 4 = 0
    and line 5 = $750,000. Nonbusiness tax (brackets, PDF p. 18): $2,394.32 plus
    3.125% of the excess over $100,000 = 2,394.32 + 0.03125 x 650,000 =
    22,706.82, entered as $22,707. No Schedule of Credits line applies (the $20
    exemption credit needs MAGI less exemptions under $30,000).
    """
    result = evaluate_return(
        year=2025, state="OH", filing_status="Single", w2_income=750_000, backend="ots"
    )
    assert result.state_taxable_income == 750_000
    assert abs(result.state_total_tax - 22_706.82) <= WHOLE_DOLLAR_HALF


@pytest.mark.requires_ots_reference
def test_ots_ohio_2025_exemption_below_750000_is_unchanged():
    """$749,999 is in the $80,001 - $749,999 row: $1,900, so line 5 = $748,099."""
    result = evaluate_return(
        year=2025, state="OH", filing_status="Single", w2_income=749_999, backend="ots"
    )
    assert result.state_taxable_income == 748_099


# Form 760 Tax Rate Schedule (2023-2025 instructions, p. 34): "Not over $3,000"
# 2%; over $3,000 but not over $5,000, 3%; over $5,000 but not over $17,000, 5%;
# over $17,000, 5.75%. Filing Status 1 wages put line 15 on each knot: wages =
# knot + standard deduction ($8,000 in 2023, $8,500 in 2024, $8,750 in 2025) +
# one $930 exemption. Every wage figure is above the $11,950 filing threshold.
VA_STANDARD_DEDUCTION = {2023: 8_000, 2024: 8_500, 2025: 8_750}
VA_EXEMPTION = 930
VA_KNOTS = {3_000: 2.0, 5_000: 3.0, 17_000: 5.0}
VA_CASES = [
    pytest.param(year, knot, rate, id=f"{year}-{knot}")
    for year in VA_STANDARD_DEDUCTION
    for knot, rate in VA_KNOTS.items()
    if knot + VA_STANDARD_DEDUCTION[year] + VA_EXEMPTION > 11_950
]


@pytest.mark.xfail(
    strict=True,
    reason=(
        "VA-OTS-BRACKET-AT-KNOT: OTS VA_760 Report_bracket_info tests `<` where "
        "the schedule's rows end at 'not over'; docs/upstream-ots-reports.md "
        "report 26"
    ),
)
@pytest.mark.parametrize(("year", "knot", "rate"), VA_CASES)
def test_ots_virginia_bracket_at_a_schedule_knot(year, knot, rate):
    """Taxable income on a knot is reported in the schedule row it ends."""
    wages = knot + VA_STANDARD_DEDUCTION[year] + VA_EXEMPTION
    result = evaluate_return(
        year=year, state="VA", filing_status="Single", w2_income=wages, backend="ots"
    )
    assert result.state_taxable_income == knot
    assert result.state_tax_bracket == pytest.approx(rate, abs=OTS_PRINT_PRECISION)


@pytest.mark.parametrize(
    ("year", "wages", "reported"),
    [(2025, 750_000, True), (2025, 749_999, False), (2024, 900_000, False)],
)
def test_ots_ohio_reports_the_2025_exemption_it_allows_at_750000(year, wages, reported):
    """Reported where the income inputs can put Ohio MAGI at $750,000 or more."""
    result = evaluate_return(
        year=year, state="OH", filing_status="Single", w2_income=wages, backend="ots"
    )
    ids = {record.id for record in result.assumptions}
    assert ("oh.ots.exemption.allowed_at_750000" in ids) is reported
