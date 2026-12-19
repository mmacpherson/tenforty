"""OTS California: Form 540 line 62 and the Tax Table ceiling.

Line 62 is the Mental Health Services Tax (renamed the Behavioral Health
Services Tax for 2025): 1% of line 19 taxable income over $1,000,000. OTS
CA_540 reads it as an entered line and adds it into total tax (line 64; line 65
in 2020 and 2021), so tenforty computes it from line 19 and enters it
(tenforty-s48h.108). Before that fix every OTS California return over $1,000,000
of taxable income was understated by 1% of the excess.

Expected values, none produced by either backend:

- 2024 and 2025 scenario 10 is the independent derivation in
  docs/validation/derivations/ca-2024-2025.md, the same case the graph is held
  to (tests/fixtures/state_official_batch2/ca.py).
- 2020 and 2023 are derived by hand in
  docs/validation/derivations/ca-540-line-62-2020-2023.md, with the arithmetic
  repeated beside each case below.
"""

import pytest

from tenforty import evaluate_return

from .fixtures.state_official_batch2.ca import CASES as CA_OFFICIAL_CASES

pytestmark = pytest.mark.requires_ots

STATUS_NAMES = {"S": "Single", "MFJ": "Married/Joint", "HoH": "Head_of_House"}

LINE_62_CASES = [
    case for case in CA_OFFICIAL_CASES if case.case_id in ("CA-2024-s10", "CA-2025-s10")
]


def test_the_official_line_62_cases_are_present():
    """Both years of scenario 10 are found in the official fixture."""
    assert {case.case_id for case in LINE_62_CASES} == {"CA-2024-s10", "CA-2025-s10"}


@pytest.mark.parametrize("case", LINE_62_CASES, ids=lambda case: case.case_id)
def test_ots_line_64_includes_line_62_official(case):
    """OTS line 64 is one of the record's permitted outcomes for scenario 10."""
    result = evaluate_return(
        year=case.year,
        state="CA",
        filing_status=STATUS_NAMES.get(case.filing_status, case.filing_status),
        backend="ots",
        **case.inputs,
    )
    observed = (result.state_taxable_income, result.state_total_tax)
    assert observed in [tuple(map(float, outcome)) for outcome in case.outcomes]


# (year, wages, line 19, line 31 = line 48, line 62, total tax)
# 2023 (2023 Form 540 booklet): standard deduction $5,363 (p. 13); Schedule X
#   over $698,271: $67,876.49 + 12.30% (p. 75); 67,876.49 + 0.123 x 501,729 =
#   129,589.157 -> 129,589; the $144 exemption credit is fully phased out at
#   this AGI; line 62 = 1% x 200,000 = 2,000; line 64 = 131,589.
# 2020 (2020 Form 540 booklet): standard deduction $4,601 (p. 13); Schedule X
#   over $599,012: $58,227.85 + 12.30%; 58,227.85 + 0.123 x 600,988 =
#   132,149.374 -> 132,149; the $124 exemption credit is fully phased out;
#   line 62 = 2,000; line 65 = 134,149.
HAND_DERIVED = [
    (2023, 1_205_363, 1_200_000, 129_589, 2_000, 131_589),
    (2020, 1_204_601, 1_200_000, 132_149, 2_000, 134_149),
]


@pytest.mark.parametrize(
    ("year", "wages", "line_19", "line_48", "line_62", "total_tax"), HAND_DERIVED
)
def test_ots_line_64_includes_line_62_derived(
    year, wages, line_19, line_48, line_62, total_tax
):
    """OTS total tax is line 48 plus line 62 in an OTS-only year."""
    assert line_48 + line_62 == total_tax
    result = evaluate_return(
        year=year, state="CA", filing_status="Single", w2_income=wages, backend="ots"
    )
    assert result.state_taxable_income == line_19
    assert result.state_total_tax == total_tax


def test_line_62_from_line_19():
    """1% of whole-dollar line 19 over $1,000,000, rounded half up to the dollar."""
    from tenforty.core import _ca_line_62
    from tenforty.models import OTSState

    assert _ca_line_62(OTSState.CA, {"L19": 1_000_000.0}) == 0
    assert _ca_line_62(OTSState.CA, {"L19": 999_000.0}) == 0
    assert _ca_line_62(OTSState.CA, {"L19": 1_000_049.0}) == 0
    assert _ca_line_62(OTSState.CA, {"L19": 1_000_050.0}) == 1
    assert _ca_line_62(OTSState.CA, {"L19": 1_194_460.0}) == 1_945
    assert _ca_line_62(OTSState.CA, None) == 0
    assert _ca_line_62(OTSState.NY, {"L19": 2_000_000.0}) == 0


TOP_RATE = 0.123
LINE_62_RATE = 0.01
STEP = 1_000


@pytest.mark.parametrize("year", range(2018, 2026))
def test_every_ots_year_adds_line_62_above_one_million_only(year):
    """$1,000 more taxable income adds 12.3% below $1M and 13.3% above it.

    Both pairs sit in the 12.3% top bracket of every year's Schedule X, so the
    difference isolates line 62 entering the total (line 64, or line 65 in 2020
    and 2021) without any line 31 figure. Each side is rounded to the dollar.
    """

    def tax(wages):
        return evaluate_return(
            year=year,
            state="CA",
            filing_status="Single",
            w2_income=wages,
            backend="ots",
        ).state_total_tax

    below = tax(900_000 + STEP) - tax(900_000)
    above = tax(1_500_000 + STEP) - tax(1_500_000)
    assert below == pytest.approx(TOP_RATE * STEP, abs=1.0)
    assert above == pytest.approx((TOP_RATE + LINE_62_RATE) * STEP, abs=1.0)


# Form 540 line 31: "If your taxable income on line 19 is $100,000 or less, use
# the tax table" (2023-2025 booklets, p. 13 and the Tax Table header, p. 75).
# The last row, $99,951 to $100,000, Single: 2023 $5,951, 2024 $5,840, 2025
# $5,736. Line 32 exemption credit, AGI under the phase-out threshold: $144,
# $149, $153. Line 64 = row - credit.
TABLE_CEILING_CASES = [
    (2023, 105_363, 5_951 - 144),
    (2024, 105_540, 5_840 - 149),
    (2025, 105_706, 5_736 - 153),
]


@pytest.mark.xfail(
    strict=True,
    reason=(
        "CA-OTS-SCHEDULE-AT-100K: OTS CA_540 takes the Tax Table only below "
        "$100,000 of taxable income, where the form says $100,000 or less; "
        "docs/upstream-ots-reports.md report 24"
    ),
)
@pytest.mark.parametrize(("year", "wages", "total_tax"), TABLE_CEILING_CASES)
def test_ots_taxable_income_of_exactly_100000_uses_the_tax_table(
    year, wages, total_tax
):
    """Line 31 at exactly $100,000 is the last Tax Table row."""
    result = evaluate_return(
        year=year, state="CA", filing_status="Single", w2_income=wages, backend="ots"
    )
    assert result.state_taxable_income == 100_000
    assert result.state_total_tax == total_tax
