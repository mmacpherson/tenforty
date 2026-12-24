"""OTS state filing statuses a federal filer lowers to on PA-40 and Form 760.

Neither state form has a head-of-household or qualifying surviving spouse
status (tenforty-r91.9):

- PA-40 IN, Filing Status, 2023-2025: "(S) Single. You must file as single if
  on Dec. 31 ... 1. You were not married". PA_40 used to exit non-zero on
  Head_of_House (a bare OTSError).
- Form 760 instructions, Filing Status, p. 8, 2023-2025: "Fill in the Head of
  Household oval if your filing status is Single and you checked the Head of
  Household box on your federal return"; https://www.tax.virginia.gov/filing-status:
  federal Single, Head of Household and Qualifying Widow(er) "must use Filing
  Status 1". VA_760 used to be refused (ValueError) for both.

Expected values are derived by hand from those instructions, never from either
backend; the arithmetic is beside each case.
"""

import pytest

from tenforty.models import UnsupportedInputError
from tests.fixtures.ots_reference import evaluate_return

pytestmark = pytest.mark.requires_ots

LOWERED_STATUSES = ("Head_of_House", "Widow(er)")
WAGES = 80_000

# PA-40 line 12 = line 11 x 3.07% (PA-40 IN 2023-2025, line 12: "Multiply Line
# 11 by 3.07 percent (0.0307)"); wages only, so line 11 = $80,000 and line 12 =
# $2,456.00. Status prices nothing on line 12.
PA_TAX = 2_456.0

# Form 760, Filing Status 1, wages only (VAGI = FAGI = $80,000), one $930
# personal exemption, standard deduction from the line 11 instructions:
#   2023: $8,000 -> line 15 = 80,000 - 8,000 - 930 = 71,070;
#         720 + 5.75% x (71,070 - 17,000) = 720 + 3,109.025 = 3,829.025
#   2024: $8,500 -> 70,570; 720 + 0.0575 x 53,570 = 3,800.275
#   2025: $8,750 -> 70,320; 720 + 0.0575 x 53,320 = 3,785.90
# Rate schedule rows: "over $17,000 ... $720 + 5.75%" (Tax Rate Schedule, p. 34
# 2024). The form rounds tax to the dollar ("should be rounded", same page);
# OTS keeps cents, so the bound is the half dollar that rounding allows.
VA_CASES = {
    2023: (71_070, 3_829.025),
    2024: (70_570, 3_800.275),
    2025: (70_320, 3_785.90),
}
WHOLE_DOLLAR_HALF = 0.5


@pytest.mark.parametrize("status", LOWERED_STATUSES)
@pytest.mark.parametrize("year", [2023, 2024, 2025])
def test_pa_federal_hoh_and_qss_file_single(year, status):
    """PA-40 line 12 is 3.07% of line 11 under the Single status."""
    result = evaluate_return(
        year=year, state="PA", filing_status=status, w2_income=WAGES, backend="ots"
    )
    assert result.state_taxable_income == WAGES
    assert result.state_total_tax == PA_TAX


@pytest.mark.parametrize("status", LOWERED_STATUSES)
@pytest.mark.parametrize("year", [2023, 2024, 2025])
def test_va_federal_hoh_and_qss_use_filing_status_1(year, status):
    """Form 760 lines 15 and 16 are Filing Status 1's."""
    taxable_income, schedule_tax = VA_CASES[year]
    result = evaluate_return(
        year=year, state="VA", filing_status=status, w2_income=WAGES, backend="ots"
    )
    assert result.state_taxable_income == taxable_income
    assert abs(result.state_total_tax - schedule_tax) <= WHOLE_DOLLAR_HALF


@pytest.mark.parametrize(
    ("state", "status"),
    [(state, status) for state in ("PA", "VA") for status in LOWERED_STATUSES],
)
@pytest.mark.parametrize("year", [2023, 2024, 2025])
def test_lowered_status_prices_the_state_return_as_single(year, state, status):
    """Every state line equals the Single return's; the federal return keeps its status."""
    single, lowered = (
        evaluate_return(
            year=year,
            state=state,
            filing_status=filing_status,
            w2_income=WAGES,
            backend="ots",
        )
        for filing_status in ("Single", status)
    )
    for field in (
        "state_adjusted_gross_income",
        "state_taxable_income",
        "state_total_tax",
        "state_tax_bracket",
    ):
        assert getattr(lowered, field) == getattr(single, field), field


@pytest.mark.parametrize("year", [2023, 2024, 2025])
def test_ma_widow_is_refused_with_what_to_pass(year):
    """Form 1 has no qualifying surviving spouse status; Single and HoH price differently."""
    with pytest.raises(UnsupportedInputError, match="Single or Head_of_House"):
        evaluate_return(
            year=year,
            state="MA",
            filing_status="Widow(er)",
            w2_income=WAGES,
            backend="ots",
        )
