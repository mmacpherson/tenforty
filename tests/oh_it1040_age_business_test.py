"""Ohio senior citizen credit and Business Income Deduction.

Values: docs/validation/derivations/oh-2024-2025-age-65.md and
oh-2024-2025-business-income.md (independent derivations).
"""

import pytest

from tenforty import evaluate_return
from tenforty.models import UnsupportedInputError
from tenforty.state_facts import OH

pytestmark = pytest.mark.requires_graph

AGE_CASES = [
    pytest.param(2024, "Single", 40_000, True, False, 37_600, 628, id="A-2024"),
    pytest.param(2025, "Single", 40_000, True, False, 37_600, 610, id="A-2025"),
    pytest.param(2024, "Single", 101_899, True, False, 99_999, 2_344, id="B-2024"),
    pytest.param(2025, "Single", 101_899, True, False, 99_999, 2_326, id="B-2025"),
    pytest.param(2024, "Single", 102_000, True, False, 100_100, 2_398, id="C-2024"),
    pytest.param(2025, "Single", 102_000, True, False, 100_100, 2_397, id="C-2025"),
    pytest.param(2024, "Married/Joint", 70_000, True, True, 65_700, 1_261, id="D-2024"),
    pytest.param(2025, "Married/Joint", 70_000, True, True, 65_700, 1_244, id="D-2025"),
    pytest.param(
        2024, "Married/Joint", 70_000, False, True, 65_700, 1_261, id="E-2024"
    ),
    pytest.param(
        2025, "Married/Joint", 70_000, False, True, 65_700, 1_244, id="E-2025"
    ),
    pytest.param(2024, "Married/Sep", 40_000, True, False, 37_600, 628, id="F-2024"),
    pytest.param(2025, "Married/Sep", 40_000, True, False, 37_600, 610, id="F-2025"),
    pytest.param(2024, "Married/Joint", 20_000, True, True, 15_200, 0, id="G-2024"),
    pytest.param(2025, "Married/Joint", 20_000, True, True, 15_200, 0, id="G-2025"),
    pytest.param(2024, "Married/Joint", 31_000, True, True, 26_200, 234, id="H-2024"),
    pytest.param(2025, "Married/Joint", 31_000, True, True, 26_200, 218, id="H-2025"),
]

BUSINESS_CASES = [
    pytest.param(2024, "Single", 30_000, 20_000, 28_587, 26_437, 371, id="B1-2024"),
    pytest.param(2025, "Single", 30_000, 20_000, 28_587, 26_437, 353, id="B1-2025"),
    pytest.param(
        2024, "Married/Sep", 30_000, 20_000, 28_587, 26_437, 371, id="B2-2024"
    ),
    pytest.param(
        2025, "Married/Sep", 30_000, 20_000, 28_587, 26_437, 353, id="B2-2025"
    ),
    pytest.param(2024, "Single", 30_000, 300_000, 67_390, 65_490, 1_500, id="B3-2024"),
    pytest.param(2025, "Single", 30_000, 300_000, 66_925, 65_025, 1_500, id="B3-2025"),
    pytest.param(
        2024, "Married/Sep", 30_000, 300_000, 192_390, 190_490, 5_250, id="B4-2024"
    ),
    pytest.param(
        2025, "Married/Sep", 30_000, 300_000, 191_925, 190_025, 5_250, id="B4-2025"
    ),
    pytest.param(
        2024, "Married/Joint", 30_000, 300_000, 67_390, 63_590, 1_500, id="B5-2024"
    ),
    pytest.param(
        2025, "Married/Joint", 30_000, 300_000, 66_925, 63_125, 1_500, id="B5-2025"
    ),
    pytest.param(2024, "Single", 0, 250_000, 0, 0, 0, id="B6-2024"),
    pytest.param(2025, "Single", 0, 250_000, 0, 0, 0, id="B6-2025"),
    pytest.param(2024, "Single", 60_000, -10_000, 50_000, 47_850, 960, id="B7-2024"),
    pytest.param(2025, "Single", 60_000, -10_000, 50_000, 47_850, 942, id="B7-2025"),
    pytest.param(2024, "Single", 0, 40_000, 0, 0, 0, id="B8-2024"),
    pytest.param(2025, "Single", 0, 40_000, 0, 0, 0, id="B8-2025"),
]


def _oh(year, status, **inputs):
    facts = dict(inputs.pop("facts", {}))
    if status == "Married/Joint":
        facts.setdefault(
            "spouses_both_have_qualifying_income", inputs.pop("both", False)
        )
    inputs.pop("both", None)
    return evaluate_return(
        year=year,
        state="OH",
        filing_status=status,
        backend="graph",
        state_facts=OH(**facts) if facts else None,
        **inputs,
    )


@pytest.mark.parametrize("year,status,wages,filer,spouse,base,tax", AGE_CASES)
def test_senior_citizen_credit(year, status, wages, filer, spouse, base, tax):
    """$50 per return for 65+ with MAGI less exemptions under $100,000."""
    result = _oh(
        year,
        status,
        w2_income=wages,
        filer_65_or_older=filer,
        spouse_65_or_older=spouse,
        both=True,
    )
    assert result.state_taxable_income == base
    assert result.state_total_tax == tax


@pytest.mark.parametrize("year,status,wages,profit,agi,base,tax", BUSINESS_CASES)
def test_business_income_deduction(year, status, wages, profit, agi, base, tax):
    """Schedule C profit is deducted up to the limit and taxed at 3% above it.

    Whole-dollar half-SE-tax rounding before Schedule SE line 12 is added may
    move AGI and the base by $1 on the large-profit cases; tax does not move.
    """
    result = _oh(year, status, w2_income=wages, self_employment_income=profit)
    if status == "Married/Joint":
        # A joint return does not say whose wages w2_income is, so Schedule SE
        # line 8a stays zero (TaxReturnInput.schedule_se_ss_wages) and half the
        # SE tax is 1,860 (12.4% x 30,000 / 2) above the record's one-earner
        # figure. Line 6 stays 50,000, so the tax is unchanged.
        agi -= 1_860
        base -= 1_860
    assert result.state_adjusted_gross_income == pytest.approx(agi, abs=1)
    assert result.state_taxable_income == pytest.approx(base, abs=1)
    assert result.state_total_tax == tax


@pytest.mark.parametrize("year", [2024, 2025])
def test_rental_income_requires_the_business_income_fact(year):
    """Rent is business income only when renting is a trade or business."""
    with pytest.raises(UnsupportedInputError, match="trade or business"):
        _oh(year, "Single", w2_income=50_000, rental_income=10_000)


@pytest.mark.parametrize("year", [2024, 2025])
def test_explicit_zero_keeps_rent_nonbusiness(year):
    """Line 10 is zero: AGI 60,000 keeps the rent and line 13 deducts nothing."""
    result = _oh(
        year,
        "Single",
        w2_income=50_000,
        rental_income=10_000,
        facts={"other_business_income": 0},
    )
    assert result.state_adjusted_gross_income == 60_000


@pytest.mark.parametrize("year", [2024, 2025])
def test_business_rent_is_deducted(year):
    """Line 10 = 10,000; lines 11 and 13 = 10,000; line 3 AGI = 50,000."""
    result = _oh(
        year,
        "Single",
        w2_income=50_000,
        rental_income=10_000,
        facts={"other_business_income": 10_000},
    )
    assert result.state_adjusted_gross_income == 50_000


@pytest.mark.parametrize("year", [2024, 2025])
def test_a_business_loss_nets_against_schedule_c(year):
    """Line 10 = 20,000 - 5,000 = 15,000, so line 13 deducts 15,000.

    The same AGI without the loss on the schedule deducts 20,000, so line 3 is
    exactly $5,000 higher with it.
    """
    common = dict(w2_income=30_000, self_employment_income=20_000, rental_income=-5_000)
    netted = _oh(year, "Single", facts={"other_business_income": -5_000}, **common)
    apart = _oh(year, "Single", facts={"other_business_income": 0}, **common)
    difference = netted.state_adjusted_gross_income - apart.state_adjusted_gross_income
    assert difference == 5_000


@pytest.mark.parametrize("year", [2024, 2025])
def test_schedule_1_income_without_the_fact_is_reported(year):
    """The convention is visible in assumptions."""
    result = _oh(year, "Single", w2_income=50_000, schedule_1_income=4_000)
    assert "oh.it_1040.other_business_income" in [a.id for a in result.assumptions]
