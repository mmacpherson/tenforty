"""Virginia Form 760 on the graph: age deduction, exemptions, itemizing, STA.

Expected values are independent: the blind two-model derivation archived in
docs/validation/derivations/va-760-2024-2025.md (figures used only where both
models agree) and the NJ/VA blind fixture derivation's 50/50 Spouse Tax
Adjustment illustrations (docs/validation/state-fixtures/NJ-VA-2024-2025.md,
cases 7 and 9). Sources: Virginia Form 760 instructions, 2024 and 2025,
https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf
and .../2025-760-instructions.pdf, printed pp. 8-13 and 35.
"""

import pytest

from tenforty import evaluate_return, evaluate_returns, marginal_rate
from tenforty.models import FederalItemized, UnsupportedInputError
from tenforty.state_facts import VA

pytestmark = pytest.mark.requires_graph


def _va(year, status, wages, **kwargs):
    return evaluate_return(
        year=year,
        state="VA",
        filing_status=status,
        w2_income=wages,
        backend="graph",
        **kwargs,
    )


ITEMIZED = FederalItemized(regular_tax=20_000, amt=20_000)

# (id, year, status, wages, inputs, VAGI L9, taxable L15, net tax L18)
AGREED_CASES = [
    ("S1", 2024, "Single", 55_000, {"filer_65_or_older": True}, 48_000, 37_770, 1_914),
    (
        "S2",
        2024,
        "Single",
        90_000,
        {
            "filer_65_or_older": True,
            "state_facts": VA(filer_born_on_or_before_january_1_1939=True),
        },
        78_000,
        67_770,
        3_639,
    ),
    (
        "S4",
        2025,
        "Married/Joint",
        80_000,
        {
            "filer_65_or_older": True,
            "state_facts": VA(spouse_virginia_adjusted_gross_income=30_000),
        },
        73_000,
        52_840,
        2_522,
    ),
    (
        "S5",
        2024,
        "Married/Joint",
        80_000,
        {
            "filer_65_or_older": True,
            "spouse_65_or_older": True,
            "state_facts": VA(spouse_virginia_adjusted_gross_income=20_500),
        },
        61_000,
        40_540,
        1_815,
    ),
    (
        "S7",
        2024,
        "Single",
        120_000,
        {"federal_itemized": ITEMIZED, "state_facts": VA(itemized_deductions=15_000)},
        120_000,
        104_070,
        5_727,
    ),
    (
        "S8",
        2024,
        "Single",
        120_000,
        {"federal_itemized": ITEMIZED, "state_facts": VA(itemized_deductions=7_000)},
        120_000,
        112_070,
        6_187,
    ),
    (
        "NJVA-7-5050",
        2024,
        "Married/Joint",
        100_000,
        {"state_facts": VA(spouse_virginia_adjusted_gross_income=50_000)},
        100_000,
        81_140,
        4_149,
    ),
    (
        "NJVA-9-5050",
        2025,
        "Married/Joint",
        120_000,
        {"state_facts": VA(spouse_virginia_adjusted_gross_income=60_000)},
        120_000,
        100_640,
        5_270,
    ),
]


@pytest.mark.parametrize(
    ("year", "status", "wages", "inputs", "vagi", "taxable", "tax"),
    [case[1:] for case in AGREED_CASES],
    ids=[case[0] for case in AGREED_CASES],
)
def test_independent_virginia_returns(year, status, wages, inputs, vagi, taxable, tax):
    """Lines 9, 15 and 18 match the independent derivations exactly."""
    result = _va(year, status, wages, **inputs)
    assert result.state_adjusted_gross_income == vagi
    assert result.state_taxable_income == taxable
    assert result.state_total_tax == tax


def test_s6_head_of_household_dependents():
    """S6: federal HoH files VA Filing Status 1 with three $930 Section A boxes.

    Both models agree on line 15 = 28,460; one priced line 16 in the wrong
    bracket, so line 16/18 is not an agreed figure and is not asserted here.
    """
    result = _va(2025, "Head_of_House", 40_000, num_dependents=2)
    assert result.state_taxable_income == 28_460


def test_s3_computed_spouse_tax_adjustment_brackets_the_two_derivations():
    """S3: the worksheet path below the $259 shortcut.

    The models agree through line 16 (2,654) and differ on whether STA
    worksheet lines 8, 9 and 11 are whole dollars: 197 (rounded, as every
    amount entered must be, and as line 11 copies whole-dollar line 16) or 198
    (unrounded). Either reading is accepted here; the graph rounds.
    """
    result = _va(
        2025,
        "Married/Joint",
        70_000,
        state_facts=VA(spouse_virginia_adjusted_gross_income=10_000),
    )
    assert result.state_taxable_income == 50_640
    assert result.state_total_tax in (2_456, 2_457)


def test_s9_odd_joint_taxable_income():
    """S9: both models agree on line 15 = 27,711 and line 18 = 1,153."""
    result = _va(
        2025,
        "Married/Joint",
        48_001,
        num_dependents=1,
        state_facts=VA(spouse_virginia_adjusted_gross_income=8_000),
    )
    assert result.state_taxable_income == 27_711
    assert result.state_total_tax == 1_153


@pytest.mark.parametrize("year", [2024, 2025])
def test_joint_return_requires_the_spouse_vagi(year):
    """The STA needs the spouse's VAGI; it has no default."""
    with pytest.raises(UnsupportedInputError, match="spouse_virginia_adjusted"):
        _va(year, "Married/Joint", 100_000)
    with pytest.raises(UnsupportedInputError, match="spouse_virginia_adjusted"):
        evaluate_return(
            year=year,
            state="VA",
            filing_status="Married/Joint",
            w2_income=100_000,
            backend="auto",
        )


@pytest.mark.parametrize("year", [2024, 2025])
def test_one_earner_zero_is_supplied_and_gives_no_adjustment(year):
    """Spouse VAGI 0 fails worksheet line 3 (0 - $930 <= 0): no STA."""
    one_earner = _va(
        year,
        "Married/Joint",
        100_000,
        state_facts=VA(spouse_virginia_adjusted_gross_income=0),
    )
    split = _va(
        year,
        "Married/Joint",
        100_000,
        state_facts=VA(spouse_virginia_adjusted_gross_income=50_000),
    )
    assert one_earner.state_total_tax - split.state_total_tax == 259


def test_spouse_vagi_must_be_whole_dollars():
    """Form 760 amounts are whole dollars."""
    with pytest.raises(ValueError):
        VA(spouse_virginia_adjusted_gross_income=10_000.5)


@pytest.mark.parametrize("year", [2024, 2025])
def test_married_separate_with_age_box_is_refused(year):
    """The age deduction tests joint AFAGI, which needs the spouse's income."""
    for flags in ({"filer_65_or_older": True}, {"spouse_65_or_older": True}):
        with pytest.raises(UnsupportedInputError, match="married filing separately"):
            _va(year, "Married/Sep", 50_000, allow_unvalidated=True, **flags)
    _va(year, "Married/Sep", 50_000)


@pytest.mark.parametrize("year", [2024, 2025])
def test_born_before_1939_requires_the_age_box(year):
    """A 1939 birth date without the 65-or-older flag is contradictory."""
    with pytest.raises(UnsupportedInputError, match="filer_65_or_older"):
        _va(
            year,
            "Single",
            50_000,
            state_facts=VA(filer_born_on_or_before_january_1_1939=True),
        )


@pytest.mark.parametrize("year", [2024, 2025])
def test_federal_itemized_expenses_require_the_prepared_schedule_a(year):
    """Virginia Schedule A cannot be derived from the federal aggregate."""
    with pytest.raises(UnsupportedInputError, match="itemized_deductions"):
        _va(year, "Single", 120_000, federal_itemized=ITEMIZED)
    _va(
        year,
        "Single",
        120_000,
        standard_or_itemized="Standard",
        state_and_local_taxes=5_000,
    )


@pytest.mark.parametrize("year", [2024, 2025])
def test_auto_election_is_reported(year):
    """Auto applies the federal optimum to Virginia, which must follow it."""
    ids = {record.id for record in _va(year, "Single", 50_000).assumptions}
    assert "va.itemized_deductions.federal_optimum" in ids


@pytest.mark.parametrize("year", [2024, 2025])
def test_joint_income_derivative_needs_an_owner(year):
    """The fixed spouse VAGI does not say whose income a perturbation is."""
    with pytest.raises(UnsupportedInputError):
        marginal_rate(
            year=year,
            state="VA",
            filing_status="Married/Joint",
            w2_income=100_000,
            state_facts=VA(spouse_virginia_adjusted_gross_income=50_000),
        )


def test_batch_matches_scalar_with_joint_fact():
    """Batch evaluation carries the joint fact to Married/Joint rows only."""
    frame = evaluate_returns(
        year=2024,
        state="VA",
        filing_status=["Single", "Married/Joint"],
        w2_income=[100_000],
        backend="graph",
        state_facts=VA(spouse_virginia_adjusted_gross_income=50_000),
    )
    assert list(frame["state_total_tax"]) == [
        _va(2024, "Single", 100_000).state_total_tax,
        4_149,
    ]
