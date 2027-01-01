"""Ohio Schedule of Adjustments and Schedule of Credits readings, 2024 and 2025.

Expected values come from the blind derivation archived in
docs/validation/derivations/oh-no-surprises-2024-2025.md (two models working
only from the Ohio IT 1040 booklets, Schedules of Credits and IRS Form 1040
instructions), each rechecked by hand there. None was computed with tenforty.
"""

import math
from pathlib import Path

import pytest

import tenforty
from tenforty.models import UnsupportedInputError
from tenforty.state_facts import OH
from tests.fixtures.ots_reference import evaluate_return

pytestmark = pytest.mark.requires_graph

PAGE = Path(__file__).resolve().parents[1] / "docs" / "states" / "OH.md"
US_INTEREST = "oh.schedule_of_adjustments.us_obligation_interest_taxed"
EIC_UNDETERMINED = (
    "oh.schedule_of_credits.earned_income_credit.federal_eic_not_determined"
)
RETIREMENT = "oh.schedule_of_credits.retirement_income_credit.not_claimed"
PENSION = {"schedule_1_income": 10_000}
PENSION_FACT = {"taxable_other_income": 10_000}
BUSINESS = "oh.it_1040.other_business_income"
EXEMPT_NOT_ADDED = "state.tax_exempt_interest.not_added"


def _oh(year, status="Single", backend="graph", **inputs):
    return evaluate_return(
        year=year, state="OH", filing_status=status, backend=backend, **inputs
    )


def _ids(result):
    return [record.id for record in result.assumptions]


# Derivation scenarios N1-N8: (inputs, Ohio AGI, income tax base, line 10).
CASES = {
    "N1": (
        {
            "w2_income": 50_000,
            "schedule_1_income": 11_000,
            "state_facts": OH(taxable_other_income=0),
        },
        {2024: (50_000, 47_850, 960), 2025: (50_000, 47_850, 942)},
    ),
    "N2": (
        {
            "w2_income": 60_000,
            "tax_exempt_interest": 4_500,
            "state_facts": OH(taxable_exempt_interest=3_000),
        },
        {2024: (63_000, 60_850, 1318), 2025: (63_000, 60_850, 1299)},
    ),
    "N3": (
        {
            "filing_status": "Married/Joint",
            "w2_income": 42_000,
            "schedule_1_income": 7_000,
            "state_facts": OH(
                taxable_other_income=7_000, spouses_both_have_qualifying_income=True
            ),
        },
        {2024: (49_000, 44_700, 743), 2025: (49_000, 44_700, 727)},
    ),
    "N4": (
        {
            "filing_status": "Head_of_House",
            "w2_income": 45_000,
            "num_dependents": 1,
            "eitc_eligible": True,
            "num_eitc_children": 1,
        },
        {2024: (45_000, 40_700, 569), 2025: (45_000, 40_700, 486)},
    ),
    "N5": (
        {
            "filing_status": "Married/Joint",
            "w2_income": 45_000,
            "num_dependents": 3,
            "eitc_eligible": True,
            "num_eitc_children": 3,
            "state_facts": OH(spouses_both_have_qualifying_income=True),
        },
        {2024: (45_000, 34_250, 0), 2025: (45_000, 34_250, 0)},
    ),
    "N6": (
        {
            "w2_income": 10_000,
            "schedule_1_income": 30_000,
            "filer_65_or_older": True,
            "state_facts": OH(taxable_other_income=30_000, retirement_income=30_000),
        },
        {2024: (40_000, 37_600, 428), 2025: (40_000, 37_600, 410)},
    ),
    "N7": (
        {
            "filing_status": "Married/Joint",
            "schedule_1_income": 86_000,
            "filer_65_or_older": True,
            "spouse_65_or_older": True,
            "state_facts": OH(
                taxable_other_income=56_000,
                retirement_income=56_000,
                spouses_both_have_qualifying_income=True,
            ),
        },
        {2024: (56_000, 51_700, 734), 2025: (56_000, 51_700, 717)},
    ),
    "N8": (
        {
            "w2_income": 25_000,
            "schedule_1_income": 4_000,
            "state_facts": OH(taxable_other_income=4_000, retirement_income=4_000),
        },
        {2024: (29_000, 26_600, 276), 2025: (29_000, 26_600, 257)},
    ),
}


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("case", sorted(CASES))
def test_derived_returns(case, year):
    """Blind derivation N1-N8: Ohio AGI, line 5 and line 10."""
    inputs, expected = CASES[case]
    inputs = dict(inputs)
    status = inputs.pop("filing_status", "Single")
    result = _oh(year, status, **inputs)
    assert (
        result.state_adjusted_gross_income,
        result.state_taxable_income,
        result.state_total_tax,
    ) == expected[year]


@pytest.mark.parametrize("year", [2024, 2025])
def test_schedule_1_income_requires_the_ohio_part(year):
    """Nonzero schedule_1_income needs taxable_other_income; 0 is allowed."""
    with pytest.raises(UnsupportedInputError) as refusal:
        _oh(year, w2_income=50_000, schedule_1_income=1_000)
    assert refusal.value.identifier == "state_facts.OH.taxable_other_income"
    assert (
        refusal.value.details["criterion"] == "state.schedule_1_income.federal_amount"
    )
    assert "Social Security" in str(refusal.value)
    assert "explicit zero" in str(refusal.value)
    deducted = _oh(
        year,
        w2_income=50_000,
        schedule_1_income=1_000,
        state_facts=OH(taxable_other_income=0),
    )
    kept = _oh(
        year,
        w2_income=50_000,
        schedule_1_income=1_000,
        state_facts=OH(taxable_other_income=1_000),
    )
    assert kept.federal_adjusted_gross_income == 51_000
    assert deducted.state_adjusted_gross_income == 50_000
    assert kept.state_adjusted_gross_income == 51_000
    assert BUSINESS not in _ids(deducted)
    assert BUSINESS in _ids(kept)
    for bad in (1_001, 1_000.6):
        with pytest.raises(UnsupportedInputError):
            _oh(
                year,
                w2_income=50_000,
                schedule_1_income=1_000,
                state_facts=OH(taxable_other_income=bad),
            )
    with pytest.raises(UnsupportedInputError):
        _oh(
            year,
            w2_income=50_000,
            schedule_1_income=-1_000,
            state_facts=OH(taxable_other_income=1),
        )
    negative = _oh(
        year,
        w2_income=50_000,
        schedule_1_income=-1_000,
        state_facts=OH(taxable_other_income=0),
    )
    assert negative.state_adjusted_gross_income == 49_000
    with pytest.raises(ValueError):
        OH(taxable_other_income=-1)


@pytest.mark.parametrize("year", [2024, 2025])
def test_tax_exempt_interest_requires_the_other_state_part(year):
    """Schedule of Adjustments line 1 adds only other states' bond interest."""
    with pytest.raises(UnsupportedInputError) as refusal:
        _oh(year, w2_income=60_000, tax_exempt_interest=4_500)
    assert refusal.value.identifier == "state_facts.OH.taxable_exempt_interest"
    assert (
        refusal.value.details["criterion"] == "state.tax_exempt_interest.federal_amount"
    )
    ohio_bonds = _oh(
        year,
        w2_income=60_000,
        tax_exempt_interest=4_500,
        state_facts=OH(taxable_exempt_interest=0),
    )
    assert ohio_bonds.state_adjusted_gross_income == 60_000
    assert EXEMPT_NOT_ADDED not in _ids(ohio_bonds)
    with pytest.raises(UnsupportedInputError):
        _oh(
            year,
            w2_income=60_000,
            tax_exempt_interest=4_500,
            state_facts=OH(taxable_exempt_interest=4_501),
        )
    with pytest.raises(ValueError):
        OH(taxable_exempt_interest=-1)


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("inputs", "reported"),
    [
        ({"w2_income": 60_000, "taxable_interest": 1_000}, True),
        ({"w2_income": 60_000, "ordinary_dividends": 1_000}, True),
        ({"w2_income": 60_000}, False),
        ({"w2_income": 20_000, "taxable_interest": 1_000}, False),
    ],
    ids=["interest", "dividends", "neither", "no-tax"],
)
def test_us_obligation_interest_is_reported_where_it_can_matter(year, inputs, reported):
    """Schedule of Adjustments 2024 line 25 / 2025 line 26 is taken as 0."""
    assert (US_INTEREST in _ids(_oh(year, **inputs))) == reported


@pytest.mark.parametrize("year", [2024, 2025])
def test_earned_income_credit_is_30_percent_of_the_federal_credit(year):
    """Schedule of Credits line 13 against the federal credit tenforty reports.

    A structural check beside the derived N4 and N5 values: the Ohio credit is
    the federal credit times 30%, rounded, applied after the joint credit.
    """
    base = {
        "w2_income": 45_000,
        "num_dependents": 1,
        "num_ctc_dependents": 1,
        "num_eitc_children": 1,
    }
    without = _oh(year, "Head_of_House", eitc_eligible=False, **base)
    with_credit = _oh(year, "Head_of_House", eitc_eligible=True, **base)
    federal = with_credit.federal_earned_income_credit
    assert federal > 0
    expected = math.floor(federal * 0.30 + 0.5)
    assert without.state_total_tax - with_credit.state_total_tax == expected
    assert [a.id for a in with_credit.assumptions] == [
        "federal.form_2441.care_credit_excluded",
        "federal.form_8959.line_1.w2_box_1_used_as_box_5",
        "oh.local_income_tax",
    ]


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("status", "inputs", "reported"),
    [
        ("Head_of_House", {"w2_income": 45_000, "num_dependents": 1}, True),
        ("Single", {"w2_income": 45_000, "num_dependents": 2}, True),
        ("Single", {"w2_income": 45_000}, False),
        ("Head_of_House", {"w2_income": 70_000, "num_dependents": 1}, False),
        (
            "Head_of_House",
            {"w2_income": 45_000, "num_dependents": 1, "eitc_eligible": False},
            False,
        ),
    ],
    ids=["hoh", "dependents", "childless", "over-limit", "determined"],
)
def test_undetermined_federal_credit_is_reported(year, status, inputs, reported):
    """An undetermined federal EIC counts as 0 and says so where it can matter."""
    assert (EIC_UNDETERMINED in _ids(_oh(year, status, **inputs))) == reported


@pytest.mark.parametrize("year", [2024, 2025])
def test_derivatives_refuse_an_undetermined_federal_credit(year):
    """A derivative of Ohio tax never takes an undetermined credit as 0."""
    with pytest.raises(UnsupportedInputError, match="eitc_eligible"):
        tenforty.marginal_rate(
            year=year,
            state="OH",
            w2_income=45_000,
            num_dependents=1,
            filing_status="Head_of_House",
        )
    rate = tenforty.marginal_rate(
        year=year,
        state="OH",
        w2_income=45_000,
        num_dependents=1,
        filing_status="Head_of_House",
        eitc_eligible=False,
    )
    assert math.isfinite(rate)


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("status", "inputs", "facts", "reported"),
    [
        ("Single", {"filer_65_or_older": True, **PENSION}, PENSION_FACT, True),
        (
            "Married/Joint",
            {"spouse_65_or_older": True, **PENSION},
            {"spouses_both_have_qualifying_income": False, **PENSION_FACT},
            True,
        ),
        (
            "Single",
            {"filer_65_or_older": True, **PENSION},
            {"retirement_income": 0, **PENSION_FACT},
            False,
        ),
        # No age test: IT 1040 booklet, Schedule of Credits line 2 (2024 and
        # 2025 p. 28) lists MAGI, retirement-plan income received on account
        # of retirement and in Ohio AGI, and no prior lump sum retirement
        # credit; only lines 4 and 5 require 65 or older.
        ("Single", PENSION, PENSION_FACT, True),
        (
            "Single",
            {"filer_65_or_older": True, "w2_income": 150_000, **PENSION},
            PENSION_FACT,
            False,
        ),
        (
            "Single",
            {"filer_65_or_older": True, "w2_income": 10_000, **PENSION},
            PENSION_FACT,
            False,
        ),
        ("Single", {"filer_65_or_older": True}, {}, False),
        (
            "Single",
            {"filer_65_or_older": True, "schedule_1_income": 500},
            {"taxable_other_income": 500},
            False,
        ),
        (
            "Single",
            {"filer_65_or_older": True, **PENSION},
            {"taxable_other_income": 0},
            False,
        ),
        ("Single", {"pensions": 10_000, "taxable_pensions": 10_000}, {}, True),
        (
            "Single",
            {
                "ira_distributions": 300,
                "taxable_ira_distributions": 300,
                "schedule_1_income": 201,
            },
            {"taxable_other_income": 201},
            True,
        ),
        (
            "Single",
            {"ira_distributions": 500, "taxable_ira_distributions": 500},
            {},
            False,
        ),
        (
            "Single",
            {"pensions": 10_000, "taxable_pensions": 10_000},
            {"retirement_income": 10_000},
            False,
        ),
        ("Single", {"pensions": 10_000, "taxable_pensions": 0}, {}, False),
    ],
    ids=[
        "aged",
        "aged-spouse",
        "given",
        "under-65",
        "over-limit",
        "no-tax",
        "wages-only",
        "below-table-2",
        "other-income-not-in-ohio-agi",
        "taxable-pension",
        "ira-plus-other-income",
        "ira-below-table-2",
        "pension-given",
        "pension-not-taxable",
    ],
)
def test_missing_retirement_income_is_reported(year, status, inputs, facts, reported):
    """Schedule of Credits line 2 needs the retirement income; absent is 0.

    Retirement income reaches Ohio AGI only through taxable_ira_distributions,
    taxable_pensions and the Ohio-taxed part of schedule_1_income, and Table 2
    starts at $501, so a return without $501 of them, such as wages only,
    cannot have the credit and is not reported.
    """
    inputs = {"w2_income": 40_000, **inputs}
    result = _oh(year, status, state_facts=OH(**facts) if facts else None, **inputs)
    assert (RETIREMENT in _ids(result)) == reported


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("income", "credit"),
    [(500, 0), (501, 25), (1_500, 25), (1_501, 50), (3_001, 80), (5_001, 130)],
)
def test_retirement_income_credit_follows_table_2(year, income, credit):
    """Table 2 band edges (booklet p. 44), by difference against no income.

    40,000 of wages, MAGI less exemptions 37,600: tax remains to absorb any
    Table 2 amount, and the joint filing credit does not apply.
    """
    without = _oh(year, w2_income=40_000, state_facts=OH(retirement_income=0))
    with_credit = _oh(year, w2_income=40_000, state_facts=OH(retirement_income=income))
    assert without.state_total_tax - with_credit.state_total_tax == credit


@pytest.mark.parametrize("year", [2024, 2025])
def test_retirement_income_credit_needs_magi_less_exemptions_under_100000(year):
    """Booklet p. 28: MAGI less exemptions under $100,000."""
    without = _oh(year, w2_income=110_000, state_facts=OH(retirement_income=0))
    with_income = _oh(year, w2_income=110_000, state_facts=OH(retirement_income=20_000))
    assert with_income.state_total_tax == without.state_total_tax


def test_missing_joint_fact_error_states_the_500_test():
    """The removed 0/499/500 threshold test, restated on the fact's wording.

    The graph no longer compares two incomes with $500; the filer answers it.
    The error and the page say "at least $500" for each spouse separately, so
    $500 qualifies and $499 does not, and name what does not count.
    """
    with pytest.raises(UnsupportedInputError) as refusal:
        _oh(2025, "Married/Joint", w2_income=60_000)
    text = str(refusal.value)
    assert "each spouse separately has at least $500 of qualifying income" in text
    for excluded in ("interest", "dividends", "capital gains", "rents and royalties"):
        assert excluded in text
    assert "Social Security" in text
    page = PAGE.read_text()
    assert "exactly $500 qualifies, $499 does not" in page


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    ("status", "inputs", "expected"),
    [
        ("Single", {"w2_income": 50_000}, []),
        (
            "Single",
            {"w2_income": 50_000, "schedule_1_income": 1_000},
            ["oh.ots.schedule_1_income.not_deducted"],
        ),
        (
            "Single",
            {"w2_income": 50_000, "rental_income": 10_000},
            ["oh.ots.business_income_deduction.not_taken"],
        ),
        (
            "Married/Joint",
            {"w2_income": 50_000},
            ["oh.ots.joint_filing_credit.not_taken"],
        ),
        (
            "Single",
            {"w2_income": 50_000, "filer_65_or_older": True},
            ["oh.ots.senior_citizen_credit.not_taken"],
        ),
        (
            "Head_of_House",
            {
                "w2_income": 45_000,
                "num_dependents": 1,
                "eitc_eligible": True,
                "num_eitc_children": 1,
            },
            ["oh.ots.earned_income_credit.not_taken"],
        ),
        ("Single", {"w2_income": 50_000, "taxable_interest": 100}, [US_INTEREST]),
    ],
    ids=["plain", "schedule-1", "business", "joint", "senior", "eic", "interest"],
)
@pytest.mark.parametrize("year", [2023, 2024, 2025])
def test_ots_reports_what_it_leaves_out(year, status, inputs, expected):
    """OTS computes Ohio without these lines; each record says so."""
    result = _oh(year, status, backend="ots", **inputs)
    ohio = [record.id for record in result.assumptions if record.state == "OH"]
    if year in (2024, 2025):
        expected = [*expected, "oh.local_income_tax"]
    assert sorted(ohio) == sorted(expected)
