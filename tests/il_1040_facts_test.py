"""Illinois IL-1040 facts, Schedule M and Schedule ICR on the graph backend.

Line 2 adds back all federally tax-exempt interest, and Schedule M subtracts
only the listed exempt obligations; lines 5 to 7 subtract the Social Security,
retirement income and state refunds federal other income may hold; Schedule
ICR credits property tax and K-12 education expenses. Expected values come
from docs/validation/derivations/il-no-surprises-2024-2025.md.
"""

import pytest

from tenforty import evaluate_return, evaluate_returns
from tenforty.models import UnsupportedInputError
from tenforty.state_facts import IL

pytestmark = pytest.mark.requires_graph

YEARS = (2024, 2025)
EXEMPTION = {2024: 2_775, 2025: 2_850}
PROPERTY_TAX = "il.schedule_icr.line_4.property_tax_credit_not_claimed"
EDUCATION = "il.schedule_icr.line_7.education_expense_credit_not_claimed"
US_INTEREST = "il.schedule_m.line_22.us_obligation_interest_taxed"
NET_OF_ENTERED = "il.schedule_m.line_42.net_of_entered_amounts"
NOT_ADDED = "state.tax_exempt_interest.not_added"


def _il(year, filing_status="Single", w2_income=60_000, **inputs):
    return evaluate_return(
        year=year,
        state="IL",
        filing_status=filing_status,
        w2_income=w2_income,
        backend="graph",
        **inputs,
    )


def _ids(result):
    return {record.id for record in result.assumptions}


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "inputs,field",
    [
        ({"tax_exempt_interest": 1_000}, "taxable_exempt_interest"),
        ({"schedule_1_income": 1_000}, "taxable_other_income"),
        ({"schedule_1_income": -1_000}, "taxable_other_income"),
    ],
)
def test_federal_aggregates_require_the_illinois_part(year, inputs, field):
    """Line 2 and lines 5-7: the federal amount does not say what Illinois taxes."""
    with pytest.raises(UnsupportedInputError) as raised:
        _il(year, **inputs)
    assert raised.value.code == "required_fact"
    assert raised.value.identifier == f"state_facts.IL.{field}"
    assert "explicit zero" in str(raised.value)
    _il(year, state_facts=IL(**{field: 0}), **inputs)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "inputs,facts",
    [
        ({"tax_exempt_interest": 1_000}, {"taxable_exempt_interest": 1_001}),
        ({"schedule_1_income": 1_000}, {"taxable_other_income": 1_001}),
        ({"schedule_1_income": -1_000}, {"taxable_other_income": 1}),
    ],
)
def test_illinois_part_cannot_exceed_the_federal_amount(year, inputs, facts):
    """The Illinois-taxed part is part of the federal amount."""
    with pytest.raises(UnsupportedInputError):
        _il(year, state_facts=IL(**facts), **inputs)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "field",
    [
        "taxable_exempt_interest",
        "taxable_other_income",
        "other_subtractions",
        "property_tax_paid",
        "k12_education_expenses",
    ],
)
def test_facts_cannot_be_negative(year, field):
    """Each fact is a nonnegative amount; 0 is accepted."""
    facts = {"taxable_exempt_interest": 0, "taxable_other_income": 0}
    _il(
        year,
        tax_exempt_interest=1_000,
        schedule_1_income=1_000,
        state_facts=IL(**{**facts, field: 0}),
    )
    with pytest.raises(ValueError, match=field):
        IL(**{field: -1})


@pytest.mark.parametrize("year", YEARS)
def test_line_2_adds_all_tax_exempt_interest_the_fact_leaves_taxed(year):
    """Line 2 is all of federal line 2a; the listed exempt part comes back off."""
    without = _il(year, state_facts=IL(property_tax_paid=0))
    result = _il(
        year,
        tax_exempt_interest=5_000,
        state_facts=IL(taxable_exempt_interest=5_000, property_tax_paid=0),
    )
    assert result.state_adjusted_gross_income == 65_000
    assert NOT_ADDED not in _ids(result)
    assert result.state_total_tax > without.state_total_tax


@pytest.mark.parametrize("year", YEARS)
def test_exempt_other_income_adds_to_the_supplied_subtractions(year):
    """Line 8 is the supplied line 7 plus the exempt parts tenforty enters."""
    result = _il(
        year,
        schedule_1_income=8_000,
        tax_exempt_interest=1_000,
        state_facts=IL(
            taxable_other_income=3_000,
            taxable_exempt_interest=600,
            other_subtractions=2_000,
        ),
    )
    assert result.state_adjusted_gross_income == 68_000 + 1_000 - 5_000 - 400 - 2_000
    records = {record.id: record for record in result.assumptions}
    assert "$5,400" in records[NET_OF_ENTERED].text


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "income,facts,reported",
    [
        ({"taxable_interest": 1_000}, None, True),
        ({"ordinary_dividends": 1_000}, None, True),
        ({"taxable_interest": 1_000}, IL(other_subtractions=0), False),
        ({}, None, False),
    ],
)
def test_us_obligation_interest_is_reported(year, income, facts, reported):
    """Schedule M line 22 has no input of its own; supplying line 7 settles it."""
    result = _il(year, state_facts=facts, **income)
    assert (US_INTEREST in _ids(result)) is reported


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "schedule_1_income,facts,reported",
    [
        (8_000, IL(taxable_other_income=3_000, other_subtractions=2_000), True),
        (8_000, IL(taxable_other_income=3_000, other_subtractions=0), False),
        (8_000, IL(taxable_other_income=8_000, other_subtractions=2_000), False),
        (0, IL(other_subtractions=2_000), False),
    ],
)
def test_net_of_entered_is_reported_only_where_both_are_nonzero(
    year, schedule_1_income, facts, reported
):
    """A double count is possible only when both subtractions are nonzero."""
    result = _il(year, schedule_1_income=schedule_1_income, state_facts=facts)
    assert (NET_OF_ENTERED in _ids(result)) is reported


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "status,wages,dependents,facts,expected",
    [
        ("Single", 60_000, 0, None, {PROPERTY_TAX}),
        ("Single", 60_000, 1, None, {PROPERTY_TAX, EDUCATION}),
        ("Single", 60_000, 1, IL(property_tax_paid=0), {EDUCATION}),
        ("Single", 60_000, 1, IL(k12_education_expenses=0), {PROPERTY_TAX}),
        ("Single", 250_000, 1, None, {PROPERTY_TAX, EDUCATION}),
        ("Single", 250_001, 1, None, set()),
        ("Married/Joint", 500_000, 0, None, {PROPERTY_TAX}),
        ("Married/Joint", 500_001, 0, None, set()),
        ("Single", 2_000, 0, None, set()),
    ],
)
def test_schedule_icr_credits_are_reported_where_they_could_apply(
    year, status, wages, dependents, facts, expected
):
    """Reported within the federal AGI limit, with tax to reduce, fact absent."""
    result = _il(
        year,
        filing_status=status,
        w2_income=wages,
        num_dependents=dependents,
        state_facts=facts,
    )
    assert _ids(result) & {PROPERTY_TAX, EDUCATION} == expected


@pytest.mark.parametrize("year", YEARS)
def test_schedule_icr_credits_cannot_exceed_the_tax(year):
    """Schedule ICR lines 5 and 8 take the lesser of the credit and the tax."""
    result = _il(
        year,
        w2_income=10_000,
        num_dependents=1,
        state_facts=IL(property_tax_paid=20_000, k12_education_expenses=10_000),
    )
    assert result.state_total_tax == 0


def test_assumptions_are_reported_by_row():
    """Each batch row carries its own record."""
    frame = evaluate_returns(
        year=2025,
        state="IL",
        w2_income=[60_000.0, 60_000.0, 300_000.0],
        taxable_interest=[1_000.0, 0.0, 0.0],
        backend="graph",
        mode="zip",
    )
    rows = frame["assumptions"].to_list()
    assert [any(US_INTEREST in record for record in row) for row in rows] == [
        True,
        False,
        False,
    ]
    assert [any(PROPERTY_TAX in record for record in row) for row in rows] == [
        True,
        True,
        False,
    ]


# Independent derivation, docs/validation/derivations/il-no-surprises-2024-2025.md.
# Values are (line 9, line 11, line 19).
DERIVED_CASES = {
    "A": (
        dict(filing_status="Single", w2_income=60_000, tax_exempt_interest=5_000),
        IL(taxable_exempt_interest=4_000, property_tax_paid=0),
        {2024: (64_000, 61_225, 3_031), 2025: (64_000, 61_150, 3_027)},
    ),
    "B": (
        dict(
            filing_status="Married/Joint",
            w2_income=80_000,
            schedule_1_income=25_000,
            filer_65_or_older=True,
            spouse_65_or_older=True,
        ),
        IL(taxable_other_income=3_000, property_tax_paid=0),
        {2024: (83_000, 75_450, 3_735), 2025: (83_000, 75_300, 3_727)},
    ),
    "C": (
        dict(filing_status="Head_of_House", w2_income=70_000, num_dependents=1),
        IL(property_tax_paid=5_500, k12_education_expenses=4_000),
        {2024: (70_000, 64_450, 2_165), 2025: (70_000, 64_300, 2_158)},
    ),
    "D": (
        dict(
            filing_status="Single",
            w2_income=60_000,
            taxable_interest=2_000,
            schedule_1_income=700,
        ),
        IL(taxable_other_income=0, other_subtractions=800, property_tax_paid=0),
        {2024: (61_200, 58_425, 2_892), 2025: (61_200, 58_350, 2_888)},
    ),
    "E1": (
        dict(filing_status="Married/Joint", w2_income=500_000),
        IL(property_tax_paid=10_000),
        {2024: (500_000, 494_450, 23_975), 2025: (500_000, 494_300, 23_968)},
    ),
    "E2": (
        dict(filing_status="Married/Joint", w2_income=500_001),
        IL(property_tax_paid=10_000),
        {2024: (500_001, 500_001, 24_750), 2025: (500_001, 500_001, 24_750)},
    ),
}


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("case", sorted(DERIVED_CASES))
def test_derived_returns(case, year):
    """Lines 9, 11 and 19 of the derived returns."""
    inputs, facts, expected = DERIVED_CASES[case]
    result = evaluate_return(
        year=year, state="IL", backend="graph", state_facts=facts, **inputs
    )
    assert (
        result.state_adjusted_gross_income,
        result.state_taxable_income,
        result.state_total_tax,
    ) == expected[year]
