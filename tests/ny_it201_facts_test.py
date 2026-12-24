"""New York IT-201 lines 20 and 21 from state facts, and the NY assumptions.

Expected values: independent derivation, docs/validation/derivations/
ny-2024-2025-facts.md (blind, from IT-201-I 2024 and 2025 and the NYS tax
table pages; F4 and F6 adjudicated there). Line 20 is interest on other
states' obligations (IT-201-I p. 7); line 21 is W-2 414(h) contributions
(p. 8). Not tenforty output.
"""

import pytest

from tenforty.models import UnsupportedInputError
from tenforty.state_facts import NY
from tests.fixtures.ots_reference import evaluate_return

CITY_TAX = "ny.it201.city_resident_tax_not_included"
NO_414H = "ny.it201.line_21.no_414h_contributions"

# (case, year, status, wages, dependents, exempt interest, other-state part,
#  414(h), line 33, line 37, line 46)
DERIVED = [
    ("F1", 2025, "Single", 80_000, 0, 10_000, 10_000, None, 90_000, 82_000, 4_352),
    ("F2", 2024, "Single", 40_000, 0, 3_000, 1_200, None, 41_200, 33_200, 1_663),
    ("F3", 2025, "Married/Joint", 50_000, 0, 2_000, 2_000, None, 52_000, 35_950, 1_646),
    (
        "F4",
        2024,
        "Married/Joint",
        150_000,
        0,
        5_000,
        2_000,
        None,
        152_000,
        135_950,
        7_440,
    ),
    ("F5", 2025, "Single", 60_000, 0, 0, None, 3_000, 63_000, 55_000, 2_862),
    ("F6", 2024, "Head_of_House", 120_000, 1, 0, None, 4_000, 124_000, 111_800, 6_178),
    ("F7", 2025, "Single", 100_000, 0, 6_000, 4_000, 5_000, 109_000, 101_000, 5_507),
    ("F8", 2024, "Married/Joint", 90_000, 0, 1_500, 0, 2_500, 92_500, 76_450, 3_872),
]


def _facts(other_state, contributions):
    supplied = {
        name: value
        for name, value in (
            ("taxable_exempt_interest", other_state),
            ("public_employee_414h_contributions", contributions),
        )
        if value is not None
    }
    return NY(**supplied) if supplied else None


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "case,year,status,wages,dependents,exempt,other_state,contributions,agi,taxable,tax",
    DERIVED,
    ids=[row[0] for row in DERIVED],
)
def test_derived_returns(
    case,
    year,
    status,
    wages,
    dependents,
    exempt,
    other_state,
    contributions,
    agi,
    taxable,
    tax,
):
    """Lines 33, 37 and 46 of the blind-derived returns."""
    result = evaluate_return(
        year=year,
        state="NY",
        filing_status=status,
        w2_income=wages,
        num_dependents=dependents,
        tax_exempt_interest=exempt,
        state_facts=_facts(other_state, contributions),
        backend="graph",
    )
    assert result.state_adjusted_gross_income == agi
    assert result.state_taxable_income == taxable
    assert result.state_total_tax == tax
    ids = {assumption.id for assumption in result.assumptions}
    assert CITY_TAX in ids
    assert (NO_414H in ids) == (contributions is None)


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_nonzero_exempt_interest_requires_the_taxable_part(year):
    """The federal amount does not say which obligations paid it."""
    with pytest.raises(UnsupportedInputError) as refusal:
        evaluate_return(
            year=year,
            state="NY",
            w2_income=50_000,
            tax_exempt_interest=1_000,
            backend="graph",
        )
    assert refusal.value.identifier == "state_facts.NY.taxable_exempt_interest"
    assert "explicit zero" in str(refusal.value)


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_taxable_part_cannot_exceed_exempt_interest(year):
    """The other-state part is part of Form 1040 line 2a."""
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        evaluate_return(
            year=year,
            state="NY",
            w2_income=50_000,
            tax_exempt_interest=1_000,
            state_facts=NY(taxable_exempt_interest=1_001),
            backend="graph",
        )


@pytest.mark.parametrize(
    "facts",
    [
        {"taxable_exempt_interest": -1},
        {"taxable_exempt_interest": float("inf")},
        {"taxable_exempt_interest": float("nan")},
        {"public_employee_414h_contributions": -1},
        {"public_employee_414h_contributions": float("inf")},
    ],
)
def test_negative_or_infinite_facts_are_refused(facts):
    """Both amounts are finite and nonnegative."""
    with pytest.raises(ValueError):
        NY(**facts)


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_wages_without_the_414h_fact_report_it(year):
    """Absent on a return with wages: line 21 is 0, and the result says so."""
    result = evaluate_return(year=year, state="NY", w2_income=60_000, backend="graph")
    (record,) = [a for a in result.assumptions if a.id == NO_414H]
    assert record.input_path == "state_facts.NY.public_employee_414h_contributions"
    stated = evaluate_return(
        year=year,
        state="NY",
        w2_income=60_000,
        state_facts=NY(public_employee_414h_contributions=0),
        backend="graph",
    )
    assert NO_414H not in {a.id for a in stated.assumptions}
    assert stated.state_total_tax == result.state_total_tax
    no_wages = evaluate_return(
        year=year, state="NY", taxable_interest=5_000, backend="graph"
    )
    assert NO_414H not in {a.id for a in no_wages.assumptions}


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2018, 2024])
def test_ots_returns_report_city_tax_and_414h(year):
    """OTS NY has no line 21 input and computes no city tax."""
    result = evaluate_return(
        year=year,
        state="NY",
        filing_status="Married/Joint",
        w2_income=90_000,
        backend="ots",
    )
    expected_ids = {CITY_TAX, NO_414H}
    if year == 2024:
        expected_ids.add("federal.form_8959.line_1.w2_box_1_used_as_box_5")
    assert {a.id for a in result.assumptions} == expected_ids
    (record,) = [a for a in result.assumptions if a.id == NO_414H]
    assert record.input_path is None


# (case, year, status, wages, schedule_1_income, taxable part, line 33, line 46)
OTHER_INCOME = [
    ("H1", 2025, "Single", 40_000, 6_000, 0, 40_000, 1_597),
    ("H2", 2024, "Married/Joint", 120_000, 6_500, 4_000, 124_000, 5_713),
    ("H3", 2024, "Single", 18_500, 2_000, 0, 18_500, 391),
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "case,year,status,wages,other,taxable,agi,tax",
    OTHER_INCOME,
    ids=[row[0] for row in OTHER_INCOME],
)
def test_exempt_schedule_1_income_is_subtracted(
    case, year, status, wages, other, taxable, agi, tax
):
    """Blind cases, docs/validation/derivations/ny-2024-2025-other-income.md.

    H3's household credit ($40) is from federal AGI 20,500; NY AGI would give $45.
    """
    result = evaluate_return(
        year=year,
        state="NY",
        filing_status=status,
        w2_income=wages,
        schedule_1_income=other,
        state_facts=NY(taxable_other_income=taxable),
        backend="graph",
    )
    assert result.state_adjusted_gross_income == agi
    assert result.state_total_tax == tax


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_nonzero_schedule_1_income_requires_the_taxable_part(year):
    """The federal aggregate does not say which kinds of income it holds."""
    with pytest.raises(UnsupportedInputError) as refusal:
        evaluate_return(
            year=year,
            state="NY",
            w2_income=50_000,
            schedule_1_income=1_000,
            backend="graph",
        )
    assert refusal.value.identifier == "state_facts.NY.taxable_other_income"
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        evaluate_return(
            year=year,
            state="NY",
            w2_income=50_000,
            schedule_1_income=1_000,
            state_facts=NY(taxable_other_income=1_001),
            backend="graph",
        )
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        evaluate_return(
            year=year,
            state="NY",
            w2_income=50_000,
            schedule_1_income=-1_000,
            state_facts=NY(taxable_other_income=1),
            backend="graph",
        )


GENERIC_EXEMPT = "state.tax_exempt_interest.not_added"


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_supplied_fact_suppresses_the_generic_exempt_interest_record(year):
    """NY graph adds the taxable part itself, so the generic record stays off."""
    result = evaluate_return(
        year=year,
        state="NY",
        w2_income=50_000,
        tax_exempt_interest=1_000,
        state_facts=NY(taxable_exempt_interest=0),
        backend="graph",
    )
    assert GENERIC_EXEMPT not in {a.id for a in result.assumptions}


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2024, 2025])
def test_ots_reports_the_generic_exempt_interest_record(year):
    """OTS adds none of it on line 20, and says so."""
    result = evaluate_return(
        year=year,
        state="NY",
        w2_income=50_000,
        tax_exempt_interest=1_000,
        backend="ots",
    )
    assert GENERIC_EXEMPT in {a.id for a in result.assumptions}
