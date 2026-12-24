"""Each reported assumption fires only on a return its rule can change.

Structural checks (a record or message is present or absent); no tax value
here comes from tenforty. Reviews of 2026-12-18 (tenforty-s48h.107, .109,
.112, .116 and the first-use test) found records on returns they could not
affect, and states missing a record the others give.
"""

import pytest

from tenforty import state_facts
from tenforty.models import UnsupportedInputError
from tests.fixtures.ots_reference import evaluate_return

pytestmark = pytest.mark.requires_graph

YEARS = (2024, 2025)


def _ids(state, year, status="Single", **inputs):
    result = evaluate_return(
        year=year,
        state=state,
        filing_status=status,
        backend="graph",
        **({"w2_income": 75_000} | inputs),
    )
    return {record.id for record in result.assumptions}


CA_AMT = "ca.schedule_p.alternative_minimum_tax_not_computed"
# Form 540 booklet, line 18, Standard Deduction Chart (single or separate).
CA_SINGLE_STANDARD = {2024: 5_540, 2025: 5_706}


@pytest.mark.parametrize("year", YEARS)
def test_california_amt_record_needs_california_itemizing(year):
    """Schedule P matters through itemized taxes only when line 18 itemizes."""
    standard = CA_SINGLE_STANDARD[year]

    def ids(amount):
        return _ids(
            "CA",
            year,
            state_and_local_taxes=amount,
            state_facts=state_facts.CA(itemized_deductions=amount),
        )

    assert CA_AMT not in ids(3_000)
    assert CA_AMT not in ids(standard)
    assert CA_AMT in ids(standard + 1)


SPOUSE_CONSISTENT = {
    "CA": "ca.itemized_deductions.separate_spouse_consistent",
    "AZ": "az.itemized_deductions.separate_spouse_consistent",
}


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("state", sorted(SPOUSE_CONSISTENT))
def test_separate_return_reports_the_spouse_deduction_rule(state, year):
    """Both spouses itemize or neither does (CA booklet line 18; AZ 140 Box 6).

    Kept on a plain separate return: the spouse's itemizing forces this return
    to itemize even with nothing itemized, which tenforty does not compute.
    """
    record = SPOUSE_CONSISTENT[state]
    assert record in _ids(state, year, "Married/Sep")
    assert record not in _ids(state, year, "Single")
    itemizing = evaluate_return(
        year=year,
        state=state,
        filing_status="Married/Sep",
        w2_income=75_000,
        backend="graph",
        state_and_local_taxes=30_000,
        state_facts=getattr(state_facts, state)(itemized_deductions=30_000),
    )
    texts = [r.text for r in itemizing.assumptions if r.id == record]
    assert texts
    # The remedy is now the spouse's election itself (tenforty-s48h.131),
    # which replaces the earlier itemized_deductions=0 workaround.
    assert f"state_facts.{state}(spouse_claims_itemized_deductions=True)" in texts[0]


PA_CHILDREN = "pa.schedule_sp.dependents_are_children"


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("wages", "dependents", "reported"),
    [
        # Table 1: $6,500 plus $9,500 per child, ten points per $250 above it.
        (75_000, 2, False),  # above $6,500 + 2 x $9,500 + $2,250 = $27,750
        (20_000, 2, True),  # full forgiveness with two children, none with none
        (5_000, 2, False),  # full forgiveness with no children already
        (20_000, 0, False),
    ],
)
def test_pa_dependents_record_only_where_forgiveness_can_differ(
    year, wages, dependents, reported
):
    """Whether dependents are children matters only where Table 1 differs."""
    ids = _ids("PA", year, w2_income=wages, num_dependents=dependents)
    assert (PA_CHILDREN in ids) is reported


US_OBLIGATION = {
    "NY": "ny.it201.line_28.us_obligation_interest_taxed",
    "NJ": "nj.nj_1040.line_16a.us_obligation_interest_taxed",
    "PA": "pa.pa_40.line_2.us_obligation_interest_taxed",
}


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("state", sorted(US_OBLIGATION))
def test_us_obligation_interest_is_reported_with_interest(state, year):
    """NY line 28, NJ exempt income and PA line 2 exempt U.S. obligations."""
    record = US_OBLIGATION[state]
    assert record not in _ids(state, year)
    assert record in _ids(state, year, taxable_interest=5_000)
    assert record in _ids(state, year, ordinary_dividends=5_000)
    assert record not in _ids(state, year, w2_income=0, taxable_interest=1_000)


@pytest.mark.parametrize("year", YEARS)
def test_nc_separate_refusal_gives_a_next_step(year):
    """The refusal says what to pass and that False is valid (tenforty-nbkr).

    The graph computes NC Married/Sep with the spouse fact, so the message no
    longer sends the user to backend='ots', which gets the spouse case wrong.
    """
    with pytest.raises(UnsupportedInputError) as refused:
        _ids("NC", year, "Married/Sep")
    message = str(refused.value)
    assert "state_facts.NC(spouse_claims_itemized_deductions=True) or =False" in message
    assert "False is valid" in message
    assert "backend='ots'" not in message


def test_ms_head_of_family_refusal_names_both_routes():
    """Pass a dependent, or the documented head_of_family_eligible=False."""
    with pytest.raises(UnsupportedInputError) as refused:
        _ids("MS", 2024, "Head_of_House")
    message = str(refused.value)
    assert "num_dependents" in message
    assert "tenforty.state_facts.MS(head_of_family_eligible=False)" in message
    assert "docs/states/MS.md" in message
    evaluate_return(
        year=2024,
        state="MS",
        filing_status="Head_of_House",
        w2_income=75_000,
        backend="graph",
        state_facts=state_facts.MS(head_of_family_eligible=False),
    )


OTS_SEPARATE = {
    "CA": "ca.ots.form_540.line_18.separate_spouse_not_known",
    "AZ": "az.ots.form_140.line_43.separate_spouse_not_known",
    "NY": "ny.ots.it201.line_34.separate_spouse_not_known",
}
# Years OTS covers for each state (AZ_140 only from 2024 in tenforty's map).
OTS_YEARS = {"CA": (2018, 2023, 2025), "AZ": (2024, 2025), "NY": (2018, 2023, 2025)}


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    ("state", "year"),
    [(state, year) for state, years in OTS_YEARS.items() for year in years],
)
def test_ots_separate_return_says_the_spouse_choice_is_unknown(state, year):
    """CA line 18, AZ Box 6 and NY line 34 bind separate filers together.

    OTS has no input for the spouse's choice (CA_540 and NY_IT201 take the
    larger; AZ_140 is sent L43_Deductions: Standard), so every OTS Married/Sep
    return reports it, and no other status does.
    """

    def ids(status):
        result = evaluate_return(
            year=year,
            state=state,
            filing_status=status,
            w2_income=60_000,
            backend="ots",
        )
        return {record.id for record in result.assumptions}

    assert OTS_SEPARATE[state] in ids("Married/Sep")
    assert OTS_SEPARATE[state] not in ids("Single")
