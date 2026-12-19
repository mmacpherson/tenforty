"""Married filing separately: both spouses itemize or both take the standard deduction.

tenforty-s48h.131. Each state below states the rule on its form:

- CA: Form 540 booklet, line 18 (2024 and 2025).
- AZ: Form 140 instructions, page 5, Box 6 (2024 and 2025).
- NY: IT-201 instructions, line 34, Notes (2024 and 2025).
- OR: OR-40 instructions, Table 5 and "Standard deduction - Married filing
  separately" (2024 and 2025).
- MS: Form 80-100 instructions, Deductions (2024 and 2025).

Expected deductions are the published standard deduction for a separate filer
(published table rows): CA $5,540 (2024) and $5,706 (2025), booklet line 18
chart; AZ $14,600 and $15,750, Form 140 instructions line 43; NY $8,000 both
years, IT-201 standard deduction table; OR $2,745 and $2,835, OR-40 Table 5
"If spouse claims standard deduction" (0 "If spouse claims itemized
deductions"); MS $2,300 both years, Form 80-100 instructions. The checks are
differences in state taxable income, which equal the deduction the rule sets.
"""

import pytest

from tenforty import evaluate_return, state_facts

pytestmark = pytest.mark.requires_graph

STANDARD = {
    ("CA", 2024): 5_540,
    ("CA", 2025): 5_706,
    ("AZ", 2024): 14_600,
    ("AZ", 2025): 15_750,
    ("NY", 2024): 8_000,
    ("NY", 2025): 8_000,
    ("OR", 2024): 2_745,
    ("OR", 2025): 2_835,
    ("MS", 2024): 2_300,
    ("MS", 2025): 2_300,
}
CASES = sorted(STANDARD)


def _separate(state, year, spouse_itemizes=None, itemized=None):
    facts = {}
    inputs = {}
    if spouse_itemizes is not None:
        facts["spouse_claims_itemized_deductions"] = spouse_itemizes
    if itemized is not None:
        facts["itemized_deductions"] = itemized
        inputs["state_and_local_taxes"] = itemized
    return evaluate_return(
        year=year,
        state=state,
        filing_status="Married/Sep",
        w2_income=60_000,
        backend="graph",
        state_facts=getattr(state_facts, state)(**facts) if facts else None,
        **inputs,
    )


def _ids(result):
    return {record.id for record in result.assumptions}


def _record(state):
    return f"{state.lower()}.itemized_deductions.separate_spouse_consistent"


@pytest.mark.parametrize(("state", "year"), CASES)
def test_spouse_itemizing_forces_itemizing_below_the_standard_deduction(state, year):
    """With nothing itemized, the spouse's itemizing removes the standard deduction."""
    assumed = _separate(state, year)
    forced = _separate(state, year, spouse_itemizes=True)
    assert (
        forced.state_taxable_income - assumed.state_taxable_income
        == STANDARD[(state, year)]
    )
    assert _record(state) in _ids(assumed)
    assert _record(state) not in _ids(forced)


@pytest.mark.parametrize(("state", "year"), CASES)
def test_spouse_standard_deduction_forces_the_standard_deduction(state, year):
    """A larger itemized amount is not taken when the spouse takes the standard."""
    itemized = STANDARD[(state, year)] + 10_000
    assumed = _separate(state, year, itemized=itemized)
    forced = _separate(state, year, spouse_itemizes=False, itemized=itemized)
    plain = _separate(state, year, spouse_itemizes=False)
    assert forced.state_taxable_income == plain.state_taxable_income
    assert forced.state_taxable_income - assumed.state_taxable_income == 10_000
    assert _record(state) not in _ids(forced)


@pytest.mark.parametrize(("state", "year"), CASES)
def test_spouse_fact_matches_the_larger_when_consistent(state, year):
    """The fact only changes the result where the spouse's choice differs."""
    itemized = STANDARD[(state, year)] + 10_000
    assert (
        _separate(state, year, spouse_itemizes=True, itemized=itemized).state_total_tax
        == _separate(state, year, itemized=itemized).state_total_tax
    )
    assert (
        _separate(state, year, spouse_itemizes=False).state_total_tax
        == _separate(state, year).state_total_tax
    )


@pytest.mark.parametrize(("state", "year"), CASES)
def test_other_statuses_ignore_the_spouse_fact(state, year):
    """The fact exists only for Married/Sep returns."""
    other = [
        d
        for d in state_facts.available(state, year)
        if d.name == "spouse_claims_itemized_deductions"
    ]
    assert other
    assert other[0].statuses == ("Married/Sep",)
    single = evaluate_return(
        year=year,
        state=state,
        filing_status="Single",
        w2_income=60_000,
        backend="graph",
    )
    assert _record(state) not in _ids(single)
