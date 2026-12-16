"""Arizona Form 140 input handling, 2024 and 2025.

Rules from the Form 140 instructions
(https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140i.pdf
and the 2024 edition). Official whole returns are in
state_official_batch2/az.py.
"""

import pytest

from tenforty import evaluate_return
from tenforty.models import UnsupportedInputError
from tenforty.state_facts import AZ

pytestmark = pytest.mark.requires_graph

YEARS = (2024, 2025)
STANDARD_HOH = {2024: 21_900, 2025: 23_625}


def _az(year, **inputs):
    return evaluate_return(year=year, state="AZ", backend="graph", **inputs)


@pytest.mark.parametrize("year", YEARS)
def test_qualifying_surviving_spouse_files_as_head_of_household(year):
    """Box 5: a federal qualifying widow(er) may file as head of household."""
    result = _az(year, filing_status="Widow(er)", w2_income=100_000)
    assert result.state_taxable_income == 100_000 - STANDARD_HOH[year]


@pytest.mark.parametrize("year", YEARS)
def test_long_term_gain_requires_the_post_2011_amount(year):
    """Line 23 depends on acquisition dates no other input carries."""
    with pytest.raises(UnsupportedInputError, match="acquired after 2011"):
        _az(year, w2_income=60_000, long_term_capital_gains=10_000)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("acquired", [0, 10_000])
def test_line_24_subtracts_a_quarter_of_line_23(year, acquired):
    """Line 24 is 25% of the post-2011 gain."""
    plain = _az(year, w2_income=70_000)
    result = _az(
        year,
        w2_income=60_000,
        long_term_capital_gains=10_000,
        state_facts=AZ(post_2011_long_term_capital_gains=acquired),
    )
    assert plain.state_taxable_income - result.state_taxable_income == acquired // 4


@pytest.mark.parametrize("year", YEARS)
def test_federal_itemizing_requires_the_prepared_arizona_amount(year):
    """Line 43 takes Arizona's own itemized amount."""
    with pytest.raises(UnsupportedInputError, match="itemized"):
        _az(year, w2_income=100_000, itemized_deductions=40_000)
    result = _az(
        year,
        w2_income=100_000,
        itemized_deductions=40_000,
        state_facts=AZ(itemized_deductions=30_000),
    )
    assert result.state_taxable_income == 70_000


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "agi,credit",
    [(200_000, 100), (200_001, 95), (201_000, 95), (201_001, 90), (219_001, 0)],
)
def test_dependent_credit_reduction_steps(year, agi, credit):
    """Table V: 5% less for each $1,000, or part, of AGI over $200,000."""
    inputs = dict(filing_status="Single", w2_income=agi)
    without = _az(year, **inputs)
    result = _az(year, num_dependents=1, **inputs)
    assert without.state_total_tax - result.state_total_tax == credit
