"""Arizona Form 140 input handling, 2024 and 2025.

Rules from the Form 140 instructions
(https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140i.pdf
and the 2024 edition). Official whole returns are in
state_official_batch2/az.py.
"""

import pytest

from tenforty import evaluate_return
from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput, UnsupportedInputError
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


GAIN_ASSUMPTION = "az.long_term_gain.acquired_before_2012"


def _assumption_ids(result):
    return [record.id for record in result.assumptions]


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("gain,reported", [(10_000, True), (0, False), (-3_000, False)])
def test_a_gain_without_line_23_is_reported(year, gain, reported):
    """Without the fact, a gain is treated as pre-2012 and says so."""
    result = _az(year, w2_income=60_000, long_term_capital_gains=gain)
    assert (GAIN_ASSUMPTION in _assumption_ids(result)) is reported
    supplied = _az(
        year,
        w2_income=60_000,
        long_term_capital_gains=gain,
        state_facts=AZ(post_2011_long_term_capital_gains=0),
    )
    assert GAIN_ASSUMPTION not in _assumption_ids(supplied)
    assert supplied.state_total_tax == result.state_total_tax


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


# Worksheet I, line 8 income limits by dependents: Table I (joint), Table II
# (head of household), Table III (single or separate). Worksheet II: $40 per
# filer (two when joint) and dependent, capped at $240 joint or head of
# household and $120 otherwise. Same in the 2024 and 2025 instructions.
FAMILY_CREDIT_ROWS = [
    ("Married/Joint", 0, 20_000, 80),
    ("Married/Joint", 1, 20_000, 120),
    ("Married/Joint", 2, 23_600, 160),
    ("Married/Joint", 3, 27_300, 200),
    ("Married/Joint", 4, 31_000, 240),
    ("Married/Joint", 6, 31_000, 240),
    ("Head_of_House", 1, 20_000, 80),
    ("Head_of_House", 2, 20_135, 120),
    ("Head_of_House", 3, 23_800, 160),
    ("Head_of_House", 4, 25_200, 200),
    ("Head_of_House", 5, 26_575, 240),
    ("Head_of_House", 7, 26_575, 240),
    ("Single", 0, 10_000, 40),
    ("Single", 2, 10_000, 120),
    ("Single", 3, 10_000, 120),
    ("Married/Sep", 1, 10_000, 80),
]


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("status,dependents,limit,credit", FAMILY_CREDIT_ROWS)
def test_line_50_tables(year, status, dependents, limit, credit):
    """The credit is paid at the printed limit and not a dollar above it."""
    for income, expected in ((limit, credit), (limit + 1, 0)):
        tax_input = TaxReturnInput(
            year=year,
            state="AZ",
            filing_status=status,
            num_dependents=dependents,
            w2_income=income,
        )
        runtime, _ = GraphBackend()._create_evaluator(tax_input)
        assert runtime.eval("az_140_L50_family_income_tax_credit") == expected
