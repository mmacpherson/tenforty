"""Arizona Form 140 input handling, 2024 and 2025.

Rules from the Form 140 instructions
(https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140i.pdf
and the 2024 edition). Official whole returns are in
state_official_batch2/az.py.
"""

import pytest

from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput, UnsupportedInputError
from tenforty.state_facts import AZ
from tests.fixtures.ots_reference import evaluate_return, evaluate_returns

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


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "inputs,field",
    [
        ({"tax_exempt_interest": 1_000}, "taxable_exempt_interest"),
        ({"schedule_1_income": 1_000}, "taxable_other_income"),
        ({"schedule_1_income": -1_000}, "taxable_other_income"),
    ],
)
def test_federal_aggregates_require_the_arizona_part(year, inputs, field):
    """Lines 15 and 30: the federal amount does not say what Arizona taxes."""
    with pytest.raises(UnsupportedInputError) as raised:
        _az(year, w2_income=60_000, **inputs)
    assert raised.value.code == "required_fact"
    assert raised.value.identifier == f"state_facts.AZ.{field}"
    assert "explicit zero" in str(raised.value)
    _az(year, w2_income=60_000, state_facts=AZ(**{field: 0}), **inputs)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "inputs,facts",
    [
        ({"tax_exempt_interest": 1_000}, {"taxable_exempt_interest": 1_001}),
        ({"schedule_1_income": 1_000}, {"taxable_other_income": 1_001}),
        ({"schedule_1_income": -1_000}, {"taxable_other_income": 1}),
    ],
)
def test_arizona_part_cannot_exceed_the_federal_amount(year, inputs, facts):
    """The Arizona-taxed part is part of the federal amount."""
    with pytest.raises(UnsupportedInputError):
        _az(year, w2_income=60_000, state_facts=AZ(**facts), **inputs)


# Independent derivation, docs/validation/derivations/az-facts-2024-2025.md:
# Form 140 lines 15 (non-Arizona municipal interest added), 30 (taxable Social
# Security subtracted), 46 (2.5%, rounded half up) and 49 (dependent credit).
# O2's state tax refund stays in Arizona income: Form 140 has no subtraction
# for it.
FACT_CASES = {
    "X1": (
        dict(filing_status="Single", w2_income=60_000, tax_exempt_interest=5_000),
        dict(taxable_exempt_interest=2_000),
        {2024: (62_000, 47_400, 1_185), 2025: (62_000, 46_250, 1_156)},
    ),
    "X2": (
        dict(
            filing_status="Married/Joint",
            w2_income=120_000,
            num_dependents=2,
            tax_exempt_interest=4_000,
        ),
        dict(taxable_exempt_interest=4_000),
        {2024: (124_000, 94_800, 2_170), 2025: (124_000, 92_500, 2_113)},
    ),
    "O1": (
        dict(filing_status="Single", w2_income=60_000, schedule_1_income=8_000),
        dict(taxable_other_income=2_000),
        {2024: (62_000, 47_400, 1_185), 2025: (62_000, 46_250, 1_156)},
    ),
    "O2": (
        dict(filing_status="Single", w2_income=60_000, schedule_1_income=1_500),
        dict(taxable_other_income=1_500),
        {2024: (61_500, 46_900, 1_173), 2025: (61_500, 45_750, 1_144)},
    ),
    "O3": (
        dict(
            filing_status="Head_of_House",
            w2_income=40_000,
            num_dependents=1,
            schedule_1_income=3_000,
        ),
        dict(taxable_other_income=0),
        {2024: (40_000, 18_100, 353), 2025: (40_000, 16_375, 309)},
    ),
}


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("case", sorted(FACT_CASES))
def test_arizona_parts_match_the_derivation(case, year):
    """Lines 42, 45 and 52 of the derived returns."""
    inputs, facts, expected = FACT_CASES[case]
    result = _az(year, state_facts=AZ(**facts), **inputs)
    assert (
        result.state_adjusted_gross_income,
        result.state_taxable_income,
        result.state_total_tax,
    ) == expected[year]


US_INTEREST = "az.form_140.line_28.us_obligation_interest_taxed"


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "income,reported",
    [
        ({"taxable_interest": 1_000}, True),
        ({"ordinary_dividends": 1_000}, True),
        ({}, False),
    ],
)
def test_us_obligation_interest_is_reported(year, income, reported):
    """Line 28 is not an input; the return says it may hold taxed U.S. interest."""
    result = _az(year, w2_income=60_000, **income)
    assert (US_INTEREST in _assumption_ids(result)) is reported


@pytest.mark.parametrize(
    "backend",
    ["graph", pytest.param("ots", marks=pytest.mark.requires_ots)],
)
@pytest.mark.requires_ots_reference
def test_us_obligation_interest_is_reported_by_row(backend):
    """Each batch row carries its own record, on either engine."""
    frame = evaluate_returns(
        year=2025,
        state="AZ",
        w2_income=[60_000.0] * 3,
        taxable_interest=[1_000.0, 0.0, 0.0],
        ordinary_dividends=[0.0, 0.0, 500.0],
        backend=backend,
        mode="zip",
    )
    reported = [
        any(US_INTEREST in record for record in row)
        for row in frame["assumptions"].to_list()
    ]
    assert reported == [True, False, True]
