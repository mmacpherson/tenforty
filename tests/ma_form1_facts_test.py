"""Massachusetts Form 1: exemptions, the tax-exempt interest fact and refusals.

Rule sources (2024 and 2025 Form 1 and instructions; M.G.L. c.62 §3.B(b)):
line 2b is $1,000 per dependent; line 2c is $700 for each of you and your
spouse 65 or over ("x $ 700" printed on Form 1, page image checked against
the text layer, which misreads it as $1,700); Schedule B line 1 is Form 1040
lines 2a and 2b, and line 6a excludes interest on U.S. and Massachusetts
obligations, so the other-state part of tax-exempt interest is 5.0% income.
Massachusetts has no qualifying surviving spouse status. Expected values are
those rules applied to round inputs, not tenforty output.
"""

import pytest
from pydantic import ValidationError

from tenforty import evaluate_return
from tenforty.backends.graph import GraphBackend
from tenforty.models import (
    TaxReturnInput,
    UnsupportedInputError,
    UnsupportedReturnError,
)
from tenforty.state_facts import MA

pytestmark = pytest.mark.requires_graph

YEARS = [2024, 2025]


def _runtime(**inputs):
    runtime, _ = GraphBackend()._create_evaluator(TaxReturnInput(state="MA", **inputs))
    return runtime


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("status", "filer", "spouse", "expected"),
    [
        ("Single", True, False, 700),
        ("Married/Joint", True, False, 700),
        ("Married/Joint", True, True, 1_400),
        ("Married/Joint", False, True, 700),
    ],
)
def test_age_65_exemption_is_700_per_box(year, status, filer, spouse, expected):
    """Line 2c: $700 per box; the spouse box counts on a joint return."""
    runtime = _runtime(
        year=year,
        filing_status=status,
        w2_income=60_000,
        filer_65_or_older=filer,
        spouse_65_or_older=spouse,
    )
    assert runtime.eval("ma_1_L2c_age_65_exemption") == expected


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("dependents", [0, 1, 3])
def test_dependent_exemption_is_1000_each(year, dependents):
    """Line 2b: number of dependents times $1,000."""
    runtime = _runtime(
        year=year,
        filing_status="Married/Joint",
        w2_income=60_000,
        num_dependents=dependents,
    )
    assert runtime.eval("ma_1_L2b_dependent_exemptions") == 1_000 * dependents


@pytest.mark.parametrize("year", YEARS)
def test_nonzero_exempt_interest_requires_the_taxable_part(year):
    """The federal amount does not say which obligations paid it."""
    with pytest.raises(UnsupportedInputError) as refusal:
        evaluate_return(
            year=year,
            state="MA",
            w2_income=50_000,
            tax_exempt_interest=1_000,
            backend="graph",
        )
    assert refusal.value.identifier == "state_facts.MA.taxable_exempt_interest"


@pytest.mark.parametrize("year", YEARS)
def test_taxable_part_cannot_exceed_exempt_interest(year):
    """The other-state part is part of Form 1040 line 2a."""
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        evaluate_return(
            year=year,
            state="MA",
            w2_income=50_000,
            tax_exempt_interest=1_000,
            state_facts=MA(taxable_exempt_interest=1_001),
            backend="graph",
        )


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(("taxable", "added_tax"), [(0, 0), (400, 20), (1_000, 50)])
def test_taxable_part_is_five_percent_interest(year, taxable, added_tax):
    """Above the $24,000 table ceiling, line 20 is taxed at exactly 5%."""
    common = dict(year=year, state="MA", w2_income=50_000, backend="graph")
    base = evaluate_return(**common)
    result = evaluate_return(
        **common,
        tax_exempt_interest=1_000,
        state_facts=MA(taxable_exempt_interest=taxable),
    )
    assert result.state_total_tax - base.state_total_tax == added_tax
    assert (
        result.state_adjusted_gross_income - base.state_adjusted_gross_income == taxable
    )


# Independent derivation, blind, by two open-weight models (cold-derive run
# cold-ma-ma-facts-20261216T225514Z), each figure rechecked by hand against the
# 2024 and 2025 Form 1, its instructions and Schedule Y; the same in both
# years. Record, sources and the one disagreement (M2 line 22, settled by the
# printed table row 23,550-23,600 = $1,179): docs/validation/derivations/
# ma-2024-2025-worksheets.md, "State facts and rounding".
# case: (inputs, state facts, (line 3, line 9, line 14, line 16, line 19,
#        line 22, worksheet line 7, line 27, line 28, line 29, owed))
DERIVED = {
    "M1": (
        dict(filing_status="Single", w2_income=30_000, schedule_1_income=2_500),
        dict(taxable_other_income=2_500),
        (30_000, 2_500, 0, 2_000, 26_100, 1_305, 32_500, 0, 1_305, 0, 1_305),
    ),
    "M2": (
        dict(filing_status="Single", w2_income=30_000, schedule_1_income=-3_000),
        dict(taxable_other_income=0),
        (30_000, 0, 0, 2_000, 23_600, 1_179, 30_000, 0, 1_179, 0, 1_179),
    ),
    "M3": (
        dict(
            filing_status="Single", w2_income=6_000, short_term_capital_gains=8_000.40
        ),
        {},
        (6_000, 0, 0, 459, 1_141, 56, 14_000, 0, 736, 136, 600),
    ),
    "M4": (
        dict(filing_status="Head_of_House", w2_income=25_200.49),
        {},
        (25_200, 0, 0, 1_928, 16_472, 824, 25_200, 0, 824, 0, 824),
    ),
    "M5": (
        dict(filing_status="Single", w2_income=40_000),
        dict(state_wages=43_000),
        (43_000, 0, 0, 2_000, 36_600, 1_830, 43_000, 0, 1_830, 0, 1_830),
    ),
    "M6": (
        dict(filing_status="Single", w2_income=50_000),
        dict(charitable_deduction=2_000),
        (50_000, 0, 0, 4_000, 41_600, 2_080, 50_000, 0, 2_080, 0, 2_080),
    ),
    "M7": (
        dict(filing_status="Single", w2_income=9_000),
        dict(charitable_deduction=1_000),
        (9_000, 0, 0, 1_689, 2_911, 146, 9_000, 0, 146, 46, 100),
    ),
    "M8": (
        dict(filing_status="Single", w2_income=8_200),
        dict(charitable_deduction=500),
        (8_200, 0, 0, 1_127, 2_673, 134, 8_200, 0, 134, 114, 20),
    ),
    "M9": (
        dict(filing_status="Single", w2_income=60_000),
        dict(rent_paid=18_000),
        (60_000, 0, 4_000, 6_000, 49_600, 2_480, 60_000, 0, 2_480, 0, 2_480),
    ),
    "M10": (
        dict(filing_status="Married/Sep", w2_income=40_000),
        dict(rent_paid=6_000),
        (40_000, 0, 2_000, 4_000, 31_600, 1_580, 40_000, 0, 1_580, 0, 1_580),
    ),
    "M11": (
        dict(filing_status="Single", w2_income=30_000),
        dict(rent_paid=5_001),
        (30_000, 0, 2_501, 4_501, 21_099, 1_054, 30_000, 0, 1_054, 0, 1_054),
    ),
    "M12": (
        dict(filing_status="Single", w2_income=8_300),
        dict(rent_paid=6_000),
        (8_300, 0, 3_000, 3_635, 265, 14, 8_300, 0, 14, 0, 14),
    ),
}

DERIVED_NODES = (
    "ma_1_L3_wages",
    "ma_1_L9_other_income",
    "ma_1_L14_rental_deduction",
    "ma_1_L16_total",
    "ma_1_L19_ma_taxable_income",
    "ma_1_L22_ma_base_tax",
    "ma_1_L27_ws7",
    "ma_1_L27_no_tax_status",
    "ma_1_L28_ma_total_tax",
    "ma_1_L29_limited_income_credit",
    "ma_1_TaxAfterLimitedIncomeCredit",
)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("case", list(DERIVED))
def test_state_facts_match_the_independent_derivation(year, case):
    """Each derived line, and the public total after the credit."""
    inputs, facts, expected = DERIVED[case]
    tax_input = TaxReturnInput(year=year, state="MA", **inputs)
    tax_input._state_facts = facts
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    assert tuple(runtime.eval(node) for node in DERIVED_NODES) == expected
    result = evaluate_return(
        year=year,
        state="MA",
        **inputs,
        state_facts=MA(**facts) if facts else None,
        backend="graph",
    )
    assert result.state_total_tax == expected[-1]


@pytest.mark.parametrize("year", YEARS)
def test_nonzero_other_income_requires_the_taxable_part(year):
    """Schedule 1 line 8z does not say what Massachusetts taxes."""
    with pytest.raises(UnsupportedInputError) as refusal:
        evaluate_return(
            year=year,
            state="MA",
            w2_income=30_000,
            schedule_1_income=2_500,
            backend="graph",
        )
    assert refusal.value.identifier == "state_facts.MA.taxable_other_income"
    assert "0 is valid" in str(refusal.value)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("federal", [2_500, -3_000])
def test_taxable_other_income_cannot_exceed_a_positive_federal_amount(year, federal):
    """The Massachusetts part is part of a positive line 8z, else 0."""
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        evaluate_return(
            year=year,
            state="MA",
            w2_income=30_000,
            schedule_1_income=federal,
            state_facts=MA(taxable_other_income=2_501),
            backend="graph",
        )


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "fact", ["state_wages", "taxable_other_income", "rent_paid", "charitable_deduction"]
)
def test_negative_facts_are_refused(year, fact):
    """Each amount is nonnegative: the fact model refuses a negative value."""
    with pytest.raises(ValidationError, match="greater than or equal to 0"):
        MA(**{fact: -1})


@pytest.mark.parametrize("year", YEARS)
def test_supplied_zero_state_wages_replaces_federal_wages(year):
    """A supplied 0 is box 16, not an absent fact."""
    tax_input = TaxReturnInput(year=year, state="MA", w2_income=30_000)
    tax_input._state_facts = {"state_wages": 0}
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    assert runtime.eval("ma_1_L3_wages") == 0


@pytest.mark.parametrize("year", YEARS)
def test_widower_status_is_refused(year):
    """Massachusetts Form 1 has no qualifying surviving spouse status."""
    with pytest.raises(UnsupportedReturnError) as refusal:
        evaluate_return(
            year=year,
            state="MA",
            filing_status="Widow(er)",
            w2_income=50_000,
            backend="graph",
        )
    assert refusal.value.identifier == "ma_no_qualifying_surviving_spouse"
