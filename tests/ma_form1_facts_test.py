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
