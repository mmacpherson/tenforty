"""VA-EMPTY-ITEMIZED. Structural comparison of the two deduction routes."""

import pytest

from tenforty import state_facts
from tests.fixtures.ots_reference import evaluate_return

pytestmark = [pytest.mark.requires_graph, pytest.mark.requires_ots]


@pytest.mark.parametrize("year,standard", [(2024, 8_500), (2025, 8_750)])
@pytest.mark.parametrize(
    "status", ["Single", "Married/Joint", "Married/Sep", "Head_of_House", "Widow(er)"]
)
def test_virginia_forced_itemized_zero_vs_standard(year, standard, status):
    """Independent derivation from Form 760 lines 10-11, printed p. 11.

    https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf#page=17
    https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2025-760-instructions.pdf#page=17
    With enough income to use the full deduction, replacing zero on line 10
    with line 11 lowers taxable income by the standard amount, twice that
    amount for Virginia status 2. OTS receives only an amount on line 10.
    """
    inputs = dict(year=year, state="VA", filing_status=status, w2_income=440_568)
    joint = status == "Married/Joint"
    facts = {"spouse_virginia_adjusted_gross_income": 0} if joint else {}
    forced = dict(inputs, standard_or_itemized="Itemized")
    ots = evaluate_return(**forced, backend="ots")
    graph = evaluate_return(
        **forced,
        backend="graph",
        state_facts=state_facts.VA(**facts) if joint else None,
    )
    zero = evaluate_return(
        **forced,
        backend="graph",
        state_facts=state_facts.VA(**facts, itemized_deductions=0),
    )
    ordinary = evaluate_return(
        **inputs,
        backend="graph",
        standard_or_itemized="Standard",
        state_facts=state_facts.VA(**facts),
    )
    assert (
        ots.federal_taxable_income
        == graph.federal_taxable_income
        == inputs["w2_income"]
    )
    assert graph.state_taxable_income == zero.state_taxable_income
    assert ots.state_taxable_income == ordinary.state_taxable_income
    assert zero.state_taxable_income - ots.state_taxable_income == standard * (
        2 if joint else 1
    )
