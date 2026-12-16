"""Graph PA-40, 2024 and 2025: income classes, whole dollars, refusals, Schedule SP.

Expected figures come from independent derivations made without tenforty
output:

- docs/validation/derivations/pa-business-gains-2023-2025.md and
  docs/validation/derivations/pa-rental-2024-2025.md, whose cases the OTS
  tests already pin; the graph must give the form's whole-dollar line 12.
- docs/validation/derivations/pa-2024-2025.md scenario 9 for Schedule SP.
- docs/validation/derivations/pa-sp-tei-iso-2024-2025.md for tax-exempt
  interest, incentive stock options and partial Tax Forgiveness.

The tie sweep derives line 12 by integer arithmetic from the rule itself:
line 11 x 3.07%, whole dollars, 50 cents and over up (PA-40 IN p. 4).
"""

from __future__ import annotations

import pytest

import tenforty
from tenforty.backends.graph import _load_resolved_graph
from tenforty.graphlib import FilingStatus, Runtime
from tenforty.models import UnsupportedInputError
from tenforty.state_facts import PA

from . import ots_pa_business_gains_test as business_gains
from . import ots_pa_rental_test as rental

pytestmark = pytest.mark.requires_graph

YEARS = (2024, 2025)
PA_JOINT_CLASSES = "pa.pa_40.joint_class_household_totals"


def _graph(year: int, filing_status: str = "Single", **inputs):
    return tenforty.evaluate_return(
        year=year, state="PA", filing_status=filing_status, backend="graph", **inputs
    )


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("case", business_gains.CASES, ids=lambda case: case.name)
def test_business_and_gains_match_the_derivation(case, year):
    """Lines 4 and 5 carry the derived business and gain amounts."""
    result = _graph(year, case.filing_status, **case.inputs)
    assert result.state_adjusted_gross_income == case.total_taxable_income
    assert result.state_taxable_income == case.adjusted_taxable_income
    assert result.state_total_tax == case.tax


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("case", rental.CASES, ids=lambda case: case.name)
def test_rental_matches_the_derivation(case, year):
    """Line 6 carries the derived rental amount; a loss offsets nothing."""
    result = _graph(
        year,
        case.filing_status,
        w2_income=case.w2_income,
        rental_income=case.rental_income,
    )
    assert result.state_adjusted_gross_income == case.total_taxable_income
    assert result.state_taxable_income == case.adjusted_taxable_income
    assert result.state_total_tax == case.tax


def _rule_tax(taxable: int) -> int:
    """Line 11 x 3.07%, whole dollars, half up: (307 x L11 + 5,000) // 10,000."""
    return (taxable * 307 + 5_000) // 10_000


EXACT_TIES = [
    taxable for taxable in range(0, 1_000_001) if taxable * 307 % 10_000 == 5_000
]


def test_every_whole_dollar_tie_under_a_million_rounds_up():
    """Every exact half-dollar line 12 product rounds up, as the rule says."""
    assert len(EXACT_TIES) == 100
    for year in YEARS:
        frame = tenforty.evaluate_returns(
            year=year,
            state="PA",
            filing_status="Single",
            w2_income=[float(taxable) for taxable in EXACT_TIES],
            backend="graph",
        )
        assert frame["state_total_tax"].to_list() == [
            _rule_tax(taxable) for taxable in EXACT_TIES
        ]


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("wages", "entered"), [(50_000.49, 50_000), (50_000.50, 50_001)]
)
def test_each_entry_is_rounded_to_whole_dollars(year, wages, entered):
    """Each income entry is a whole-dollar amount, 50 cents and over up."""
    result = _graph(year, w2_income=wages)
    assert result.state_taxable_income == entered
    assert result.state_total_tax == _rule_tax(entered)


@pytest.mark.parametrize("year", YEARS)
def test_short_and_long_gains_net_within_line_5_only(year):
    """PA-40 IN p. 17: no short/long split; a net class loss offsets nothing."""
    netted = _graph(
        year,
        w2_income=40_000,
        short_term_capital_gains=-3_000,
        long_term_capital_gains=5_000,
    )
    assert netted.state_taxable_income == 42_000
    lost = _graph(
        year,
        w2_income=40_000,
        short_term_capital_gains=-9_000,
        long_term_capital_gains=5_000,
    )
    assert lost.state_taxable_income == 40_000


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("filing_status", "amounts", "recorded"),
    [
        ("Married/Joint", {"self_employment_income": 20_000.0}, True),
        ("Married/Joint", {"long_term_capital_gains": -8_000.0}, True),
        ("Married/Joint", {"rental_income": 5_000.0}, True),
        ("Married/Joint", {}, False),
        ("Single", {"rental_income": 5_000.0}, False),
    ],
)
def test_joint_class_household_totals_are_reported(
    year, filing_status, amounts, recorded
):
    """Graph joint returns with a class amount report the household reading."""
    result = _graph(year, filing_status, w2_income=100_000, **amounts)
    ids = [record.id for record in result.assumptions]
    assert (PA_JOINT_CLASSES in ids) is recorded


@pytest.mark.parametrize("year", YEARS)
def test_tax_exempt_interest_requires_the_pa_taxable_part(year):
    """The federal amount does not say which obligations paid it."""
    with pytest.raises(UnsupportedInputError, match="taxable_exempt_interest"):
        _graph(year, w2_income=60_000, tax_exempt_interest=4_000)


@pytest.mark.parametrize("year", YEARS)
def test_pa_taxable_part_cannot_exceed_tax_exempt_interest(year):
    """The PA-taxable part is part of the federal amount."""
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        _graph(
            year,
            w2_income=60_000,
            tax_exempt_interest=1_000,
            state_facts=PA(taxable_exempt_interest=1_001),
        )


@pytest.mark.parametrize("year", YEARS)
def test_schedule_1_other_income_is_refused(year):
    """The aggregate does not identify its PA class or taxability."""
    with pytest.raises(UnsupportedInputError, match="classifies Schedule 1"):
        _graph(year, w2_income=60_000, schedule_1_income=1_000)


@pytest.mark.parametrize("year", YEARS)
def test_negative_incentive_stock_option_amount_is_refused(year):
    """PA compensation from an exercise is a nonnegative spread."""
    with pytest.raises(UnsupportedInputError, match="incentive stock options"):
        _graph(year, w2_income=60_000, incentive_stock_option_gains=-1_000)


# docs/validation/derivations/pa-sp-tei-iso-2024-2025.md, scenarios A and B.
@pytest.mark.parametrize("year", YEARS)
def test_other_states_bond_interest_is_pa_interest(year):
    """Scenario A: New Jersey bond interest is PA line 2 interest."""
    result = _graph(
        year,
        w2_income=60_000,
        tax_exempt_interest=4_000,
        state_facts=PA(taxable_exempt_interest=2_500),
    )
    assert result.state_taxable_income == 62_500
    assert result.state_total_tax == 1_919


@pytest.mark.parametrize("year", YEARS)
def test_incentive_stock_option_spread_is_pa_compensation(year):
    """Scenario B: the ISO spread is line 1a compensation."""
    result = _graph(year, w2_income=50_000, incentive_stock_option_gains=10_000)
    assert result.state_taxable_income == 60_000
    assert result.state_total_tax == 1_842


_STATUS = {
    "Single": "single",
    "Married/Joint": "married_joint",
    "Head_of_House": "head_of_household",
    "Married/Sep": "married_separate",
}


def _schedule_sp(year, filing_status, wages, children=0, pa_exempt_interest=0):
    runtime = Runtime(
        _load_resolved_graph(year), FilingStatus.from_str(_STATUS[filing_status])
    )
    runtime.set("pa_40_L1a_gross_compensation", wages)
    runtime.set("pa_40_L19b_dependent_children", children)
    runtime.set("pa_40_TaxExemptInterest", pa_exempt_interest)
    return {
        line: runtime.eval(node)
        for line, node in {
            "L12": "pa_40_L12_pa_tax_liability",
            "SP11": "pa_40_L20_eligibility_income",
            "L21": "pa_40_L21_tax_forgiveness_credit",
            "net": "pa_40_PATax",
        }.items()
    }


# (filing status, wages, children, PA-exempt interest) -> (L12, SP line 11,
# L21, L12 - L21). s9: pa-2024-2025.md; C-F: pa-sp-tei-iso-2024-2025.md.
SP_CASES = {
    "s9": (("Married/Joint", 20_000, 2, 0), (614, 20_000, 614, 0)),
    "C": (("Single", 7_000, 0, 0), (215, 7_000, 172, 43)),
    "D": (("Head_of_House", 26_000, 2, 0), (798, 26_000, 638, 160)),
    "E": (("Married/Joint", 14_600, 0, 500), (448, 15_100, 45, 403)),
    "F": (("Married/Joint", 23_700, 1, 0), (728, 23_700, 364, 364)),
}


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("label", SP_CASES)
def test_schedule_sp_tax_forgiveness(label, year):
    """Schedule SP lines 11 and 16 on the raw graph."""
    inputs, (l12, eligibility, forgiveness, net) = SP_CASES[label]
    assert _schedule_sp(year, *inputs) == {
        "L12": l12,
        "SP11": eligibility,
        "L21": forgiveness,
        "net": net,
    }


@pytest.mark.parametrize("year", YEARS)
def test_public_state_tax_is_line_12_before_forgiveness(year):
    """state_total_tax is PA-40 line 12, as on OTS; line 21 is not netted."""
    result = _graph(year, "Married/Joint", w2_income=20_000, num_dependents=2)
    assert result.state_total_tax == 614
