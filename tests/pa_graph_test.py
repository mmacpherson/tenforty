"""Graph PA-40, 2024 and 2025: income classes, whole dollars, refusals, Schedule SP.

Expected figures come from independent derivations made without tenforty
output:

- docs/validation/derivations/pa-business-gains-2023-2025.md and
  docs/validation/derivations/pa-rental-2024-2025.md, whose cases the OTS
  tests already pin; the graph must give the form's whole-dollar line 12.
- docs/validation/derivations/pa-2024-2025.md scenario 9 for Schedule SP.
- docs/validation/derivations/pa-sp-tei-iso-2024-2025.md for tax-exempt
  interest, incentive stock options and partial Tax Forgiveness.
- docs/validation/derivations/pa-mfs-deferrals-2024-2025.md for Schedule SP on
  married-filing-separately returns and for elective deferrals.

The tie sweep derives line 12 by integer arithmetic from the rule itself:
line 11 x 3.07%, whole dollars, 50 cents and over up (PA-40 IN p. 4).
"""

from __future__ import annotations

import pytest

from tenforty.backends.graph import _load_resolved_graph
from tenforty.graphlib import FilingStatus, Runtime
from tenforty.models import UnsupportedInputError
from tenforty.state_facts import PA
from tests.fixtures import ots_reference

from . import ots_pa_business_gains_test as business_gains
from . import ots_pa_rental_test as rental

pytestmark = pytest.mark.requires_graph

YEARS = (2024, 2025)
PA_JOINT_CLASSES = "pa.pa_40.joint_class_household_totals"
FEDERAL_WAGES = "pa.pa_40.line_1a.federal_wages"
FEDERAL_GAINS = "pa.pa_40.line_5.federal_gains"
MARRIED_TABLE = "pa.schedule_sp.married_table"
DEPENDENTS_ARE_CHILDREN = "pa.schedule_sp.dependents_are_children"


def _graph(year: int, filing_status: str = "Single", **inputs):
    return ots_reference.evaluate_return(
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


SINGLE_TABLE_1_LAST_COLUMN = 8_750
"""Above this a Single filer with no dependents gets no Tax Forgiveness, so
state_total_tax is line 12 (Schedule SP Eligibility Income Table 1)."""


def test_every_whole_dollar_tie_under_a_million_rounds_up():
    """Every exact half-dollar line 12 product rounds up, as the rule says."""
    assert len(EXACT_TIES) == 100
    forgiven = [t for t in EXACT_TIES if t <= SINGLE_TABLE_1_LAST_COLUMN]
    taxed = [t for t in EXACT_TIES if t > SINGLE_TABLE_1_LAST_COLUMN]
    for year in YEARS:
        frame = ots_reference.evaluate_returns(
            year=year,
            state="PA",
            filing_status="Single",
            w2_income=[float(taxable) for taxable in taxed],
            backend="graph",
        )
        assert frame["state_total_tax"].to_list() == [
            _rule_tax(taxable) for taxable in taxed
        ]
        for taxable in forgiven:
            runtime = Runtime(
                _load_resolved_graph(year), FilingStatus.from_str("single")
            )
            runtime.set("pa_40_L1a_gross_compensation", taxable)
            assert runtime.eval("pa_40_L12_pa_tax_liability") == _rule_tax(taxable)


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
def test_schedule_1_other_income_requires_the_pa_taxable_part(year):
    """The aggregate does not identify its PA class or taxability."""
    with pytest.raises(UnsupportedInputError) as raised:
        _graph(year, w2_income=60_000, schedule_1_income=1_000)
    assert raised.value.code == "required_fact"
    assert raised.value.identifier == "state_facts.PA.taxable_other_income"


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("other", "taxable"), [(1_000, 1_000), (1_000, 0), (-2_000, 0)]
)
def test_pa_taxable_other_income_is_taxed_once(year, other, taxable):
    """Line 9 is 60,000 plus the PA-taxable part, whatever its class."""
    result = _graph(
        year,
        w2_income=60_000,
        schedule_1_income=other,
        state_facts=PA(taxable_other_income=taxable),
    )
    assert result.state_taxable_income == 60_000 + taxable
    assert result.state_total_tax == _rule_tax(60_000 + taxable)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(("other", "taxable"), [(1_000, 1_001), (-1_000, 1)])
def test_pa_taxable_other_income_cannot_exceed_schedule_1_income(year, other, taxable):
    """The PA-taxable part is part of a positive federal amount."""
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        _graph(
            year,
            w2_income=60_000,
            schedule_1_income=other,
            state_facts=PA(taxable_other_income=taxable),
        )


@pytest.mark.parametrize("year", YEARS)
def test_nontaxable_other_income_is_eligibility_income(year):
    """Schedule SP counts nontaxable income such as alimony.

    Single, wages 6,000, alimony 2,000 (not PA-taxable): line 12 = 6,000 x
    3.07% = 184.20 -> 184; eligibility income 8,000; Table 1, no children,
    "does not exceed $8,000" -> 40% (PA-40 SP IN, Eligibility Income Table 1);
    184 x 0.4 = 73.60 -> 74; tax 184 - 74 = 110.
    """
    result = _graph(
        year,
        w2_income=6_000,
        schedule_1_income=2_000,
        state_facts=PA(taxable_other_income=0),
    )
    assert result.state_total_tax == 110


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


# PA-40 line 12 less line 21 (pa-sp-tei-iso-2024-2025.md scenarios C-F, the
# "12 - 21" column; pa-2024-2025.md scenario 9, "PA tax (L12 - L21)").
PUBLIC_SP_CASES = {
    "s9": ("Married/Joint", {"w2_income": 20_000, "num_dependents": 2}, 0),
    "C": ("Single", {"w2_income": 7_000}, 43),
    "D": ("Head_of_House", {"w2_income": 26_000, "num_dependents": 2}, 160),
    "E": (
        "Married/Joint",
        {
            "w2_income": 14_600,
            "tax_exempt_interest": 500,
            "state_facts": PA(taxable_exempt_interest=0),
        },
        403,
    ),
    "F": ("Married/Joint", {"w2_income": 23_700, "num_dependents": 1}, 364),
}


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("label", PUBLIC_SP_CASES)
def test_public_state_tax_is_after_tax_forgiveness(label, year):
    """state_total_tax is line 12 less the line 21 Tax Forgiveness Credit."""
    filing_status, inputs, net = PUBLIC_SP_CASES[label]
    assert _graph(year, filing_status, **inputs).state_total_tax == net


# pa-mfs-deferrals-2024-2025.md: (filing status, wages, dependents, facts) ->
# PA-40 line 12 less line 21.
MFS_CASES = {
    "G": (7_000, 0, {"spouse_eligibility_income": 7_000}, 86),
    "H": (
        7_000,
        0,
        {"spouse_eligibility_income": 7_000, "separated_from_spouse": True},
        43,
    ),
    "I": (7_000, 1, {"separated_from_spouse": True}, 0),
    "J": (40_000, 0, {}, 1_228),
}


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("label", MFS_CASES)
def test_married_filing_separately_schedule_sp(label, year):
    """Table 2 with both spouses' income, or Table 1 alone when separated."""
    wages, children, facts, net = MFS_CASES[label]
    result = _graph(
        year,
        "Married/Sep",
        w2_income=wages,
        num_dependents=children,
        state_facts=PA(**facts),
    )
    assert result.state_total_tax == net
    ids = [record.id for record in result.assumptions]
    assert (MARRIED_TABLE in ids) is (label == "G")


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(("wages", "children"), [(7_000, 0), (15_250, 0), (24_750, 1)])
def test_spouse_income_is_required_where_forgiveness_is_possible(year, wages, children):
    """Up to Table 2's last column the spouse's income decides the credit."""
    with pytest.raises(UnsupportedInputError) as raised:
        _graph(year, "Married/Sep", w2_income=wages, num_dependents=children)
    assert raised.value.code == "required_fact"
    assert raised.value.identifier == "state_facts.PA.spouse_eligibility_income"


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("wages", "children", "facts"),
    [
        (15_251, 0, {}),
        (24_751, 1, {}),
        (7_000, 0, {"separated_from_spouse": True}),
    ],
)
def test_spouse_income_is_not_required_where_it_cannot_matter(
    year, wages, children, facts
):
    """Above the last column, or when separated, the spouse's income is unused."""
    result = _graph(
        year,
        "Married/Sep",
        w2_income=wages,
        num_dependents=children,
        state_facts=PA(**facts),
    )
    assert MARRIED_TABLE not in [record.id for record in result.assumptions]


# (status, box 1, box 16) -> line 12 less line 21.
DEFERRAL_CASES = {
    "K": ("Single", 50_000, 55_000, 1_689),
    "L": ("Married/Joint", 90_000, 96_000, 2_947),
    "M": ("Single", 6_000, 7_000, 43),
}


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("label", DEFERRAL_CASES)
def test_box_16_state_wages_replace_box_1(label, year):
    """pa-mfs-deferrals-2024-2025.md K-M: box 16 is line 1a."""
    filing_status, box_1, box_16, net = DEFERRAL_CASES[label]
    result = _graph(
        year,
        filing_status,
        w2_income=box_1,
        state_facts=PA(state_wages=box_16),
    )
    assert result.state_total_tax == net
    assert FEDERAL_WAGES not in [record.id for record in result.assumptions]


@pytest.mark.parametrize("year", YEARS)
def test_box_16_already_holds_the_option_spread(year):
    """pa-sp-tei-iso-2024-2025.md B: line 1a 60,000, tax 1,842, counted once."""
    result = _graph(
        year,
        w2_income=50_000,
        incentive_stock_option_gains=10_000,
        state_facts=PA(state_wages=60_000),
    )
    assert result.state_total_tax == 1_842


@pytest.mark.parametrize("year", YEARS)
def test_zero_box_16_is_zero_compensation(year):
    """A supplied 0 is box 16, not an absent fact: line 1a is 0."""
    result = _graph(year, w2_income=50_000, state_facts=PA(state_wages=0))
    assert result.state_taxable_income == 0
    assert result.state_total_tax == 0


@pytest.mark.parametrize("backend", ["graph", "ots"])
@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("amounts", "expected"),
    [
        ({"w2_income": 50_000}, {FEDERAL_WAGES}),
        ({"taxable_interest": 1_000}, set()),
        ({"short_term_capital_gains": -500}, {FEDERAL_GAINS}),
        (
            {"w2_income": 50_000, "long_term_capital_gains": 2_000},
            {FEDERAL_WAGES, FEDERAL_GAINS},
        ),
    ],
)
def test_federal_wages_and_gains_are_reported(backend, year, amounts, expected):
    """Both engines enter box 1 wages and the federal gains as given."""
    result = ots_reference.evaluate_return(
        year=year, state="PA", filing_status="Single", backend=backend, **amounts
    )
    ids = {record.id for record in result.assumptions}
    assert ids & {FEDERAL_WAGES, FEDERAL_GAINS} == expected


@pytest.mark.parametrize("year", YEARS)
def test_overpayment_is_net_of_penalties(year):
    """Line 29: line 24 more than the total of lines 12, 25 and 27."""
    runtime = Runtime(_load_resolved_graph(year), FilingStatus.from_str("single"))
    runtime.set("pa_40_L1a_gross_compensation", 40_000)
    runtime.set("pa_40_L13_pa_tax_withheld", 2_000)
    runtime.set("pa_40_L27_penalties_interest", 100)
    assert runtime.eval("pa_40_L12_pa_tax_liability") == 1_228
    assert runtime.eval("pa_40_L29_overpayment") == 2_000 - 1_228 - 100


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(("dependents", "reported"), [(0, False), (1, True), (3, True)])
def test_dependents_are_children_is_reported_when_dependents_are_given(
    year, dependents, reported
):
    """Line 19b counts children only; any nonzero num_dependents is reported."""
    result = _graph(year, "Single", w2_income=9_000, num_dependents=dependents)
    records = [r for r in result.assumptions if r.id == DEPENDENTS_ARE_CHILDREN]
    assert bool(records) is reported
    if reported:
        assert "num_dependents" in records[0].text
        assert "federal" in records[0].text
