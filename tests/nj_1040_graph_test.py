"""New Jersey NJ-1040 on the graph: official values, inputs it refuses, facts and assumptions.

Value evidence (independent derivations from the NJ Division of Taxation
NJ-1040 forms and instruction booklets, made without tenforty output):
docs/validation/derivations/nj-gains-business-2023-2025.md (categories,
losses, NJ-DOP netting, table and schedule) and
docs/validation/derivations/nj-exemptions-rental-2024-2025.md (dependent and
senior exemptions, rents), and docs/validation/derivations/nj-facts-2024-2025.md
(W-2 box 16 wages, other states' bond interest, unemployment and prizes, the
line 41 property tax deduction). The case tables are the ones the OTS tests use; on
the graph every case must match exactly, with no signature. Rate-schedule
amounts keep cents: whole-dollar rounding is optional (printed p. 4).
"""

from dataclasses import dataclass, field

import pytest

from tenforty import state_facts
from tenforty.models import UnsupportedInputError
from tests.fixtures.ots_reference import evaluate_return, evaluate_returns

from .ots_nj_exemptions_rental_test import CASES as EXEMPTION_CASES
from .ots_nj_gains_business_test import CASES as GAINS_CASES

pytestmark = pytest.mark.requires_graph

YEARS = (2024, 2025)
PROPERTY_TAX = "nj.nj_1040.line_41.property_tax_deduction_not_claimed"
AGE_65 = "nj.nj_1040.age_65_from_federal_flag"
FEDERAL_WAGES = "nj.nj_1040.line_15.federal_wages"
FEDERAL_GAINS = "nj.nj_1040.line_19.federal_gains"


@dataclass(frozen=True)
class FactCase:
    """One scenario of nj-facts-2024-2025.md, the same in 2024 and 2025."""

    name: str
    filing_status: str
    inputs: dict
    facts: dict
    gross_income: float
    taxable_income: float
    tax: float
    extra: dict = field(default_factory=dict)


# Independent derivation (cold-derive, two models agreeing), each line 43
# checked by hand against the printed Tax Table row or Tax Rate Schedule:
# docs/validation/derivations/nj-facts-2024-2025.md. Rate-schedule tax keeps
# cents (whole-dollar rounding is optional, instructions p. 4).
FACT_CASES = [
    # Line 15 = W-2 box 16, 64,000; Tax Table row 63,000-63,050, status 1.
    FactCase(
        "N1-box-16",
        "Single",
        {"w2_income": 60_000},
        {"state_wages": 64_000},
        64_000,
        63_000,
        1_990,
    ),
    # Line 16a = 2,000 + 1,200 (New York bonds); 16b = 1,800 (NJ municipal).
    # Rate Schedule, MFJ, 80,000-150,000: 107,200 x .05525 - 2,775.00.
    FactCase(
        "N2-box-16-exempt-interest",
        "Married/Joint",
        {"w2_income": 100_000, "taxable_interest": 2_000, "tax_exempt_interest": 3_000},
        {"state_wages": 106_000, "taxable_exempt_interest": 1_200},
        109_200,
        107_200,
        3_147.80,
    ),
    # Unemployment 5,000 is NJ-exempt; the 1,500 raffle prize is line 26.
    # Tax Table row 40,500-40,550, status 1.
    FactCase(
        "N3-unemployment-prize",
        "Single",
        {"w2_income": 40_000, "schedule_1_income": 6_500},
        {"taxable_other_income": 1_500},
        41_500,
        40_500,
        747,
    ),
    # Worksheet H: 9,000 property taxes; lines 6 and 10 exemptions 5,000.
    # Tax Table row 76,000-76,050, status 2.
    FactCase(
        "N4-property-tax-dependents",
        "Married/Joint",
        {"w2_income": 90_000, "num_dependents": 2},
        {"property_tax_deduction": 9_000},
        90_000,
        76_000,
        1_506,
    ),
    # Tenant: 18% of 20,000 rent = 3,600. Tax Table row 45,400-45,450.
    FactCase(
        "N5-tenant",
        "Single",
        {"w2_income": 50_000},
        {"property_tax_deduction": 3_600},
        50_000,
        45_400,
        1_017,
    ),
    # 18,000 property taxes, limited to 15,000 (Worksheet H line 2).
    # Rate Schedule, single, 75,000-500,000: 104,000 x .0637 - 2,126.25.
    FactCase(
        "N6-property-tax-limit",
        "Single",
        {"w2_income": 120_000},
        {"property_tax_deduction": 15_000},
        120_000,
        104_000,
        4_498.55,
    ),
]


def _graph(year, status="Single", **inputs):
    return evaluate_return(
        year=year, state="NJ", filing_status=status, backend="graph", **inputs
    )


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "case", GAINS_CASES + EXEMPTION_CASES, ids=lambda case: case.name
)
def test_graph_matches_the_independent_derivations(case, year):
    """Gross income (line 29), taxable income (line 42) and tax (line 54)."""
    result = _graph(year, case.filing_status, **case.inputs)
    assert result.state_adjusted_gross_income == pytest.approx(case.gross_income)
    assert result.state_taxable_income == pytest.approx(case.taxable_income)
    assert result.state_total_tax == pytest.approx(case.total_tax, abs=0.005)


@pytest.mark.parametrize("year", YEARS)
def test_auto_selects_graph(year):
    """NJ 2024-2025 is in graph scope, so auto prices it on the graph."""
    auto = evaluate_return(year=year, state="NJ", w2_income=60_000, backend="auto")
    assert PROPERTY_TAX in {record.id for record in auto.assumptions}


@pytest.mark.parametrize("year", YEARS)
def test_federal_adjustments_do_not_reduce_nj_gross_income(year):
    """Line 29 is built from categories: half SE tax and other federal adjustments stay in."""
    result = _graph(year, w2_income=40_000, self_employment_income=20_000)
    assert result.federal_adjusted_gross_income < 60_000
    assert result.state_adjusted_gross_income == 60_000


@pytest.mark.parametrize("year", YEARS)
def test_spouse_age_box_counts_only_on_a_joint_return(year):
    """Line 7: "If you are filing jointly, your spouse can take a $1,000 exemption"."""
    base = _graph(year, "Married/Sep", w2_income=50_000)
    spouse = _graph(year, "Married/Sep", w2_income=50_000, spouse_65_or_older=True)
    assert spouse.state_taxable_income == base.state_taxable_income
    joint = _graph(year, "Married/Joint", w2_income=50_000)
    joint_spouse = _graph(
        year, "Married/Joint", w2_income=50_000, spouse_65_or_older=True
    )
    assert joint.state_taxable_income - joint_spouse.state_taxable_income == 1_000
    assert AGE_65 in {record.id for record in joint_spouse.assumptions}
    assert AGE_65 not in {record.id for record in spouse.assumptions}


@pytest.mark.parametrize("year", YEARS)
def test_explicit_exemption_total_is_at_least_the_computed_lines(year):
    """dependent_exemptions is the line 13 total; below lines 6, 7, 10, 11 it is ignored."""
    two_children = {"w2_income": 80_000, "num_dependents": 2}
    computed = _graph(year, "Married/Joint", **two_children)
    assert computed.state_taxable_income == 80_000 - 5_000
    below = _graph(year, "Married/Joint", dependent_exemptions=4_000, **two_children)
    assert below.state_taxable_income == computed.state_taxable_income
    veteran = _graph(year, "Married/Joint", dependent_exemptions=11_000, **two_children)
    assert veteran.state_taxable_income == 80_000 - 11_000


@pytest.mark.parametrize("year", YEARS)
def test_state_adjustment_is_refused(year):
    """No NJ-1040 line can be identified for the deprecated aggregate."""
    with pytest.raises(UnsupportedInputError, match=r"New Jersey|NJ-1040"):
        _graph(year, w2_income=60_000, state_adjustment=1_000)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("case", FACT_CASES, ids=lambda case: case.name)
def test_facts_follow_the_independent_derivation(case, year):
    """Lines 29, 42 and 43 (line 54 here) of nj-facts-2024-2025.md."""
    result = _graph(
        year,
        case.filing_status,
        state_facts=state_facts.NJ(**case.facts),
        **case.inputs,
    )
    assert result.state_adjusted_gross_income == pytest.approx(case.gross_income)
    assert result.state_taxable_income == pytest.approx(case.taxable_income)
    assert result.state_total_tax == pytest.approx(case.tax, abs=0.005)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("inputs", "fact"),
    [
        ({"tax_exempt_interest": 1_000}, "taxable_exempt_interest"),
        ({"schedule_1_income": 1_000}, "taxable_other_income"),
        ({"schedule_1_income": -1_000}, "taxable_other_income"),
    ],
    ids=lambda value: value if isinstance(value, str) else next(iter(value)),
)
def test_federal_aggregates_require_the_nj_part(year, inputs, fact):
    """The federal amounts do not say what New Jersey taxes; 0 is an answer."""
    with pytest.raises(UnsupportedInputError, match=fact) as refusal:
        _graph(year, w2_income=60_000, **inputs)
    assert refusal.value.code == "required_fact"
    zero = _graph(
        year, w2_income=60_000, state_facts=state_facts.NJ(**{fact: 0}), **inputs
    )
    plain = _graph(year, w2_income=60_000)
    assert zero.state_adjusted_gross_income == plain.state_adjusted_gross_income
    assert zero.state_total_tax == plain.state_total_tax


@pytest.mark.parametrize("year", YEARS)
def test_taxable_exempt_interest_cannot_exceed_the_federal_amount(year):
    """Only part of tax_exempt_interest can be other states' bond interest."""
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        _graph(
            year,
            w2_income=60_000,
            tax_exempt_interest=1_000,
            state_facts=state_facts.NJ(taxable_exempt_interest=1_000.01),
        )


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    ("schedule_1_income", "taxable"),
    [(1_000, 1_000.01), (-1_000, 1)],
    ids=["above", "not-positive"],
)
def test_taxable_other_income_cannot_exceed_a_positive_federal_amount(
    year, schedule_1_income, taxable
):
    """The NJ-taxable part is part of a positive schedule_1_income."""
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        _graph(
            year,
            w2_income=60_000,
            schedule_1_income=schedule_1_income,
            state_facts=state_facts.NJ(taxable_other_income=taxable),
        )


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "facts",
    [
        {"state_wages": -1},
        {"taxable_exempt_interest": -1},
        {"taxable_other_income": -1},
    ],
    ids=lambda facts: next(iter(facts)),
)
def test_negative_nj_amounts_are_refused(year, facts):
    """Box 16 wages and the NJ-taxable parts are nonnegative amounts."""
    with pytest.raises(ValueError):
        _graph(
            year,
            w2_income=60_000,
            tax_exempt_interest=1_000,
            schedule_1_income=1_000,
            state_facts=state_facts.NJ(
                **{"taxable_exempt_interest": 0, "taxable_other_income": 0, **facts}
            ),
        )


@pytest.mark.parametrize("year", YEARS)
def test_property_tax_deduction_above_the_worksheet_h_limit_is_refused(year):
    """Worksheet H line 2 limits the deduction to $15,000."""
    at_limit = _graph(
        year,
        w2_income=200_000,
        state_facts=state_facts.NJ(property_tax_deduction=15_000),
    )
    assert at_limit.state_taxable_income == 200_000 - 1_000 - 15_000
    with pytest.raises(UnsupportedInputError, match=r"\$15,000"):
        _graph(
            year,
            w2_income=200_000,
            state_facts=state_facts.NJ(property_tax_deduction=15_000.01),
        )


@pytest.mark.parametrize("year", YEARS)
def test_box_16_replaces_box_1_and_silences_the_wage_assumption(year):
    """Line 15 is W-2 box 16; absent, box 1 is used and the reading reported."""
    federal = _graph(year, w2_income=60_000)
    assert federal.state_adjusted_gross_income == 60_000
    (record,) = [r for r in federal.assumptions if r.id == FEDERAL_WAGES]
    assert record.input_path == "state_facts.NJ.state_wages"
    assert "401(k)" in record.text
    assert "state_wages" in record.text
    lower = _graph(year, w2_income=60_000, state_facts=state_facts.NJ(state_wages=0))
    assert lower.state_adjusted_gross_income == 0
    assert FEDERAL_WAGES not in {r.id for r in lower.assumptions}
    assert FEDERAL_WAGES not in {r.id for r in _graph(year).assumptions}


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("backend", ["graph", "ots"])
def test_federal_wages_and_gains_are_reported_on_both_backends(year, backend):
    """Both backends take box 1 on line 15 and the federal gains on line 19."""
    result = evaluate_return(
        year=year,
        state="NJ",
        w2_income=60_000,
        long_term_capital_gains=-3_000,
        backend=backend,
    )
    reported = {record.id for record in result.assumptions}
    assert {FEDERAL_WAGES, FEDERAL_GAINS} <= reported
    (gains,) = [r for r in result.assumptions if r.id == FEDERAL_GAINS]
    assert "carryover" in gains.text
    quiet = evaluate_return(
        year=year, state="NJ", taxable_interest=500, backend=backend
    )
    assert not {FEDERAL_WAGES, FEDERAL_GAINS} & {r.id for r in quiet.assumptions}


@pytest.mark.filterwarnings("ignore::tenforty.models.LegacyItemizedDeductionsWarning")
@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "inputs",
    [
        {"state_and_local_taxes": 9_000},
        {"itemized_deductions": 5_000},
        {"federal_itemized": {"regular_tax": 5_000, "amt": 5_000}},
    ],
    ids=lambda inputs: next(iter(inputs)),
)
def test_federal_itemized_expenses_require_the_nj_deductions(year, inputs):
    """NJ has no itemized deduction; its lines 31 and 41 must be supplied."""
    with pytest.raises(UnsupportedInputError, match="property_tax_deduction"):
        _graph(year, w2_income=90_000, **inputs)
    with pytest.raises(UnsupportedInputError):
        _graph(
            year,
            w2_income=90_000,
            state_facts=state_facts.NJ(property_tax_deduction=0),
            **inputs,
        )
    supplied = _graph(
        year,
        w2_income=90_000,
        state_facts=state_facts.NJ(
            property_tax_deduction=0, medical_expense_deduction=0
        ),
        **inputs,
    )
    plain = _graph(year, w2_income=90_000)
    assert supplied.state_total_tax == plain.state_total_tax


@pytest.mark.parametrize("year", YEARS)
def test_prepared_deductions_reduce_taxable_income(year):
    """Line 42 = line 29 - line 38 (with line 31) - line 41."""
    result = _graph(
        year,
        w2_income=90_000,
        state_facts=state_facts.NJ(
            property_tax_deduction=8_000, medical_expense_deduction=500
        ),
    )
    assert result.state_taxable_income == 90_000 - 1_000 - 500 - 8_000
    assert PROPERTY_TAX not in {record.id for record in result.assumptions}


@pytest.mark.parametrize("year", YEARS)
def test_negative_prepared_deduction_is_refused(year):
    """A prepared deduction is a nonnegative amount."""
    with pytest.raises(ValueError):
        _graph(
            year,
            w2_income=90_000,
            state_facts=state_facts.NJ(property_tax_deduction=-1),
        )


def test_property_tax_assumption_is_reported_on_every_graph_row_without_the_fact():
    """The zero line 41 is a choice between common situations, so it is reported."""
    (record,) = [
        record
        for record in _graph(2025, w2_income=60_000).assumptions
        if record.id == PROPERTY_TAX
    ]
    assert record.input_path == "state_facts.NJ.property_tax_deduction"
    assert record.value == 0
    frame = evaluate_returns(
        year=2025,
        state="NJ",
        filing_status=["Single", "Married/Joint"],
        w2_income=60_000,
        backend="graph",
    )
    assert all(
        any(PROPERTY_TAX in item for item in row) for row in frame["assumptions"]
    )


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_does_not_report_the_property_tax_assumption():
    """OTS NJ computes no line 41 either, but the reading is the graph's."""
    ots = evaluate_return(year=2025, state="NJ", w2_income=60_000, backend="ots")
    assert PROPERTY_TAX not in {record.id for record in ots.assumptions}


@pytest.mark.parametrize("year", YEARS)
def test_supplied_exempt_interest_fact_suppresses_the_generic_assumption(year):
    """With the other-state part given, the interest is not left unread."""
    result = _graph(
        year,
        w2_income=60_000,
        tax_exempt_interest=1_000,
        state_facts=state_facts.NJ(taxable_exempt_interest=0),
    )
    assert "state.tax_exempt_interest.not_added" not in {
        record.id for record in result.assumptions
    }


# Tax Rate Schedules, 2024 and 2025 NJ-1040 instructions p. 63 (rates and
# subtractions the same both years): Table A (Single) over $75,000 to
# $500,000, line 42 x .0637 - $2,126.25; Table B (joint) over $150,000 to
# $500,000, line 42 x .0637 - $4,042.50. Line 42 is wages less the $1,000
# regular exemption per person (line 6). Entries are dollars and cents (p. 4,
# "Rounding"); the sub-cent product is entered to the cent, half up
# (tenforty-s48h.110). Independent derivation from the form, 2026-12-19:
#   Single 137,777: 136,777 x .0637 = 8,712.6949 - 2,126.25 = 6,586.4449 -> 6,586.44
#   Single 250,000: 249,000 x .0637 = 15,861.30 - 2,126.25 = 13,735.05
#   Single 101,050: 100,050 x .0637 = 6,373.185 - 2,126.25 = 4,246.935 -> 4,246.94 (tie)
#   Joint 152,051: 150,051 x .0637 = 9,558.2487 - 4,042.50 = 5,515.7487 -> 5,515.75
RATE_SCHEDULE_CENTS = [
    ("Single", 137_777, 6_586.44),
    ("Single", 250_000, 13_735.05),
    ("Single", 101_050, 4_246.94),
    ("Married/Joint", 152_051, 5_515.75),
]


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(("status", "wages", "expected"), RATE_SCHEDULE_CENTS)
def test_rate_schedule_tax_is_rounded_to_the_cent(year, status, wages, expected):
    """Line 43 from the Tax Rate Schedules is to the cent, a half cent up."""
    result = evaluate_return(
        year=year, state="NJ", filing_status=status, w2_income=wages, backend="graph"
    )
    assert result.state_total_tax == expected
