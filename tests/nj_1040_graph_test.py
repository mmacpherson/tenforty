"""New Jersey NJ-1040 on the graph: official values, inputs it refuses, facts and assumptions.

Value evidence (independent derivations from the NJ Division of Taxation
NJ-1040 forms and instruction booklets, made without tenforty output):
docs/validation/derivations/nj-gains-business-2023-2025.md (categories,
losses, NJ-DOP netting, table and schedule) and
docs/validation/derivations/nj-exemptions-rental-2024-2025.md (dependent and
senior exemptions, rents). The case tables are the ones the OTS tests use; on
the graph every case must match exactly, with no signature. Rate-schedule
amounts keep cents: whole-dollar rounding is optional (printed p. 4).
"""

import pytest

from tenforty import evaluate_return, evaluate_returns, state_facts
from tenforty.models import UnsupportedInputError

from .ots_nj_exemptions_rental_test import CASES as EXEMPTION_CASES
from .ots_nj_gains_business_test import CASES as GAINS_CASES

pytestmark = pytest.mark.requires_graph

YEARS = (2024, 2025)
PROPERTY_TAX = "nj.nj_1040.line_41.property_tax_deduction_not_claimed"
AGE_65 = "nj.nj_1040.age_65_from_federal_flag"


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
@pytest.mark.parametrize(
    "inputs",
    [
        {"schedule_1_income": 1_000},
        {"tax_exempt_interest": 1_000},
        {"state_adjustment": 1_000},
    ],
    ids=lambda inputs: next(iter(inputs)),
)
def test_inputs_without_an_nj_line_are_refused(year, inputs):
    """No NJ-1040 line can be identified for these, so graph refuses them."""
    with pytest.raises(UnsupportedInputError, match=r"New Jersey|NJ-1040"):
        _graph(year, w2_income=60_000, **inputs)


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
    ots = evaluate_return(year=2025, state="NJ", w2_income=60_000, backend="ots")
    assert PROPERTY_TAX not in {record.id for record in ots.assumptions}
