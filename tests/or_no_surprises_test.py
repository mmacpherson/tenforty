"""Oregon OR-40 no-surprises readings, 2024 and 2025.

Values in CASES are an independent derivation, archived in
docs/validation/derivations/or-no-surprises-2024-2025.md: two models working
blind from Oregon Department of Revenue documents, each figure rechecked by
hand from the OR-40 instructions (tax tables, rate charts, Table 4, Table 5,
the exemption credit worksheet) and Schedule OR-A before tenforty ran. Federal
AGI and Form 1040 line 22 are stipulated, as in tests/oregon_graph_test.py, so
the federal return does not enter the expectation.
"""

import json
from functools import lru_cache

import pytest

import tenforty
from tenforty import FederalItemized
from tenforty.backends.graph import _load_resolved_graph
from tenforty.graphlib import FilingStatus, Graph, Runtime
from tenforty.models import UnsupportedInputError
from tenforty.state_facts import OR
from tests.fixtures.ots_reference import evaluate_return

pytestmark = pytest.mark.requires_graph

STIPULATED = (
    "us_1040_L11_agi",
    "us_1040_L22_tax_after_credits",
    "us_form_8863_L9_refundable_aotc",
    "us_schedule_1a_L13_qualified_tips_deduction",
    "us_schedule_1a_L21_qualified_overtime_deduction",
    "us_schedule_1a_L30_car_loan_interest_deduction",
)
STATUS = {
    "Single": "single",
    "Married/Joint": "married_joint",
    "Head_of_House": "head_of_household",
}

# (case, year, status, stipulated federal and Oregon fact inputs, expected
# OR-40 lines). Inputs name graph nodes without the or_40_ prefix.
CASES = [
    # R1: Social Security 6,000 and an Oregon refund 4,000 in federal AGI.
    (
        "R1",
        2024,
        "Single",
        {
            "agi": 70_000,
            "l22": 6_000,
            "Schedule1Income": 10_000,
            "TaxableOtherIncome": 0,
        },
        {
            "L18_federal_tax_subtraction": 6_000,
            "L23_or_taxable_income": 51_255,
            "L25_or_bracket_tax": 4_183,
            "ExemptionCredit": 249,
            "L32_or_total_tax": 3_934,
        },
    ),
    (
        "R1",
        2025,
        "Single",
        {
            "agi": 70_000,
            "l22": 6_000,
            "Schedule1Income": 10_000,
            "TaxableOtherIncome": 0,
        },
        {
            "L18_federal_tax_subtraction": 6_000,
            "L23_or_taxable_income": 51_165,
            "L25_or_bracket_tax": 4_167,
            "ExemptionCredit": 256,
            "L32_or_total_tax": 3_911,
        },
    ),
    # R2: 1,500 California and 500 Oregon municipal bond interest.
    (
        "R2",
        2024,
        "Single",
        {
            "agi": 60_000,
            "l22": 5_000,
            "TaxExemptInterest": 2_000,
            "OtherStateBondInterest": 1_500,
        },
        {
            "L12_or_total_additions": 1_500,
            "L23_or_taxable_income": 53_755,
            "L25_or_bracket_tax": 4_402,
            "L32_or_total_tax": 4_153,
        },
    ),
    (
        "R2",
        2025,
        "Single",
        {
            "agi": 60_000,
            "l22": 5_000,
            "TaxExemptInterest": 2_000,
            "OtherStateBondInterest": 1_500,
        },
        {
            "L12_or_total_additions": 1_500,
            "L23_or_taxable_income": 53_665,
            "L25_or_bracket_tax": 4_386,
            "L32_or_total_tax": 4_130,
        },
    ),
    # R3: joint, both 65 or older: two line 17 boxes at $1,000.
    (
        "R3",
        2024,
        "Married/Joint",
        {"agi": 60_000, "l22": 3_000, "Filer65": 1, "Spouse65": 1},
        {
            "StdDed": 7_495,
            "L23_or_taxable_income": 49_505,
            "L25_or_bracket_tax": 3_734,
            "ExemptionCredit": 498,
            "L32_or_total_tax": 3_236,
        },
    ),
    (
        "R3",
        2025,
        "Married/Joint",
        {"agi": 60_000, "l22": 3_000, "Filer65": 1, "Spouse65": 1},
        {
            "StdDed": 7_670,
            "L23_or_taxable_income": 49_330,
            "L25_or_bracket_tax": 3_699,
            "ExemptionCredit": 512,
            "L32_or_total_tax": 3_187,
        },
    ),
    # R4: Schedule OR-ASC codes 390, 391 and 392.
    (
        "R4",
        2025,
        "Single",
        {"agi": 70_000, "l22": 6_500, "tips": 6_000, "overtime": 2_000, "car": 1_000},
        {
            "L20_or_total_subtractions": 15_500,
            "L23_or_taxable_income": 51_665,
            "L25_or_bracket_tax": 4_211,
            "L32_or_total_tax": 3_955,
        },
    ),
    # R5: Schedule OR-A line 23 of 14,500 (Oregon income tax left out).
    (
        "R5",
        2024,
        "Single",
        {"agi": 90_000, "l22": 10_000, "L22_itemized": 14_500},
        {
            "L18_federal_tax_subtraction": 8_250,
            "L22_deduction": 14_500,
            "L23_or_taxable_income": 67_250,
            "L25_or_bracket_tax": 5_582,
            "L32_or_total_tax": 5_333,
        },
    ),
    (
        "R5",
        2025,
        "Single",
        {"agi": 90_000, "l22": 10_000, "L22_itemized": 14_500},
        {
            "L18_federal_tax_subtraction": 8_500,
            "L22_deduction": 14_500,
            "L23_or_taxable_income": 67_000,
            "L25_or_bracket_tax": 5_553,
            "L32_or_total_tax": 5_297,
        },
    ),
    # R6: head of household, 65 or older, one dependent.
    (
        "R6",
        2024,
        "Head_of_House",
        {"agi": 40_000, "l22": 1_000, "Filer65": 1, "RegularExemptions": 1},
        {
            "StdDed": 5_620,
            "L23_or_taxable_income": 33_380,
            "L25_or_bracket_tax": 2_317,
            "ExemptionCredit": 498,
            "L32_or_total_tax": 1_819,
        },
    ),
    (
        "R6",
        2025,
        "Head_of_House",
        {"agi": 40_000, "l22": 1_000, "Filer65": 1, "RegularExemptions": 1},
        {
            "StdDed": 5_760,
            "L23_or_taxable_income": 33_240,
            "L25_or_bracket_tax": 2_290,
            "ExemptionCredit": 512,
            "L32_or_total_tax": 1_778,
        },
    ),
]
FEDERAL = {
    "agi": "us_1040_L11_agi",
    "l22": "us_1040_L22_tax_after_credits",
    "tips": "us_schedule_1a_L13_qualified_tips_deduction",
    "overtime": "us_schedule_1a_L21_qualified_overtime_deduction",
    "car": "us_schedule_1a_L30_car_loan_interest_deduction",
}


@lru_cache
def _component_graph(year):
    data = json.loads(_load_resolved_graph(year).to_json())
    for node in data["nodes"].values():
        if node.get("name") in STIPULATED:
            node["op"] = {"type": "input"}
            data["inputs"].append(node["id"])
    return Graph.from_json(json.dumps(data))


def _runtime(year, status, inputs):
    runtime = Runtime(_component_graph(year), FilingStatus.from_str(STATUS[status]))
    names = {
        node.get("name")
        for node in json.loads(_component_graph(year).to_json())["nodes"].values()
    }
    for name in STIPULATED:
        if name in names:
            runtime.set(name, 0)
    for key, value in inputs.items():
        runtime.set(FEDERAL.get(key, f"or_40_{key}"), value)
    return runtime


@pytest.mark.parametrize(
    "case,year,status,inputs,expected",
    CASES,
    ids=[f"{case[0]}-{case[1]}" for case in CASES],
)
def test_derived_or_40_lines(case, year, status, inputs, expected):
    """Independent derivation R1-R6 (see the module docstring)."""
    runtime = _runtime(year, status, inputs)
    observed = {line: runtime.eval(f"or_40_{line}") for line in expected}
    assert observed == expected


def _or(year=2025, **inputs):
    return evaluate_return(
        year=year,
        state="OR",
        backend="graph",
        **{"w2_income": 60_000, **inputs},
    )


def _ids(result):
    return {record.id for record in result.assumptions}


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "inputs,fact",
    [
        ({"schedule_1_income": 5_000}, "taxable_other_income"),
        ({"schedule_1_income": -5_000}, "taxable_other_income"),
        ({"tax_exempt_interest": 1_000}, "taxable_exempt_interest"),
    ],
)
def test_federal_aggregates_require_the_oregon_part(year, inputs, fact):
    """Schedule 1 income and tax-exempt interest need the part Oregon taxes."""
    with pytest.raises(UnsupportedInputError, match=fact) as refusal:
        _or(year, **inputs)
    assert "zero" in str(refusal.value)
    _or(year, **inputs, state_facts=OR(**{fact: 0}))


@pytest.mark.parametrize("year", [2024, 2025])
def test_the_oregon_part_cannot_exceed_the_federal_amount(year):
    """Each fact is bounded by its federal amount, as in the other states."""
    with pytest.raises(UnsupportedInputError):
        _or(year, schedule_1_income=1_000, state_facts=OR(taxable_other_income=2_000))
    with pytest.raises(UnsupportedInputError):
        _or(year, schedule_1_income=-1_000, state_facts=OR(taxable_other_income=1))
    with pytest.raises(UnsupportedInputError):
        _or(
            year,
            tax_exempt_interest=1_000,
            state_facts=OR(taxable_exempt_interest=2_000),
        )


@pytest.mark.parametrize("year", [2024, 2025])
def test_taxed_other_income_and_exempt_interest_change_taxable_income(year):
    """The exempt part is subtracted; the other-state part is added."""
    base = _or(year).state_taxable_income
    other = _or(
        year, schedule_1_income=5_000, state_facts=OR(taxable_other_income=2_000)
    )
    interest = _or(
        year, tax_exempt_interest=3_000, state_facts=OR(taxable_exempt_interest=1_200)
    )
    assert other.state_adjusted_gross_income == 65_000
    assert interest.state_taxable_income == base + 1_200
    assert "state.tax_exempt_interest.not_added" not in _ids(interest)


@pytest.mark.parametrize("year", [2024, 2025])
def test_us_obligation_interest_is_reported_where_interest_meets_tax(year):
    """Schedule OR-ASC code 315 has no input, so it is reported, not guessed."""
    record = "or.schedule_or_asc.code_315.us_obligation_interest_taxed"
    assert record in _ids(_or(year, taxable_interest=500))
    assert record in _ids(_or(year, ordinary_dividends=500))
    assert record not in _ids(_or(year))
    assert record not in _ids(_or(year, w2_income=0, taxable_interest=500))


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "status,threshold", [("Single", 125_000), ("Married/Joint", 200_000)]
)
def test_portland_area_taxes_reported_only_above_their_threshold(
    year, status, threshold
):
    """Metro SHS and Multnomah PFA start above $125,000 / $200,000 OR taxable income."""
    record = "or.local_income_tax_not_included"
    low = _or(year, filing_status=status, w2_income=threshold)
    high = _or(year, filing_status=status, w2_income=threshold + 40_000)
    assert low.state_taxable_income <= threshold
    assert high.state_taxable_income > threshold
    assert record not in _ids(low)
    assert record in _ids(high)


STANDARD_DEDUCTION_SINGLE = {2024: 2_745, 2025: 2_835}  # OR-40 Table 5


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "itemizing",
    [
        {"federal_itemized": FederalItemized(regular_tax=30_000, amt=30_000)},
        {"state_and_local_taxes": 2_000},
        {"itemized_deductions": 30_000, "standard_or_itemized": "Itemized"},
    ],
)
def test_federal_itemized_expenses_require_schedule_or_a(year, itemizing):
    """The maintainer, 2026-12-18: required as Virginia requires its Schedule A."""
    with pytest.raises(UnsupportedInputError, match="itemized_deductions") as refusal:
        _or(year, **itemizing)
    assert "0 is valid" in str(refusal.value)
    _or(year, **itemizing, state_facts=OR(itemized_deductions=0))


@pytest.mark.parametrize("year", [2024, 2025])
def test_schedule_or_a_takes_the_larger_deduction(year):
    """Line 18 is the larger of Schedule OR-A and the standard deduction."""
    itemized = FederalItemized(regular_tax=30_000, amt=30_000)
    record = "or.schedule_or_a.itemized_deductions_not_supplied"
    zero = _or(year, federal_itemized=itemized, state_facts=OR(itemized_deductions=0))
    supplied = _or(
        year, federal_itemized=itemized, state_facts=OR(itemized_deductions=20_000)
    )
    small = _or(
        year, federal_itemized=itemized, state_facts=OR(itemized_deductions=100)
    )
    assert supplied.state_taxable_income == zero.state_taxable_income - (
        20_000 - STANDARD_DEDUCTION_SINGLE[year]
    )
    assert small.state_taxable_income == zero.state_taxable_income
    assert record not in _ids(zero) | _ids(supplied) | _ids(small)


@pytest.mark.parametrize("year", [2024, 2025])
def test_forced_standard_reports_only_an_itemized_total_above_line_17(year):
    """A forced federal standard deduction needs no Schedule OR-A fact.

    The record fires only where the federal itemized total beats Oregon's
    standard deduction.
    """
    record = "or.schedule_or_a.itemized_deductions_not_supplied"
    standard = {"standard_or_itemized": "Standard"}
    large = _or(
        year,
        federal_itemized=FederalItemized(regular_tax=30_000, amt=30_000),
        **standard,
    )
    below = _or(year, itemized_deductions=1_000, **standard)
    assert record in _ids(large)
    assert record not in _ids(below)
    assert record not in _ids(_or(year))


def test_age_65_boxes_follow_the_federal_spouse_rule():
    """Line 17c counts on a separate return too, $1,000.

    spouse_65_or_older is refused on statuses without a spouse box. The
    federal subtraction stays at the $4,250 separate-return cap either way, so
    only line 17 moves.
    """
    base = _or(filing_status="Married/Sep")
    separate = _or(filing_status="Married/Sep", spouse_65_or_older=True)
    assert base.federal_income_tax > 4_250
    assert separate.federal_income_tax > 4_250
    assert separate.state_taxable_income == base.state_taxable_income - 1_000


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "inputs",
    [
        {"num_dependents": 2},
        {"filer_65_or_older": True},
        {
            "filing_status": "Married/Joint",
            "filer_65_or_older": True,
            "spouse_65_or_older": True,
            "num_dependents": 1,
        },
        {"filing_status": "Married/Sep", "spouse_65_or_older": True},
        {
            "filing_status": "Head_of_House",
            "filer_65_or_older": True,
            "num_dependents": 1,
        },
    ],
)
def test_ots_map_passes_dependents_and_age_boxes(year, inputs):
    """OR-40 lines 6c, 17a and 17c reach OTS (tenforty-3nvf); it agrees with graph.

    Below $50,000 of taxable income the engines price the table to within the
    parity tolerance; at these incomes they are within $1.
    """
    args = {"year": year, "state": "OR", "w2_income": 60_000, **inputs}
    ots = evaluate_return(**args, backend="ots")
    graph = evaluate_return(**args, backend="graph")
    assert ots.state_taxable_income == graph.state_taxable_income
    assert abs(ots.state_total_tax - graph.state_total_tax) <= 1


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    "name", ["qualified_tips", "qualified_overtime", "vehicle_loan_interest"]
)
def test_ots_refuses_the_schedule_1a_subtractions_it_cannot_take(name):
    """OTS gets no Schedule OR-ASC codes 390-392; graph computes them."""
    with pytest.raises(UnsupportedInputError, match=r"tenforty-s48h\.119"):
        evaluate_return(
            year=2025, state="OR", w2_income=60_000, backend="ots", **{name: 1_000}
        )


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    "inputs,record",
    [
        ({"schedule_1_income": 3_000}, "or.ots.schedule_1_income.taxed"),
        (
            {"state_and_local_taxes": 9_000},
            "or.ots.schedule_or_a.itemized_deductions_not_used",
        ),
        (
            {"taxable_interest": 500},
            "or.schedule_or_asc.code_315.us_obligation_interest_taxed",
        ),
    ],
)
@pytest.mark.requires_ots_reference
def test_ots_reports_what_its_map_leaves_out(inputs, record):
    """Each OTS record fires only on a return that has the item."""
    args = {"year": 2025, "state": "OR", "w2_income": 60_000, "backend": "ots"}
    assert record in _ids(evaluate_return(**args, **inputs))
    assert record not in _ids(evaluate_return(**args))


def test_state_facts_available_lists_the_oregon_facts():
    """Discovery names the facts this page documents."""
    names = {
        descriptor.name for descriptor in tenforty.state_facts.available("OR", 2025)
    }
    assert names == {
        "itemized_deductions",
        "spouse_claims_itemized_deductions",
        "taxable_exempt_interest",
        "taxable_other_income",
    }


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_itemized_record_needs_an_amount_above_line_17():
    """$1,000 of federal itemized expenses cannot beat the $2,835 line 17."""
    result = evaluate_return(
        year=2025,
        state="OR",
        w2_income=60_000,
        itemized_deductions=1_000,
        backend="ots",
    )
    assert "or.ots.schedule_or_a.itemized_deductions_not_used" not in _ids(result)


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "federal, spouse_itemizes, amount, expected",
    [
        ("Standard", None, None, True),
        ("Itemized", None, 0, True),
        ("Standard", None, 7000, False),
        ("Standard", True, 0, False),
        ("Standard", True, 100, False),
        ("Itemized", False, 7000, True),
    ],
)
def test_or_separate_spouse_eligibility(
    year, federal, spouse_itemizes, amount, expected
):
    """OR-40 line 17c follows the state election independently of federal Schedule A."""
    facts = {}
    if amount is not None:
        facts["itemized_deductions"] = amount
    if spouse_itemizes is not None:
        facts["spouse_claims_itemized_deductions"] = spouse_itemizes
    args = dict(
        year=year,
        state="OR",
        filing_status="Married/Sep",
        spouse_65_or_older=True,
        w2_income=60000,
        standard_or_itemized=federal,
        state_facts=OR(**facts),
    )
    key = "or.or_40.line_17c.spouse_eligibility"
    result = evaluate_return(**args)
    records = [a for a in result.assumptions if a.id == key]
    assert len(records) == int(expected)
    if records:
        (record,) = records
        assert record.state == "OR"
        assert record.input_path == "spouse_65_or_older"
        assert "no gross income" in record.text
        assert "another taxpayer's dependent" in record.text
        assert "filing" not in record.text
    frame = tenforty.evaluate_returns(**args)
    assert list(frame["assumptions"][0]) == [a.to_json() for a in result.assumptions]


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("backend", ["graph", "ots"])
def test_or_spouse_box_only_on_separate_returns(year, backend):
    """Blindness, a joint spouse and the filer's age do not trigger the age condition."""
    key = "or.or_40.line_17c.spouse_eligibility"
    for status, flag, expected in (
        ("Married/Sep", "spouse_65_or_older", True),
        ("Married/Joint", "spouse_65_or_older", False),
        ("Married/Sep", "filer_65_or_older", False),
        ("Married/Sep", "spouse_blind", False),
    ):
        result = evaluate_return(
            year=year,
            state="OR",
            backend=backend,
            filing_status=status,
            w2_income=60000,
            **{flag: True},
        )
        assert (key in _ids(result)) is expected
