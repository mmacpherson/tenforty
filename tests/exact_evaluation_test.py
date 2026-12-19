"""Public graph evaluation runs on the exact engine (yxun.6 PR2).

evaluate_return and evaluate_returns read every float input as its shortest
round-trip decimal, evaluate every line as an exact rational, and return the
nearest float to each exact result. Lines the graph leaves unrounded therefore
carry no float residue, and every whole-dollar line is unchanged.

Value evidence here is independent derivation from published figures, never
tenforty output:

- 2024 standard deductions: Rev. Proc. 2023-34 section 3.15 (Single and Married
  filing separately $14,600; Married filing jointly and surviving spouse
  $29,200; Head of household $21,900).
- 2025 standard deductions as amended by P.L. 119-21 section 70102 and shown in
  the 2025 Form 1040 instructions: $15,750; $31,500; $23,625.
- Additional Medicare Tax: 0.9% of Medicare wages above $200,000 (Single, Head
  of household, surviving spouse), $250,000 (joint), $125,000 (separate);
  IRC 3101(b)(2) and Form 8959 lines 1-7.

The float runtime appears only as a structural comparison for whole-dollar
lines (parity), never as the source of an expected amount.
"""

import math
from fractions import Fraction
from functools import lru_cache

import pytest
from hypothesis import given, settings
from hypothesis import strategies as st

import tenforty
from tenforty import GraphInputError, evaluate_return, evaluate_returns
from tenforty.backends.graph import (
    FEDERAL_OUTPUT_NODES,
    STATE_FORM_NAMES,
    _input_runtime,
    _natural_values,
    _state_output_node,
    state_output_lines,
)
from tenforty.core import _graph_facts
from tenforty.models import FederalItemized, OTSState, TaxReturnInput
from tenforty.state_facts import IN, OH, VA

pytestmark = pytest.mark.requires_graph

STANDARD_DEDUCTION = {
    2024: {
        "Single": 14_600,
        "Married/Sep": 14_600,
        "Married/Joint": 29_200,
        "Widow(er)": 29_200,
        "Head_of_House": 21_900,
    },
    2025: {
        "Single": 15_750,
        "Married/Sep": 15_750,
        "Married/Joint": 31_500,
        "Widow(er)": 31_500,
        "Head_of_House": 23_625,
    },
}
MEDICARE_THRESHOLD = {
    "Single": 200_000,
    "Head_of_House": 200_000,
    "Widow(er)": 200_000,
    "Married/Joint": 250_000,
    "Married/Sep": 125_000,
}
ADDITIONAL_MEDICARE_RATE = Fraction(9, 1000)

STATES = [None, "AZ", "CA", "IL", "IN", "MA", "MI", "NC", "NJ", "NY", "OH", "OR"]
STATUSES = list(MEDICARE_THRESHOLD)


def _facts(state, status):
    if state == "IN":
        return IN(county_code=49)
    if state == "OH" and status == "Married/Joint":
        return OH(spouses_both_have_qualifying_income=False)
    if state == "VA" and status == "Married/Joint":
        return VA(spouse_virginia_adjusted_gross_income=0)
    return None


def test_unrounded_line_carries_no_float_residue():
    """2024 Single, wages $15,049.99: line 15 is exactly $449.99.

    Line 11 (AGI) is the wages, $15,049.99. Line 15 is line 11 less the $14,600
    standard deduction: 15,049.99 - 14,600 = 449.99. Float arithmetic gives
    449.9899999999998.
    """
    result = evaluate_return(year=2024, w2_income=15_049.99, backend="graph")
    assert result.federal_adjusted_gross_income == 15_049.99
    assert result.federal_taxable_income == 449.99


def test_batch_reads_the_same_exact_value():
    """evaluate_returns reaches the same exact $449.99 row by row."""
    frame = evaluate_returns(
        year=2024, w2_income=[15_049.99, 15_049.99], backend="graph"
    )
    assert frame["federal_taxable_income"].to_list() == [449.99, 449.99]


SCALAR_BATCH_CASES = [
    pytest.param(year, state, status, kw, id=f"{year}-{state}-{status}-{label}")
    for year in (2024, 2025)
    for state in (None, "CA", "NY", "IN", "OH")
    for status in ("Single", "Married/Joint", "Head_of_House")
    for label, kw in {
        "wages": {"w2_income": 87_654.32},
        "mix": {
            "w2_income": 48_000.5,
            "taxable_interest": 1_234.56,
            "qualified_dividends": 1_111.11,
            "ordinary_dividends": 2_222.22,
            "long_term_capital_gains": 9_876.54,
            "self_employment_income": 5_000.5,
        },
    }.items()
]


@pytest.mark.parametrize(("year", "state", "status", "kw"), SCALAR_BATCH_CASES)
def test_batch_rows_equal_scalar_returns(year, state, status, kw):
    """Each evaluate_returns row equals evaluate_return for the same inputs."""
    common = {
        "year": year,
        "state": state,
        "filing_status": status,
        "eitc_eligible": False,
        "state_facts": _facts(state, status),
        "backend": "graph",
    }
    scalar = evaluate_return(**common, **kw).model_dump()
    frame = evaluate_returns(**common, **{name: [value] for name, value in kw.items()})
    row = frame.row(0, named=True)
    compared = [field for field in scalar if field in row and field != "assumptions"]
    assert compared
    for field in compared:
        assert row[field] == scalar[field], field


def test_itemized_amt_difference_is_the_decimal_difference():
    """regular_tax - amt is read as decimals: 30,000.30 - 10,000.10 = 20,000.20."""
    model = TaxReturnInput(
        year=2025,
        w2_income=100_000,
        federal_itemized=FederalItemized(regular_tax=30_000.3, amt=10_000.1),
    )
    assert 30_000.3 - 10_000.1 != 20_000.2
    assert _natural_values(model)["itemized_amt_difference"] == 20_000.2


def test_exact_set_errors_are_structured():
    """A non-finite input refused by the exact runtime is a typed input error."""
    from tenforty.backends.graph import _load_exact_graph
    from tenforty.graphlib import FilingStatus
    from tenforty.graphlib import graphlib as native

    runtime = native._ExactRuntime(_load_exact_graph(2025), FilingStatus.single())
    with pytest.raises(GraphInputError) as raised:
        runtime.set("us_1040_L1a_wages", math.inf)
    assert raised.value.code == "nonfinite_input"
    assert raised.value.stage == "set"


@lru_cache(maxsize=4)
def _whole_dollar_nodes(year: int) -> frozenset[str]:
    """Nodes integer-valued by construction: rounding ops and their closure.

    A node is whole-dollar when it is a rounding op (Tax Table or whole-dollar
    rounding, floor), an integer literal, or a sum, difference, negation,
    max, min, selection or by-status choice of whole-dollar nodes.
    """
    import json

    from tenforty.backends.graph import _load_resolved_graph_snapshot

    _, text = _load_resolved_graph_snapshot(year)
    nodes = json.loads(text)["nodes"]
    memo: dict[str, bool] = {}

    def whole(key: str) -> bool:
        if key in memo:
            return memo[key]
        memo[key] = False
        op = nodes[key]["op"]
        kind = op["type"]
        if kind in ("tax_table_quantize", "floor"):
            result = True
        elif kind == "literal":
            value = op["value"]
            result = isinstance(value, dict) and value.get("d") == "1"
        elif kind in ("add", "sub", "max", "min"):
            result = whole(str(op["left"])) and whole(str(op["right"]))
        elif kind == "neg":
            result = whole(str(op["arg"]))
        elif kind == "if_positive":
            result = whole(str(op["then"])) and whole(str(op["otherwise"]))
        elif kind == "by_status":
            result = all(whole(str(value)) for value in op["values"].values())
        else:
            result = False
        memo[key] = result
        return result

    return frozenset(
        node["name"] for key, node in nodes.items() if node.get("name") and whole(key)
    )


_CENTS = st.integers(min_value=0, max_value=30_000_000).map(lambda c: c / 100)
_SMALL_CENTS = st.integers(min_value=0, max_value=2_000_000).map(lambda c: c / 100)
_DOLLARS = st.integers(min_value=0, max_value=300_000).map(float)
_SMALL_DOLLARS = st.integers(min_value=0, max_value=20_000).map(float)


def _return(year, state, status, wages, interest, dividends, gains):
    tax_input = TaxReturnInput(
        year=year,
        state=state,
        filing_status=status,
        eitc_eligible=False,
        w2_income=wages,
        taxable_interest=interest,
        qualified_dividends=dividends,
        ordinary_dividends=dividends,
        long_term_capital_gains=gains,
    )
    _graph_facts(tax_input, _facts(state, status), False)
    nodes = list(FEDERAL_OUTPUT_NODES)
    if state:
        form = STATE_FORM_NAMES[OTSState(state)]
        nodes += [
            _state_output_node(form, line)
            for line in state_output_lines(OTSState(state), year).values()
        ]
    return tax_input, list(dict.fromkeys(nodes))


_REFUSED = {("MA", "Widow(er)"), ("NC", "Married/Sep")}


@given(
    year=st.sampled_from([2024, 2025]),
    state=st.sampled_from(STATES),
    status=st.sampled_from(STATUSES),
    wages=_CENTS,
    interest=_SMALL_CENTS,
    dividends=_SMALL_CENTS,
    gains=_SMALL_CENTS,
)
# Two evaluations of a whole return per example, an oracle rather than a cheap
# invariant: bounded rather than scaled with the profile, as CLAUDE.md asks.
@settings(max_examples=300)
def test_unrounded_lines_equal_decimal_arithmetic(
    year, state, status, wages, interest, dividends, gains
):
    """AGI, taxable income and Additional Medicare Tax equal Fraction arithmetic.

    Inputs are any amounts in cents. AGI is wages + interest + ordinary
    dividends + capital gain; taxable income is AGI less the standard
    deduction, floored at zero; Additional Medicare Tax is 0.9% of wages above
    the threshold. The public result is the nearest float to each.
    """
    if (state, status) in _REFUSED:
        return
    tax_input, _ = _return(year, state, status, wages, interest, dividends, gains)
    exact_runtime, _ = _input_runtime(tax_input)

    def decimal(amount: float) -> Fraction:
        return Fraction(repr(amount))

    agi = decimal(wages) + decimal(interest) + decimal(dividends) + decimal(gains)
    taxable = max(Fraction(0), agi - STANDARD_DEDUCTION[year][status])
    medicare = ADDITIONAL_MEDICARE_RATE * max(
        Fraction(0), decimal(wages) - MEDICARE_THRESHOLD[status]
    )
    assert exact_runtime.eval("us_1040_L11_agi") == float(agi)
    assert exact_runtime.eval("us_1040_L15_taxable_income") == float(taxable)
    assert exact_runtime.eval("us_form_8959_L18_total_additional_medicare") == float(
        medicare
    )
    result = evaluate_return(
        year=year,
        state=state,
        filing_status=status,
        eitc_eligible=False,
        w2_income=wages,
        taxable_interest=interest,
        qualified_dividends=dividends,
        ordinary_dividends=dividends,
        long_term_capital_gains=gains,
        state_facts=_facts(state, status),
        backend="graph",
    )
    assert result.federal_taxable_income == float(taxable)
    assert result.federal_additional_medicare_tax == float(medicare)


@given(
    year=st.sampled_from([2024, 2025]),
    state=st.sampled_from(STATES),
    status=st.sampled_from(STATUSES),
    wages=_DOLLARS,
    interest=_SMALL_DOLLARS,
    dividends=_SMALL_DOLLARS,
    gains=_SMALL_DOLLARS,
)
# Same oracle cost as above.
@settings(max_examples=300)
def test_whole_dollar_lines_keep_float_parity_on_whole_dollar_inputs(
    year, state, status, wages, interest, dividends, gains
):
    """With whole-dollar inputs, every whole-dollar line equals the float runtime's.

    Whole-dollar inputs keep the float runtime's sums and differences exact, so
    a rounding or Tax Table step sees the same argument on both engines (cents
    that cancel are the case where float misreads a step:
    test_cents_that_cancel_land_on_the_tax_table_row). Other unrounded lines may
    differ from float only by float residue: relative 1e-12, far above a few
    ulps per operation over the graph's depth and far below a cent.
    """
    if (state, status) in _REFUSED:
        return
    tax_input, nodes = _return(year, state, status, wages, interest, dividends, gains)
    exact_runtime, _ = _input_runtime(tax_input)
    float_runtime, _ = _input_runtime(tax_input, exact=False)
    whole_dollar = _whole_dollar_nodes(year)
    for node in nodes:
        exact = exact_runtime.eval(node)
        approximate = float_runtime.eval(node)
        if node in whole_dollar:
            assert exact == approximate, node
        else:
            assert math.isclose(exact, approximate, rel_tol=1e-12, abs_tol=1e-9), node


def test_cents_that_cancel_land_on_the_tax_table_row():
    """2024 Single, interest $20,000, long-term gain $0.01: total tax is $543.

    Line 15 = 20,000.01 - 14,600 = 5,400.01. The Qualified Dividends and
    Capital Gain Tax Worksheet taxes line 5 = 5,400.01 - 0.01 = 5,400.00 from
    the Tax Table, row "at least 5,400 but less than 5,450", Single: $543
    (2024 Form 1040 instructions, Tax Table; transcribed in
    tests/fixtures/federal_tax_table/irs_tax_table_2024.csv). The gain is taxed
    at 0%. Float arithmetic reads line 5 as 5,399.999... and took the 5,350 row
    ($538).
    """
    result = evaluate_return(
        year=2024,
        filing_status="Single",
        taxable_interest=20_000,
        long_term_capital_gains=0.01,
        backend="graph",
    )
    assert result.federal_taxable_income == 5_400.01
    assert result.federal_total_tax == 543


def test_resolved_runtime_reads_exact_values():
    """Raw packaged-graph access evaluates exactly too: line 15 is 449.99."""
    runtime = tenforty.graphlib.ResolvedRuntime(
        2024, tenforty.graphlib.FilingStatus.single()
    )
    runtime.set("us_1040_L1a_wages", 15_049.99)
    runtime.set("us_form_8959_L1_medicare_wages", 15_049.99)
    assert runtime.eval("us_1040_L15_taxable_income") == 449.99
