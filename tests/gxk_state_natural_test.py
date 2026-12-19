"""Private exact natural preparation and replay for every in-scope state (gxk).

The private transport re-prepares a return from its original natural inputs on
every candidate and on the mandatory replay. Until this change it accepted only
federal and Mississippi rows. Each state's carriers now come from the verified
manifest: a bound fact's concept names the natural field it reads, and any
declared perturbation-ownership rule decides joint refusals. Nothing here is
hand-listed per state.

These are structural checks. A private natural point must equal the public
exact evaluation of the same return, and a degenerate bracket [w, w] at the
public value must be accepted and replayed. No tax amount is asserted.
"""

import struct
from fractions import Fraction

import pytest

from tenforty import evaluate_return, state_facts
from tenforty.errors import GraphInputError
from tenforty.graph_scope import graph_state_in_scope
from tenforty.mappings import STATE_FORM_NAMES

from .fixtures.helpers import native_graph_module

pytestmark = pytest.mark.requires_graph

YEARS = (2024, 2025)


def _states(year):
    return sorted(
        state.value
        for state in STATE_FORM_NAMES
        if graph_state_in_scope(state, year) and state.value != "MS"
    )


@pytest.fixture
def qa(monkeypatch):
    """Run the adapter on the extension carrying the natural-solve transport."""
    from tenforty import _exact_federal_qa

    native = native_graph_module()
    monkeypatch.setattr(
        _exact_federal_qa, "_native", lambda: native._qa_natural_federal
    )
    return _exact_federal_qa.run


def _facts(state, status):
    if state == "IN":
        return state_facts.IN(county_code=49)
    if state == "OH" and status == "Married/Joint":
        return state_facts.OH(spouses_both_have_qualifying_income=False)
    if state == "VA" and status == "Married/Joint":
        return state_facts.VA(spouse_virginia_adjusted_gross_income=0)
    return None


ROWS = [
    {"w2_income": 48_000.5},
    {
        "w2_income": 87_654.32,
        "taxable_interest": 1_234.56,
        "qualified_dividends": 1_111.11,
        "ordinary_dividends": 2_222.22,
        "self_employment_income": 5_000.5,
        "long_term_capital_gains": 9_876.54,
    },
]

CASES = [
    pytest.param(year, state, status, row, id=f"{year}-{state}-{status}-{index}")
    for year in YEARS
    for state in _states(year)
    for status in ("Single", "Head_of_House")
    for index, row in enumerate(ROWS)
]


def _point(qa, output, **kw):
    reply = qa(0.0, qa_outputs=(output,), **kw)
    point = Fraction(int(reply["point"]["n"]), int(reply["point"]["d"]))
    return float(point)


@pytest.mark.parametrize(("year", "state", "status", "row"), CASES)
def test_state_natural_point_equals_public_exact_evaluation(
    qa, year, state, status, row
):
    """Private natural preparation reproduces the public exact return."""
    kw = {
        "year": year,
        "state": state,
        "filing_status": status,
        "eitc_eligible": False,
        "state_facts": _facts(state, status),
        **row,
    }
    public = evaluate_return(backend="graph", **kw)
    for field in ("federal_total_tax", "state_total_tax"):
        node = _output_node(year, state, field)
        if node is None:
            continue
        assert _point(qa, node, **kw) == getattr(public, field), field


@pytest.mark.parametrize(("year", "state", "status", "row"), CASES)
def test_state_degenerate_bracket_is_accepted_and_replayed(
    qa, year, state, status, row
):
    """A bracket [w, w] at the public state tax is accepted after a fresh replay."""
    kw = {
        "year": year,
        "state": state,
        "filing_status": status,
        "eitc_eligible": False,
        "state_facts": _facts(state, status),
        **row,
    }
    node = _output_node(year, state, "state_total_tax")
    if node is None:
        node = _output_node(year, state, "federal_total_tax")
        target = evaluate_return(backend="graph", **kw).federal_total_tax
    else:
        target = evaluate_return(backend="graph", **kw).state_total_tax
    wages = row["w2_income"]
    reply = qa(
        target,
        for_input="w2_income",
        qa_bounds=(wages, wages),
        qa_outputs=(node,),
        **kw,
    )
    assert reply["replays"] == 1
    assert reply["result"]["bits"] == struct.pack(">d", wages).hex()


def _output_node(year, state, field):
    from tenforty.backends.graph import (
        FEDERAL_OUTPUT_NODES,
        _state_output_node,
        state_output_lines,
    )
    from tenforty.models import OTSState

    if field.startswith("federal_"):
        return next(
            node for node, name in FEDERAL_OUTPUT_NODES.items() if name == field
        )
    line = state_output_lines(OTSState(state), year).get(field)
    if line is None:
        return None
    return _state_output_node(STATE_FORM_NAMES[OTSState(state)], line)


@pytest.mark.parametrize("year", YEARS)
def test_declared_ownership_rule_refuses_joint_state_solves(qa, year):
    """VA declares perturbation ownership for joint state outputs, so it refuses."""
    kw = {
        "year": year,
        "state": "VA",
        "filing_status": "Married/Joint",
        "eitc_eligible": False,
        "state_facts": _facts("VA", "Married/Joint"),
        "w2_income": 60_000.0,
    }
    node = _output_node(year, "VA", "state_total_tax")
    with pytest.raises(GraphInputError) as refused:
        qa(1.0, for_input="w2_income", qa_bounds=(0.0, 1e5), qa_outputs=(node,), **kw)
    assert refused.value.code == "planning_needs_owner"
    assert refused.value.identifier == "va_perturbation_ownership"
