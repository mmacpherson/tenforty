"""Behavioural boundaries for runtime-owned Mississippi fact presence."""

import importlib.resources
import json

import pytest

from tenforty import evaluate_return, evaluate_returns, state_facts
from tenforty.models import UnsupportedInputError

pytestmark = pytest.mark.requires_graph

HEAD = "ms_80105_HeadOfFamilyEligible"
COUNT = "ms_80105_Dependents"
INVARIANT = "ms_head_of_family_dependent"
TAXPAYER_AGI = "ms_80105_TaxpayerAGI"
SPOUSE_AGI = "ms_80105_SpouseAGI"
MS_AGI = "ms_80105_L13_ms_agi"


@pytest.mark.parametrize("batch", [False, True])
@pytest.mark.parametrize(
    ("status", "eligible", "dependents", "code"),
    [
        ("Head_of_House", None, 0, "invariant_failed"),
        ("Head_of_House", None, 1, None),
        ("Head_of_House", True, 0, "invariant_failed"),
        ("Head_of_House", False, 0, None),
        ("Widow(er)", None, 1, "required_fact"),
        ("Widow(er)", True, 0, "invariant_failed"),
        ("Widow(er)", False, 0, None),
    ],
)
def test_public_eligibility_guard_uses_effective_baseline(
    batch, status, eligible, dependents, code
):
    """Pin the required, baseline, and explicit-override paths in both public APIs."""
    inputs = dict(
        year=2024,
        state="MS",
        backend="graph",
        filing_status=status,
        num_dependents=dependents,
        w2_income=50_000,
        state_facts=(
            None
            if eligible is None
            else state_facts.MS(head_of_family_eligible=eligible)
        ),
    )
    evaluate = evaluate_returns if batch else evaluate_return
    if code is None:
        evaluate(**inputs)
        return
    with pytest.raises(UnsupportedInputError) as failure:
        evaluate(**inputs)
    assert failure.value.code == code
    if code == "invariant_failed":
        assert failure.value.identifier == INVARIANT


def test_native_eligibility_guard_and_setter_invalidation():
    """Execute named raw guards across writes and unsets."""
    from tenforty.backends.graph import _load_resolved_graph
    from tenforty.graphlib import FilingStatus, Runtime

    runtime = Runtime(_load_resolved_graph(2024), FilingStatus.head_of_household())
    assert runtime.eval(HEAD) == 1
    with pytest.raises(ValueError, match=INVARIANT):
        runtime.check_invariants([INVARIANT])
    runtime.set(COUNT, 1)
    runtime.check_invariants([INVARIANT])
    runtime.set(COUNT, 0)
    with pytest.raises(ValueError, match=INVARIANT):
        runtime.check_invariants([INVARIANT])
    runtime.set(HEAD, False)
    assert runtime.eval(HEAD) == 0
    runtime.check_invariants([INVARIANT])
    runtime.unset(HEAD)
    assert runtime.eval(HEAD) == 1
    with pytest.raises(ValueError, match=INVARIANT):
        runtime.check_invariants([INVARIANT])


def test_native_required_is_lazy_and_zero_selects_joint_columns():
    """Demand the spouse value only after the actual-column path is selected."""
    from tenforty.backends.graph import _load_resolved_graph
    from tenforty.graphlib import FilingStatus, Runtime

    runtime = Runtime(_load_resolved_graph(2024), FilingStatus.married_joint())
    assert runtime.eval(MS_AGI) == 0
    runtime.set(TAXPAYER_AGI, 0)
    with pytest.raises(ValueError, match=SPOUSE_AGI):
        runtime.eval(MS_AGI)
    runtime.set(SPOUSE_AGI, 0)
    assert runtime.eval(MS_AGI) == 0
    runtime.unset(TAXPAYER_AGI)
    assert runtime.eval(MS_AGI) == 0


@pytest.mark.parametrize("value", [-1, 2.5, 2**53 + 1, True])
def test_native_count_validation_is_atomic(value):
    """Refuse invalid counts without changing a previously supplied value."""
    from tenforty.backends.graph import _load_resolved_graph
    from tenforty.graphlib import FilingStatus, Runtime

    runtime = Runtime(_load_resolved_graph(2024), FilingStatus.single())
    runtime.set(COUNT, 2)
    with pytest.raises(ValueError, match=COUNT):
        runtime.set(COUNT, value)
    assert runtime.eval(COUNT) == 2


@pytest.mark.parametrize("method", ["eval_scenarios", "eval_scenarios_zip"])
def test_native_batch_checks_count_values(method):
    """Reject an invalid count in either batch entry point."""
    from tenforty.backends.graph import _load_resolved_graph

    graph = _load_resolved_graph(2024)
    with pytest.raises(ValueError, match=COUNT):
        getattr(graph, method)({COUNT: [-1]}, ["single"], [COUNT])


def test_shipped_schema_keeps_legacy_reading_and_removes_writable_presence_controls():
    """Accept legacy graphs and refuse v3 semantics under a v2 header."""
    from tenforty.graphlib import Graph

    package = importlib.resources.files("tenforty.forms")
    document = json.loads(package.joinpath("us_tax_graph_2024.json").read_bytes())
    assert document["meta"]["schema_version"] == 3
    graph = Graph.from_json(json.dumps(document))
    assert {TAXPAYER_AGI, SPOUSE_AGI, HEAD, COUNT} <= set(graph.input_names())
    assert "ms_80105_UseAGIFacts" not in graph.node_names()
    assert "ms_80105_UseHeadOfFamilyFact" not in graph.node_names()
    document["meta"]["schema_version"] = 2
    with pytest.raises(ValueError, match="schema"):
        Graph.from_json(json.dumps(document))
    legacy = {
        "meta": {"schema_version": 2},
        "nodes": {"0": {"id": 0, "name": "legacy", "op": {"type": "input"}}},
        "inputs": [0],
        "outputs": [0],
    }
    loaded = Graph.from_json(json.dumps(legacy))
    assert json.loads(loaded.to_json())["meta"]["schema_version"] == 2


@pytest.mark.parametrize(
    ("method", "statuses"),
    [
        ("eval_scenarios", ["qualifying_widow"]),
        ("eval_scenarios_zip", ["qualifying_widow", "single"]),
    ],
)
@pytest.mark.parametrize("invalid", [False, "bad", pytest.param(object(), id="object")])
def test_native_batch_reports_earlier_row_before_later_typed_conversion(
    method, statuses, invalid
):
    """A later column value cannot mask an earlier scenario's demanded fact."""
    from tenforty.backends.graph import _load_resolved_graph

    graph = _load_resolved_graph(2024)
    with pytest.raises(ValueError, match=r"batch row 0: Required fact"):
        getattr(graph, method)({COUNT: [1, invalid]}, statuses, [HEAD])
