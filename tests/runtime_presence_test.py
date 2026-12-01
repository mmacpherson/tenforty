"""Behavioural boundaries for runtime-owned Mississippi fact presence."""

import importlib.resources
import json
from decimal import Decimal
from fractions import Fraction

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

NEAR_BOUND_DECIMAL = Decimal("9007199254740990.999")
NEAR_BOUND_FRACTION = Fraction(9007199254740990999, 1000)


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


@pytest.mark.parametrize(
    "value", [-1, 2.5, 2**53 + 1, True, NEAR_BOUND_DECIMAL, NEAR_BOUND_FRACTION]
)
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
@pytest.mark.parametrize("invalid", [-1, True, NEAR_BOUND_DECIMAL, NEAR_BOUND_FRACTION])
def test_native_batch_checks_count_values(method, invalid):
    """Reject an invalid count in either batch entry point."""
    from tenforty.backends.graph import _load_resolved_graph

    graph = _load_resolved_graph(2024)
    with pytest.raises(ValueError, match=COUNT):
        getattr(graph, method)({COUNT: [invalid]}, ["single"], [COUNT])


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
@pytest.mark.parametrize(
    "invalid",
    [
        False,
        "bad",
        pytest.param(object(), id="object"),
        NEAR_BOUND_DECIMAL,
    ],
)
def test_native_batch_reports_earlier_row_before_later_typed_conversion(
    method, statuses, invalid
):
    """A later column value cannot mask an earlier scenario's demanded fact."""
    from tenforty.backends.graph import _load_resolved_graph

    graph = _load_resolved_graph(2024)
    with pytest.raises(ValueError, match=r"batch row 0: Required fact"):
        getattr(graph, method)({COUNT: [1, invalid]}, statuses, [HEAD])


@pytest.mark.parametrize("value", [Decimal("2"), Fraction(2, 1)])
def test_integral_python_numbers_are_admitted_without_rounding(value):
    """Exactly integral Decimal and Fraction values use all Python setter paths."""
    from tenforty.backends.graph import _load_resolved_graph
    from tenforty.graphlib import FilingStatus, Runtime

    graph = _load_resolved_graph(2024)
    runtime = Runtime(graph, FilingStatus.single())
    runtime.set(COUNT, value)
    assert runtime.eval(COUNT) == 2
    for set_batch in (graph.eval_scenarios, graph.eval_scenarios_zip):
        _, _, outputs = set_batch({COUNT: [value]}, ["single"], [COUNT])
        assert outputs[COUNT] == [2]


def test_prepared_spouse_value_only_overrides_the_prepared_path():
    """Prepared zero is supplied, while actual columns still demand actual facts."""
    from tenforty.backends.graph import _load_resolved_graph
    from tenforty.graphlib import FilingStatus, Runtime

    runtime = Runtime(_load_resolved_graph(2024), FilingStatus.married_joint())
    spouse_column = "ms_80105_L13B_spouse_ms_agi"
    runtime.set("ms_80105_UsePreparedAGI", 1)
    runtime.set("ms_80105_PreparedHouseholdAGI", 50_000)
    runtime.set(SPOUSE_AGI, 20_000)
    assert runtime.eval(spouse_column) == 20_000
    runtime.set("ms_80105_PreparedSpouseAGI", 0)
    assert runtime.eval(spouse_column) == 0
    runtime.set(TAXPAYER_AGI, 0)
    assert runtime.eval(spouse_column) == 20_000
    runtime.unset(SPOUSE_AGI)
    with pytest.raises(ValueError, match=SPOUSE_AGI):
        runtime.eval(spouse_column)


def test_raw_wide_invariant_comparison_is_json_safe():
    """Preserve wide comparison details without rounding in raw Python errors."""
    from tenforty.graphlib import FilingStatus, Graph, Runtime

    graph = {
        "meta": {"schema_version": 3},
        "nodes": {
            "0": {
                "id": 0,
                "name": "x",
                "op": {
                    "type": "fact",
                    "unit": "Count",
                    "whole_dollars": False,
                    "policies": [{"status": "single", "absence": "zero"}],
                },
            }
        },
        "inputs": [0],
        "outputs": [0],
        "invariants": [
            {
                "type": "require",
                "id": "wide",
                "owner": "fixture",
                "statuses": ["single"],
                "when_present": [],
                "when_true": [],
                "message": "wide",
                "predicates": [
                    {
                        "op": "le",
                        "left": {
                            "type": "sum",
                            "terms": [
                                {"type": "node", "node": 0},
                                {"type": "integer", "value": "4"},
                            ],
                        },
                        "right": {"type": "integer", "value": "0"},
                    }
                ],
            }
        ],
    }
    runtime = Runtime(Graph.from_json(json.dumps(graph)), FilingStatus.single())
    runtime.set("x", 2**53 - 1)
    with pytest.raises(ValueError) as failure:
        runtime.check_invariants(["wide"])
    assert failure.value.details == {"left": str(2**53 + 3), "right": 0, "op": "le"}


def test_wide_invariant_facade_restores_integer_details_and_cause(monkeypatch):
    """Keep the public invariant error contract for wide raw comparison details."""
    from types import SimpleNamespace

    from tenforty.backends import graph

    raw = ValueError("wide comparison")
    raw.code = "invariant_failed"
    raw.identifier = "wide"
    raw.details = {"left": "9007199254740995", "right": "-9007199254740995", "op": "le"}

    class Runtime:
        def check_invariants(self, ids):
            assert ids == ["wide"]
            raise raw

    form = {
        "facts": [],
        "invariants": [
            {"id": "wide", "statuses": ["single"], "message": "guard failed"}
        ],
    }
    monkeypatch.setattr(graph, "_form_for", lambda state, year: form)
    monkeypatch.setattr(graph, "concept_fields", lambda year: {})
    monkeypatch.setattr(graph, "_input_runtime", lambda tax_input: (Runtime(), None))
    tax_input = SimpleNamespace(
        state=None,
        year=SimpleNamespace(value=2025),
        filing_status=SimpleNamespace(value="single"),
    )
    with pytest.raises(UnsupportedInputError) as failure:
        graph._require_declared_invariants(tax_input)
    assert failure.value.code == "invariant_failed"
    assert failure.value.identifier == "wide"
    assert failure.value.details == {
        "left": 9007199254740995,
        "right": -9007199254740995,
        "op": "le",
    }
    assert type(failure.value.details["left"]) is int
    assert type(failure.value.details["right"]) is int
    assert failure.value.__cause__ is raw


@pytest.mark.parametrize(
    ("target", "value", "code"),
    [
        ("gap", None, "stub_write"),
        pytest.param("computed", object(), "non_writable_node", id="computed"),
    ],
)
def test_native_read_only_targets_are_refused_before_numeric_coercion(
    target, value, code
):
    """Forbidden v3 writes fail on their target even with a nonnumeric value."""
    from tenforty.graphlib import FilingStatus, Graph, Runtime

    document = {
        "meta": {"schema_version": 3},
        "nodes": {
            "0": {
                "id": 0,
                "name": "gap",
                "op": {
                    "type": "unimplemented",
                    "bead": "fixture",
                    "reason": "fixture gap",
                },
            },
            "1": {
                "id": 1,
                "name": "computed",
                "op": {"type": "literal", "value": {"n": "42", "d": "1"}},
            },
        },
        "outputs": [1],
    }
    runtime = Runtime(Graph.from_json(json.dumps(document)), FilingStatus.single())
    with pytest.raises(ValueError) as failure:
        runtime.set(target, value)
    assert failure.value.code == code
    assert failure.value.identifier == target
    assert runtime.eval("computed") == 42

    if target == "computed":
        document["meta"]["schema_version"] = 2
        del document["nodes"]["0"]
        legacy = Runtime(Graph.from_json(json.dumps(document)), FilingStatus.single())
        with pytest.raises(TypeError):
            legacy.set(target, value)
        legacy.set(target, 7)
        assert legacy.eval(target) == 42
