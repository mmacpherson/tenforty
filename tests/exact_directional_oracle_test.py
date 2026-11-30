"""Private exact directional contracts; expected values are independently fixed.

Set TENFORTY_RUN_EXACT_DIRECTIONAL_ORACLE=1 when the private JSONL endpoint is
available. This does not activate the public gradient or solver interfaces.
"""

import copy
import json
import os
from pathlib import Path

import pytest

from .fixtures.directional_witnesses import ratio, refusal_witnesses, witnesses
from .fixtures.fraction_oracle_protocol import invoke

pytestmark = pytest.mark.skipif(
    os.environ.get("TENFORTY_RUN_EXACT_DIRECTIONAL_ORACLE") != "1",
    reason="private directional JSONL endpoint is not enabled",
)
CORPUS = json.loads((Path(__file__).parent / "fixtures/op-corpus/v2.json").read_text())


def _request(ident, graph, output, group, mode, sets=None):
    return {
        "id": ident,
        "action": "directional",
        "graph": graph,
        "filing_status": "single",
        "sets": sets or [],
        "output": output,
        "group": group,
        "mode": mode,
        "trace": True,
    }


def test_independent_composed_true_and_planning_witnesses(tmp_path):
    """Pin point, limit and each tangent separately, including jumps and probes."""
    graph, cases = witnesses()
    requests = [
        _request(f"{name}:{mode}", graph, output, [0], mode)
        for name, output, _ in cases
        for mode in ("true", "planning")
    ]
    results = invoke(requests, tmp_path)
    for name, _, (point, limit, true, planning) in cases:
        for mode, tangent in (("true", true), ("planning", planning)):
            result = results[f"{name}:{mode}"]
            assert result["ok"], (name, mode, result)
            assert result["point"] == ratio(point), (name, mode, result)
            assert result["limit"] == ratio(limit), (name, mode, result)
            assert result["tangent"] == ratio(tangent), (name, mode, result)
    for name, motion, slope in (
        ("square", "above", None),
        ("linear-plus-square", "above", None),
        ("negative-flat-floor", "const", ratio(0)),
    ):
        actual = results[f"{name}:true"]
        assert actual["motion"] == motion, (name, actual)
        assert actual["affine_slope"] == slope, (name, actual)
    # The unavailable speculative branch must never contaminate the point cache.
    # The branch division node is the only division after the removable quotient.
    invalid = next(
        int(key)
        for key, node in graph["nodes"].items()
        if node["op"] == {"type": "div", "left": 2, "right": 1}
    )
    probe_result = results["nonfatal-invalid-probe:planning"]
    assert invalid not in probe_result["trace"]["point_requests"]


def test_selected_domain_and_bounded_proof_refusals(tmp_path):
    """Preserve typed refusal separately from mathematical point values."""
    graph = refusal_witnesses()
    queries = [
        ("domain", 4, "division_by_zero"),
        ("side", 8, "unresolved_side"),
        ("limit", 10, "unresolved_limit"),
    ]
    results = invoke(
        [_request(name, graph, output, [0], "true") for name, output, _ in queries],
        tmp_path,
    )
    for name, _, kind in queries:
        result = results[name]
        assert not result["ok"], (name, result)
        assert result["kind"] == kind, (name, result)


def test_authored_corpus_positive_seed_concrete_directional_contracts(tmp_path):
    """Reuse all corpus jets expressible as nonnegative unit source groups."""
    requests, expected = [], {}
    for case in CORPUS["cases"]:
        for index, direction in enumerate(case["expected"].get("directions", [])):
            if not all(seed["delta"] == ratio(1) for seed in direction["seeds"]):
                continue
            graph = copy.deepcopy(case["graph"])
            graph.setdefault("meta", {})["schema_version"] = 2
            for mode in ("true", "planning"):
                jet = direction[mode]
                if "limit" not in jet or "tangent" not in jet:
                    continue
                ident = f"{case['id']}:{index}:{mode}"
                request = _request(
                    ident,
                    graph,
                    graph["outputs"][0],
                    [seed["input"] for seed in direction["seeds"]],
                    mode,
                    [
                        {"name": item["name"], "exact": item["value"]}
                        for item in case["sets"]
                    ],
                )
                request["filing_status"] = case["status"]
                requests.append(request)
                expected[ident] = (jet["limit"]["value"], jet["tangent"]["value"])
    assert requests
    results = invoke(requests, tmp_path)
    for ident, (limit, tangent) in expected.items():
        actual = results[ident]
        assert actual["ok"], (ident, actual)
        assert actual["limit"] == limit, (ident, actual)
        assert actual["tangent"] == tangent, (ident, actual)


def test_nonunit_quantizer_offsets_and_signed_ties(tmp_path):
    """A jump uses true approach side even when planning passes a tangent."""
    from .fixtures.directional_witnesses import quantizer_witnesses

    graph, cases = quantizer_witnesses()
    requests = [
        _request(f"{name}:{mode}", graph, output, [0], mode)
        for name, output, _ in cases
        for mode in ("true", "planning")
    ]
    results = invoke(requests, tmp_path)
    for name, _, (point, limit, true, planning) in cases:
        for mode, tangent in (("true", true), ("planning", planning)):
            result = results[f"{name}:{mode}"]
            assert result["ok"], (name, mode, result)
            assert result["point"] == ratio(point), (name, mode, result)
            assert result["limit"] == ratio(limit), (name, mode, result)
            assert result["tangent"] == ratio(tangent), (name, mode, result)


def test_probe_budget_failure_is_fatal_and_true_mode_does_not_probe(tmp_path):
    """Exhaustion at the first optional request cannot masquerade as rejection."""
    graph, cases = witnesses()
    output = next(output for name, output, _ in cases if name == "equal-probe")
    planning = _request("planning", graph, output, [0], "planning")
    true = _request("true", graph, output, [0], "true")
    baseline = invoke([planning, true], tmp_path)
    assert baseline["planning"]["ok"] and baseline["true"]["ok"]
    assert baseline["planning"]["trace"]["probe_requests"]
    assert baseline["true"]["trace"]["probe_requests"] == []
    spent = baseline["planning"]["trace"]["probe_work"][0]
    candidate = baseline["planning"]["trace"]["probe_requests"][0]
    tight = {**planning, "id": "tight", "limits": {"eval_work": spent}}
    exact = {
        **planning,
        "id": "exact",
        "limits": {"eval_work": baseline["planning"]["trace"]["work"]},
    }
    results = invoke([tight, exact], tmp_path)
    assert results["exact"]["ok"], results["exact"]
    assert results["exact"]["tangent"] == ratio(2)
    assert not results["tight"]["ok"], results["tight"]
    assert results["tight"]["kind"] == "resource_limit", results["tight"]
    assert candidate in results["tight"]["trace"]["probe_requests"]
