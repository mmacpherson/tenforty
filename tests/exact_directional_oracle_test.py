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
    assert invalid not in probe_result["trace"]["true_cache"]
    assert invalid not in probe_result["trace"]["planning_cache"]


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
            graph.setdefault("meta", {}).setdefault("schema_version", 2)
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
    assert len(requests) == 90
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


def test_authored_corpus_negative_directions_via_negated_axis(tmp_path):
    """Represent x=x0-t using a new positive source without changing corpus jets."""
    requests, expected = [], {}
    for case in CORPUS["cases"]:
        for index, direction in enumerate(case["expected"].get("directions", [])):
            seeds = direction["seeds"]
            if len(seeds) != 1 or seeds[0]["delta"] != ratio(-1):
                continue
            original = seeds[0]["input"]
            graph = copy.deepcopy(case["graph"])
            old = graph["nodes"][str(original)]
            if old["op"]["type"] not in {"input", "import"}:
                continue
            name = old["name"]
            sets = case["sets"]
            source = next(
                (
                    entry["value"]
                    for entry in sets
                    if entry["name"] == name and "value" in entry
                ),
                ratio(0),
            )
            next_id = max(map(int, graph["nodes"])) + 1
            input_id, literal_id, negative_id = next_id, next_id + 1, next_id + 2
            graph["nodes"][str(input_id)] = {
                "id": input_id,
                "name": f"negative_axis_{input_id}",
                "op": {"type": "input"},
            }
            graph["nodes"][str(literal_id)] = {
                "id": literal_id,
                "name": f"initial_{literal_id}",
                "op": {"type": "literal", "value": source},
            }
            graph["nodes"][str(negative_id)] = {
                "id": negative_id,
                "name": f"negative_{negative_id}",
                "op": {"type": "neg", "arg": input_id},
            }
            old["op"] = {"type": "add", "left": literal_id, "right": negative_id}
            graph["inputs"] = [i for i in graph["inputs"] if i != original] + [input_id]
            graph.setdefault("meta", {}).setdefault("schema_version", 2)
            remaining = [
                {"name": entry["name"], "exact": entry["value"]}
                for entry in sets
                if entry["name"] != name
            ]
            for mode in ("true", "planning"):
                jet = direction[mode]
                if "limit" not in jet or "tangent" not in jet:
                    continue
                ident = f"{case['id']}:{index}:{mode}"
                request = _request(
                    ident, graph, graph["outputs"][0], [input_id], mode, remaining
                )
                request["filing_status"] = case["status"]
                requests.append(request)
                expected[ident] = (jet["limit"]["value"], jet["tangent"]["value"])
    assert len(requests) == 91
    results = invoke(requests, tmp_path)
    for ident, (limit, tangent) in expected.items():
        result = results[ident]
        assert result["ok"], (ident, result)
        assert result["limit"] == limit, (ident, result)
        assert result["tangent"] == tangent, (ident, result)


def test_authored_corpus_selected_side_domain_error(tmp_path):
    """Execute the corpus's one true-jet error; planning deferrals stay deferred."""
    case = next(
        c for c in CORPUS["cases"] if c["id"] == "conditional-direction-domain-error"
    )
    direction = case["expected"]["directions"][0]
    assert direction["true"]["error"]["kind"] == "division_by_zero"
    graph = copy.deepcopy(case["graph"])
    graph.setdefault("meta", {}).setdefault("schema_version", 2)
    request = _request(
        "corpus-domain",
        graph,
        graph["outputs"][0],
        [seed["input"] for seed in direction["seeds"]],
        "true",
    )
    result = invoke([request], tmp_path)["corpus-domain"]
    assert not result["ok"], result
    assert result["kind"] == "division_by_zero", result
    assert result["node"] == direction["true"]["error"]["node"], result


def test_unresolved_probe_candidates_leave_ordinary_cache_untouched(tmp_path):
    """Unproved optional side or limit retains the legal selected tangent."""
    from .fixtures.directional_witnesses import probe_refusal_witnesses

    graph, cases = probe_refusal_witnesses()
    results = invoke(
        [_request(name, graph, output, [0], "planning") for name, output, _ in cases],
        tmp_path,
    )
    for name, _, candidate in cases:
        result = results[name]
        assert result["ok"], (name, result)
        assert result["point"] == ratio(0)
        assert result["limit"] == ratio(0)
        assert result["tangent"] == ratio(1)
        assert candidate in result["trace"]["probe_requests"]
        assert candidate not in result["trace"]["point_requests"]
        assert candidate not in result["trace"]["true_cache"]
        assert candidate not in result["trace"]["planning_cache"]
        for descendant in (5, 6, 7) if candidate == 8 else (5, 9):
            assert descendant not in result["trace"]["true_cache"]
            assert descendant not in result["trace"]["planning_cache"]


def test_phase_out_and_bracket_sides_and_floor_jump(tmp_path):
    """Pin valid phase-out and bracket sides and the replacement floor jump."""
    from .fixtures.directional_witnesses import piecewise_witnesses

    graph, cases = piecewise_witnesses()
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


def test_phase_out_unknown_opening_side_is_budgeted(tmp_path):
    """Equal limits require no side probe, and exact work still has a budget."""
    from .fixtures.directional_witnesses import piecewise_witnesses

    graph, cases = piecewise_witnesses()
    output = next(node for name, node, _ in cases if name == "opening-unknown-motion")
    request = _request("unknown", graph, output, [0], "planning")
    baseline = invoke([request], tmp_path)["unknown"]
    assert baseline["ok"], baseline
    assert baseline["limit"] == ratio(2)
    assert baseline["tangent"] == ratio(0)
    assert baseline["motion"] == "unknown"
    assert output in baseline["trace"]["true_cache"]
    assert output in baseline["trace"]["planning_cache"]
    assert baseline["trace"]["probe_requests"] == []
    limits = {"eval_work": baseline["trace"]["work"] - 1}
    tight = invoke([{**request, "limits": limits}], tmp_path)["unknown"]
    assert not tight["ok"]
    assert tight["kind"] == "resource_limit"


def test_directional_refuses_negative_phase_out_base(tmp_path):
    """A directional point query shares the PhaseOut load domain."""
    from .fixtures.directional_witnesses import invalid_phase_out_witness

    graph, node = invalid_phase_out_witness()
    requests = [_request(mode, graph, 0, [0], mode) for mode in ("true", "planning")]
    for result in invoke(requests, tmp_path).values():
        assert not result["ok"]
        assert (result["stage"], result["kind"], result["node"], result["field"]) == (
            "load",
            "invalid_phase_out",
            node,
            "base",
        )


def test_repeated_seed_multiplicity_and_invalid_source(tmp_path):
    """Repeated input IDs sum; non-input source IDs are rejected explicitly."""
    graph, cases = witnesses()
    output = next(output for name, output, _ in cases if name == "large-cancellation")
    doubled = _request("duplicate", graph, output, [0, 0], "true")
    invalid = _request("invalid", graph, output, [1], "true")
    results = invoke([doubled, invalid], tmp_path)
    assert results["duplicate"]["ok"], results["duplicate"]
    assert results["duplicate"]["point"] == ratio(0)
    assert results["duplicate"]["limit"] == ratio(0)
    assert results["duplicate"]["tangent"] == ratio(2)
    assert not results["invalid"]["ok"], results["invalid"]
    assert results["invalid"]["kind"] == "invalid_seed", results["invalid"]


def test_batch_groups_share_one_meter_and_results_are_atomic(tmp_path):
    """Check output/group order, duplicate multiplicity and a total budget."""
    graph, cases = witnesses()
    outputs = [
        0,
        next(output for name, output, _ in cases if name == "large-cancellation"),
        next(output for name, output, _ in cases if name == "square"),
    ]
    single = _request("single", graph, outputs[1], [0], "true")
    batch = _request("batch", graph, outputs[1], [0], "true")
    batch.pop("output")
    batch.pop("group")
    batch.update(action="directional_batch", outputs=outputs, groups=[[0], [0, 0]])
    base = invoke([single, batch], tmp_path)
    assert base["single"]["ok"] and base["batch"]["ok"], base
    matrix = base["batch"]["results"]
    assert len(matrix) == 2 and all(len(row) == 3 for row in matrix)
    for row, tangents in zip(matrix, ((1, 1, 0), (2, 2, 0)), strict=True):
        for result, tangent in zip(row, tangents, strict=True):
            assert result["point"] == ratio(0)
            assert result["limit"] == ratio(0)
            assert result["tangent"] == ratio(tangent)
    budget = base["single"]["trace"]["work"]
    assert base["batch"]["trace"]["work"] > budget
    tight = {**batch, "id": "tight-batch", "limits": {"eval_work": budget}}
    result = invoke([tight], tmp_path)["tight-batch"]
    assert not result["ok"] and result["kind"] == "resource_limit", result
    assert "results" not in result


def test_empty_batch_shapes_and_preallocation_budget(tmp_path):
    """Charge empty dimensions before allocating, without a synthetic node."""
    graph, _ = witnesses()
    base = _request("shape", graph, 0, [0], "true")
    base.pop("output")
    base.pop("group")
    base["action"] = "directional_batch"
    cases = [
        ("empty", [], [], 1, []),
        ("no-outputs", [], [[], [], []], 4, [[], [], []]),
        ("no-groups", [0, 0], [], 3, []),
    ]
    requests = []
    for name, outputs, groups, budget, _ in cases:
        success = {**base, "id": name, "outputs": outputs, "groups": groups}
        if name != "no-groups":
            success["limits"] = {"eval_work": budget}
        requests.append(success)
        requests.append(
            {
                **base,
                "id": f"{name}-short",
                "outputs": outputs,
                "groups": groups,
                "limits": {"eval_work": budget - 1},
            }
        )
    requests.append({**base, "id": "empty-seed", "outputs": [0], "groups": [[]]})
    requests.append(
        {
            **base,
            "id": "empty-seed-short",
            "outputs": [0],
            "groups": [[]],
            "limits": {"eval_work": 3},
        }
    )
    results = invoke(requests, tmp_path)
    for name, _, _, budget, expected in cases:
        success, failure = results[name], results[f"{name}-short"]
        assert success["ok"] and success["results"] == expected, (name, success)
        assert success["trace"]["work"] >= budget, (name, success)
        assert not failure["ok"] and failure["kind"] == "resource_limit", (
            name,
            failure,
        )
        assert failure["stage"] == "directional" and "node" not in failure
        assert "results" not in failure and failure["trace"]["point_requests"] == []
    selected = results["empty-seed"]
    assert selected["ok"], selected
    assert selected["results"][0][0]["point"] == ratio(0)
    assert selected["results"][0][0]["limit"] == ratio(0)
    assert selected["results"][0][0]["tangent"] == ratio(0)
    failure = results["empty-seed-short"]
    assert not failure["ok"] and failure["kind"] == "resource_limit", failure
    assert failure["stage"] == "directional" and "node" not in failure
    assert "results" not in failure and failure["trace"]["point_requests"] == []


def test_directional_depth_at_configured_maximum(tmp_path):
    """Exercise true and planning through the ordinary bounded endpoint."""
    for count in (512, 513):
        graph = {
            "meta": {"schema_version": 2},
            "nodes": {
                "0": {"id": 0, "op": {"type": "input"}},
                **{
                    str(i): {"id": i, "op": {"type": "neg", "arg": i - 1}}
                    for i in range(1, count)
                },
            },
            "inputs": [0],
            "outputs": [count - 1],
        }
        requests = [
            _request(mode, graph, count - 1, [0], mode) for mode in ("true", "planning")
        ]
        results = invoke(requests, tmp_path)
        if count == 512:
            for result in results.values():
                assert result["ok"], result
                assert result["point"] == result["limit"] == ratio(0)
                assert result["tangent"] == ratio(-1)
        else:
            for result in results.values():
                assert result["stage"] == "eval"
                assert result["kind"] == "resource_limit" and result["node"] == 0


def test_proof_depth_can_refuse_after_a_shallow_point(tmp_path):
    """An opening guard demands a deep branch only in the true proof."""
    graph = {
        "meta": {"schema_version": 2},
        "nodes": {
            "0": {"id": 0, "op": {"type": "input"}},
            "1": {"id": 1, "op": {"type": "literal", "value": ratio(0)}},
            **{
                str(i): {"id": i, "op": {"type": "neg", "arg": 0 if i == 2 else i - 1}}
                for i in range(2, 514)
            },
            "514": {
                "id": 514,
                "op": {"type": "if_positive", "cond": 0, "then": 513, "otherwise": 1},
            },
        },
        "inputs": [0],
        "outputs": [514],
    }
    result = invoke([_request("true", graph, 514, [0], "true")], tmp_path)["true"]
    assert result["stage"] == "directional"
    assert result["kind"] == "resource_limit" and result["node"] == 2
    assert result["trace"]["point_requests"] == [514, 0, 1]
    assert result["trace"]["true_requests"] == [514, 0, *reversed(range(2, 514))]
    assert result["trace"]["true_cache"] == [0]
