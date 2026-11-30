"""Private solver contracts derived independently with Fraction arithmetic.

Run only when TENFORTY_RUN_EXACT_SOLVER_ORACLE=1 and the test-only JSONL
endpoint is present. No public solver or tax-law expected values are asserted.
"""

import json
import os
import subprocess
from fractions import Fraction
from pathlib import Path

import pytest

from .fixtures.fraction_oracle import decode_ratio, encode_ratio

pytestmark = pytest.mark.skipif(
    os.environ.get("TENFORTY_RUN_EXACT_SOLVER_ORACLE") != "1",
    reason="private solver JSONL endpoint is not enabled",
)
ROOT = Path(__file__).resolve().parents[1]


def graph():
    """Build an input and exact cancellation outputs independent of runtime."""

    def literal(value):
        return {"type": "literal", "value": encode_ratio(value)}

    ops = [
        {"type": "input"},
        literal(2**54),
        literal(1),
        literal(-(2**54)),
        {"type": "neg", "arg": 0},
    ]
    return {
        "meta": {"schema_version": 2},
        "nodes": {
            str(i): {"id": i, "name": f"n{i}", "op": op} for i, op in enumerate(ops)
        },
        "inputs": [0],
        "outputs": [0, 1, 2, 3, 4],
    }


def request(**kwargs):
    """Use finite inputs and a zero target unless a witness overrides them."""
    return {
        "graph": graph(),
        "status": "single",
        "inputs": [],
        "outputs": [0],
        "axes": [0],
        "seed_bits": "0000000000000000",
        "target": encode_ratio(0),
        "tolerance": encode_ratio(0),
        "policy": "inclusive",
        "mode": "newton",
        **kwargs,
    }


def invoke(requests, tmp_path):
    """Run the ignored private solver endpoint using separate JSONL files."""
    source, destination = (
        tmp_path / "solver-requests.jsonl",
        tmp_path / "solver-responses.jsonl",
    )
    source.write_text(
        "".join(json.dumps(row, separators=(",", ":")) + "\n" for row in requests)
    )
    env = os.environ | {
        "TENFORTY_EXACT_SOLVER_REQUESTS": str(source),
        "TENFORTY_EXACT_SOLVER_RESPONSES": str(destination),
    }
    root = Path(os.environ.get("TENFORTY_EXACT_SOLVER_ROOT", ROOT))
    subprocess.run(
        [
            "cargo",
            "test",
            "--locked",
            "-p",
            "tenforty-graph",
            "exact_solver_jsonl",
            "--",
            "--ignored",
            "--nocapture",
        ],
        cwd=root,
        env=env,
        check=True,
        capture_output=True,
        text=True,
        timeout=300,
    )
    rows = [json.loads(line) for line in destination.read_text().splitlines()]
    assert len(rows) == len(requests)
    return rows


def test_accepted_seed_replays_canonical_float_and_preserves_negative_zero(tmp_path):
    """Pin decimal ingress, original bits and mandatory replay at accepted seeds."""
    cases = [
        ("0000000000000000", Fraction(0)),
        ("8000000000000000", Fraction(0)),
        ("3fb9999999999999", Fraction(9999999999999999, 10**17)),
        ("3fb999999999999a", Fraction(1, 10)),
        ("3fb999999999999b", Fraction(10000000000000002, 10**17)),
        ("3fd3333333333334", Fraction(7500000000000001, 25000000000000000)),
        ("426d1a94a2000100", Fraction(1250000000000039, 1250)),
    ]
    rows = invoke(
        [request(seed_bits=bits, target=encode_ratio(value)) for bits, value in cases],
        tmp_path,
    )
    for (bits, coordinate), response in zip(cases, rows, strict=True):
        assert response["error"] is None, response
        result = response["result"]
        assert result["bits"] == bits
        assert decode_ratio(result["coordinate"]) == coordinate
        assert decode_ratio(result["residual"]) == 0
        assert response["replays"] == 1


def test_ordered_output_sum_retains_unit_and_signed_residual(tmp_path):
    """2**54 + 1 - 2**54 is exactly 1 regardless of floating cancellation."""
    assert Fraction(2**54) + 1 - 2**54 == 1
    cases = [(1, 0), (2, -1), (0, 1)]
    rows = invoke(
        [
            request(
                outputs=[1, 2, 3],
                target=encode_ratio(target),
                tolerance=encode_ratio(abs(residual)),
                policy="inclusive",
            )
            for target, residual in cases
        ],
        tmp_path,
    )
    for (_, residual), response in zip(cases, rows, strict=True):
        assert response["error"] is None, response
        assert decode_ratio(response["result"]["residual"]) == residual
        assert response["replays"] == 1


def test_duplicate_axes_are_rejected(tmp_path):
    """Unlike directional groups, solver axes must be unique."""
    response = invoke([request(axes=[0, 0])], tmp_path)[0]
    assert response["result"] is None, response
    assert response["error"]["kind"] == "duplicate_axis", response


def test_inclusive_and_strict_tolerance_boundaries(tmp_path):
    """Acceptance is exactly <= or <, including zero tolerance."""
    requests = [
        request(
            outputs=[2],
            target=encode_ratio(0),
            tolerance=encode_ratio(1),
            policy="inclusive",
        ),
        request(
            outputs=[2],
            target=encode_ratio(0),
            tolerance=encode_ratio(1),
            policy="strict",
            max_trials=1,
        ),
        request(target=encode_ratio(0), tolerance=encode_ratio(0), policy="inclusive"),
        request(
            target=encode_ratio(0),
            tolerance=encode_ratio(0),
            policy="strict",
            max_trials=1,
        ),
    ]
    boundary_inclusive, boundary_strict, exact_inclusive, exact_strict = invoke(
        requests, tmp_path
    )
    assert (
        boundary_inclusive["result"] is not None and boundary_inclusive["error"] is None
    )
    assert decode_ratio(boundary_inclusive["result"]["residual"]) == 1
    assert exact_inclusive["result"] is not None and exact_inclusive["error"] is None
    assert decode_ratio(exact_inclusive["result"]["residual"]) == 0
    for response in (boundary_strict, exact_strict):
        assert response["result"] is None and response["error"] is not None, response


def test_exact_newton_and_bisection_answers(tmp_path):
    """The identity's root at 1/2 has one exact binary64 representation."""
    half = encode_ratio(Fraction(1, 2))
    requests = [
        request(target=half, mode="newton"),
        request(
            target=half,
            mode="bisection",
            lower_bits="0000000000000000",
            upper_bits="3ff0000000000000",
        ),
    ]
    for response in invoke(requests, tmp_path):
        assert response["error"] is None, response
        assert response["result"]["bits"] == "3fe0000000000000"
        assert decode_ratio(response["result"]["coordinate"]) == Fraction(1, 2)
        assert decode_ratio(response["result"]["residual"]) == 0
        assert response["replays"] == 1


def test_replay_charges_same_solve_budget_even_for_accepted_seed(tmp_path):
    """An accepted seed cannot skip the mandatory fresh, charged replay."""
    seed = request()
    baseline = invoke([seed], tmp_path)[0]
    assert baseline["error"] is None, baseline
    assert baseline["replays"] == 1
    prior = baseline["work_before_replay"]
    assert isinstance(prior, int) and prior < baseline["work"]
    constrained = invoke([{**seed, "work": prior}], tmp_path)[0]
    assert constrained["result"] is None, constrained
    assert constrained["error"]["kind"] == "resource_limit", constrained
    assert constrained["work_before_replay"] == prior


def test_adjacent_bracket_exhaustion_is_local_not_global_infeasibility(tmp_path):
    """A step brackets 1/2 locally although a separate branch has a root."""
    spec = graph()
    ops = [
        {"type": "literal", "value": encode_ratio(2)},
        {"type": "literal", "value": encode_ratio(Fraction(5, 2))},
        {"type": "sub", "left": 0, "right": 5},
        {"type": "sub", "left": 0, "right": 6},
        {"type": "floor", "arg": 0},
        {"type": "if_positive", "cond": 7, "then": 8, "otherwise": 9},
    ]
    for index, op in enumerate(ops, 5):
        spec["nodes"][str(index)] = {"id": index, "name": f"n{index}", "op": op}
    spec["outputs"] = [10]
    assert Fraction(3) - Fraction(5, 2) == Fraction(1, 2)
    response = invoke(
        [
            request(
                graph=spec,
                outputs=[10],
                target=encode_ratio(Fraction(1, 2)),
                mode="bisection",
                lower_bits="3fefffffffffffff",
                upper_bits="3ff0000000000000",
            )
        ],
        tmp_path,
    )[0]
    assert response["result"] is None, response
    assert response["error"]["kind"] == "bracket_exhausted", response
    endpoints = response["error"]["endpoints"]
    assert [item["bits"] for item in endpoints] == [
        "3fefffffffffffff",
        "3ff0000000000000",
    ]
    assert [decode_ratio(item["coordinate"]) for item in endpoints] == [
        Fraction(9999999999999999, 10**16),
        Fraction(1),
    ]
    assert [decode_ratio(item["residual"]) for item in endpoints] == [
        Fraction(-1, 2),
        Fraction(1, 2),
    ]


def test_tagged_float_targets_and_accepted_bound(tmp_path):
    """A tagged float target uses the same canonical decimal rule as the seed."""
    bits = "3fb999999999999a"
    cases = [
        request(seed_bits=bits, target={"bits": bits}),
        request(
            target=encode_ratio(1),
            mode="bisection",
            lower_bits="0000000000000000",
            upper_bits="3ff0000000000000",
        ),
    ]
    responses = invoke(cases, tmp_path)
    assert responses[0]["error"] is None, responses[0]
    assert decode_ratio(responses[0]["result"]["coordinate"]) == Fraction(1, 10)
    assert decode_ratio(responses[0]["result"]["residual"]) == 0
    assert responses[1]["error"] is None, responses[1]
    assert responses[1]["result"]["bits"] == "3ff0000000000000"
    assert responses[1]["replays"] == 1


def test_cumulative_trial_budget_cannot_refill_between_candidates(tmp_path):
    """Budget spent across bracket endpoints and midpoint is solve-wide."""
    solve = request(
        target=encode_ratio(Fraction(1, 2)),
        mode="bisection",
        lower_bits="0000000000000000",
        upper_bits="3ff0000000000000",
    )
    baseline = invoke([solve], tmp_path)[0]
    assert baseline["error"] is None and baseline["trials"] >= 3, baseline
    before_replay = baseline["work_before_replay"]
    limited = invoke([{**solve, "work": before_replay - 1}], tmp_path)[0]
    assert limited["result"] is None and limited["error"]["kind"] == "resource_limit", (
        limited
    )
    assert limited["work_before_replay"] is None, limited
    assert limited["trials"] >= 2, limited


def test_selected_division_domain_error_is_not_fallback(tmp_path):
    """A demanded division by zero remains a typed failure."""
    spec = graph()
    spec["nodes"]["5"] = {
        "id": 5,
        "name": "zero",
        "op": {"type": "literal", "value": encode_ratio(0)},
    }
    spec["nodes"]["6"] = {
        "id": 6,
        "name": "bad",
        "op": {"type": "div", "left": 2, "right": 5},
    }
    spec["outputs"] = [6]
    response = invoke([request(graph=spec, outputs=[6])], tmp_path)[0]
    assert (
        response["result"] is None and response["error"]["kind"] == "division_by_zero"
    ), response
    assert response["error"]["node"] == 6


def test_newton_sums_all_output_tangents_in_order(tmp_path):
    """One Newton step solves x+2x=3 and -x+2x=1 exactly."""
    spec = graph()
    spec["nodes"]["5"] = {
        "id": 5,
        "name": "twice",
        "op": {"type": "add", "left": 0, "right": 0},
    }
    spec["outputs"] = [0, 4, 5]
    cases = [([0, 5], 3), ([4, 5], 1)]
    responses = invoke(
        [
            request(
                graph=spec, outputs=outputs, target=encode_ratio(target), max_trials=2
            )
            for outputs, target in cases
        ],
        tmp_path,
    )
    for response in responses:
        assert response["error"] is None, response
        assert response["result"]["bits"] == "3ff0000000000000"
        assert decode_ratio(response["result"]["residual"]) == 0
        assert response["trials"] == 2


def test_unresolved_planning_with_bracket_falls_back_to_bisection(
    tmp_path, monkeypatch
):
    """A bounded proof refusal is recoverable when a local bracket exists."""
    from .fixtures.fraction_oracle_protocol import invoke as directional_invoke

    spec = graph()
    additions = [
        {"type": "mul", "left": 0, "right": 0},
        {"type": "mul", "left": 0, "right": 0},
        {"type": "sub", "left": 5, "right": 6},
        {"type": "if_positive", "cond": 7, "then": 2, "otherwise": 0},
    ]
    for index, op in enumerate(additions, 5):
        spec["nodes"][str(index)] = {"id": index, "name": f"n{index}", "op": op}
    spec["outputs"] = [8]
    # x*x - x*x is exactly zero, so the selected function is x. The deliberately
    # separate products make the initial bounded side certificate unresolved.
    monkeypatch.setenv(
        "TENFORTY_EXACT_ORACLE_ROOT",
        os.environ.get("TENFORTY_EXACT_SOLVER_ROOT", str(ROOT)),
    )
    direction = {
        "id": "refusal",
        "action": "directional",
        "graph": spec,
        "filing_status": "single",
        "sets": [],
        "output": 8,
        "group": [0],
        "mode": "planning",
    }
    result = directional_invoke([direction], tmp_path)["refusal"]
    assert not result["ok"] and result["kind"] == "unresolved_side", result
    solve = request(
        graph=spec,
        outputs=[8],
        target=encode_ratio(Fraction(1, 2)),
        lower_bits="0000000000000000",
        upper_bits="3ff0000000000000",
    )
    response = invoke([solve], tmp_path)[0]
    assert response["error"] is None, response
    assert response["result"]["bits"] == "3fe0000000000000"
    assert decode_ratio(response["result"]["residual"]) == 0
    assert response["trials"] >= 3


def test_signed_zero_bounds_do_not_invent_opposite_sign_bracket(tmp_path):
    """Distinct binary zero bits coalesce to the same exact coordinate."""
    common = {
        "lower_bits": "8000000000000000",
        "upper_bits": "0000000000000000",
        "target": encode_ratio(1),
    }
    bisection, newton = invoke(
        [request(mode="bisection", **common), request(mode="newton", **common)],
        tmp_path,
    )
    assert bisection["result"] is None and bisection["error"]["kind"] == "no_bracket", (
        bisection
    )
    assert newton["result"] is None and newton["error"]["kind"] == "no_progress", newton
    assert bisection["error"]["kind"] != "bracket_exhausted"
    assert newton["error"]["kind"] != "bracket_exhausted"


def test_solver_refuses_negative_phase_out_base_before_trials(tmp_path):
    """The solver shares the PhaseOut load domain, even for an unused node."""
    from .fixtures.directional_witnesses import invalid_phase_out_witness

    graph, node = invalid_phase_out_witness()
    (result,) = invoke([request(graph=graph)], tmp_path)
    assert result["result"] is None
    assert result["error"] == {
        "kind": "invalid_phase_out",
        "node": node,
        "field": "base",
        "stage": "load",
    }
    assert result["trials"] == 0
