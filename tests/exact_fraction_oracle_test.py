"""Internal exact lane against an independent Fraction/interval oracle.

Run with TENFORTY_RUN_EXACT_ORACLE=1 after the Rust test-only JSONL endpoint
is present. This does not test .5 gradients or .6 public adapters/solver.
"""

import copy
import json
import os
import random
from fractions import Fraction
from pathlib import Path

import pytest

from .fixtures.fraction_oracle import (
    OracleError,
    decode_ratio,
    encode_ratio,
    evaluate,
    shortest_decimal,
)
from .fixtures.fraction_oracle_protocol import invoke

CORPUS = json.loads((Path(__file__).parent / "fixtures/op-corpus/v2.json").read_text())
pytestmark = pytest.mark.skipif(
    os.environ.get("TENFORTY_RUN_EXACT_ORACLE") != "1",
    reason="set TENFORTY_RUN_EXACT_ORACLE=1 to run the internal Rust JSONL test endpoint",
)


def _graph(graph):
    graph = copy.deepcopy(graph)
    graph.setdefault("meta", {}).setdefault("schema_version", 2)
    return graph


def _sets(entries):
    bits = {
        "NaN": "7ff8000000000000",
        "inf": "7ff0000000000000",
        "-inf": "fff0000000000000",
    }
    return [
        {"name": item["name"], "f64_bits": bits[item["nonfinite"]]}
        if "nonfinite" in item
        else {"name": item["name"], "exact": item["value"]}
        for item in entries
    ]


def _requests():
    return [
        {
            "id": case["id"],
            "action": "eval",
            "graph": _graph(case["graph"]),
            "filing_status": case["status"],
            "sets": _sets(case["sets"]),
            "output": case["graph"]["outputs"][0],
            "trace": True,
        }
        for case in CORPUS["cases"]
    ]


def test_all_corpus_values_errors_and_lazy_cache_against_fraction(tmp_path):
    """Execute all 95 named value/error cases; leave derivative entries to .5."""
    responses = invoke(_requests(), tmp_path)
    for case in CORPUS["cases"]:
        ident, expected, actual = case["id"], case["expected"], responses[case["id"]]
        if "error" in expected:
            with pytest.raises(OracleError) as reference:
                evaluate(case["graph"], case["status"], case["sets"])
            assert not actual["ok"], (ident, actual)
            for key in ("stage", "kind", "node", "name"):
                if key in expected["error"]:
                    assert actual.get(key) == expected["error"][key], (
                        ident,
                        key,
                        actual,
                    )
                    assert getattr(reference.value, key) == expected["error"][key]
        else:
            reference = evaluate(case["graph"], case["status"], case["sets"])
            expected_value = decode_ratio(expected["value"]["value"])
            assert reference.value == expected_value, ident
            assert actual["ok"], (ident, actual)
            assert actual["value"] == encode_ratio(expected_value), (ident, actual)
            forbidden = set(expected.get("uncached_after_value", []))
            assert not forbidden.intersection(actual["cache"]), (ident, actual)
            assert not forbidden.intersection(actual["requests"]), (ident, actual)


def test_binary64_ingress_uses_independent_shortest_decimal(tmp_path):
    """Compare exact ratios for fixed bit patterns, including a decimal tie."""
    patterns = [
        "0000000000000000",
        "8000000000000000",
        "3fb9999999999999",
        "3fb999999999999a",
        "3fb999999999999b",
        "3fd3333333333334",
        "426d1a94a2000100",
        "0000000000000001",
        "8000000000000001",
        "000fffffffffffff",
        "0010000000000000",
        "7fefffffffffffff",
    ]
    rng = random.Random(0x5948554E)
    while len(patterns) < 268:
        bits = rng.getrandbits(64)
        if (bits >> 52) & 0x7FF != 0x7FF:
            candidate = f"{bits:016x}"
            if candidate not in patterns:
                patterns.append(candidate)
    requests = [
        {"id": bits, "action": "convert_f64", "f64_bits": bits} for bits in patterns
    ]
    responses = invoke(requests, tmp_path)
    for bits in patterns:
        assert responses[bits]["ok"], (bits, responses[bits])
        assert responses[bits]["value"] == encode_ratio(shortest_decimal(bits)), bits


def test_canonical_graph_serialization_keeps_exact_source_ratios(tmp_path):
    """Graph serialization normalizes exact values without a binary64 detour."""
    graph = {
        "meta": {"schema_version": 2},
        "nodes": {
            "0": {
                "id": 0,
                "name": "rate",
                "op": {"type": "literal", "value": {"n": "11", "d": "250"}},
            },
            "1": {
                "id": 1,
                "name": "third",
                "op": {"type": "literal", "value": {"n": "2", "d": "6"}},
            },
            "2": {
                "id": 2,
                "name": "zero",
                "op": {"type": "literal", "value": {"n": "0", "d": "9"}},
            },
        },
        "inputs": [],
        "outputs": [0, 1, 2],
    }
    graph["nodes"]["3"] = {
        "id": 3,
        "name": "unbounded",
        "op": {"type": "bracket_tax", "table": "rates", "income": 1},
    }
    graph["outputs"].append(3)
    statuses = (
        "single",
        "married_joint",
        "married_separate",
        "head_of_household",
        "qualifying_widow",
    )
    graph["tables"] = {
        "rates": {
            "brackets": {
                status: [{"threshold": None, "rate": {"n": "11", "d": "250"}}]
                for status in statuses
            }
        }
    }
    response = invoke(
        [{"id": "graph", "action": "roundtrip_graph", "graph": graph}], tmp_path
    )["graph"]
    assert response["ok"], response
    nodes = response["graph"]["nodes"]
    assert nodes["0"]["op"]["value"] == {"n": "11", "d": "250"}
    assert nodes["1"]["op"]["value"] == {"n": "1", "d": "3"}
    assert nodes["2"]["op"]["value"] == {"n": "0", "d": "1"}
    for status in statuses:
        bracket = response["graph"]["tables"]["rates"]["brackets"][status][0]
        assert bracket["threshold"] is None
        assert bracket["rate"] == {"n": "11", "d": "250"}


def _wire(value):
    return {"n": str(value), "d": "1"}


def _literal(node_id, value):
    return {
        "id": node_id,
        "name": f"n{node_id}",
        "op": {"type": "literal", "value": _wire(value)},
    }


def test_limits_are_structured_and_inactive_work_is_not_requested(tmp_path):
    """Load, set, eval and active intermediate limits name the relevant node."""
    input_graph = {
        "meta": {"schema_version": 2},
        "nodes": {"0": {"id": 0, "name": "x", "op": {"type": "input"}}},
        "inputs": [0],
        "outputs": [0],
    }
    literal_graph = {
        "meta": {"schema_version": 2},
        "nodes": {"0": _literal(0, 256)},
        "inputs": [],
        "outputs": [0],
    }
    branch_graph = {
        "meta": {"schema_version": 2},
        "nodes": {
            "0": {"id": 0, "name": "x", "op": {"type": "input"}},
            "1": _literal(1, 255),
            "2": {"id": 2, "name": "big", "op": {"type": "mul", "left": 1, "right": 1}},
            "3": _literal(3, 7),
            "4": {
                "id": 4,
                "name": "out",
                "op": {"type": "if_positive", "cond": 0, "then": 2, "otherwise": 3},
            },
        },
        "inputs": [0],
        "outputs": [4],
    }

    def request(ident, graph, *, sets=(), limits=None, output=0):
        return {
            "id": ident,
            "action": "eval",
            "graph": graph,
            "filing_status": "single",
            "sets": list(sets),
            "output": output,
            "trace": True,
            "limits": limits or {},
        }

    request_data = [
        request("load", literal_graph, limits={"value_bits": 8}),
        request(
            "set",
            input_graph,
            sets=[{"name": "x", "exact": _wire(1)}],
            limits={"set_work": 0},
        ),
        request("eval", input_graph, limits={"eval_work": 0}),
        request(
            "inactive",
            branch_graph,
            sets=[{"name": "x", "exact": _wire(0)}],
            limits={"intermediate_bits": 8},
            output=4,
        ),
        request(
            "active",
            branch_graph,
            sets=[{"name": "x", "exact": _wire(1)}],
            limits={"intermediate_bits": 8},
            output=4,
        ),
        request(
            "retry",
            branch_graph,
            sets=[{"name": "x", "exact": _wire(1)}],
            limits={"intermediate_bits": 32},
            output=4,
        ),
    ]
    responses = invoke(request_data, tmp_path)
    for ident, stage, node in (
        ("load", "load", 0),
        ("set", "set", 0),
        ("eval", "eval", 0),
        ("active", "eval", 2),
    ):
        result = responses[ident]
        assert (
            not result["ok"]
            and result["stage"] == stage
            and result["kind"] == "resource_limit"
            and result["node"] == node
        ), (ident, result)
    assert responses["inactive"]["ok"] and responses["inactive"]["value"] == _wire(7)
    assert 2 not in responses["inactive"]["requests"]
    assert responses["retry"]["ok"] and responses["retry"]["value"] == _wire(255 * 255)


def test_float_and_exact_inputs_select_correct_tenth_threshold_branch(tmp_path):
    """Decimal-facing binary64 inputs and explicit dyadics keep their meanings."""
    graph = {
        "meta": {"schema_version": 2},
        "nodes": {
            "0": {"id": 0, "name": "x", "op": {"type": "input"}},
            "1": {
                "id": 1,
                "name": "tenth",
                "op": {"type": "literal", "value": {"n": "1", "d": "10"}},
            },
            "2": {
                "id": 2,
                "name": "difference",
                "op": {"type": "sub", "left": 0, "right": 1},
            },
            "3": _literal(3, 1),
            "4": _literal(4, 0),
            "5": {
                "id": 5,
                "name": "out",
                "op": {"type": "if_positive", "cond": 2, "then": 3, "otherwise": 4},
            },
        },
        "inputs": [0],
        "outputs": [5],
    }
    assignments = [
        ("below", {"f64_bits": "3fb9999999999999"}, 0),
        ("center", {"f64_bits": "3fb999999999999a"}, 0),
        ("above", {"f64_bits": "3fb999999999999b"}, 1),
        (
            "binary-dyadic",
            {"exact": {"n": "3602879701896397", "d": "36028797018963968"}},
            1,
        ),
        ("exact-below", {"exact": {"n": str(10**29 - 1), "d": str(10**30)}}, 0),
        ("exact-above", {"exact": {"n": str(10**29 + 1), "d": str(10**30)}}, 1),
    ]
    requests = [
        {
            "id": ident,
            "action": "eval",
            "graph": graph,
            "filing_status": "single",
            "sets": [{"name": "x", **assignment}],
            "output": 5,
            "trace": True,
        }
        for ident, assignment, _ in assignments
    ]
    responses = invoke(requests, tmp_path)
    for ident, _, expected in assignments:
        assert responses[ident]["ok"] and responses[ident]["value"] == _wire(
            expected
        ), (ident, responses[ident])


def test_signed_floor_and_round_boundaries_are_exact(tmp_path):
    """Floor and floor(x + 1/2) use rational comparisons around signed ties."""
    from fractions import Fraction

    values = [
        Fraction(-3, 2),
        Fraction(-1),
        Fraction(-1, 2),
        Fraction(0),
        Fraction(1, 2),
        Fraction(3, 2),
    ]
    values += [
        Fraction(-1, 2) - Fraction(1, 10**20),
        Fraction(-1, 2) + Fraction(1, 10**20),
        Fraction(1, 2) - Fraction(1, 10**20),
        Fraction(1, 2) + Fraction(1, 10**20),
    ]
    requests, expectations = [], {}
    for index, value in enumerate(values):
        for mode in ("floor", "round"):
            ident = f"{index}-{mode}"
            graph = {
                "meta": {"schema_version": 2},
                "nodes": {
                    "0": {"id": 0, "name": "x", "op": {"type": "input"}},
                    "1": {
                        "id": 1,
                        "name": "out",
                        "op": {
                            "type": "tax_table_quantize",
                            "arg": 0,
                            "step": _wire(1),
                            "output_offset": _wire(0),
                            "mode": mode,
                        },
                    },
                },
                "inputs": [0],
                "outputs": [1],
            }
            requests.append(
                {
                    "id": ident,
                    "action": "eval",
                    "graph": graph,
                    "filing_status": "single",
                    "sets": [{"name": "x", "exact": encode_ratio(value)}],
                    "output": 1,
                }
            )
            expectations[ident] = (
                value + (Fraction(1, 2) if mode == "round" else 0)
            ).__floor__()
    responses = invoke(requests, tmp_path)
    for ident, expected in expectations.items():
        assert responses[ident]["ok"] and responses[ident]["value"] == _wire(
            expected
        ), (ident, responses[ident])


def test_load_size_checks_precede_normalization_and_comparisons_are_metered(tmp_path):
    """Reduced results cannot hide oversized wire values or cross-products."""
    raw_graph = {
        "meta": {"schema_version": 2},
        "nodes": {
            "0": {
                "id": 0,
                "name": "raw",
                "op": {"type": "literal", "value": {"n": "256", "d": "256"}},
            }
        },
        "inputs": [],
        "outputs": [0],
    }
    graph_bytes = copy.deepcopy(raw_graph)
    graph_bytes["nodes"]["0"]["op"]["value"] = _wire(1)
    comparison = {
        "meta": {"schema_version": 2},
        "nodes": {
            "0": _literal(0, 255),
            "1": {
                "id": 1,
                "name": "fraction",
                "op": {"type": "literal", "value": {"n": "1", "d": "255"}},
            },
            "2": {"id": 2, "name": "out", "op": {"type": "max", "left": 0, "right": 1}},
        },
        "inputs": [],
        "outputs": [2],
    }
    requests = [
        {
            "id": "raw",
            "action": "eval",
            "graph": raw_graph,
            "filing_status": "single",
            "sets": [],
            "output": 0,
            "limits": {"value_bits": 8},
        },
        {
            "id": "raw-ok",
            "action": "eval",
            "graph": raw_graph,
            "filing_status": "single",
            "sets": [],
            "output": 0,
            "limits": {"value_bits": 9},
        },
        {
            "id": "bytes",
            "action": "eval",
            "graph": graph_bytes,
            "filing_status": "single",
            "sets": [],
            "output": 0,
            "limits": {"graph_bytes": 1},
        },
        {
            "id": "comparison",
            "action": "eval",
            "graph": comparison,
            "filing_status": "single",
            "sets": [],
            "output": 2,
            "limits": {"intermediate_bits": 8},
        },
        {
            "id": "comparison-ok",
            "action": "eval",
            "graph": comparison,
            "filing_status": "single",
            "sets": [],
            "output": 2,
            "limits": {"intermediate_bits": 32},
        },
    ]
    results = invoke(requests, tmp_path)
    for ident, stage, node in (
        ("raw", "load", 0),
        ("bytes", "load", None),
        ("comparison", "eval", 2),
    ):
        result = results[ident]
        assert (
            not result["ok"]
            and result["stage"] == stage
            and result["kind"] == "resource_limit"
            and result.get("node") == node
        ), (ident, result)
    assert results["raw-ok"]["ok"] and results["raw-ok"]["value"] == _wire(1)
    assert results["comparison-ok"]["ok"] and results["comparison-ok"][
        "value"
    ] == _wire(255)


def test_float_ingress_expands_finite_extremes_with_default_budget(tmp_path):
    """Default exact input limits admit extreme finite binary64 decimals."""
    graph = {
        "meta": {"schema_version": 2},
        "nodes": {"0": {"id": 0, "name": "x", "op": {"type": "input"}}},
        "inputs": [0],
        "outputs": [0],
    }
    patterns = [
        "0000000000000001",
        "8000000000000001",
        "01a56e1fc2f8f359",
        "7e37e43c8800759c",
        "7fefffffffffffff",
    ]
    requests = [
        {
            "id": bits,
            "action": "eval",
            "graph": graph,
            "filing_status": "single",
            "sets": [{"name": "x", "f64_bits": bits}],
            "output": 0,
        }
        for bits in patterns
    ]
    requests.append(
        {
            "id": "tight",
            "action": "eval",
            "graph": graph,
            "filing_status": "single",
            "sets": [{"name": "x", "f64_bits": "01a56e1fc2f8f359"}],
            "output": 0,
            "limits": {"value_bits": 64},
        }
    )
    responses = invoke(requests, tmp_path)
    for bits in patterns:
        assert responses[bits]["ok"] and responses[bits]["value"] == encode_ratio(
            shortest_decimal(bits)
        ), (bits, responses[bits])
    assert (
        not responses["tight"]["ok"]
        and responses["tight"]["stage"] == "set"
        and responses["tight"]["kind"] == "resource_limit"
        and responses["tight"]["node"] == 0
    )


def test_eval_work_exact_boundary_counts_requests_and_addition(tmp_path):
    """Three requests plus the documented charge for adding 1/1 consume 131."""
    graph = {
        "meta": {"schema_version": 2},
        "nodes": {
            "0": _literal(0, 1),
            "1": _literal(1, 1),
            "2": {"id": 2, "name": "sum", "op": {"type": "add", "left": 0, "right": 1}},
        },
        "inputs": [],
        "outputs": [2],
    }
    # Three resolver requests; predicted add width B=3, L=ceil(B/64)=1.
    # Cost is 3 + 8*(B+1)*(L+1)^2 = 131 units under the provisional policy.
    required = 3 + 8 * (3 + 1) * (1 + 1) ** 2
    requests = [
        {
            "id": ident,
            "action": "eval",
            "graph": graph,
            "filing_status": "single",
            "sets": [],
            "output": 2,
            "trace": True,
            "limits": {"eval_work": budget},
        }
        for ident, budget in (("enough", required), ("short", required - 1))
    ]
    result = invoke(requests, tmp_path)
    assert result["enough"]["ok"] and result["enough"]["value"] == _wire(2)
    assert result["enough"]["work"] == required
    assert (
        not result["short"]["ok"]
        and result["short"]["stage"] == "eval"
        and result["short"]["kind"] == "resource_limit"
        and result["short"]["node"] == 2
    )


def test_negative_zero_wire_is_invalid_but_negative_float_zero_is_canonical(tmp_path):
    """Schema wire syntax rejects -0; finite binary64 ingress normalizes it."""
    graph = {
        "meta": {"schema_version": 2},
        "nodes": {"0": {"id": 0, "name": "x", "op": {"type": "input"}}},
        "inputs": [0],
        "outputs": [0],
    }
    invalid_graph = copy.deepcopy(graph)
    invalid_graph["nodes"]["0"] = {
        "id": 0,
        "name": "x",
        "op": {"type": "literal", "value": {"n": "-0", "d": "1"}},
    }
    requests = [
        {
            "id": "literal",
            "action": "eval",
            "graph": invalid_graph,
            "filing_status": "single",
            "sets": [],
            "output": 0,
        },
        {
            "id": "setter",
            "action": "eval",
            "graph": graph,
            "filing_status": "single",
            "sets": [{"name": "x", "exact": {"n": "-0", "d": "1"}}],
            "output": 0,
        },
        {
            "id": "negative-float-zero",
            "action": "eval",
            "graph": graph,
            "filing_status": "single",
            "sets": [{"name": "x", "f64_bits": "8000000000000000"}],
            "output": 0,
        },
    ]
    result = invoke(requests, tmp_path)
    for ident, stage in (("literal", "load"), ("setter", "set")):
        assert (
            not result[ident]["ok"]
            and result[ident]["stage"] == stage
            and result[ident]["kind"] == "invalid_scalar"
            and result[ident]["node"] == 0
        ), (ident, result[ident])
    assert result["setter"]["name"] == "x"
    assert result["negative-float-zero"]["ok"] and result["negative-float-zero"][
        "value"
    ] == _wire(0)


def test_exact_to_f64_bits_matches_independent_midpoint_oracle(tmp_path):
    """Internal output helper follows nearest-even without public API claims."""
    from fractions import Fraction

    from .fixtures.fraction_oracle import nearest_binary64_bits

    normal_midpoint = Fraction(1) + Fraction(1, 2**53)
    upper_midpoint = Fraction(1) + Fraction(3, 2**53)
    epsilon = Fraction(1, 2**120)
    subnormal_midpoint = Fraction(1, 2**1075)
    normal_boundary = Fraction(2**53 - 1, 2**1075)
    overflow_midpoint = Fraction(2**1024 - 2**970)
    values = [
        Fraction(0),
        normal_midpoint - epsilon,
        normal_midpoint,
        normal_midpoint + epsilon,
        upper_midpoint,
        -normal_midpoint,
        subnormal_midpoint - Fraction(1, 2**1100),
        subnormal_midpoint,
        subnormal_midpoint + Fraction(1, 2**1100),
        -subnormal_midpoint,
        Fraction(3, 2**1075),
        normal_boundary - Fraction(1, 2**1100),
        normal_boundary,
        normal_boundary + Fraction(1, 2**1100),
        Fraction(2**1024 - 2**971),
        overflow_midpoint - 1,
    ]
    requests = [
        {"id": str(i), "action": "exact_to_f64_bits", "exact": encode_ratio(value)}
        for i, value in enumerate(values)
    ]
    requests += [
        {
            "id": "overflow",
            "action": "exact_to_f64_bits",
            "exact": encode_ratio(overflow_midpoint),
        },
        {
            "id": "negative-overflow",
            "action": "exact_to_f64_bits",
            "exact": encode_ratio(-overflow_midpoint),
        },
    ]
    result = invoke(requests, tmp_path)
    for i, value in enumerate(values):
        assert result[str(i)]["ok"] and result[str(i)][
            "f64_bits"
        ] == nearest_binary64_bits(value), (i, result[str(i)])
    for ident in ("overflow", "negative-overflow"):
        assert (
            not result[ident]["ok"]
            and result[ident]["stage"] == "output"
            and result[ident]["kind"] == "float_overflow"
        ), result[ident]


def _raw_phase_out(base, rate=Fraction(1, 2)):
    threshold = encode_ratio(Fraction(4))
    return _graph(
        {
            "nodes": {
                "0": {"id": 0, "name": "income", "op": {"type": "input"}},
                "1": {
                    "id": 1,
                    "op": {
                        "type": "phase_out",
                        "base": encode_ratio(base),
                        "threshold": {
                            status: threshold
                            for status in (
                                "single",
                                "married_joint",
                                "married_separate",
                                "head_of_household",
                                "qualifying_widow",
                            )
                        },
                        "rate": encode_ratio(rate),
                        "agi": 0,
                    },
                },
            },
            "inputs": [0],
            "outputs": [1],
        }
    )


def test_exact_loader_refuses_negative_phase_out_base_even_if_unused(tmp_path):
    """Reject a negative base before demand-driven evaluation starts."""
    graph = _raw_phase_out(Fraction(-1, 2))
    graph["outputs"] = [0]
    request = {
        "id": "negative-base",
        "action": "eval",
        "graph": graph,
        "filing_status": "single",
        "output": 0,
    }
    result = invoke([request], tmp_path)["negative-base"]
    assert result == {
        "id": "negative-base",
        "ok": False,
        "stage": "load",
        "kind": "invalid_phase_out",
        "node": 1,
        "field": "base",
    }


def test_exact_phase_out_allows_nonnegative_bases_at_threshold(tmp_path):
    """The exact equation agrees on either side of a nonnegative base."""
    cases = (
        ("zero-base", 0, Fraction(1, 2), (0, 0, 0)),
        ("zero-base-signed-rate", 0, Fraction(-1, 2), (0, 0, Fraction(1, 2))),
        ("positive-base", 2, Fraction(1, 2), (2, 2, Fraction(3, 2))),
    )
    requests = [
        {
            "id": f"{name}:{income}",
            "action": "eval",
            "graph": _raw_phase_out(Fraction(base), rate),
            "filing_status": "single",
            "output": 1,
            "sets": [{"name": "income", "exact": encode_ratio(Fraction(income))}],
        }
        for name, base, rate, _ in cases
        for income in (3, 4, 5)
    ]
    results = invoke(requests, tmp_path)
    for name, _, _, answers in cases:
        for income, expected in zip((3, 4, 5), answers, strict=True):
            result = results[f"{name}:{income}"]
            assert result["ok"], result
            assert result["value"] == encode_ratio(Fraction(expected))


def _point_request(identifier, ops, *, depth=512, work=2**32):
    output = len(ops) - 1
    return {
        "id": identifier,
        "action": "eval",
        "graph": {
            "meta": {"schema_version": 2},
            "nodes": {str(i): {"id": i, "op": op} for i, op in enumerate(ops)},
            "inputs": [],
            "outputs": [output],
        },
        "filing_status": "single",
        "output": output,
        "trace": True,
        "limits": {"depth": depth, "eval_work": work},
    }


def test_point_demand_preserves_first_error_and_completed_cache(tmp_path):
    """A missing table wins over its income, while an earlier child stays cached."""
    ops = [
        {"type": "literal", "value": _wire(1)},
        {"type": "bracket_tax", "table": "absent", "income": 99},
        {"type": "add", "left": 0, "right": 1},
    ]
    left_error = [
        {"type": "neg", "arg": 99},
        {"type": "literal", "value": _wire(1)},
        {"type": "div", "left": 0, "right": 1},
    ]
    requests = [_point_request("table", ops), _point_request("left", left_error)]
    result = invoke(requests, tmp_path)
    assert result["table"]["kind"] == "table_not_found"
    assert result["table"]["requests"] == [2, 0, 1]
    assert result["table"]["cache"] == [0]
    assert result["table"]["work"] == 3
    assert result["left"]["kind"] == "node_not_found"
    assert result["left"]["node"] == 99
    assert result["left"]["requests"] == [2, 0, 99]
    assert result["left"]["cache"] == []


def test_point_demand_keeps_forward_parents_at_the_depth_boundary(tmp_path):
    """A selected status/conditional path adds logical frames until completion."""
    statuses = (
        "single",
        "married_joint",
        "married_separate",
        "head_of_household",
        "qualifying_widow",
    )
    ops = [
        {"type": "literal", "value": _wire(1)},
        {"type": "neg", "arg": 0},
        {"type": "by_status", "values": dict.fromkeys(statuses, 1)},
        {"type": "if_positive", "cond": 0, "then": 2, "otherwise": 3},
    ]
    # Positive guard skips a cycle. The terminal cache hit for node 0 fits even
    # though three frames are active when it is requested.
    requests = [_point_request(str(depth), ops, depth=depth) for depth in (2, 3)]
    result = invoke(requests, tmp_path)
    assert result["2"]["kind"] == "resource_limit"
    assert result["2"]["node"] == 1
    assert result["2"]["requests"] == [3, 0, 2, 1]
    assert result["2"]["cache"] == [0]
    assert result["3"]["ok"] and result["3"]["value"] == _wire(-1)
    assert result["3"]["requests"] == [3, 0, 2, 1, 0]


def test_point_guard_is_charged_once_before_the_selected_cache_hit(tmp_path):
    """Three requests and one width-two comparison consume 99 units."""
    ops = [
        {"type": "literal", "value": _wire(1)},
        {"type": "if_positive", "cond": 0, "then": 0, "otherwise": 99},
    ]
    requests = [_point_request(str(work), ops, work=work) for work in (98, 99)]
    result = invoke(requests, tmp_path)
    assert result["98"]["kind"] == "resource_limit" and result["98"]["node"] == 0
    assert result["98"]["requests"] == [1, 0, 0]
    assert result["98"]["work"] == 98
    assert result["99"]["ok"] and result["99"]["value"] == _wire(1)
    assert result["99"]["work"] == 99


def test_point_cycle_precedes_depth_and_binary_aliases_remain_requests(tmp_path):
    """Active cycles outrank depth; both slots of a binary op are requested."""
    cycle = [{"type": "neg", "arg": 0}]
    aliased = [
        {"type": "literal", "value": _wire(1)},
        {"type": "add", "left": 0, "right": 0},
    ]
    result = invoke(
        [
            _point_request("cycle", cycle, depth=1),
            _point_request("alias", aliased, depth=2, work=131),
        ],
        tmp_path,
    )
    assert result["cycle"]["kind"] == "cycle"
    assert result["cycle"]["requests"] == [0, 0]
    assert result["cycle"]["cache"] == []
    assert result["cycle"]["work"] == 2
    assert result["alias"]["ok"] and result["alias"]["value"] == _wire(2)
    assert result["alias"]["requests"] == [1, 0, 0]
    assert result["alias"]["work"] == 131


def test_point_depth_at_configured_maximum(tmp_path):
    """Exercise the ordinary exact point endpoint at the logical frame cap."""
    leaf = {"type": "literal", "value": _wire(1)}
    ops = [leaf, *({"type": "neg", "arg": i} for i in range(512))]
    result = invoke(
        [
            _point_request("at-cap", ops[:-1]),
            _point_request("above-cap", ops),
        ],
        tmp_path,
    )
    assert result["at-cap"]["ok"] and result["at-cap"]["value"] == _wire(-1)
    assert result["at-cap"]["requests"] == list(reversed(range(512)))
    assert result["above-cap"]["kind"] == "resource_limit"
    assert result["above-cap"]["node"] == 0
    assert result["above-cap"]["requests"] == list(reversed(range(513)))
    assert result["above-cap"]["cache"] == []
