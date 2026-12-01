"""Frozen arithmetic witnesses for the private exact lane, not public admission.

Sources and derivations: ~/.local/state/tenforty/reviews/2026-11-30-yxun7-
ms-tie-evidence.md and ...-ms-cone-closure.md. No expected amount is derived
from the evaluator. Synthetic graphs are not filed tax returns.
"""

import os
from fractions import Fraction

import pytest

from .fixtures.fraction_oracle import encode_ratio
from .fixtures.fraction_oracle_protocol import invoke

pytestmark = pytest.mark.skipif(
    os.environ.get("TENFORTY_RUN_EXACT_ORACLE") != "1",
    reason="private exact JSONL endpoint is not enabled",
)


def graph(operations, output):
    """Encode a minimal private graph with named inputs and exact literals."""
    return {
        "meta": {"schema_version": 2},
        "nodes": {
            str(i): {"id": i, "name": f"n{i}", "op": operation}
            for i, operation in enumerate(operations)
        },
        "inputs": [i for i, op in enumerate(operations) if op["type"] == "input"],
        "outputs": [output],
    }


def literal(value):
    """Use the same reduced ratio wire form for independently defined inputs."""
    return {"type": "literal", "value": encode_ratio(Fraction(value))}


def round_op(arg):
    """Synthetic whole-dollar nearest quantization with midpoint upward."""
    return {
        "type": "tax_table_quantize",
        "arg": arg,
        "step": encode_ratio(Fraction(1)),
        "output_offset": encode_ratio(Fraction(0)),
        "mode": "round",
    }


def request(ident, source, output, value, status="single"):
    """Construct a private exact request; no public backend is involved."""
    return {
        "id": ident,
        "action": "eval",
        "graph": source,
        "filing_status": status,
        "sets": [{"name": "n0", "exact": encode_ratio(value)}],
        "output": output,
    }


def assert_results(responses, expected):
    """Demand each exact value and distinguish errors from wrong values."""
    assert responses.keys() == expected.keys()
    for ident, result in responses.items():
        assert result["ok"], (ident, result)
        assert result["value"] == encode_ratio(expected[ident]), (ident, result)


def test_ms_2025_balance_ties_and_neighbors_on_private_exact_graph(tmp_path):
    """Cover all frozen 400 ties and both cent/whole-dollar neighbors."""
    source = graph(
        [
            {"type": "input"},
            literal(Fraction(11, 250)),
            {"type": "mul", "left": 0, "right": 1},
            round_op(2),
        ],
        3,
    )
    requests, expected = [], {}
    for n in range(125, 100001, 250):
        for cents_delta in (-100, -1, 0, 1, 100):
            cents = 100 * n + cents_delta
            ident = f"{n}:{cents_delta}"
            requests.append(request(ident, source, 3, Fraction(cents, 100)))
            expected[ident] = Fraction((11 * cents + 12500) // 25000)
    assert len(requests) == 2000
    assert_results(invoke(requests, tmp_path), expected)


def test_synthetic_se_composite_cap_threshold_and_tie(tmp_path):
    """Probe the frozen SE-shaped algebra; this is not a filed return."""
    source = graph(
        [
            {"type": "input"},
            literal(Fraction(1847, 2000)),
            {"type": "mul", "left": 0, "right": 1},
            literal(400),
            {"type": "sub", "left": 3, "right": 2},
            literal(176100),
            {"type": "min", "left": 2, "right": 5},
            literal(Fraction(31, 250)),
            {"type": "mul", "left": 6, "right": 7},
            literal(Fraction(29, 1000)),
            {"type": "mul", "left": 2, "right": 9},
            {"type": "add", "left": 8, "right": 10},
            literal(Fraction(1, 2)),
            {"type": "mul", "left": 11, "right": 12},
            literal(0),
            {"type": "if_positive", "cond": 4, "then": 14, "otherwise": 13},
            round_op(15),
        ],
        16,
    )
    # Strict condition is adjusted to accept equality at E=400: it is included
    # with values on either side, plus both sides of the cap and frozen tie.
    values = [
        Fraction(43313, 100),
        Fraction(43314, 100),
        Fraction(800000, 1847),
        Fraction(19068760, 100),
        Fraction(19068761, 100),
        Fraction(352200000, 1847),
        Fraction(399999),
        Fraction(39999999, 100),
        Fraction(400000),
        Fraction(40000001, 100),
        Fraction(400001),
    ]
    requests, expected = [], {}
    for i, value in enumerate(values):
        earned = Fraction(1847, 2000) * value
        half_tax = (
            (Fraction(31, 250) * min(earned, 176100) + Fraction(29, 1000) * earned) / 2
            if earned >= 400
            else Fraction(0)
        )
        ident = f"se-{i}"
        requests.append(request(ident, source, 16, value))
        expected[ident] = Fraction(
            (2 * half_tax.numerator + half_tax.denominator)
            // (2 * half_tax.denominator)
        )
    assert [expected[f"se-{i}"] for i in range(6, 11)] == [
        16274,
        16274,
        16275,
        16275,
        16275,
    ]
    assert_results(invoke(requests, tmp_path), expected)


def test_synthetic_prepared_dollars_idempotence_and_status_selection(tmp_path):
    """Keep half-dollar selection, including signed boundaries, status-local."""
    source = graph(
        [
            {"type": "input"},
            round_op(0),
            round_op(1),
            literal(100),
            {"type": "add", "left": 2, "right": 3},
            {
                "type": "by_status",
                "values": {
                    "single": 1,
                    "married_joint": 4,
                    "married_separate": 1,
                    "head_of_household": 4,
                    "qualifying_widow": 1,
                },
            },
        ],
        5,
    )
    requests, expected = [], {}
    statuses = (
        "single",
        "married_joint",
        "married_separate",
        "head_of_household",
        "qualifying_widow",
    )
    for status in statuses:
        for cents in (-151, -150, -149, -51, -50, -49, 49, 50, 51, 149, 150, 151):
            value = Fraction(cents, 100)
            ident = f"{status}:{cents}"
            requests.append(request(ident, source, 5, value, status))
            expected[ident] = Fraction(
                (2 * value.numerator + value.denominator) // (2 * value.denominator)
                + (100 if status in {"married_joint", "head_of_household"} else 0)
            )
    assert_results(invoke(requests, tmp_path), expected)
