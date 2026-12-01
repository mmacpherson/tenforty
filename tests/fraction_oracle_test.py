"""Independent Fraction oracle for the exact-value lane (tenforty-yxun.4.2)."""

import json
from fractions import Fraction
from pathlib import Path

import pytest

from .fixtures.fraction_oracle import (
    OracleError,
    decode_ratio,
    evaluate,
    shortest_decimal,
)

CORPUS = json.loads((Path(__file__).parent / "fixtures/op-corpus/v2.json").read_text())


@pytest.mark.parametrize("case", CORPUS["cases"], ids=lambda case: case["id"])
def test_fraction_oracle_against_independent_corpus(case):
    """Exercise every corpus value or staged error and each cache obligation."""
    expected = case["expected"]
    if "error" in expected:
        with pytest.raises(OracleError) as caught:
            evaluate(case["graph"], case["status"], case["sets"])
        for key in ("stage", "kind", "node", "name"):
            if key in expected["error"]:
                assert getattr(caught.value, key) == expected["error"][key]
    else:
        result = evaluate(case["graph"], case["status"], case["sets"])
        assert result.value == decode_ratio(expected["value"]["value"])
        forbidden = set(expected.get("uncached_after_value", ()))
        assert not forbidden & result.cache.keys()
        assert not forbidden.intersection(result.requests)


def test_all_operation_value_witnesses_are_consumed():
    """No corpus operation is silently omitted from the value comparison."""
    seen = {case["id"] for case in CORPUS["cases"] if "value" in case["expected"]}
    assert len(seen) == 83
    assert len(CORPUS["cases"]) == 95
    assert len(CORPUS["supported_ops"]) == 16
    for op in CORPUS["supported_ops"]:
        assert CORPUS["coverage"][op]["value"]
        assert set(CORPUS["coverage"][op]["value"]) <= seen


@pytest.mark.parametrize(
    ("bits", "expected"),
    [
        ("0000000000000000", Fraction(0)),
        ("8000000000000000", Fraction(0)),
        ("3fb9999999999999", Fraction(9999999999999999, 10**17)),
        ("3fb999999999999a", Fraction(1, 10)),
        ("3fb999999999999b", Fraction(10000000000000002, 10**17)),
        ("3fd3333333333334", Fraction(7500000000000001, 25000000000000000)),
        ("426d1a94a2000100", Fraction(1250000000000039, 1250)),
        ("0000000000000001", Fraction(5, 10**324)),
        ("8000000000000001", Fraction(-5, 10**324)),
        ("7fefffffffffffff", Fraction(17976931348623157 * 10**292)),
    ],
)
def test_shortest_roundtrip_decimal_pinned_bits(bits, expected):
    """Expected ratios follow independently derived decimal intervals and parity."""
    assert shortest_decimal(bits) == expected


@pytest.mark.parametrize(
    "bits", ["7ff0000000000000", "fff0000000000000", "7ff8000000000000"]
)
def test_nonfinite_bits_are_rejected(bits):
    """The exact decimal ingress rejects infinities and NaNs."""
    with pytest.raises(ValueError, match="nonfinite"):
        shortest_decimal(bits)


@pytest.mark.parametrize(
    "ratio",
    [
        {"n": "1", "d": "0"},
        {"n": "1", "d": "-2"},
        {"n": "1", "d": "2", "x": "0"},
        {"n": " 1", "d": "2"},
        {"n": "-0", "d": "1"},
    ],
)
def test_invalid_wire_ratios_are_rejected(ratio):
    """Wire integers and denominators are validated before normalization."""
    with pytest.raises(ValueError):
        decode_ratio(ratio)


def test_exact_ratio_reduces_and_rejects_negative_denominator():
    """Raw wire ratios normalize while negative denominators remain invalid."""
    from .fixtures.fraction_oracle import encode_ratio

    assert encode_ratio(decode_ratio({"n": "6", "d": "8"})) == {"n": "3", "d": "4"}
    assert encode_ratio(decode_ratio({"n": "0", "d": "97"})) == {"n": "0", "d": "1"}


def test_dyadic_interval_tie_is_between_two_shortest_decimals():
    """Both 17-digit candidates are inside the interval; the even one wins."""
    from .fixtures.fraction_oracle import _dyadic

    bits = int("426d1a94a2000100", 16)
    center = _dyadic(bits)
    lower, upper = (_dyadic(bits - 1) + center) / 2, (center + _dyadic(bits + 1)) / 2
    even = Fraction(10000000000000312, 10_000)
    odd = Fraction(10000000000000313, 10_000)
    assert center == Fraction(32000000000001, 32)
    assert center - even == odd - center == Fraction(1, 20_000)
    assert lower < even < center < odd < upper
    assert center - Fraction(1000000000000031, 1_000) > center - lower
    assert Fraction(1000000000000032, 1_000) - center > upper - center
    assert shortest_decimal(f"{bits:016x}") == even


def test_inactive_division_is_never_requested():
    """A zero condition selects the safe branch without resolving division."""
    graph = {
        "nodes": {
            "0": {
                "id": 0,
                "name": "zero",
                "op": {"type": "literal", "value": {"n": "0", "d": "1"}},
            },
            "1": {"id": 1, "name": "bad", "op": {"type": "div", "left": 0, "right": 0}},
            "2": {
                "id": 2,
                "name": "out",
                "op": {"type": "if_positive", "cond": 0, "then": 1, "otherwise": 0},
            },
        },
        "inputs": [],
        "outputs": [2],
    }
    result = evaluate(graph, "single", [])
    assert result.value == 0
    assert 1 not in result.requests
    graph["nodes"]["0"]["op"]["value"]["n"] = "1"
    graph["nodes"]["1"]["op"]["right"] = 3
    graph["nodes"]["3"] = {
        "id": 3,
        "name": "divisor",
        "op": {"type": "literal", "value": {"n": "0", "d": "1"}},
    }
    with pytest.raises(OracleError) as caught:
        evaluate(graph, "single", [])
    assert (caught.value.stage, caught.value.kind, caught.value.node) == (
        "eval",
        "division_by_zero",
        1,
    )


@pytest.mark.parametrize(
    ("value", "bits"),
    [
        (Fraction(1) + Fraction(1, 2**53), "3ff0000000000000"),
        (Fraction(1) + Fraction(3, 2**53), "3ff0000000000002"),
        (-(Fraction(1) + Fraction(1, 2**53)), "bff0000000000000"),
        (Fraction(1, 2**1075), "0000000000000000"),
        (Fraction(-1, 2**1075), "8000000000000000"),
        (Fraction(3, 2**1075), "0000000000000002"),
        (Fraction(2**53 - 1, 2**1075), "0010000000000000"),
        (Fraction(2**1024 - 2**971), "7fefffffffffffff"),
    ],
)
def test_exact_to_binary64_rounds_ties_to_even(value, bits):
    """Midpoint arithmetic determines output bits, including negative zero."""
    from .fixtures.fraction_oracle import nearest_binary64_bits

    assert nearest_binary64_bits(value) == bits


def test_exact_to_binary64_overflow_midpoint():
    """The upper rounding boundary at max finite overflows to infinity."""
    from .fixtures.fraction_oracle import nearest_binary64_bits

    with pytest.raises(OverflowError):
        nearest_binary64_bits(Fraction(2**1024 - 2**970))


@pytest.mark.parametrize(("income", "expected"), [(3, -2), (4, -2), (5, 0)])
def test_negative_base_phase_out_respects_threshold(income, expected):
    """The raw operation returns its base through the threshold, then clamps."""
    graph = {
        "nodes": {
            "0": {"id": 0, "name": "income", "op": {"type": "input"}},
            "1": {
                "id": 1,
                "name": "phase",
                "op": {
                    "type": "phase_out",
                    "agi": 0,
                    "base": {"n": "-2", "d": "1"},
                    "threshold": {"single": {"n": "4", "d": "1"}},
                    "rate": {"n": "1", "d": "2"},
                },
            },
        },
        "inputs": [0],
        "outputs": [1],
    }
    sets = [{"name": "income", "value": {"n": str(income), "d": "1"}}]
    assert evaluate(graph, "single", sets).value == Fraction(expected)
