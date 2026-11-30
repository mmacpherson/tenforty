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
        assert not set(expected.get("uncached_after_value", ())) & result.cache.keys()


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
    ],
)
def test_invalid_wire_ratios_are_rejected(ratio):
    """Wire integers and denominators are validated before normalization."""
    with pytest.raises(ValueError):
        decode_ratio(ratio)
