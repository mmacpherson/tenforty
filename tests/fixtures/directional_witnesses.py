"""Independent exact right-hand directional examples; synthetic, not tax evidence.

Each expression has x(0)=0 and x(t)=t for 0<t<1. The four numbers are
(point value, right limit, true tangent, planning tangent). A planning tangent
is a declared surrogate, not a mathematical derivative.
"""

from fractions import Fraction


def ratio(value):
    """Encode a rational scalar canonically."""
    value = Fraction(value)
    return {"n": str(value.numerator), "d": str(value.denominator)}


def witnesses():
    """Produce graph cases with expectations fixed by the algebra below."""
    nodes = {}

    def node(op):
        number = len(nodes)
        nodes[str(number)] = {"id": number, "name": f"n{number}", "op": op}
        return number

    def binary(kind, left, right):
        return node({"type": kind, "left": left, "right": right})

    def conditional(guard, positive, otherwise):
        return node(
            {
                "type": "if_positive",
                "cond": guard,
                "then": positive,
                "otherwise": otherwise,
            }
        )

    x = node({"type": "input"})
    zero = node({"type": "literal", "value": ratio(0)})
    one = node({"type": "literal", "value": ratio(1)})
    half = node({"type": "literal", "value": ratio(Fraction(1, 2))})
    square = binary("mul", x, x)
    twice = binary("add", x, x)
    half_x = binary("mul", half, x)
    quant = node(
        {
            "type": "tax_table_quantize",
            "arg": x,
            "step": ratio(1),
            "output_offset": ratio(0),
            "mode": "floor",
        }
    )
    max_quant = binary("max", quant, half_x)
    min_quant = binary("min", quant, half_x)
    probe = conditional(quant, twice, x)
    below = binary("sub", quant, square)
    above = binary("add", quant, square)
    below_guard = conditional(below, twice, x)
    above_guard = conditional(above, twice, x)
    unequal_guard = conditional(quant, binary("add", one, twice), x)
    quotient = binary("div", x, x)
    removable = conditional(x, quotient, zero)
    cancellation = binary(
        "sub",
        binary("add", node({"type": "literal", "value": ratio(2**40)}), x),
        node({"type": "literal", "value": ratio(2**40)}),
    )
    linear_quadratic = binary("add", x, square)
    negative_floor = node(
        {"type": "floor", "arg": node({"type": "neg", "arg": square})}
    )
    masked_jump = binary("mul", x, negative_floor)
    invalid = binary("div", one, zero)
    failed_probe = conditional(quant, invalid, x)
    tiny = node({"type": "literal", "value": ratio(Fraction(1, 2**54))})
    tiny_guard = binary("sub", binary("add", one, tiny), one)
    exact_tie = conditional(tiny_guard, twice, x)
    opposing_guard = binary("sub", quant, half_x)
    opposing_condition = conditional(opposing_guard, twice, x)
    outputs = [
        max_quant,
        min_quant,
        probe,
        below_guard,
        above_guard,
        unequal_guard,
        removable,
        cancellation,
        linear_quadratic,
        square,
        negative_floor,
        masked_jump,
        failed_probe,
        exact_tie,
        opposing_condition,
    ]
    # Q(t)=0, Q's planning slope=1. The below/above guards are -t²/+t².
    # The point of IfPositive(x,x/x,0) is 0; its positive side is 1.
    # floor(-t²) is -1 for every 0<t<1, although its point is 0.
    answers = [
        ("quant-max", 0, 0, Fraction(1, 2), 1),
        ("quant-min", 0, 0, 0, Fraction(1, 2)),
        ("equal-probe", 0, 0, 1, 2),
        ("below-flat-guard", 0, 0, 1, 1),
        ("above-flat-guard", 0, 0, 2, 2),
        ("unequal-probe", 0, 0, 1, 1),
        ("removable-selected-quotient", 0, 1, 0, 0),
        ("large-cancellation", 0, 0, 1, 1),
        ("linear-plus-square", 0, 0, 1, 1),
        ("square", 0, 0, 0, 0),
        ("negative-flat-floor", 0, -1, 0, 0),
        ("masked-jump", 0, 0, -1, -1),
        ("nonfatal-invalid-probe", 0, 0, 1, 1),
        ("sub-ulp-positive-guard", 0, 0, 2, 2),
        ("negative-true-positive-planning-guard", 0, 0, 1, 1),
    ]
    graph = {
        "meta": {"schema_version": 2},
        "nodes": nodes,
        "inputs": [x],
        "outputs": outputs,
    }
    return graph, [
        (name, output, tuple(map(Fraction, values)))
        for output, (name, *values) in zip(outputs, answers, strict=True)
    ]


def refusal_witnesses():
    """Separate selected-side domain failure from an unproved finite side."""
    nodes = {
        "0": {"id": 0, "name": "n0", "op": {"type": "input"}},
        "1": {"id": 1, "name": "n1", "op": {"type": "literal", "value": ratio(0)}},
        "2": {"id": 2, "name": "n2", "op": {"type": "literal", "value": ratio(1)}},
        "3": {"id": 3, "name": "n3", "op": {"type": "div", "left": 2, "right": 1}},
        "4": {
            "id": 4,
            "name": "n4",
            "op": {"type": "if_positive", "cond": 0, "then": 3, "otherwise": 1},
        },
        "5": {"id": 5, "name": "n5", "op": {"type": "mul", "left": 0, "right": 0}},
        "6": {"id": 6, "name": "n6", "op": {"type": "mul", "left": 0, "right": 0}},
        "7": {"id": 7, "name": "n7", "op": {"type": "sub", "left": 5, "right": 6}},
        "8": {
            "id": 8,
            "name": "n8",
            "op": {"type": "if_positive", "cond": 7, "then": 2, "otherwise": 1},
        },
        "9": {"id": 9, "name": "n9", "op": {"type": "div", "left": 0, "right": 5}},
        "10": {
            "id": 10,
            "name": "n10",
            "op": {"type": "if_positive", "cond": 0, "then": 9, "otherwise": 1},
        },
    }
    # n4: selected side has 1/0 (domain error); ordinary point is zero.
    # n8: x²-x² is identically zero mathematically, but distinct-node
    # cancellation is deliberately beyond the initial bounded certificate.
    # n10: x/x² = 1/x diverges; the contract conservatively refuses a finite
    # limit for this non-identical zero-limit denominator.
    return {
        "meta": {"schema_version": 2},
        "nodes": nodes,
        "inputs": [0],
        "outputs": [4, 8, 10],
    }


def quantizer_witnesses():
    """Quantizer side selection with nonunit bands, offset and signed ties."""
    nodes = {}

    def node(op):
        i = len(nodes)
        nodes[str(i)] = {"id": i, "name": f"n{i}", "op": op}
        return i

    def binary(kind, left, right):
        return node({"type": kind, "left": left, "right": right})

    def quant(arg, mode):
        return node(
            {
                "type": "tax_table_quantize",
                "arg": arg,
                "step": ratio(2),
                "output_offset": ratio(-2),
                "mode": mode,
            }
        )

    x = node({"type": "input"})
    square = binary("mul", x, x)
    two = node({"type": "literal", "value": ratio(2)})
    negative_one = node({"type": "literal", "value": ratio(-1)})
    one = node({"type": "literal", "value": ratio(1)})
    floor_below = quant(binary("sub", two, square), "floor")
    round_below = quant(binary("sub", negative_one, square), "round")
    round_above = quant(binary("add", one, x), "round")
    graph = {
        "meta": {"schema_version": 2},
        "nodes": nodes,
        "inputs": [x],
        "outputs": [floor_below, round_below, round_above],
    }
    # floor: 2*floor((2-t²)/2)-2 = -2 on the right, versus 0 at t=0.
    # round: 2*floor((-1-t²)/2+1/2)-2 = -4, versus -2 at t=0.
    # round: 2*floor((1+t)/2+1/2)-2 = 0 for 0<=t<2.
    answers = [
        ("nonunit-floor-below", floor_below, (0, -2, 0, 0)),
        ("negative-round-tie-below", round_below, (-2, -4, 0, 0)),
        ("positive-round-tie-above", round_above, (0, 0, 0, 1)),
    ]
    return graph, answers


def probe_refusal_witnesses():
    """Build optional candidates with unresolved side and limit proofs."""
    graph = refusal_witnesses()
    graph["nodes"]["11"] = {
        "id": 11,
        "name": "n11",
        "op": {
            "type": "tax_table_quantize",
            "arg": 0,
            "step": ratio(1),
            "output_offset": ratio(0),
            "mode": "floor",
        },
    }
    graph["nodes"]["12"] = {
        "id": 12,
        "name": "n12",
        "op": {"type": "if_positive", "cond": 11, "then": 8, "otherwise": 0},
    }
    graph["nodes"]["13"] = {
        "id": 13,
        "name": "n13",
        "op": {"type": "if_positive", "cond": 11, "then": 10, "otherwise": 0},
    }
    graph["outputs"] = [12, 13]
    return graph, [("probe-unresolved-side", 12, 8), ("probe-unresolved-limit", 13, 10)]


def piecewise_witnesses():
    """Build exact synthetic bracket and phase-out side cases."""
    nodes = {}

    def node(op):
        i = len(nodes)
        nodes[str(i)] = {"id": i, "name": f"n{i}", "op": op}
        return i

    def binary(kind, left, right):
        return node({"type": kind, "left": left, "right": right})

    statuses = (
        "single",
        "married_joint",
        "married_separate",
        "head_of_household",
        "qualifying_widow",
    )
    x = node({"type": "input"})
    four = node({"type": "literal", "value": ratio(4)})
    ten = node({"type": "literal", "value": ratio(10)})
    above = binary("add", four, x)
    below = binary("sub", four, x)
    threshold_below = binary("sub", ten, x)
    origin_below = node({"type": "neg", "arg": x})

    def phase(agi, base, rate):
        return node(
            {
                "type": "phase_out",
                "agi": agi,
                "base": ratio(base),
                "rate": ratio(rate),
                "threshold": {status: ratio(4) for status in statuses},
            }
        )

    opening_above = phase(above, 2, Fraction(1, 2))
    opening_below = phase(below, 2, Fraction(1, 2))
    zero_base = phase(above, 0, Fraction(1, 2))
    zero_base_rising = phase(above, 0, Fraction(-1, 2))
    zero_base_stationary = phase(below, 0, Fraction(-1, 2))
    unknown_shift = binary("sub", binary("mul", x, x), binary("mul", x, x))
    unknown_side = phase(binary("add", four, unknown_shift), 2, Fraction(1, 2))
    floor_jump = node({"type": "floor", "arg": origin_below})
    zero_rate = phase(above, 4, 0)
    bracket_below = node(
        {"type": "bracket_tax", "table": "rates", "income": threshold_below}
    )
    bracket_origin = node(
        {"type": "bracket_tax", "table": "rates", "income": origin_below}
    )
    half = node({"type": "literal", "value": ratio(Fraction(1, 2))})
    half_x = binary("mul", half, x)
    quant = node(
        {
            "type": "tax_table_quantize",
            "arg": x,
            "step": ratio(1),
            "output_offset": ratio(0),
            "mode": "floor",
        }
    )
    opposite_motion = binary("sub", quant, half_x)
    opposing_income = binary("add", ten, opposite_motion)
    bracket_opposing = node(
        {"type": "bracket_tax", "table": "rates", "income": opposing_income}
    )
    graph = {
        "meta": {"schema_version": 2},
        "nodes": nodes,
        "inputs": [x],
        "outputs": [
            opening_above,
            opening_below,
            zero_base,
            zero_base_rising,
            zero_base_stationary,
            unknown_side,
            floor_jump,
            zero_rate,
            bracket_below,
            bracket_origin,
            bracket_opposing,
        ],
        "tables": {
            "rates": {
                "brackets": {
                    status: [
                        {"threshold": ratio(10), "rate": ratio(Fraction(1, 4))},
                        {"threshold": None, "rate": ratio(Fraction(1, 2))},
                    ]
                    for status in statuses
                }
            }
        },
    }
    # Above the threshold the positive base falls at half the AGI increment.
    # With zero base a positive rate clamps, while rate -1/2 gives x/2 above
    # the threshold. For 0 < x < 1, floor(-x) = -1.
    # The progressive bracket is 0 below zero and income/4 below 10.
    answers = [
        ("opening-from-above", opening_above, (2, 2, Fraction(-1, 2), Fraction(-1, 2))),
        ("opening-from-below", opening_below, (2, 2, 0, 0)),
        ("zero-base", zero_base, (0, 0, 0, 0)),
        (
            "zero-base-signed-rate-from-above",
            zero_base_rising,
            (0, 0, Fraction(1, 2), Fraction(1, 2)),
        ),
        ("zero-base-signed-rate-from-below", zero_base_stationary, (0, 0, 0, 0)),
        ("opening-unknown-motion", unknown_side, (2, 2, 0, 0)),
        ("signed-floor-jump", floor_jump, (0, -1, 0, 0)),
        ("zero-rate", zero_rate, (4, 4, 0, 0)),
        (
            "bracket-from-below",
            bracket_below,
            (Fraction(5, 2), Fraction(5, 2), Fraction(-1, 4), Fraction(-1, 4)),
        ),
        ("bracket-origin-from-below", bracket_origin, (0, 0, 0, 0)),
        (
            "bracket-opposing-motions",
            bracket_opposing,
            (Fraction(5, 2), Fraction(5, 2), Fraction(-1, 8), Fraction(1, 4)),
        ),
    ]
    return graph, answers


def invalid_phase_out_witness():
    """Return a negative-base node unreachable from the requested output."""
    graph, _ = piecewise_witnesses()
    node = next(
        node for node in graph["nodes"].values() if node["op"]["type"] == "phase_out"
    )
    node["op"]["base"] = ratio(Fraction(-1, 2))
    graph["outputs"] = [0]
    return graph, node["id"]
