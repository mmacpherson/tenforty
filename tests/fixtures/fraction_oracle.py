"""Independent exact graph and binary64 decimal reference for tests only.

This module imports no tenforty code. All scalar operations use Python integers
and Fraction; binary64 input is decoded from its bits, never through float repr.
"""

from dataclasses import dataclass
from fractions import Fraction
from re import fullmatch


class OracleError(Exception):
    """Structured error from an independently evaluated corpus case."""

    def __init__(self, stage, kind, *, node=None, name=None):
        """Keep the stage and relevant identity separately from message text."""
        super().__init__(stage, kind, node, name)
        self.stage, self.kind, self.node, self.name = stage, kind, node, name


def decode_ratio(value):
    """Parse the exact wire shape into a normalized rational."""
    if not isinstance(value, dict) or set(value) != {"n", "d"}:
        raise ValueError("expected exactly n and d")
    if value["n"] == "-0":
        raise ValueError("negative zero is not a canonical wire integer")
    if any(
        not isinstance(value[k], str)
        or fullmatch(r"-?(0|[1-9][0-9]*)", value[k]) is None
        for k in ("n", "d")
    ):
        raise ValueError("invalid integer")
    numerator, denominator = int(value["n"]), int(value["d"])
    if denominator <= 0:
        raise ValueError("nonpositive denominator")
    return Fraction(numerator, denominator)


def encode_ratio(value):
    """Produce canonical reduced wire numerator and denominator."""
    value = Fraction(value)
    return {"n": str(value.numerator), "d": str(value.denominator)}


def _dyadic(bits):
    exponent, significand = (bits >> 52) & 0x7FF, bits & ((1 << 52) - 1)
    if exponent == 0x7FF:
        raise ValueError("nonfinite binary64")
    if exponent:
        significand |= 1 << 52
        power = exponent - 1023 - 52
    else:
        power = -1074
    return Fraction(significand * (1 << max(power, 0)), 1 << max(-power, 0))


def _decimal_order(value):
    """Return floor(log10(value)) without any floating-point calculation."""
    exponent = len(str(value.numerator)) - len(str(value.denominator))
    power = Fraction(10**exponent) if exponent >= 0 else Fraction(1, 10**-exponent)
    return exponent - (value < power)


def _ceil(value):
    return -((-value.numerator) // value.denominator)


def shortest_decimal(hex_bits):
    """Return the canonical shortest-roundtrip decimal as an exact Fraction.

    Enumerate shortest decimal lattices inside the IEEE nearest-even rounding
    interval. Resolve equal digit counts by distance, then even coefficient.
    """
    if not isinstance(hex_bits, str) or fullmatch(r"[0-9a-fA-F]{16}", hex_bits) is None:
        raise ValueError("expected 16 hexadecimal digits")
    bits = int(hex_bits, 16)
    sign = -1 if bits >> 63 else 1
    magnitude = bits & ((1 << 63) - 1)
    center = _dyadic(magnitude)
    if magnitude == 0:
        return Fraction(0)
    lower_neighbor = _dyadic(magnitude - 1)
    upper_neighbor = (
        center + (center - lower_neighbor)
        if magnitude == 0x7FEFFFFFFFFFFFFF
        else _dyadic(magnitude + 1)
    )
    lower, upper = (lower_neighbor + center) / 2, (center + upper_neighbor) / 2
    inclusive = magnitude % 2 == 0
    order = _decimal_order(center)
    for digits in range(1, 18):
        candidates = []
        for exponent in range(order - digits, order - digits + 3):
            quantum = (
                Fraction(10**exponent) if exponent >= 0 else Fraction(1, 10**-exponent)
            )
            lo, hi = lower / quantum, upper / quantum
            first = _ceil(lo)
            last = hi.numerator // hi.denominator
            if not inclusive and lo.denominator == 1:
                first += 1
            if not inclusive and hi.denominator == 1:
                last -= 1
            first, last = max(first, 10 ** (digits - 1)), min(last, 10**digits - 1)
            if first > last:
                continue
            nearest = center / quantum
            floor_nearest = nearest.numerator // nearest.denominator
            for coefficient in {
                first,
                last,
                max(first, min(last, floor_nearest)),
                max(first, min(last, floor_nearest + 1)),
            }:
                candidate = coefficient * quantum
                candidates.append(
                    (abs(candidate - center), coefficient % 2, coefficient, candidate)
                )
        if candidates:
            return sign * min(candidates)[-1]
    raise AssertionError("no shortest decimal found")


@dataclass(frozen=True)
class Result:
    """A value and exactly the nodes resolved by the lazy evaluator."""

    value: Fraction
    cache: dict[int, Fraction]
    requests: tuple[int, ...]


_OPS = frozenset(
    {
        "input",
        "import",
        "literal",
        "add",
        "sub",
        "mul",
        "div",
        "max",
        "min",
        "neg",
        "floor",
        "tax_table_quantize",
        "bracket_tax",
        "phase_out",
        "by_status",
        "if_positive",
    }
)


def evaluate(graph, status, sets):
    """Evaluate an exact corpus graph lazily, raising structured oracle errors."""
    nodes = {int(k): v for k, v in graph["nodes"].items()}
    for node_id, node in nodes.items():
        op = node["op"]
        kind = op["type"]
        if kind not in _OPS:
            raise OracleError("load", "unknown_variant", name=kind)
        if kind == "phase_out" and decode_ratio(op["base"]) < 0:
            raise OracleError("load", "invalid_phase_out", node=node_id)
        if kind == "tax_table_quantize":
            step = decode_ratio(op["step"])
            if step <= 0 or step.denominator != 1:
                raise OracleError("load", "invalid_quantizer", node=node_id)
    inputs = {}
    for entry in sets:
        if "nonfinite" in entry:
            raise OracleError("set", "nonfinite_input", name=entry["name"])
        inputs[entry["name"]] = decode_ratio(entry["value"])
    cache, active, requests = {}, set(), []

    def resolve(node_id):
        requests.append(node_id)
        if node_id in cache:
            return cache[node_id]
        if node_id in active:
            raise OracleError("eval", "cycle")
        if node_id not in nodes:
            raise OracleError("eval", "node_not_found", node=node_id)
        active.add(node_id)
        node = nodes[node_id]
        op = node["op"]
        kind = op["type"]
        if kind in {"input", "import"}:
            value = inputs.get(node["name"], Fraction(0))
        elif kind == "literal":
            value = decode_ratio(op["value"])
        elif kind in {"add", "sub", "mul", "div", "max", "min"}:
            left, right = resolve(op["left"]), resolve(op["right"])
            if kind == "add":
                value = left + right
            elif kind == "sub":
                value = left - right
            elif kind == "mul":
                value = left * right
            elif kind == "div":
                if not right:
                    raise OracleError("eval", "division_by_zero", node=node_id)
                value = left / right
            elif kind == "max":
                value = max(left, right)
            else:
                value = min(left, right)
        elif kind == "neg":
            value = -resolve(op["arg"])
        elif kind == "floor":
            value = Fraction(resolve(op["arg"]).__floor__())
        elif kind == "tax_table_quantize":
            x, step = resolve(op["arg"]), decode_ratio(op["step"])
            offset = decode_ratio(op["output_offset"])
            value = (
                step
                * (
                    x / step + (Fraction(1, 2) if op["mode"] == "round" else 0)
                ).__floor__()
                + offset
            )
        elif kind == "by_status":
            value = resolve(op["values"][status])
        elif kind == "if_positive":
            condition = resolve(op["cond"])
            value = resolve(op["then"] if condition > 0 else op["otherwise"])
        elif kind == "phase_out":
            base, threshold, rate = (
                decode_ratio(op["base"]),
                decode_ratio(op["threshold"][status]),
                decode_ratio(op["rate"]),
            )
            income = resolve(op["agi"])
            value = (
                base
                if income <= threshold
                else max(Fraction(0), base - (income - threshold) * rate)
            )
        elif kind == "bracket_tax":
            table = graph.get("tables", {}).get(op["table"])
            if table is None:
                raise OracleError("eval", "table_not_found", name=op["table"])
            income, lower, value = (
                max(Fraction(0), resolve(op["income"])),
                Fraction(0),
                Fraction(0),
            )
            brackets = table["brackets"][status]
            for index, bracket in enumerate(brackets):
                threshold = (
                    None
                    if bracket["threshold"] is None
                    else decode_ratio(bracket["threshold"])
                )
                width = income - lower
                if threshold is not None and index < len(brackets) - 1:
                    width = min(width, threshold - lower)
                value += max(Fraction(0), width) * decode_ratio(bracket["rate"])
                if threshold is not None:
                    lower = threshold
        else:
            raise AssertionError(f"unhandled operation {kind}")
        active.remove(node_id)
        cache[node_id] = value
        return value

    value = resolve(graph["outputs"][0])
    return Result(value, cache, tuple(requests))


def nearest_binary64_bits(value):
    """Round an exact rational to binary64, with ties even and signed underflow.

    Integer bisection over representable positive bit patterns provides an
    independent oracle; this does not invoke a host floating-point conversion.
    """
    value = Fraction(value)
    sign = 1 << 63 if value < 0 else 0
    magnitude = abs(value)
    max_finite = 0x7FEFFFFFFFFFFFFF
    maximum = _dyadic(max_finite)
    previous = _dyadic(max_finite - 1)
    if magnitude >= maximum + (maximum - previous) / 2:
        raise OverflowError("binary64 overflow")
    lo, hi = 0, max_finite
    while lo < hi:
        mid = (lo + hi + 1) // 2
        if _dyadic(mid) <= magnitude:
            lo = mid
        else:
            hi = mid - 1
    if lo == max_finite:
        rounded = lo
    else:
        below, above = _dyadic(lo), _dyadic(lo + 1)
        down, up = magnitude - below, above - magnitude
        rounded = lo if down < up or (down == up and lo % 2 == 0) else lo + 1
    return f"{sign | rounded:016x}"
