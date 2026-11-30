"""Independent point/right-side witnesses for the private exact lane."""

from fractions import Fraction

from .fixtures.directional_witnesses import ratio, witnesses
from .fixtures.fraction_oracle import evaluate


def test_witness_points_and_punctured_values_against_fraction_arithmetic():
    """Verify independent graph point values at several exact side inputs."""
    graph, cases = witnesses()
    for t in (Fraction(0), Fraction(1, 2), Fraction(1, 8), Fraction(1, 32)):
        right = t > 0
        expected = {
            "quant-max": t / 2,
            "quant-min": Fraction(0),
            "equal-probe": t,
            "below-flat-guard": t,
            "above-flat-guard": 2 * t,
            "unequal-probe": t,
            "removable-selected-quotient": Fraction(right),
            "large-cancellation": t,
            "linear-plus-square": t + t * t,
            "square": t * t,
            "negative-flat-floor": -Fraction(right),
            "masked-jump": -t,
            "nonfatal-invalid-probe": t,
            "sub-ulp-positive-guard": 2 * t,
            "negative-true-positive-planning-guard": t,
        }
        for name, output, _ in cases:
            selected = {**graph, "outputs": [output]}
            result = evaluate(selected, "single", [{"name": "n0", "value": ratio(t)}])
            assert result.value == expected[name], (name, t)


def test_exact_expected_derivative_and_surrogate_are_distinct():
    """Pin the separately defined true and planning outcomes."""
    _, cases = witnesses()
    outcomes = {name: values for name, _, values in cases}
    assert outcomes["quant-max"] == (0, 0, Fraction(1, 2), 1)
    assert outcomes["quant-min"] == (0, 0, 0, Fraction(1, 2))
    assert outcomes["equal-probe"] == (0, 0, 1, 2)
    assert outcomes["below-flat-guard"] == (0, 0, 1, 1)
    assert outcomes["removable-selected-quotient"] == (0, 1, 0, 0)
    assert outcomes["negative-flat-floor"] == (0, -1, 0, 0)


def test_domain_and_bounded_refusal_have_distinct_mathematical_witnesses():
    """Confirm ordinary values and demonstrate the two punctured expressions."""
    import pytest

    from .fixtures.directional_witnesses import refusal_witnesses
    from .fixtures.fraction_oracle import OracleError

    graph = refusal_witnesses()
    for output in (4, 8, 10):
        selected = {**graph, "outputs": [output]}
        assert evaluate(selected, "single", []).value == 0
    for t in (Fraction(1, 2), Fraction(1, 16)):
        sets = [{"name": "n0", "value": ratio(t)}]
        with pytest.raises(OracleError) as error:
            evaluate({**graph, "outputs": [4]}, "single", sets)
        assert error.value.kind == "division_by_zero"
        assert evaluate({**graph, "outputs": [8]}, "single", sets).value == 0
        assert evaluate({**graph, "outputs": [10]}, "single", sets).value == 1 / t


def test_nonunit_quantizer_offsets_and_signed_ties():
    """Check exact point and right-hand band values independently."""
    from .fixtures.directional_witnesses import quantizer_witnesses

    graph, cases = quantizer_witnesses()
    for name, output, (point, limit, _, _) in cases:
        for t, expected in ((Fraction(0), point), (Fraction(1, 4), limit)):
            result = evaluate(
                {**graph, "outputs": [output]},
                "single",
                [{"name": "n0", "value": ratio(t)}],
            )
            assert result.value == expected, (name, t)


def test_unresolved_probe_candidates_are_inactive_in_point_values():
    """The selected Q(t)=0 branch is x(t) for the entire local plateau."""
    from .fixtures.directional_witnesses import probe_refusal_witnesses

    graph, cases = probe_refusal_witnesses()
    for _, output, _ in cases:
        for t in (Fraction(0), Fraction(1, 4)):
            result = evaluate(
                {**graph, "outputs": [output]},
                "single",
                [{"name": "n0", "value": ratio(t)}],
            )
            assert result.value == t


def test_negative_base_phase_out_and_bracket_sides():
    """Verify signed-base jumps and progressive bracket arithmetic."""
    from .fixtures.directional_witnesses import piecewise_witnesses

    graph, cases = piecewise_witnesses()
    for name, output, (point, limit, tangent, _) in cases:
        for t in (Fraction(0), Fraction(1, 4)):
            expected = point if t == 0 else limit + tangent * t
            if name.startswith("negative-base-"):
                agi = 4 + t if name.endswith("above") else 4 - t
                actual = (
                    Fraction(-2) if agi <= 4 else max(Fraction(0), -2 - (agi - 4) / 2)
                )
            else:
                actual = evaluate(
                    {**graph, "outputs": [output]},
                    "single",
                    [{"name": "n0", "value": ratio(t)}],
                ).value
            assert actual == expected, (name, t)
