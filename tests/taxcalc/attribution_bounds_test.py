"""Comparison intervals pair each reference with its own policy (atbn)."""

import pytest

from . import taxcalc_policy as policy


@pytest.fixture
def comparison(monkeypatch):
    """Isolate interval composition from engine evaluation and tax policy."""
    monkeypatch.setattr(policy, "QUANTITIES", ("taxable_income",))
    monkeypatch.setattr(policy, "election_violations", lambda *args: [])
    monkeypatch.setattr(policy, "zero_taxable_income_drift", lambda *args: [])
    monkeypatch.setattr(
        policy,
        "modeled_deltas",
        lambda backend, case, reference: {
            "taxable_income": policy.DeltaRange(*reference["adjustment"])
        },
    )
    monkeypatch.setattr(policy, "tolerance", lambda *args: 0)

    def compare(observed, first, second):
        monkeypatch.setattr(
            policy,
            "evaluate_components",
            lambda *args: {"taxable_income": observed},
        )
        return policy.unexcused_violations({}, "graph", first, second)

    return compare


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("observed", [130, 140, 180, 190])
def test_adjust_each_reference_before_forming_the_envelope(
    comparison, reverse, observed
):
    """Both adjusted intervals fit regardless of attribution order."""
    references = [
        {"taxable_income": 200, "adjustment": (-20, -10)},
        {"taxable_income": 100, "adjustment": (30, 40)},
    ]
    if reverse:
        references.reverse()
    # Adjusted intervals [180, 190] and [130, 140] have envelope [130, 190].
    assert comparison(observed, *references) == []


@pytest.mark.parametrize("reverse", [False, True])
@pytest.mark.parametrize("observed", [90, 129, 191, 230])
def test_do_not_apply_one_attributions_adjustment_to_the_other(
    comparison, reverse, observed
):
    """Crossing the references with unrelated adjustments must not excuse errors."""
    references = [
        {"taxable_income": 200, "adjustment": (-20, -10)},
        {"taxable_income": 100, "adjustment": (30, 40)},
    ]
    if reverse:
        references.reverse()
    assert comparison(observed, *references)


@pytest.mark.parametrize("reverse", [False, True])
def test_each_reference_gets_its_own_tolerance(comparison, monkeypatch, reverse):
    """Taxable-income-dependent tolerance belongs to its reference scenario."""
    monkeypatch.setattr(
        policy, "tolerance", lambda backend, quantity, income, case: income / 100
    )
    references = [
        {"taxable_income": 100, "adjustment": (0, 0)},
        {"taxable_income": 200, "adjustment": (0, 0)},
    ]
    if reverse:
        references.reverse()
    assert comparison(202, *references) == []
    assert comparison(98.5, *references)


def test_single_reference_keeps_its_own_adjustment(comparison):
    """A nonjoint return retains the existing single-reference bounds."""
    reference = {"taxable_income": 100, "adjustment": (-20, -10)}
    assert comparison(80, reference, None) == []
    assert comparison(90, reference, None) == []
    assert comparison(79, reference, None)
    assert comparison(91, reference, None)


@pytest.mark.parametrize("reverse", [False, True])
def test_mirror_guard_checks_signatures_from_either_reference(monkeypatch, reverse):
    """An alternative attribution cannot bypass the zero-income domain guard."""
    monkeypatch.setattr(
        policy,
        "_ZERO_TAXABLE_INCOME_SIGNATURES",
        {"test_signature": lambda backend, case, reference: reference["fires"]},
    )
    references = [{"fires": False}, {"fires": True}]
    if reverse:
        references.reverse()
    assert (
        len(
            policy.zero_taxable_income_drift(
                "ots", {}, references[0], {"taxable_income": 1}, references[1]
            )
        )
        == 1
    )
    assert (
        policy.zero_taxable_income_drift(
            "ots", {}, references[0], {"taxable_income": 0}, references[1]
        )
        == []
    )


@pytest.mark.parametrize("reverse", [False, True])
def test_adjustments_can_reverse_the_endpoint_order(comparison, reverse):
    """The lower raw reference may supply the upper adjusted endpoint."""
    references = [
        {"taxable_income": 100, "adjustment": (200, 210)},
        {"taxable_income": 200, "adjustment": (-150, -140)},
    ]
    if reverse:
        references.reverse()
    for observed in (50, 60, 300, 310):
        assert comparison(observed, *references) == []
    for observed in (49, 311):
        assert comparison(observed, *references)
