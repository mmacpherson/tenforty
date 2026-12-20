"""Seed first, and extreme finite values behave as on #554 (#558 review).

The exact check of the starting input runs before any proposal work, so an
accepted start never invokes the float solver, and optional proposal work can
never defeat a request #554 solves. The float solver's starting guess is kept
finite and inside the search domain.

EXTREME lists, for seeds and targets at 2**50, 1e15, 1e100, 1e300 and 1e308,
the outcome kind #554 (12d1a390) gave: "ok" (asserted here as a round trip)
or its error code. Where #554 raised an untyped TypeError (a wide number in
its error details), the typed search error is expected instead.
"""

import math
from fractions import Fraction

import pytest

import tenforty
from tenforty import GraphRuntimeError, evaluate_return, solve_for_income
from tenforty.backends.graph import GraphBackend

pytestmark = pytest.mark.requires_graph


def _within(observed: float, target: float) -> bool:
    slack = Fraction(math.ulp(observed))
    return abs(Fraction(observed) - Fraction(repr(target))) <= (
        Fraction(tenforty.SOLVE_TOLERANCE) + slack
    )


def test_a_finite_seed_that_meets_its_target_is_returned():
    """Astra's witness: the guess 5 x 1e308 overflowed before the seed check."""
    kw = {"year": 2025, "eitc_eligible": False}
    solved = solve_for_income(
        1e308, **kw, w2_income=1e308, output="federal_adjusted_gross_income"
    )
    assert solved == 1e308


def test_an_accepted_seed_never_calls_the_proposer(monkeypatch):
    """A start within tolerance is returned before any proposal work."""
    calls = []

    def spy(self, *args, **kwargs):
        calls.append(args)
        raise AssertionError("the proposer ran")

    monkeypatch.setattr(GraphBackend, "_float_proposal", spy)
    kw = {"year": 2025, "filing_status": "Single", "eitc_eligible": False}
    target = evaluate_return(backend="graph", **kw, w2_income=60_000.0).total_tax
    assert solve_for_income(target, **kw, w2_income=60_000.0) == 60_000.0
    assert calls == []


def test_an_unaccepted_seed_calls_the_proposer_once(monkeypatch):
    """A start off target leads to exactly one proposal."""
    calls = []
    original = GraphBackend._float_proposal

    def spy(self, *args, **kwargs):
        calls.append(args)
        return original(self, *args, **kwargs)

    monkeypatch.setattr(GraphBackend, "_float_proposal", spy)
    kw = {"year": 2025, "filing_status": "Single", "eitc_eligible": False}
    target = evaluate_return(backend="graph", **kw, w2_income=90_000.0).total_tax
    solve_for_income(target, **kw, w2_income=60_000.0)
    assert len(calls) == 1


EXTREME = [
    ("federal_adjusted_gross_income", None, float(2**50), float(2**50), "ok"),
    ("federal_adjusted_gross_income", None, float(2**50), 1e15, "ok"),
    ("federal_adjusted_gross_income", None, float(2**50), 1e100, "no_bracket"),
    ("federal_adjusted_gross_income", None, float(2**50), 1e300, "no_bracket"),
    ("federal_adjusted_gross_income", None, float(2**50), 1e308, "no_bracket"),
    ("federal_adjusted_gross_income", None, 1e15, float(2**50), "ok"),
    ("federal_adjusted_gross_income", None, 1e15, 1e15, "ok"),
    ("federal_adjusted_gross_income", None, 1e15, 1e100, "no_bracket"),
    ("federal_adjusted_gross_income", None, 1e15, 1e300, "no_bracket"),
    ("federal_adjusted_gross_income", None, 1e15, 1e308, "no_bracket"),
    ("federal_adjusted_gross_income", None, 1e100, float(2**50), "ok"),
    ("federal_adjusted_gross_income", None, 1e100, 1e15, "ok"),
    ("federal_adjusted_gross_income", None, 1e100, 1e100, "ok"),
    (
        "federal_adjusted_gross_income",
        None,
        1e100,
        1e300,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    (
        "federal_adjusted_gross_income",
        None,
        1e100,
        1e308,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    ("federal_adjusted_gross_income", None, 1e300, float(2**50), "resource_limit"),
    ("federal_adjusted_gross_income", None, 1e300, 1e15, "resource_limit"),
    ("federal_adjusted_gross_income", None, 1e300, 1e100, "resource_limit"),
    ("federal_adjusted_gross_income", None, 1e300, 1e300, "ok"),
    (
        "federal_adjusted_gross_income",
        None,
        1e300,
        1e308,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    ("federal_adjusted_gross_income", None, 1e308, float(2**50), "resource_limit"),
    ("federal_adjusted_gross_income", None, 1e308, 1e15, "resource_limit"),
    ("federal_adjusted_gross_income", None, 1e308, 1e100, "resource_limit"),
    ("federal_adjusted_gross_income", None, 1e308, 1e300, "ok"),
    ("federal_adjusted_gross_income", None, 1e308, 1e308, "ok"),
    ("federal_taxable_income", None, float(2**50), float(2**50), "no_bracket"),
    ("federal_taxable_income", None, float(2**50), 1e15, "ok"),
    ("federal_taxable_income", None, float(2**50), 1e100, "no_bracket"),
    ("federal_taxable_income", None, float(2**50), 1e300, "no_bracket"),
    ("federal_taxable_income", None, float(2**50), 1e308, "no_bracket"),
    ("federal_taxable_income", None, 1e15, float(2**50), "no_bracket"),
    ("federal_taxable_income", None, 1e15, 1e15, "ok"),
    ("federal_taxable_income", None, 1e15, 1e100, "no_bracket"),
    ("federal_taxable_income", None, 1e15, 1e300, "no_bracket"),
    ("federal_taxable_income", None, 1e15, 1e308, "no_bracket"),
    ("federal_taxable_income", None, 1e100, float(2**50), "ok"),
    ("federal_taxable_income", None, 1e100, 1e15, "ok"),
    (
        "federal_taxable_income",
        None,
        1e100,
        1e100,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    (
        "federal_taxable_income",
        None,
        1e100,
        1e300,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    (
        "federal_taxable_income",
        None,
        1e100,
        1e308,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    ("federal_taxable_income", None, 1e300, float(2**50), "resource_limit"),
    ("federal_taxable_income", None, 1e300, 1e15, "resource_limit"),
    ("federal_taxable_income", None, 1e300, 1e100, "resource_limit"),
    ("federal_taxable_income", None, 1e300, 1e300, "resource_limit"),
    ("federal_taxable_income", None, 1e300, 1e308, "resource_limit"),
    ("federal_taxable_income", None, 1e308, float(2**50), "resource_limit"),
    ("federal_taxable_income", None, 1e308, 1e15, "resource_limit"),
    ("federal_taxable_income", None, 1e308, 1e100, "resource_limit"),
    ("federal_taxable_income", None, 1e308, 1e300, "resource_limit"),
    ("federal_taxable_income", None, 1e308, 1e308, "resource_limit"),
    ("federal_total_tax", None, float(2**50), float(2**50), "no_bracket"),
    ("federal_total_tax", None, float(2**50), 1e15, "no_bracket"),
    ("federal_total_tax", None, float(2**50), 1e100, "no_bracket"),
    ("federal_total_tax", None, float(2**50), 1e300, "no_bracket"),
    ("federal_total_tax", None, float(2**50), 1e308, "no_bracket"),
    ("federal_total_tax", None, 1e15, float(2**50), "no_bracket"),
    ("federal_total_tax", None, 1e15, 1e15, "no_bracket"),
    ("federal_total_tax", None, 1e15, 1e100, "no_bracket"),
    ("federal_total_tax", None, 1e15, 1e300, "no_bracket"),
    ("federal_total_tax", None, 1e15, 1e308, "no_bracket"),
    ("federal_total_tax", None, 1e100, float(2**50), "bracket_exhausted"),
    ("federal_total_tax", None, 1e100, 1e15, "bracket_exhausted"),
    (
        "federal_total_tax",
        None,
        1e100,
        1e100,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    (
        "federal_total_tax",
        None,
        1e100,
        1e300,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    (
        "federal_total_tax",
        None,
        1e100,
        1e308,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    ("federal_total_tax", None, 1e300, float(2**50), "resource_limit"),
    ("federal_total_tax", None, 1e300, 1e15, "resource_limit"),
    ("federal_total_tax", None, 1e300, 1e100, "resource_limit"),
    ("federal_total_tax", None, 1e300, 1e300, "resource_limit"),
    ("federal_total_tax", None, 1e300, 1e308, "resource_limit"),
    ("federal_total_tax", None, 1e308, float(2**50), "resource_limit"),
    ("federal_total_tax", None, 1e308, 1e15, "resource_limit"),
    ("federal_total_tax", None, 1e308, 1e100, "resource_limit"),
    ("federal_total_tax", None, 1e308, 1e300, "resource_limit"),
    ("federal_total_tax", None, 1e308, 1e308, "resource_limit"),
    ("total_tax", "CA", float(2**50), float(2**50), "no_bracket"),
    ("total_tax", "CA", float(2**50), 1e15, "no_bracket"),
    ("total_tax", "CA", float(2**50), 1e100, "no_bracket"),
    ("total_tax", "CA", float(2**50), 1e300, "no_bracket"),
    ("total_tax", "CA", float(2**50), 1e308, "no_bracket"),
    ("total_tax", "CA", 1e15, float(2**50), "no_bracket"),
    ("total_tax", "CA", 1e15, 1e15, "no_bracket"),
    ("total_tax", "CA", 1e15, 1e100, "no_bracket"),
    ("total_tax", "CA", 1e15, 1e300, "no_bracket"),
    ("total_tax", "CA", 1e15, 1e308, "no_bracket"),
    ("total_tax", "CA", 1e100, float(2**50), "resource_limit"),
    ("total_tax", "CA", 1e100, 1e15, "resource_limit"),
    (
        "total_tax",
        "CA",
        1e100,
        1e100,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    (
        "total_tax",
        "CA",
        1e100,
        1e300,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    (
        "total_tax",
        "CA",
        1e100,
        1e308,
        "no_bracket",
    ),  # #554 raised TypeError (wide error detail); typed here
    ("total_tax", "CA", 1e300, float(2**50), "resource_limit"),
    ("total_tax", "CA", 1e300, 1e15, "resource_limit"),
    ("total_tax", "CA", 1e300, 1e100, "resource_limit"),
    ("total_tax", "CA", 1e300, 1e300, "resource_limit"),
    ("total_tax", "CA", 1e300, 1e308, "resource_limit"),
    ("total_tax", "CA", 1e308, float(2**50), "resource_limit"),
    ("total_tax", "CA", 1e308, 1e15, "resource_limit"),
    ("total_tax", "CA", 1e308, 1e100, "resource_limit"),
    ("total_tax", "CA", 1e308, 1e300, "resource_limit"),
    ("total_tax", "CA", 1e308, 1e308, "resource_limit"),
]


@pytest.mark.parametrize(("output", "state", "seed", "target", "expected"), EXTREME)
def test_extreme_finite_values_keep_the_554_outcome(
    output, state, seed, target, expected
):
    """Each call ends as on #554: a round trip, or the same error code."""
    kw = {"year": 2025, "state": state, "filing_status": "Single"}
    kw["eitc_eligible"] = False
    try:
        solved = solve_for_income(target, **kw, w2_income=seed, output=output)
    except GraphRuntimeError as error:
        assert error.code == expected, error
        return
    assert expected == "ok", solved
    public = getattr(evaluate_return(backend="graph", **kw, w2_income=solved), output)
    assert _within(public, target)
