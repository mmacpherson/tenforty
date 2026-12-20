"""Trials per exact solve on a fixed case set (tenforty-yxun.11).

Counts exact evaluations (trials) per solve, not wall time, so the bound is
stable in CI. Plain outward doubling plus plain bisection takes 20 to 67
trials on these cases; each bound below would catch a regression to it. The
bounds are not a promise of a step count: plateaus and jumps defeat
interpolation, and a solve may take more trials elsewhere.

Every case is a round trip: the target is observed by evaluating the return
at other wages, or is zero, and the solved input is replayed publicly.
"""

import pytest

from tenforty import _exact_federal_qa, evaluate_return, solve_for_income

pytestmark = pytest.mark.requires_graph


def _total(kw: dict, wages: float) -> float:
    return evaluate_return(backend="graph", **kw, w2_income=wages).total_tax


CASES = {
    # name: (start wages, target wages or None for a zero target, bound)
    "near": (60_000.0, 60_500.37, 14),
    "mid": (50_000.0, 123_456.78, 30),
    "far": (50_000.0, 900_000.5, 30),
    "stepped": (60_000.0, 31_000.37, 28),
    "plateau-zero": (60_000.0, None, 28),
}


@pytest.fixture
def trials(monkeypatch):
    """Record the trial count of each exact solve."""
    seen = []
    original = _exact_federal_qa.solve_row

    def record(*args, **kwargs):
        reply = original(*args, **kwargs)
        seen.append(reply["trials"])
        return reply

    monkeypatch.setattr(_exact_federal_qa, "solve_row", record)
    return seen


@pytest.mark.parametrize("case", sorted(CASES))
@pytest.mark.parametrize("state", [None, "CA", "NY", "PA"])
def test_trials_per_solve_stay_below_plain_bisection(trials, state, case):
    """Each case round-trips within a trial bound plain bisection exceeds."""
    kw = {"year": 2025, "state": state, "filing_status": "Single"}
    kw["eitc_eligible"] = False
    start, at, bound = CASES[case]
    target = 0.0 if at is None else _total(kw, at)
    solved = solve_for_income(target, **kw, w2_income=start)
    assert abs(_total(kw, solved) - target) <= 1e-6 * max(1.0, abs(target))
    assert len(trials) == 1
    assert trials[0] <= bound, trials[0]
