"""solve_for_income on stepped outputs (tenforty-s48h.79).

Below $100,000 of taxable income, federal tax comes from the Tax Table's $50
rows, and the states round their tax to whole dollars, so total_tax is a
staircase in wages. Newton's method on the planning slope cycles across a step
instead of landing on it. The solver must instead:

- for a reachable target, return an input whose evaluated output equals the
  target within the solver's tolerance (any point of a plateau is acceptable);
- for a target between two steps, raise GraphSolverError reporting the
  endpoint observations of the local interval it exhausted. That is evidence
  about one interval, not a claim about the nearest reachable values.

None of these tests asserts a tax amount. Every target is either an output
observed by evaluating the graph at some other input, or half a dollar off a
whole-dollar output (unattainable on a staircase whose every step is a whole
dollar). Each check is a round trip through evaluation.
"""

import math
import re
import struct
from fractions import Fraction

import pytest
from hypothesis import given, settings
from hypothesis import strategies as st

import tenforty
from tenforty import GraphSolverError, evaluate_return, solve_for_income

pytestmark = pytest.mark.requires_graph


def _tolerance() -> Fraction:
    """Return the exact solve's declared default tolerance, compared inclusively.

    Read from the library (tenforty.SOLVE_TOLERANCE) rather than fixed here:
    the default is Mike's decision, and these tests follow whatever is chosen.
    """
    return Fraction(tenforty.SOLVE_TOLERANCE)


def _within(value: float, target: float) -> bool:
    """|exact - target| <= tolerance, seen through the returned float.

    The tolerance bounds the exact output, not its float view. The returned
    float is the nearest binary64 to the exact value, so it may sit up to half
    an ulp from it, which at large magnitudes exceeds the tolerance itself;
    one ulp of slack covers that and nothing else.
    """
    slack = Fraction(math.ulp(value))
    return abs(Fraction(value) - Fraction(target)) <= _tolerance() + slack


STATES = [
    pytest.param(None, id="federal"),
    pytest.param("CA", id="CA"),
    pytest.param("AZ", id="AZ"),
    pytest.param("NY", id="NY"),
    pytest.param("IN", id="IN"),
]

STEPPED_WAGES = [30_000.0, 100_000.0]
"""Wages whose federal taxable income is inside the Tax Table, where every
federal and state amount on the return is a whole dollar."""

ALL_WAGES = [*STEPPED_WAGES, 400_000.0]

NODE_ID = re.compile(r"\b(us|ca|az|ny|in|il|or|ms)_[a-z0-9_]+", re.IGNORECASE)


def _return_kw(state: str | None, year: int = 2025, **extra) -> dict:
    kw = {"year": year, "state": state, "filing_status": "Single", **extra}
    if state == "IN":
        kw["state_facts"] = tenforty.state_facts.IN(county_code=49)
    return kw


def _total_tax(kw: dict, wages: float) -> float:
    return evaluate_return(backend="graph", **kw, w2_income=wages).total_tax


def _assert_reached(kw: dict, wages: float, target: float) -> None:
    assert math.isfinite(wages)
    assert _within(_total_tax(kw, wages), target)


def _ratio(record: dict) -> Fraction:
    return Fraction(int(record["n"]), int(record["d"]))


def _assert_reports_the_exhausted_interval(
    kw: dict, error: GraphSolverError, target: float
) -> None:
    """Check the endpoint observations of the local interval, and nothing more.

    Follows the private exact solver's bracket_exhausted evidence: two
    endpoints, each with its candidate bits, canonical coordinate and exact
    residual, whose residuals have opposite signs. It is not a claim that the
    endpoints' outputs are the nearest reachable values, nor that the target
    is unattainable everywhere: the message must say the evidence is local.
    """
    message = str(error)
    assert error.code == "bracket_exhausted"
    assert error.stage == "solve"
    assert "local" in message.lower(), message
    assert "nearest" not in message.lower(), message
    assert NODE_ID.search(message) is None, message
    endpoints = error.details["endpoints"]
    assert len(endpoints) == 2
    residuals = [_ratio(endpoint["residual"]) for endpoint in endpoints]
    assert min(residuals) < 0 < max(residuals)
    for endpoint, residual in zip(endpoints, residuals, strict=True):
        wages = struct.unpack(">d", bytes.fromhex(endpoint["bits"]))[0]
        observed = _total_tax(kw, wages)
        assert abs(Fraction(observed) - (Fraction(target) + residual)) <= Fraction(
            math.ulp(observed)
        )


@pytest.mark.parametrize("wages", ALL_WAGES)
@pytest.mark.parametrize("state", STATES)
def test_reachable_target_round_trips(state, wages):
    """A target observed $7,000.25 of wages away is reached from `wages`."""
    kw = _return_kw(state)
    target = _total_tax(kw, wages + 7_000.25)
    solved = solve_for_income(target_tax=target, **kw, w2_income=wages)
    _assert_reached(kw, solved, target)


@pytest.mark.parametrize("wages", STEPPED_WAGES)
@pytest.mark.parametrize("state", STATES)
def test_half_dollar_target_on_a_whole_dollar_staircase_is_unattainable(state, wages):
    """Half a dollar above an observed whole-dollar total cannot be reached."""
    kw = _return_kw(state)
    observed = _total_tax(kw, wages + 1_000)
    assert observed.is_integer()
    target = observed + 0.5
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(target_tax=target, **kw, w2_income=wages)
    _assert_reports_the_exhausted_interval(kw, raised.value, target)


@pytest.mark.parametrize("wages", ALL_WAGES)
@pytest.mark.parametrize("state", STATES)
@pytest.mark.parametrize("delta", [1000, 1000.37])
def test_bead_reproduction_resolves_or_reports_unattainable(state, wages, delta):
    """The reported probe: target = round(total_tax) + delta, from the same wages.

    Whether such a target lies on a step is not known in advance, so either
    outcome is accepted, but each must verify.
    """
    kw = _return_kw(state)
    target = round(_total_tax(kw, wages)) + delta
    try:
        solved = solve_for_income(target_tax=target, **kw, w2_income=wages)
    except GraphSolverError as error:
        _assert_reports_the_exhausted_interval(kw, error, target)
    else:
        _assert_reached(kw, solved, target)


@pytest.mark.parametrize("state", STATES)
def test_target_below_every_output_reports_no_bracket(state):
    """No wage gives negative total tax; the refusal is a GraphSolverError."""
    kw = _return_kw(state)
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(target_tax=-1.0, **kw, w2_income=400_000.0)
    error = raised.value
    assert error.code == "no_bracket"
    assert error.stage == "solve"
    assert NODE_ID.search(str(error)) is None, str(error)
    assert "w2_income" in str(error)


def test_backend_unattainable_error_carries_the_interval():
    """GraphBackend.solve raises the structured error, not a raw ValueError."""
    from tenforty.backends.graph import GraphBackend
    from tenforty.models import TaxReturnInput

    kw = _return_kw(None)
    target = _total_tax(kw, 31_000.0) + 0.5
    with pytest.raises(GraphSolverError) as raised:
        GraphBackend().solve(
            TaxReturnInput(**kw, w2_income=30_000.0), "total_tax", target, "w2_income"
        )
    _assert_reports_the_exhausted_interval(kw, raised.value, target)


# Wages on a $50 grid sit on Tax Table row edges: the standard deductions for
# these statuses in 2024 and 2025 are whole multiples of $50, so taxable income
# moves onto a row boundary with wages. The nudges land exactly on an edge, a
# few floats either side of it, or within a dollar of it.
def _near_row_edge(row: int, ulps: int, nudge: float) -> float:
    wages = 50.0 * row + nudge
    direction = math.copysign(math.inf, ulps)
    for _ in range(abs(ulps)):
        wages = math.nextafter(wages, direction)
    return wages


_ROW_EDGE_WAGES = st.builds(
    _near_row_edge,
    st.integers(min_value=300, max_value=2_300),
    st.integers(min_value=-3, max_value=3),
    st.one_of(
        st.just(0.0),
        st.floats(min_value=-1.0, max_value=1.0, allow_nan=False),
    ),
)

_START_WAGES = st.one_of(
    _ROW_EDGE_WAGES,
    st.floats(min_value=0.0, max_value=250_000.0, allow_nan=False),
)


@given(
    year=st.sampled_from([2024, 2025]),
    filing_status=st.sampled_from(["Single", "Married/Joint", "Head_of_House"]),
    state=st.sampled_from([None, "CA", "NY", "AZ"]),
    target_wages=_ROW_EDGE_WAGES,
    start_wages=_START_WAGES,
)
# A solver oracle (tens of exact evaluations per example), bounded rather than
# scaled with the profile, as CLAUDE.md asks; the strategy aims at row edges.
@settings(max_examples=200)
def test_solve_round_trips_targets_observed_on_tax_table_steps(
    year, filing_status, state, target_wages, start_wages
):
    """evaluate(solve(target)) == target for a target observed near a row edge."""
    kw = {
        "year": year,
        "state": state,
        "filing_status": filing_status,
        "eitc_eligible": False,
    }
    target = _total_tax(kw, target_wages)
    solved = solve_for_income(target_tax=target, **kw, w2_income=start_wages)
    _assert_reached(kw, solved, target)


def test_published_tax_table_amount_solves_into_its_row():
    """2024 Single, total tax $543: wages put taxable income in row 5,400-5,450.

    The 2024 Tax Table row "at least 5,400 but less than 5,450", Single, is
    $543 (tests/fixtures/federal_tax_table/irs_tax_table_2024.csv). With the
    $14,600 standard deduction (Rev. Proc. 2023-34) and wages only, taxable
    income is wages - 14,600, so the answer must lie in [20,000, 20,050).
    Any point of that plateau is acceptable.
    """
    solved = solve_for_income(
        target_tax=543, year=2024, filing_status="Single", w2_income=60_000.0
    )
    assert 20_000 <= solved < 20_050
    assert _within(_total_tax({"year": 2024, "filing_status": "Single"}, solved), 543)
