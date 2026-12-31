"""The float solver proposes; the exact check decides (tenforty-yxun.14).

solve_for_income checks the starting input exactly, then asks the float
solver (capped) for a proposal, and accepts the proposal only through #554's
own exact trial, fresh native replay and public replay. Otherwise #554's
conservative search runs from the original seed, and its outcome is returned.

Every expectation is a structural round trip: the returned input's public
evaluation equals the target within tenforty.SOLVE_TOLERANCE. No particular
income is asserted and no target value is stored: each case stores an input
at which its target is attained (from the review sweeps cited below), and
the test computes the target by public evaluation there before solving from
the case's own seed.
"""

import json
import math
from fractions import Fraction
from pathlib import Path

import pytest

import tenforty
from tenforty import GraphSolverError, evaluate_return, solve_for_income, state_facts
from tenforty.backends.graph import GraphBackend

pytestmark = pytest.mark.requires_graph

FIXTURE = Path(__file__).parent / "fixtures" / "main_solves_554_fails.json"


def _within(observed: float, target: float) -> bool:
    slack = Fraction(math.ulp(observed))
    return abs(Fraction(observed) - Fraction(repr(target))) <= (
        Fraction(tenforty.SOLVE_TOLERANCE) + slack
    )


def _attained(kw: dict, output: str, axis: str, at: float) -> float:
    """Return the public output at the attaining input: the case's target."""
    return getattr(evaluate_return(backend="graph", **(kw | {axis: at})), output)


def _round_trip(call: dict) -> None:
    kw = {"qbi_is_sstb": False, **call}
    at = kw.pop("attained_at")
    output = kw.pop("output", "total_tax")
    axis = kw.pop("for_input", "w2_income")
    target = _attained(kw, output, axis, at)
    solved = solve_for_income(target, **kw, output=output, for_input=axis)
    public = getattr(evaluate_return(backend="graph", **(kw | {axis: solved})), output)
    assert _within(public, target), (solved, public, target)


MAIN_SOLVES = json.loads(FIXTURE.read_text())["calls"]


@pytest.mark.parametrize("call", MAIN_SOLVES, ids=range(len(MAIN_SOLVES)))
def test_calls_main_solves_round_trip(call):
    """AGY's 90 calls that main solves and #554's search alone does not."""
    _round_trip(call)


EIC = "federal_earned_income_credit"

# (attaining wages: #554's answer in AGY's report, seed, children); the ids
# keep the review's target names.
WITNESSES = [
    pytest.param(8_616.0, 25_000.0, 0, id="astra-649-no-children"),
    pytest.param(13_864.0, 25_000.0, 0, id="400-no-children"),
    pytest.param(43_040.0, 60_000.0, 2, id="3008-two-children"),
]


@pytest.mark.parametrize(("at", "seed", "children"), WITNESSES)
def test_eic_targets_the_conservative_schedule_reaches_still_solve(at, seed, children):
    """Review witnesses: each solved on #554 and failed on the first #557 head."""
    kw = {
        "year": 2025,
        "filing_status": "Single",
        "eitc_eligible": True,
        "num_eitc_children": children,
    }
    target = _attained(kw, EIC, "w2_income", at)
    solved = solve_for_income(target, **kw, w2_income=seed, output=EIC)
    public = getattr(evaluate_return(backend="graph", **kw, w2_income=solved), EIC)
    assert _within(public, target)


# A spread of AGY's 40 bump-shaped regressions (2026-12-20 sweep): each solved
# on #554 and raised no_bracket on 15809c46. attained_at is #554's answer in
# AGY's report. (call kwargs, output, axis)
AGY_CASES = [
    pytest.param(
        {
            "attained_at": 12_216.0,
            "year": 2025,
            "filing_status": "Married/Joint",
            "eitc_eligible": True,
            "num_eitc_children": 0,
            "num_dependents": 0,
            "num_ctc_dependents": 0,
            "w2_income": 28_600.0,
        },
        "federal_earned_income_credit",
        "w2_income",
        id="eic-w2-10",
    ),
    pytest.param(
        {
            "attained_at": 15_588.0,
            "year": 2025,
            "filing_status": "Single",
            "eitc_eligible": True,
            "num_eitc_children": 0,
            "num_dependents": 0,
            "num_ctc_dependents": 0,
            "self_employment_income": 20_900.0,
        },
        "federal_earned_income_credit",
        "self_employment_income",
        id="eic-se-14",
    ),
    pytest.param(
        {
            "attained_at": 214_320.0,
            "year": 2024,
            "filing_status": "Single",
            "eitc_eligible": False,
            "num_dependents": 1,
            "num_ctc_dependents": 1,
            "w2_income": 286_000.0,
        },
        "federal_child_tax_credit",
        "w2_income",
        id="ctc-w2-17",
    ),
    pytest.param(
        {
            "attained_at": 45_024.0,
            "year": 2025,
            "filing_status": "Married/Joint",
            "eitc_eligible": False,
            "num_dependents": 1,
            "num_ctc_dependents": 1,
            "w2_income": 0.0,
        },
        "federal_child_tax_credit",
        "w2_income",
        id="ctc-w2-seed0-22",
    ),
    pytest.param(
        {
            "attained_at": 228_939.67600250244,
            "year": 2024,
            "filing_status": "Single",
            "eitc_eligible": False,
            "self_employment_income": 291_500.0,
        },
        "federal_qbi_deduction",
        "self_employment_income",
        id="qbi-se-24",
    ),
    pytest.param(
        {
            "attained_at": 180_000.0,
            "year": 2024,
            "filing_status": "Married/Joint",
            "eitc_eligible": False,
            "self_employment_income": 0.0,
        },
        "federal_qbi_deduction",
        "self_employment_income",
        id="qbi-se-seed0-26",
    ),
    pytest.param(
        {
            "attained_at": 522_107.1428527832,
            "year": 2024,
            "filing_status": "Married/Joint",
            "incentive_stock_option_gains": 250_000.0,
            "eitc_eligible": False,
            "w2_income": 1_000_000.0,
        },
        "federal_amt",
        "w2_income",
        id="amt-w2-36",
    ),
]


@pytest.mark.parametrize(("call", "output", "axis"), AGY_CASES)
def test_bump_shaped_outputs_the_conservative_schedule_reaches_still_solve(
    call, output, axis
):
    """AGY regressions across EIC, CTC, QBI and AMT, both input axes."""
    kw = {"qbi_is_sstb": False, **call}
    at = kw.pop("attained_at")
    target = _attained(kw, output, axis, at)
    solved = solve_for_income(target, **kw, output=output, for_input=axis)
    public = getattr(evaluate_return(backend="graph", **(kw | {axis: solved})), output)
    assert _within(public, target)


# Main's float solver returns a wrong input for these (AGY design options,
# section C): qualified dividends observed at $250,000, solved from $0.
WRONG = [
    pytest.param(state, year, status, id=f"{state}-{year}-{status}")
    for state in ["NJ", "PA"]
    for year in [2024, 2025]
    for status in [
        "Single",
        "Married/Joint",
        "Married/Sep",
        "Head_of_House",
        "Widow(er)",
    ]
]


def _dividend_kw(state, year, status):
    facts = None
    if state == "PA" and status == "Married/Sep":
        facts = state_facts.PA(spouse_eligibility_income=0)
    if state == "NJ":
        # Under 62: the solver passes through dividend-only returns that need
        # the NJ-1040 line 28b age fact; the test is about the federal tax.
        facts = state_facts.NJ(
            filer_62_or_older=False,
            **({"spouse_62_or_older": False} if status == "Married/Joint" else {}),
        )
    return {
        "year": year,
        "state": state,
        "filing_status": status,
        "eitc_eligible": False,
        "state_facts": facts,
    }


@pytest.mark.parametrize(("state", "year", "status"), WRONG)
def test_a_wrong_float_proposal_is_rejected_not_returned(
    monkeypatch, state, year, status
):
    """The exact check refuses main's wrong answer; the search finds a right one."""
    proposals = []
    original = GraphBackend._float_proposal

    def record(self, *args, **kwargs):
        proposal = original(self, *args, **kwargs)
        proposals.append(proposal)
        return proposal

    monkeypatch.setattr(GraphBackend, "_float_proposal", record)
    kw = _dividend_kw(state, year, status)
    target = evaluate_return(backend="graph", **kw, qualified_dividends=250_000.0)
    target = target.total_tax
    solved = solve_for_income(
        target, **kw, qualified_dividends=0.0, for_input="qualified_dividends"
    )
    public = evaluate_return(backend="graph", **kw, qualified_dividends=solved)
    assert _within(public.total_tax, target)
    [proposal] = proposals
    assert proposal is not None and proposal != solved
    at_proposal = evaluate_return(backend="graph", **kw, qualified_dividends=proposal)
    assert not _within(at_proposal.total_tax, target)


SINGLE_2024 = {"year": 2024, "filing_status": "Single", "eitc_eligible": False}


def _outcome(target, **kw):
    try:
        return ("ok", solve_for_income(target, **kw))
    except GraphSolverError as error:
        details = {k: v for k, v in error.details.items() if k != "proposal"}
        return (error.code, json.dumps(details, sort_keys=True, default=str))


INJECTED = [
    pytest.param(math.nan, "out_of_domain", id="nan"),
    pytest.param(math.inf, "out_of_domain", id="inf"),
    pytest.param(-5.0, "out_of_domain", id="negative"),
    pytest.param(2.0**60, "out_of_domain", id="beyond-domain"),
    pytest.param(77_777.5, "not_accepted", id="finite-wrong"),
]


@pytest.mark.parametrize(("proposal", "ending"), INJECTED)
@pytest.mark.parametrize(
    "target",
    [pytest.param(548.0, id="attainable"), pytest.param(545.0, id="between-steps")],
)
def test_an_injected_bad_proposal_gives_the_conservative_outcome(
    monkeypatch, proposal, ending, target
):
    """A bad proposal changes nothing but the recorded proposal ending."""
    kw = SINGLE_2024 | {"w2_income": 60_000.0}
    monkeypatch.setattr(GraphBackend, "_float_proposal", lambda self, *a, **k: None)
    conservative = _outcome(target, **kw)
    monkeypatch.setattr(GraphBackend, "_float_proposal", lambda self, *a, **k: proposal)
    assert _outcome(target, **kw) == conservative
    if conservative[0] != "ok":
        with pytest.raises(GraphSolverError) as raised:
            solve_for_income(target, **kw)
        assert raised.value.details["proposal"] == ending


def test_a_failed_search_says_no_proposal_converged(monkeypatch):
    """The search's code and endpoints stay; a detail records the proposal."""
    monkeypatch.setattr(GraphBackend, "_float_proposal", lambda self, *a, **k: None)
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(545.0, **SINGLE_2024, w2_income=60_000.0)
    assert raised.value.code == "bracket_exhausted"
    assert raised.value.details["proposal"] == "not_converged"
    assert "endpoints" in raised.value.details


def test_an_unexpected_proposer_error_propagates(monkeypatch):
    """Only the float solver's documented search failures mean no proposal."""

    def broken(self, *args, **kwargs):
        raise RuntimeError("proposer exploded")

    monkeypatch.setattr(GraphBackend, "_float_proposal", broken)
    with pytest.raises(RuntimeError, match="proposer exploded"):
        solve_for_income(548.0, **SINGLE_2024, w2_income=60_000.0)


def test_a_public_replay_mismatch_on_an_accepted_proposal_is_raised(monkeypatch):
    """A proposal that passes the exact trial but not the public replay is an error."""
    proposals = []
    original = GraphBackend._float_proposal

    def record(self, *args, **kwargs):
        proposal = original(self, *args, **kwargs)
        proposals.append(proposal)
        return proposal

    def disagree(self, *args, **kwargs):
        return float("nan")

    monkeypatch.setattr(GraphBackend, "_float_proposal", record)
    monkeypatch.setattr(GraphBackend, "_replayed_output", disagree)
    kw = {"year": 2025, "filing_status": "Single", "eitc_eligible": False}
    target = evaluate_return(backend="graph", **kw, w2_income=400_000.0).total_tax
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(target, **kw, w2_income=300_000.0)
    assert raised.value.code == "replay_mismatch"
    assert proposals and proposals[0] is not None
