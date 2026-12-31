"""solve_for_income where the output steps over the target, and on_step="closer".

Expected values are published table rows, transcribed from the IRS PDF (not
from tenforty or any repo table): 2025 Form 1040 instructions,
https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf (retrieved 2026-12-20,
sha256 482e9c487c608f1bbeaceef35bc3c0933e8b35443cfff447e4279d590468364a).

- PDF page 6, "What's New": the 2025 standard deduction is $15,750 for Single.
- PDF page 78, 2025 Tax Table, Single column: "at least 91,250 but less than
  91,300" is $14,995 and "at least 91,300 but less than 91,350" is $15,006.

With wages only, a 2025 Single return has taxable income wages - 15,750, so
total tax is $14,995 for wages in [107,000, 107,050) and $15,006 for wages in
[107,050, 107,100). No credit enters total tax on such a return, and there is
no other tax (no self-employment income, wages under the Additional Medicare
Tax threshold, no investment income). Total tax is nondecreasing in wages here,
so it passes $15,000 at one wage only, the row edge 107,050: the two adjacent
floats there, nextafter(107,050, 0) and 107,050, are the only step over a
target between the two rows.
"""

import math

import pytest

from tenforty import (
    GraphInputError,
    GraphSolverError,
    SolveResult,
    UnsupportedInputError,
    evaluate_return,
    marginal_rate,
    solve_for_income,
)

pytestmark = pytest.mark.requires_graph

SINGLE_2025 = {"year": 2025, "filing_status": "Single"}
EDGE = 107_050.0
BELOW_EDGE = math.nextafter(EDGE, 0.0)
LOW_ROW, HIGH_ROW = 14_995.0, 15_006.0


def test_a_target_between_rows_raises_naming_both_neighbours_in_dollars():
    """The exact default still raises, now in dollars, with plain floats in details."""
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(15_000.0, **SINGLE_2025)

    error = raised.value
    message = str(error)
    assert error.code == "bracket_exhausted"
    assert message.startswith(
        "total_tax steps from 14,995.00 to 15,006.00 at w2_income 107,050.00 "
        "(just below it: 14,995.00; at it: 15,006.00), skipping the target "
        "15,000.00."
    )
    assert "(here just below 107,050.00, 5.00 under the target)" in message
    assert "107,049.99" not in message
    assert error.details["neighbours"] == (
        {"input": BELOW_EDGE, "output": LOW_ROW},
        {"input": EDGE, "output": HIGH_ROW},
    )
    assert error.details["target"] == 15_000.0
    assert error.details["output"] == "total_tax"
    assert len(error.details["endpoints"]) == 2


@pytest.mark.parametrize(
    ("target", "value", "output"),
    [
        pytest.param(15_000.0, BELOW_EDGE, LOW_ROW, id="lower-is-closer"),
        pytest.param(15_001.0, EDGE, HIGH_ROW, id="upper-is-closer"),
        pytest.param(15_000.5, BELOW_EDGE, LOW_ROW, id="tie-takes-lower-input"),
    ],
)
def test_closer_returns_the_nearer_end_of_the_step(target, value, output):
    """$15,000 is $5 above one row and $6 below the next; $15,000.50 is a tie."""
    result = solve_for_income(target, **SINGLE_2025, on_step="closer")

    assert isinstance(result, SolveResult)
    assert result.value == value
    assert result.output_value == output
    assert result.target == target
    assert result.residual == output - target
    assert result.hit is False
    assert result.step == ((BELOW_EDGE, LOW_ROW), (EDGE, HIGH_ROW))
    assert (
        evaluate_return(**SINGLE_2025, w2_income=value, backend="graph").total_tax
        == output
    )


def test_closer_reports_a_hit_as_a_hit():
    """A target on a row is met: hit, no step, a residual within tolerance."""
    result = solve_for_income(LOW_ROW, **SINGLE_2025, on_step="closer")

    assert result.hit is True
    assert result.step is None
    assert result.output_value == LOW_ROW
    assert result.residual == 0.0
    assert 107_000.0 <= result.value < EDGE


def test_the_default_return_is_still_a_float():
    """Without on_step the result type is unchanged."""
    value = solve_for_income(LOW_ROW, **SINGLE_2025)
    assert type(value) is float
    assert 107_000.0 <= value < EDGE


def test_an_unreached_target_without_a_step_still_raises():
    """no_bracket is never turned into an answer: total tax is never negative."""
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(-1.0, **SINGLE_2025, on_step="closer")
    assert raised.value.code == "no_bracket"


def test_an_unknown_on_step_is_refused():
    """Only 'raise' and 'closer' are accepted."""
    with pytest.raises(GraphInputError) as refused:
        solve_for_income(15_000.0, **SINGLE_2025, on_step="nearest")
    assert refused.value.code == "invalid_config"


def test_the_float_solver_refuses_closer():
    """A line alias solves on the float solver, which reports no step."""
    with pytest.raises(GraphInputError) as refused:
        solve_for_income(
            15_000.0, **SINGLE_2025, for_input="L1a_wages", on_step="closer"
        )
    assert refused.value.code == "invalid_config"


# --- The earned income credit on Ohio and Virginia solves -------------------

NODE_PREFIXES = ("us_1040", "oh_it1040", "va_760", "us_schedule")


@pytest.mark.parametrize("state", ["OH", "VA"])
def test_a_solve_where_the_credit_cannot_apply_needs_no_eic_facts(state):
    """At the answer no EIC fact changes the output, so the solve needs none.

    The solve counts the undetermined credit as 0, which is the graph's input
    for a filer who cannot claim it, so it lands where that solve lands.
    """
    kw = {**SINGLE_2025, "state": state, "w2_income": 90_000.0}
    target = evaluate_return(**kw, backend="graph").total_tax + 1_000.0

    without = solve_for_income(target, **kw, on_step="closer")
    stated = solve_for_income(target, **kw, eitc_eligible=False, on_step="closer")

    assert without == stated
    replay = kw | {"w2_income": without.value}
    for facts in [{}, {"eitc_eligible": True, "num_eitc_children": 3}]:
        result = evaluate_return(**replay, **facts, backend="graph")
        assert result.total_tax == without.output_value


def test_a_solve_whose_answer_depends_on_the_credit_asks_for_the_facts():
    """An Ohio head of household solved to $500 of tax lands where the credit applies."""
    kw = {
        "year": 2025,
        "state": "OH",
        "filing_status": "Head_of_House",
        "num_dependents": 1,
    }
    with pytest.raises(UnsupportedInputError) as refused:
        solve_for_income(500.0, **kw)

    message = str(refused.value)
    assert refused.value.code == "required_fact"
    assert "eitc_eligible" in message and "total_tax" in message
    assert not any(prefix in message for prefix in NODE_PREFIXES)
    assert solve_for_income(500.0, **kw, eitc_eligible=False) > 0


def test_a_reported_step_whose_ends_depend_on_the_credit_asks_for_the_facts():
    """Neither the error nor on_step="closer" states outputs the facts would change."""
    kw = {
        "year": 2025,
        "state": "OH",
        "filing_status": "Head_of_House",
        "num_dependents": 1,
    }
    for on_step in ["raise", "closer"]:
        with pytest.raises(UnsupportedInputError, match="eitc_eligible"):
            solve_for_income(1_000.5, **kw, on_step=on_step)


def test_the_derivative_refusal_names_the_output_not_graph_lines():
    """marginal_rate still refuses an undetermined credit, in public terms."""
    with pytest.raises(UnsupportedInputError) as refused:
        marginal_rate(
            year=2025,
            state="OH",
            filing_status="Head_of_House",
            num_dependents=1,
            w2_income=45_000.0,
        )
    message = str(refused.value)
    assert message.startswith("total_tax depends on the federal earned income credit")
    assert not any(prefix in message for prefix in NODE_PREFIXES)


# --- Exact checks behind a returned or reported input ----------------------


def test_the_closer_end_gets_a_fresh_native_replay(monkeypatch):
    """The chosen end is re-evaluated natively, at zero tolerance, before return."""
    import tenforty._exact_federal_qa as qa

    calls = []
    real = qa.solve_row

    def spy(*args, **kwargs):
        calls.append(kwargs)
        return real(*args, **kwargs)

    monkeypatch.setattr(qa, "solve_row", spy)
    solve_for_income(15_000.0, **SINGLE_2025, on_step="closer")

    replays = [
        call for call in calls if call.get("phase") == "seed" and call["tolerance"] == 0
    ]
    assert [call["seed"] for call in replays] == [BELOW_EDGE]
    assert replays[0]["target"] == LOW_ROW


def test_a_recorded_end_the_native_replay_does_not_reproduce_is_refused(monkeypatch):
    """A recorded output off by far less than a float's spacing is still caught."""
    from fractions import Fraction

    import tenforty.backends.graph as graph

    real = graph._step_ends

    def shifted(error, target, scale):
        ends = real(error, target, scale)
        ends[0].output += Fraction(1, 10**30)
        return ends

    monkeypatch.setattr(graph, "_step_ends", shifted)
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(15_000.0, **SINGLE_2025, on_step="closer")
    assert raised.value.code == "replay_mismatch"
    assert raised.value.stage == "replay"
    assert str(raised.value).startswith("A fresh exact evaluation")


# Two different exact totals that round to the same float: at 9e17 of total
# tax a $30 state credit is below the float spacing, so only an exact
# comparison sees that the EIC facts change the output.
WIDE_OH = {
    "year": 2025,
    "state": "OH",
    "w2_income": 1.0000000000000005e20,
    "self_employment_income": -1e20,
    "rental_income": 11_500.0,
}


def test_wide_loss_exceeds_public_scope():
    """The synthetic precision case requires an out-of-scope loss."""
    with pytest.raises(UnsupportedInputError, match="Form 461"):
        evaluate_return(**WIDE_OH, backend="graph")


@pytest.fixture
def synthetic_loss_limit(monkeypatch):
    """Reach the precision stress case beyond the public Form 461 limit."""
    from tenforty.models import BUSINESS_LOSS_LIMIT

    monkeypatch.setitem(BUSINESS_LOSS_LIMIT, 2025, 10**20)


@pytest.mark.parametrize("on_step", ["raise", "closer"])
@pytest.mark.usefixtures("synthetic_loss_limit")
def test_eic_dependence_is_checked_exactly_not_on_the_float(on_step):
    """The EIC check compares exact outputs, on both paths."""
    from tenforty import state_facts

    kw = WIDE_OH | {"state_facts": state_facts.OH(other_business_income=0)}
    target = evaluate_return(**kw, backend="graph").total_tax
    with pytest.raises(UnsupportedInputError) as refused:
        solve_for_income(target, **kw, for_input="rental_income", on_step=on_step)
    assert refused.value.code == "required_fact"
    assert refused.value.identifier == "eitc_eligible"


@pytest.mark.usefixtures("synthetic_loss_limit")
def test_the_eic_refusal_names_the_missing_children_count():
    """With eitc_eligible=True already given, the missing fact is the count."""
    from tenforty import state_facts

    kw = WIDE_OH | {"state_facts": state_facts.OH(other_business_income=0)}
    target = evaluate_return(**kw, backend="graph").total_tax
    with pytest.raises(UnsupportedInputError) as refused:
        solve_for_income(
            target,
            **kw,
            eitc_eligible=True,
            for_input="rental_income",
            on_step="closer",
        )
    assert refused.value.identifier == "num_eitc_children"


@pytest.mark.usefixtures("synthetic_loss_limit")
def test_the_step_message_prints_exact_amounts_where_floats_coincide():
    """At about 9e17 the two ends and the target share one float; the text does not.

    The exact ends are the target less 2 and plus 4 (details["endpoints"]),
    so the message must print three different figures and a 2.00 miss.
    """
    from fractions import Fraction

    from tenforty import state_facts

    kw = WIDE_OH | {
        "state_facts": state_facts.OH(other_business_income=0),
        "eitc_eligible": False,
    }
    target = evaluate_return(**kw, backend="graph").total_tax
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(target, **kw, for_input="rental_income")

    error = raised.value
    exact_target = Fraction(repr(target))
    residuals = sorted(
        Fraction(int(end["residual"]["n"]), int(end["residual"]["d"]))
        for end in error.details["endpoints"]
    )
    assert residuals == [-2, 4]
    low, at, high = (f"{int(exact_target) + shift:,}.00" for shift in (-2, 0, 4))
    assert len({low, at, high}) == 3
    message = str(error)
    assert f"steps from {low} to {high}" in message
    assert f"skipping the target {at}." in message
    assert "2.00 under the target" in message
