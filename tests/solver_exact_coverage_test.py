"""Coverage for the exact public solve_for_income (yxun.6 PR4, tenforty-s48h.79).

The solve searches outward from the caller's value for a local sign change,
bisects it on the exact engine and replays the accepted input through the
public evaluation path. These tests cover the brackets it has to move to, the
row shapes it has to prepare, and the tolerance boundary.

Expected values are of two kinds only:

- Round trips: a target observed by evaluating the graph at another input,
  checked by evaluating at the returned input. No tax amount is asserted.
- Published table rows: the 2024 Tax Table (Form 1040 instructions,
  https://www.irs.gov/pub/irs-prior/i1040tt--2024.pdf, transcribed in
  tests/fixtures/federal_tax_table/irs_tax_table_2024.csv), Single column:
  "at least 5,400 but less than 5,450" is $543 and "at least 5,450 but less
  than 5,500" is $548. With wages only, the 2024 Single standard deduction of
  $14,600 (Rev. Proc. 2023-34, section 3.15) makes taxable income
  wages - 14,600, so total tax is $543 for wages in [20,000, 20,050) and $548
  for wages in [20,050, 20,100). No credit applies to such a return
  (eitc_eligible=False; no dependents), and no other tax.
"""

import math
import struct
from fractions import Fraction

import pytest

import tenforty
from tenforty import (
    GraphInputError,
    GraphSolverError,
    UnsupportedInputError,
    evaluate_return,
    solve_for_income,
    state_facts,
)

pytestmark = pytest.mark.requires_graph

STATUSES = ["Single", "Married/Joint", "Married/Sep", "Head_of_House", "Widow(er)"]


def _tolerance() -> Fraction:
    return Fraction(tenforty.SOLVE_TOLERANCE)


def _decimal(value: float) -> Fraction:
    """Return the exact value a float target denotes, its shortest round-trip decimal."""
    return Fraction(repr(value))


def _output(kw: dict, output: str = "total_tax") -> float:
    return getattr(evaluate_return(backend="graph", **kw), output)


def _assert_reached(kw: dict, target: float, output: str = "total_tax") -> None:
    """Check the public output at the solved row is within tolerance of the target.

    The tolerance bounds the exact output. The public float is the nearest
    binary64 to it, so one ulp of slack covers its rounding, which at large
    magnitudes exceeds the tolerance itself, and nothing else.
    """
    observed = _output(kw, output)
    slack = Fraction(math.ulp(observed))
    assert abs(Fraction(observed) - _decimal(target)) <= _tolerance() + slack


def _endpoints(error: GraphSolverError) -> list[tuple[float, Fraction]]:
    assert error.code == "bracket_exhausted"
    assert error.stage == "solve"
    pairs = []
    for endpoint in error.details["endpoints"]:
        wages = struct.unpack(">d", bytes.fromhex(endpoint["bits"]))[0]
        residual = Fraction(
            int(endpoint["residual"]["n"]), int(endpoint["residual"]["d"])
        )
        pairs.append((wages, residual))
    return sorted(pairs)


SINGLE_2024 = {"year": 2024, "filing_status": "Single", "eitc_eligible": False}


# Moving brackets: the solution lies far from the starting value, above or
# below it, on each axis the natural preparation owns. Dividend rows carry
# $120,000 of wages, so qualified dividends are past the 0% band and the
# total rises with them (see the touching-plateau test for the 0% band).
AXES = [
    pytest.param("w2_income", {}, id="wages"),
    pytest.param(
        "self_employment_income", {"w2_income": 30_000.0, "qbi_is_sstb": False}, id="se"
    ),
    pytest.param(
        "qualified_dividends",
        {"w2_income": 120_000.0, "ordinary_dividends": 2_000.0},
        id="qualified",
    ),
    pytest.param(
        "ordinary_dividends",
        {"w2_income": 120_000.0, "qualified_dividends": 1_000.0},
        id="ordinary",
    ),
]


@pytest.mark.parametrize(("start", "at"), [(0.0, 180_000.25), (900_000.0, 22_000.75)])
@pytest.mark.parametrize("state", [None, "CA"])
@pytest.mark.parametrize(("axis", "row"), AXES)
def test_bracket_moves_to_a_distant_solution(axis, row, state, start, at):
    """The solution lies far above or below the starting value on the axis."""
    kw = {"year": 2025, "state": state, "filing_status": "Single"} | row
    kw["eitc_eligible"] = False
    target = _output(kw | {axis: at})
    solved = solve_for_income(target_tax=target, **kw, **{axis: start}, for_input=axis)
    assert math.isfinite(solved)
    _assert_reached(kw | {axis: solved}, target)


@pytest.mark.parametrize("state", [None, "CA", "NY"])
@pytest.mark.parametrize("filing_status", STATUSES)
def test_every_status_round_trips(filing_status, state):
    """Each filing status reaches a target observed at other wages."""
    kw = {
        "year": 2025,
        "state": state,
        "filing_status": filing_status,
        "eitc_eligible": False,
    }
    target = _output(kw | {"w2_income": 73_210.5})
    solved = solve_for_income(target_tax=target, **kw, w2_income=40_000.0)
    _assert_reached(kw | {"w2_income": solved}, target)


PA_SEPARATE = {
    "year": 2025,
    "state": "PA",
    "filing_status": "Married/Sep",
    "eitc_eligible": False,
}


@pytest.mark.parametrize(
    "facts",
    [
        pytest.param(None, id="absent"),
        pytest.param(state_facts.PA(spouse_eligibility_income=0), id="zero"),
        pytest.param(state_facts.PA(spouse_eligibility_income=31_000), id="nonzero"),
    ],
)
def test_state_fact_absent_zero_and_nonzero_round_trip(facts):
    """A supplied or absent state fact is held fixed while wages move."""
    kw = PA_SEPARATE | {"state_facts": facts}
    target = _output(kw | {"w2_income": 61_500.5}, "state_total_tax")
    solved = solve_for_income(
        target_tax=target, **kw, w2_income=45_000.0, output="state_total_tax"
    )
    _assert_reached(kw | {"w2_income": solved}, target, "state_total_tax")


def test_conditional_crossing_refuses_rather_than_return_a_refused_row():
    """PA separate needs the spouse's income at low wages; the public path says so.

    From $20,000 (a valid row) a target of zero state tax lies at low wages,
    where public evaluation refuses the return for the missing fact. The solve
    raises that refusal at the first candidate in the region and returns no
    income the public path would refuse.
    """
    with pytest.raises(UnsupportedInputError):
        evaluate_return(backend="graph", **PA_SEPARATE, w2_income=10_000)
    evaluate_return(backend="graph", **PA_SEPARATE, w2_income=20_000)
    with pytest.raises(GraphInputError) as refused:
        solve_for_income(
            target_tax=0.0, **PA_SEPARATE, w2_income=20_000, output="state_total_tax"
        )
    assert refused.value.code == "required_fact"
    assert refused.value.identifier == "state_facts.PA.spouse_eligibility_income"


@pytest.mark.parametrize(
    "row",
    [
        pytest.param({"standard_or_itemized": "Standard"}, id="standard"),
        pytest.param(
            {"standard_or_itemized": "Itemized", "itemized_deductions": 25_000.0},
            id="itemized",
        ),
        pytest.param(
            {"federal_itemized": {"regular_tax": 31_000.0, "amt": 9_000.0}},
            id="federal-itemized",
        ),
        pytest.param({"num_dependents": 2, "eitc_eligible": False}, id="dependents"),
        pytest.param(
            {"eitc_eligible": True, "num_eitc_children": 1, "num_dependents": 1},
            id="eitc",
        ),
    ],
)
def test_elections_are_held_fixed(row):
    """Deduction elections, prepared itemized amounts and counts stay fixed."""
    kw = {"year": 2025, "filing_status": "Married/Joint", "eitc_eligible": False} | row
    target = _output(kw | {"w2_income": 96_400.5})
    solved = solve_for_income(target_tax=target, **kw, w2_income=20_000.0)
    _assert_reached(kw | {"w2_income": solved}, target)


# A joint row with both spouses' state amounts, valid at $61,611.80 of wages.
OWNERSHIP_ROWS = {
    "MS": state_facts.MS(
        taxpayer_adjusted_gross_income=41_611, spouse_adjusted_gross_income=20_000
    ),
    "VA": state_facts.VA(spouse_virginia_adjusted_gross_income=0),
}


@pytest.mark.parametrize("state", ["MS", "VA"])
def test_joint_state_output_still_needs_an_owner(state):
    """Unchanged: a joint state-dependent solve names no owning spouse."""
    with pytest.raises(UnsupportedInputError) as refused:
        solve_for_income(
            target_tax=5_000.0,
            year=2025,
            state=state,
            filing_status="Married/Joint",
            w2_income=61_611.8,
            eitc_eligible=False,
            state_facts=OWNERSHIP_ROWS[state],
            output="state_total_tax",
            allow_unvalidated=True,
        )
    assert refused.value.code == "planning_needs_owner"


@pytest.mark.parametrize("year", [2024, 2025])
def test_va_joint_federal_only_solve_is_exact(year):
    """Option D: a federal-only output on a VA joint return solves exactly.

    VA's declared Require invariants hold at every candidate (the spouse's
    VAGI is a fact that income on the federal return does not move).
    """
    kw = {
        "year": year,
        "filing_status": "Married/Joint",
        "eitc_eligible": False,
    }
    target = _output(kw | {"w2_income": 400_000.0}, "federal_total_tax")
    solved = solve_for_income(
        target_tax=target,
        **kw,
        state="VA",
        state_facts=OWNERSHIP_ROWS["VA"],
        w2_income=61_611.8,
        output="federal_total_tax",
        allow_unvalidated=True,
    )
    _assert_reached(kw | {"w2_income": solved}, target, "federal_total_tax")
    va = kw | {"state": "VA", "state_facts": OWNERSHIP_ROWS["VA"], "w2_income": solved}
    evaluate_return(backend="graph", **va, allow_unvalidated=True)


@pytest.mark.parametrize("year", [2024, 2025])
def test_ms_joint_federal_only_solve_is_refused_with_its_reason(year):
    """Option D: the solve reaches an income the fixed MS AGI facts do not fit.

    The facts split the joint AGI at the starting wages. A candidate far enough
    away gives an AGI the fixed split no longer satisfies Mississippi's
    consistency rule for, so public evaluation would refuse it: the solve says
    so, and what to do, instead of returning one.
    """
    kw = {
        "year": year,
        "filing_status": "Married/Joint",
        "eitc_eligible": False,
    }
    target = _output(kw | {"w2_income": 80_000.0}, "federal_total_tax")
    with pytest.raises(UnsupportedInputError) as refused:
        solve_for_income(
            target_tax=target,
            **kw,
            state="MS",
            state_facts=OWNERSHIP_ROWS["MS"],
            w2_income=61_611.8,
            output="federal_total_tax",
            allow_unvalidated=True,
        )
    assert refused.value.code == "invariant_failed"
    assert refused.value.identifier == "ms_agi_fact_consistency"
    message = str(refused.value)
    assert "holds fixed" in message
    assert "state=None" in message
    assert "inconsistent" not in message
    assert "Supply both" not in message


def test_se_solution_crosses_the_zero_boundary():
    """From no SE income, the carrier activates once SE becomes nonzero."""
    kw = {"year": 2025, "filing_status": "Single", "eitc_eligible": False}
    kw["w2_income"] = 30_000.0
    target = _output(kw | {"self_employment_income": 40_000.0})
    solved = solve_for_income(
        target_tax=target,
        **kw,
        self_employment_income=0.0,
        for_input="self_employment_income",
    )
    _assert_reached(kw | {"self_employment_income": solved}, target)


def test_se_target_at_zero_se_is_reached_from_above():
    """A target observed with no SE income is reached from $20,000 of it."""
    kw = {"year": 2025, "filing_status": "Single", "eitc_eligible": False}
    kw["w2_income"] = 30_000.0
    target = _output(kw | {"self_employment_income": 0.0})
    solved = solve_for_income(
        target_tax=target,
        **kw,
        self_employment_income=20_000.0,
        for_input="self_employment_income",
    )
    _assert_reached(kw | {"self_employment_income": solved}, target)


def test_qualified_solution_crosses_the_dividend_lift():
    """Qualified above ordinary lifts ordinary to match, on every candidate."""
    kw = {
        "year": 2025,
        "filing_status": "Single",
        "eitc_eligible": False,
        "w2_income": 30_000.0,
        "ordinary_dividends": 1_000.0,
    }
    target = _output(kw | {"qualified_dividends": 8_000.0})
    solved = solve_for_income(
        target_tax=target,
        **kw,
        qualified_dividends=0.0,
        for_input="qualified_dividends",
    )
    _assert_reached(kw | {"qualified_dividends": solved}, target)


def test_a_plateau_touched_without_crossing_is_found_only_by_landing_on_it(
    monkeypatch,
):
    """A target met only where the output touches it from one side: no bracket.

    2025 Single, $30,000 of wages and $2,000 of ordinary dividends: taxable
    income stays inside the 0% qualified-dividend band (Form 1040 Qualified
    Dividends and Capital Gain Tax Worksheet; $48,350 for Single in 2025,
    Rev. Proc. 2024-40), so the total is flat for qualified dividends from
    $2,000 until that band fills, and higher below $2,000, where part of the
    ordinary dividends is not qualified. The output never falls below the
    target, so there is no sign change to bracket. From $900,000 the outward
    probes do not land on the plateau, and the solve says only that its
    probes found no bracket. From a value on the plateau the search follows it to its left edge.

    The search's limitation is pinned with no float proposal (the injected
    no-proposal seam), so the conservative search alone decides; the default
    path, where a proposal can land on the plateau, is tested separately.
    """
    from tenforty.backends.graph import GraphBackend

    kw = {
        "year": 2025,
        "filing_status": "Single",
        "eitc_eligible": False,
        "w2_income": 30_000.0,
        "ordinary_dividends": 2_000.0,
    }
    target = _output(kw | {"qualified_dividends": 22_000.75})
    with monkeypatch.context() as patch, pytest.raises(GraphSolverError) as raised:
        patch.setattr(GraphBackend, "_float_proposal", lambda self, *a, **k: None)
        solve_for_income(
            target_tax=target,
            **kw,
            qualified_dividends=900_000.0,
            for_input="qualified_dividends",
        )
    assert raised.value.code == "no_bracket"
    assert "unattainable" in str(raised.value)
    assert "do not show" in str(raised.value)
    solved = solve_for_income(
        target_tax=target,
        **kw,
        qualified_dividends=10_000.0,
        for_input="qualified_dividends",
    )
    assert _output(kw | {"qualified_dividends": solved}) == target
    assert _output(kw | {"qualified_dividends": math.nextafter(solved, 0)}) != target


def test_the_default_path_solves_the_touched_plateau_from_far_away():
    """The case above, from $900,000, with the float proposal: it round-trips.

    The float solver's proposal lands on the plateau, and the exact check
    accepts it; the conservative search alone does not (pinned above).
    """
    kw = {
        "year": 2025,
        "filing_status": "Single",
        "eitc_eligible": False,
        "w2_income": 30_000.0,
        "ordinary_dividends": 2_000.0,
    }
    target = _output(kw | {"qualified_dividends": 22_000.75})
    solved = solve_for_income(
        target_tax=target,
        **kw,
        qualified_dividends=900_000.0,
        for_input="qualified_dividends",
    )
    _assert_reached(kw | {"qualified_dividends": solved}, target)


def test_attainable_published_step_solves_into_its_row():
    """$548 is the published 2024 Single amount for taxable income 5,450-5,500."""
    solved = solve_for_income(target_tax=548, **SINGLE_2024, w2_income=60_000.0)
    assert 20_050 <= solved < 20_100


def test_skipped_whole_dollar_reports_the_published_step_edge():
    """$545 lies between the published $543 and $548 rows: skipped.

    The two endpoints are adjacent floats at the wage edge 20,050, with exact
    residuals 543 - 545 = -2 and 548 - 545 = +3.
    """
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(target_tax=545, **SINGLE_2024, w2_income=60_000.0)
    (low, low_residual), (high, high_residual) = _endpoints(raised.value)
    assert high == 20_050.0
    assert low == math.nextafter(20_050.0, 0.0)
    assert (low_residual, high_residual) == (Fraction(-2), Fraction(3))
    assert "local" in str(raised.value).lower()


def test_tolerance_at_equality_is_accepted():
    """A residual exactly equal to the tolerance is accepted (inclusive)."""
    target_value = 543 + _tolerance()
    target = float(target_value)
    assert _decimal(target) == target_value
    solved = solve_for_income(target_tax=target, **SINGLE_2024, w2_income=60_000.0)
    assert 20_000 <= solved < 20_050


def test_tolerance_just_outside_is_refused_at_the_step_edge():
    """A residual a tenth of the tolerance beyond it is refused, with local evidence."""
    target_value = 543 + _tolerance() * Fraction(11, 10)
    target = float(target_value)
    assert _decimal(target) == target_value
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(target_tax=target, **SINGLE_2024, w2_income=60_000.0)
    (low, low_residual), (high, high_residual) = _endpoints(raised.value)
    assert (low, high) == (math.nextafter(20_050.0, 0.0), 20_050.0)
    assert (low_residual, high_residual) == (543 - target_value, 548 - target_value)


def test_zero_residual_and_zero_target():
    """Zero tax: taxable income below $5 is the published $0 row, wages < 14,605."""
    solved = solve_for_income(target_tax=0.0, **SINGLE_2024, w2_income=60_000.0)
    assert 0 <= solved < 14_605
    assert _output(SINGLE_2024 | {"w2_income": solved}) == 0.0


def test_large_values_where_float_spacing_exceeds_the_tolerance():
    """At $1e11 of wages, adjacent float wages move tax by more than the tolerance.

    Either an input lands within tolerance, or the solve reports two adjacent
    floats whose exact residuals straddle the target.
    """
    kw = {"year": 2025, "filing_status": "Single", "eitc_eligible": False}
    target = _output(kw | {"w2_income": 1e11})
    try:
        solved = solve_for_income(target_tax=target, **kw, w2_income=2e11)
    except GraphSolverError as error:
        (low, low_residual), (high, high_residual) = _endpoints(error)
        assert math.nextafter(low, math.inf) == high
        assert low_residual < 0 < high_residual
    else:
        _assert_reached(kw | {"w2_income": solved}, target)


def test_every_accepted_solve_is_replayed_publicly(monkeypatch):
    """A public replay that disagrees with the exact solve refuses the answer."""
    from tenforty.backends.graph import GraphBackend

    original = GraphBackend._replayed_output

    def disagree(self, *args, **kwargs):
        return original(self, *args, **kwargs) + 1.0

    monkeypatch.setattr(GraphBackend, "_replayed_output", disagree)
    with pytest.raises(GraphSolverError) as raised:
        solve_for_income(target_tax=548, **SINGLE_2024, w2_income=60_000.0)
    assert raised.value.code == "replay_mismatch"
    assert raised.value.stage == "replay"


def test_solve_tolerance_is_one_exact_rational():
    """The tolerance is a positive exact rational, read from one place."""
    assert isinstance(tenforty.SOLVE_TOLERANCE, Fraction)
    assert tenforty.SOLVE_TOLERANCE > 0
