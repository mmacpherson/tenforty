"""Public whole-cent inverse. Only the fixture tests check tax values."""

import warnings
from decimal import Decimal

import pytest

import tenforty as tf
from tenforty import core
from tests import ordinary_limits_2026_test as ordinary
from tests.development_runner import load_development_year
from tests.development_solve_test import HIGH
from tests.fixtures.business_lines_2026 import phase_in_request

pytestmark = pytest.mark.requires_graph
AGI = "federal_adjusted_gross_income"


@pytest.mark.parametrize(
    "axis", ["w2_income", "taxable_interest", "self_employment_income"]
)
def test_business_agi(axis):
    """Independent line 11a, active-business-2026/high/evidence.md."""
    _, args = phase_in_request(load_development_year(2026), HIGH)
    point = float(args.pop(axis))
    result = tf.solve_for_income(
        Decimal(HIGH["f1040_11a"]),
        output=AGI,
        for_input=axis,
        with_assumptions=True,
        **args,
    )
    assert result.hit and result.value == point
    assert result.assumptions == tf.evaluate_return(**args, **{axis: point}).assumptions


@pytest.mark.parametrize(
    "row",
    [r for r in ordinary._rows("niit") if r["id"].startswith("A-S-")],
    ids=lambda r: r["id"],
)
def test_niit(row):
    """Provisional independent line 24a, ordinary-limits-2026/niit/evidence.md."""
    _, args = ordinary._inputs(load_development_year(2026), row)
    point = float(args.pop("taxable_interest"))
    result = tf.solve_for_income(
        Decimal(row["PROV_f1040_24a"]),
        for_input="taxable_interest",
        with_assumptions=True,
        **args,
    )
    assert result.hit and result.value == point


@pytest.mark.parametrize(
    "state", [None, "AK", "FL", "NV", "SD", "TN", "TX", "WA", "WY"]
)
def test_replay(state, monkeypatch):
    """Structural round trip with the public state disclosures and a fresh replay."""
    args = dict(year=2026, state=state, long_term_capital_gains=400000)
    forward = tf.evaluate_return(w2_income=70000, **args)
    calls = []

    def observe(**kw):
        calls.append(kw["w2_income"])
        return tf.evaluate_return(**kw)

    monkeypatch.setattr(core, "evaluate_return", observe)
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        reply = tf.solve_for_income(forward.total_tax, with_assumptions=True, **args)
    assert reply.hit and reply.output_value == forward.total_tax
    assert reply.assumptions == forward.assumptions
    assert calls[-2:] == [reply.value] * 2
    assert tuple(calls) == reply.sampled
    with pytest.warns(tf.ProvisionalSolveWarning) as emitted:
        assert tf.solve_for_income(forward.total_tax, **args) == reply.value
    assert len(emitted) == 1


def test_adjacent_step():
    """Structural midpoint across the first cent of investment income."""
    args = dict(year=2026, for_input="taxable_interest", output=AGI, w2_income=300000)
    left, right = [
        tf.evaluate_return(year=2026, w2_income=300000, taxable_interest=v)
        for v in (0, 0.01)
    ]
    target = left.federal_adjusted_gross_income + 0.005
    with pytest.raises(tf.GraphSolverError) as caught:
        tf.solve_for_income(target, **args)
    assert caught.value.code == "bracket_exhausted"
    pair = caught.value.details["neighbours"]
    assert [p["input"] for p in pair] == [0, 0.01]
    reply = tf.solve_for_income(target, on_step="closer", with_assumptions=True, **args)
    assert not reply.hit and reply.value == 0
    assert reply.step_assumptions == (left.assumptions, right.assumptions)
    assert reply.assumptions == left.assumptions
    assert tuple(tuple(a["id"] for a in p["assumptions"]) for p in pair) == tuple(
        tuple(a.id for a in r.assumptions) for r in (left, right)
    )
    with pytest.warns(tf.ProvisionalSolveWarning):
        assert tf.solve_for_income(target, on_step="closer", **args).step == reply.step


def test_credit_search():
    """Structural EIC round trip. The phase-in and phase-out admit multiple crossings."""
    facts = dict(year=2026, num_dependents=1, num_eitc_children=1, eitc_eligible=True)
    output = "federal_earned_income_credit"
    target = getattr(tf.evaluate_return(w2_income=30000, **facts), output)
    reply = tf.solve_for_income(
        target, output=output, with_assumptions=True, on_step="closer", **facts
    )
    assert reply.value < 30000
    seeded = tf.solve_for_income(
        target, output=output, w2_income=30000, with_assumptions=True, **facts
    )
    assert seeded.hit and seeded.value == 30000
    with pytest.raises(tf.GraphSolverError, match="sampled") as exc:
        tf.solve_for_income(1e6, output=output, **facts)
    assert exc.value.code == "no_bracket"
    assert exc.value.details["sampled"][-1] == 2**21


def test_missing_trial_fact():
    """The initial zero does not imply a non-service business at higher income."""
    args = dict(
        year=2026, self_employment_income=10000, output=AGI, with_assumptions=True
    )
    with pytest.raises(tf.UnsupportedReturnError) as exc:
        tf.solve_for_income(300000, **args)
    assert (
        exc.value.identifier == "qbi_is_sstb"
        and exc.value.code == "federal_missing_fact"
    )
    assert exc.value.details["axis"] == "w2_income"
    assert exc.value.details["trial_income"] > 0
    assert (
        tf.solve_for_income(300000, qbi_is_sstb=False, on_step="closer", **args).value
        > 0
    )


@pytest.mark.parametrize(
    "argument,value",
    [
        ("for_input", "state_adjustment"),
        ("output", "state_total_tax"),
        ("output", "federal_effective_tax_rate"),
        ("for_input", "num_dependents"),
    ],
)
def test_named_limit(argument, value):
    """Never map unknown outputs to zero."""
    with pytest.raises(tf.GraphInputError, match=value):
        tf.solve_for_income(1, 2026, **{argument: value})


@pytest.mark.parametrize("year", [2024, 2025])
def test_existing_solver(year):
    """The legacy solver can still return a sub-cent input without a warning."""
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        assert tf.solve_for_income(15000.005, year, output=AGI) == pytest.approx(
            15000.005, abs=float(tf.SOLVE_TOLERANCE)
        )


def test_trial_refusal_and_bounds():
    """A pending worksheet at a later probe cannot be treated as a missed target."""
    with pytest.raises(tf.UnsupportedReturnError) as exc:
        tf.solve_for_income(1000000, 2026, filing_status="Married/Sep", output=AGI)
    assert exc.value.code == "federal_pending_guidance"
    assert "w2_income" in str(exc.value)
    assert exc.value.details["trial_income"] > 0
    result = tf.solve_for_income(
        10000, 2026, qualified_tips=5000, output=AGI, with_assumptions=True
    )
    assert min(result.sampled) == 5000


def test_discovery_and_undetermined():
    """An unknown refundable credit cannot serve as a zero target."""
    assert "on_step" in str(tf.guide(year=2026))
    with pytest.raises(tf.UnsupportedReturnError) as exc:
        tf.solve_for_income(0, 2026, output="federal_earned_income_credit")
    assert exc.value.identifier == "eitc_eligible"
    assert exc.value.details["trial_income"] == 0
