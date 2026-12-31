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
    assert calls[-1] == reply.value and reply.value in calls[:-1]
    assert round(reply.value - 0.01, 2) in calls[:-1]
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
    assert 2**21 in exc.value.details["sampled"]
    assert len(exc.value.details["sampled"]) <= 128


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
    solved = tf.solve_for_income(
        1000000, 2026, filing_status="Married/Sep", output=AGI, with_assumptions=True
    )
    assert solved.value == 1000000
    assert not solved.refusals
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
        tf.solve_for_income(
            1000000,
            2026,
            filing_status="Married/Sep",
            output=AGI,
            state_and_local_taxes=1,
        )
    assert exc.value.code == "federal_pending_guidance"
    assert "w2_income" in str(exc.value)
    assert exc.value.details["trial_income"] > 0
    solved = tf.solve_for_income(
        1000000, 2026, filing_status="Married/Sep", output=AGI, with_assumptions=True
    )
    assert solved.value == 1000000
    assert not solved.refusals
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


@pytest.mark.parametrize("status", ["Single", "Married/Joint"])
def test_admissible_hit_below_missing_type(status):
    """Structural replay of a valid income below a refused business-type sample."""
    args = dict(year=2026, self_employment_income=5000, filing_status=status)
    point = 150000 if status == "Single" else 300000
    row = tf.evaluate_return(w2_income=point, **args)
    answer = tf.solve_for_income(row.total_tax, **args, with_assumptions=True)
    assert (
        answer.hit and answer.value == point and answer.assumptions == row.assumptions
    )
    assert answer.refusals[0].identifier == "qbi_is_sstb"
    assert answer.refusals[0].income > point
    with pytest.warns(tf.ProvisionalSolveWarning, match="probes were refused"):
        assert tf.solve_for_income(row.total_tax, **args) == point
    seeded = tf.solve_for_income(
        row.total_tax, w2_income=point + 1, **args, with_assumptions=True
    )
    assert seeded.value == point and not seeded.refusals


def _gap(monkeypatch, refused):
    """Structural synthetic gap in real public AGI evaluations."""

    def evaluate(**facts):
        if refused(facts["w2_income"]):
            raise tf.UnsupportedReturnError(
                "Missing test fact", code="federal_missing_fact", identifier="test_fact"
            )
        return tf.evaluate_return(**facts)

    monkeypatch.setattr(core, "evaluate_return", evaluate)


@pytest.mark.parametrize(
    ("lower", "upper", "target"),
    [
        (0, 12000, 13000),
        (11900, 12500, 13000),
        (11900, 12500, 11000),
        (9000, 17000, 20000),
    ],
)
def test_refused_region(monkeypatch, lower, upper, target):
    """Search on either side of a refused midpoint and after refused samples."""
    _gap(monkeypatch, lambda x: lower <= x <= upper)
    reply = tf.solve_for_income(target, 2026, output=AGI, with_assumptions=True)
    assert reply.hit and reply.value == target
    assert reply.refusals and all(lower <= p.income <= upper for p in reply.refusals)
    assert len(reply.sampled) <= 128


def test_no_step_over_a_gap(monkeypatch):
    """An invalid middle cent cannot connect two admissible neighbours."""
    _gap(monkeypatch, lambda x: x == 12288)
    with pytest.raises(tf.UnsupportedReturnError) as exc:
        tf.solve_for_income(12288, 2026, output=AGI, on_step="closer")
    assert (
        exc.value.code == "federal_missing_fact" and exc.value.identifier == "test_fact"
    )
    assert exc.value.details["trial_income"] == 12288
    assert {12287.99, 12288.01} < set(exc.value.details["sampled"])


def test_fixed_state_refuses_once():
    """Changing wages cannot enable an unsupported state."""
    with pytest.raises(tf.UnsupportedReturnError) as exc:
        tf.solve_for_income(100, 2026, state="VA")
    assert exc.value.code == "state_year_unavailable"
    assert exc.value.details["sampled"] == [0]


def test_many_gaps_respect_budget(monkeypatch):
    """Alternating admissible samples cannot cause an unbounded walk."""
    _gap(monkeypatch, lambda x: x in {2**k for k in range(10, 22, 2)})
    with pytest.raises(tf.UnsupportedReturnError, match="128-evaluation budget") as exc:
        tf.solve_for_income(1e7, 2026, output=AGI)
    assert len(exc.value.details["sampled"]) == 126


@pytest.mark.parametrize(
    ("output", "income", "facts"),
    [
        (
            "federal_earned_income_credit",
            9500,
            dict(eitc_eligible=True, num_eitc_children=0),
        ),
        (
            "federal_earned_income_credit",
            15000,
            dict(eitc_eligible=True, num_eitc_children=1),
        ),
        (
            "federal_earned_income_credit",
            20000,
            dict(eitc_eligible=True, num_eitc_children=2),
        ),
        (
            "federal_earned_income_credit",
            20000,
            dict(eitc_eligible=True, num_eitc_children=3),
        ),
        (
            "federal_child_tax_credit",
            80000,
            dict(num_dependents=1, num_ctc_dependents=1),
        ),
        (
            "federal_qbi_deduction",
            90000,
            dict(self_employment_income=50000, qbi_is_sstb=True),
        ),
        # Form 6251 line 5 runs out at 500000 + 90100 / 0.5 AMTI.
        ("federal_amt", 480200, dict(incentive_stock_option_gains=200000)),
    ],
)
def test_peak_and_below(output, income, facts):
    """Structural round trips at a peak or plateau and immediately below."""
    facts["year"] = 2026
    peak = getattr(tf.evaluate_return(w2_income=income, **facts), output)
    assert peak > 0
    for target in (peak, peak - 1):
        reply = tf.solve_for_income(
            target, output=output, with_assumptions=True, on_step="closer", **facts
        )
        assert len(reply.sampled) <= 128
        assert (
            getattr(tf.evaluate_return(w2_income=reply.value, **facts), output)
            == reply.output_value
        )
        if reply.step:
            assert target != peak
            assert (
                min(x[1] for x in reply.step) < target < max(x[1] for x in reply.step)
            )
        else:
            assert reply.output_value == pytest.approx(target, abs=1e-6)


def test_childless_credit_skipped_target():
    """Refine the sampled peak before looking for adjacent cents."""
    facts = dict(
        year=2026,
        output="federal_earned_income_credit",
        eitc_eligible=True,
        num_eitc_children=0,
    )
    with pytest.raises(tf.GraphSolverError) as caught:
        tf.solve_for_income(650, **facts)
    assert caught.value.code == "bracket_exhausted"
    left, right = caught.value.details["neighbours"]
    assert right["input"] - left["input"] == pytest.approx(0.01)
    assert left["output"] < 650 < right["output"]


@pytest.mark.parametrize(
    "axis", ["collectibles_gain", "unrecaptured_section_1250_gain"]
)
def test_loss_has_a_singleton_special_gain_domain(axis):
    """A net long-term loss still permits a zero special component."""
    facts = dict(year=2026, w2_income=50000, long_term_capital_gains=-1000)
    target = tf.evaluate_return(**facts).total_tax
    reply = tf.solve_for_income(target, for_input=axis, with_assumptions=True, **facts)
    assert reply.hit and reply.value == 0
    with pytest.raises(tf.GraphSolverError) as caught:
        tf.solve_for_income(target + 1, for_input=axis, **facts)
    assert caught.value.code == "no_bracket"
    assert caught.value.details["sampled"] == (0.0,)


@pytest.mark.parametrize(("owner", "other"), [("filer", "spouse"), ("spouse", "filer")])
def test_other_owner_cannot_be_inferred(owner, other):
    """Changing one owner leaves the other missing at every trial."""
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        tf.solve_for_income(
            10000,
            year=2026,
            w2_income=50000,
            filing_status="Married/Joint",
            for_input=owner + "_self_employment_income",
        )
    assert caught.value.identifier == other + "_self_employment_income"
    assert caught.value.details["sampled"] == [0]


def test_missing_separation_answer_in_credit_search():
    """Name the first unanswered question on a separated-parent return."""
    with pytest.raises(tf.UnsupportedReturnError) as caught:
        tf.solve_for_income(
            500,
            year=2026,
            filing_status="Married/Sep",
            eitc_eligible=True,
            num_eitc_children=1,
            output="federal_earned_income_credit",
        )
    assert caught.value.identifier == "apart_last_six_months"


@pytest.mark.parametrize("gross", ["ira_distributions", "pensions"])
@pytest.mark.parametrize("amount", [0, 20_000])
def test_distribution_solve_at_full_taxability(gross, amount):
    """Structural round trip at the lower gross and upper taxable bounds."""
    taxable = "taxable_" + gross
    case = dict(year=2026, w2_income=50_000, **{gross: amount, taxable: amount})
    target = tf.evaluate_return(**case).federal_adjusted_gross_income
    for axis in (gross, taxable):
        args = case | {axis: 0 if axis == taxable else amount}
        solved = tf.solve_for_income(
            target, for_input=axis, output=AGI, with_assumptions=True, **args
        )
        assert solved.hit and solved.value == amount
        assert (
            tf.evaluate_return(
                **(args | {axis: solved.value})
            ).federal_adjusted_gross_income
            == target
        )
