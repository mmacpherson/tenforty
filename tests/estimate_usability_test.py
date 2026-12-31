"""Structural public API checks, including the edges of flat solve outputs."""

import math

import pytest
from pydantic import ValidationError

import tenforty as tf
from tenforty import graph_scope, state_facts
from tenforty.models import OTSState

pytestmark = pytest.mark.requires_graph


@pytest.mark.parametrize("state", ["TX", "CA"])
def test_discovery_matches_enum(state):
    """Discovery accepts the same postal codes as the evaluator."""
    assert state_facts.available(state, 2026) == ()
    for check in (graph_scope.graph_state_in_scope, graph_scope.exclusion_reasons):
        for year in (2024, 2025, 2026):
            assert check(state, year) == check(OTSState(state), year)


@pytest.mark.parametrize("year", [2024, 2025, 2026])
def test_bracket_edge(year):
    """The adjacent lower input leaves the bracket, on each year's grid."""
    args = dict(
        year=year, output="federal_tax_bracket", w2_income=90000, on_step="closer"
    )
    if year == 2026:
        args["with_assumptions"] = True
    answer = tf.solve_for_income(22, **args)
    previous = (
        round(answer.value - 0.01, 2)
        if year == 2026
        else math.nextafter(answer.value, 0)
    )
    assert answer.hit
    assert (
        tf.evaluate_return(year=year, w2_income=answer.value).federal_tax_bracket == 22
    )
    assert tf.evaluate_return(year=year, w2_income=previous).federal_tax_bracket < 22


@pytest.mark.parametrize("mode", ["zip", "cross"])
@pytest.mark.parametrize("bad,kind", [(-1, ValidationError), (100.001, ValueError)])
def test_invalid_position(mode, bad, kind):
    """Point to the invalid row even when the batch is a product."""
    with pytest.raises(kind, match="Row 1") as exc:
        tf.evaluate_returns(year=2026, mode=mode, w2_income=[100, bad])
    assert exc.value.code
    assert exc.value.details["row_index"] == 1


def test_routing_position():
    """Count every income in the previous state before the routing failure."""
    with pytest.raises(tf.UnsupportedReturnError) as exc:
        tf.evaluate_returns(
            year=2026, state=["TX", "CA"], mode="cross", w2_income=[1, 2]
        )
    assert exc.value.details["row_index"] == 2
    assert exc.value.code == "state_year_unavailable"


def test_noise_is_not_a_fractional_cent():
    """Admit binary roundoff while rejecting a genuine fraction of a cent."""
    noisy = 8333.33 * 12
    assert noisy != round(noisy, 2)
    for call in (tf.evaluate_return, tf.evaluate_returns, tf.marginal_rate):
        kw = dict(year=2026)
        if call is tf.marginal_rate:
            kw.update(with_assumptions=True)
        a, b = [call(w2_income=x, **kw) for x in (noisy, round(noisy, 2))]
        if call is tf.evaluate_returns:
            assert a["federal_total_tax"].equals(b["federal_total_tax"])
        else:
            assert a == b
        with pytest.raises(ValueError, match="whole cents") as exc:
            call(w2_income=noisy + 0.001, **kw)
        assert exc.value.code == "invalid_input"


@pytest.mark.parametrize("year", [2024, 2025, 2026])
def test_material_notices(year):
    """Screen the credit notices and reuse the household wording."""

    def notes(wages, **kw):
        r = tf.evaluate_return(year=year, w2_income=wages, **kw)
        return {record.id: record.text for record in r.assumptions}

    low = notes(10000)
    high = notes(150000)
    eic = (
        "federal.schedule_eic.undetermined"
        if year < 2026
        else "federal.form_1040.line_27a.missing_eligibility_or_count"
    )
    assert "eitc_eligible" in low[eic]
    assert eic not in high and eic not in notes(10000, eitc_eligible=False)
    key = "federal.form_1040.line_28.refundable_credit_excluded"
    assert key not in low and key not in notes(150000, num_dependents=1)
    assert key not in notes(10000, num_dependents=1, num_ctc_dependents=0)
    family = notes(32000, filing_status="Head_of_House", num_dependents=2)
    assert key in family and eic in family
    assert any("num_ctc_dependents" in t and "under 17" in t for t in family.values())
    business = notes(0, filing_status="Married/Joint", self_employment_income=300000)
    text = business["federal.schedule_se.joint_one_schedule_se"]
    assert "understated" in text and "spouse_self_employment_income" in text
    assert any("K-1" in text for text in notes(50000, schedule_1_income=10000).values())
    assert not any(
        "K-1" in text for text in notes(50000, schedule_1_income=-10000).values()
    )


@pytest.mark.parametrize("year", [2024, 2025, 2026])
@pytest.mark.parametrize("name", ["ira_distributions", "pensions"])
def test_gross_only_rate(year, name):
    """Name the taxable axis for a zero gross-only direction."""
    facts = dict(
        year=year,
        w2_income=50000,
        with_assumptions=True,
        **{name: 10000, "taxable_" + name: 10000},
    )
    point = tf.marginal_rate(wrt=name, **facts)
    vector = tf.marginal_rates(**facts)
    assert point.rate == vector.rates[name] == 0
    for result in (point, vector):
        assert any(
            "taxable_" + name in a.text and "gross" in a.text
            for a in result.assumptions
        )
