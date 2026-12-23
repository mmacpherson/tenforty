"""Warn where a planning axis immediately needs an extra state fact."""

import warnings

import pytest

import tenforty as tf

pytestmark = pytest.mark.requires_graph


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("state", "axis", "fact"),
    [
        ("CA", "schedule_1_income", "taxable_other_income"),
        ("CA", "tax_exempt_interest", "taxable_exempt_interest"),
        ("CA", "incentive_stock_option_gains", "alternative_minimum_tax"),
        ("OH", "rental_income", "other_business_income"),
        ("NJ", "state_and_local_taxes", "property_tax_deduction"),
    ],
)
def test_qualified_slope_at_missing_fact_boundary(year, state, axis, fact):
    """The named field must correspond to a real preflight refusal on the right."""
    args = dict(year=year, state=state, w2_income=60000, eitc_eligible=False)
    with pytest.raises(tf.UnsupportedInputError) as exc:
        tf.evaluate_return(**args, **{axis: 0.01})
    assert exc.value.code == "required_fact"
    with pytest.warns(tf.MarginalFactWarning, match=axis) as caught:
        scalar = tf.marginal_rate(**args, wrt=axis)
    assert len(caught) == 1
    assert fact in str(caught[0].message)
    with pytest.warns(tf.MarginalFactWarning, match=axis) as vector:
        rates = tf.marginal_rates(**args)
    assert len(vector) == 1
    assert fact in str(vector[0].message)
    assert rates[axis] == pytest.approx(scalar)


@pytest.mark.parametrize(
    "axis", ["schedule_1_income", "us_schedule_1_L8z_other_income"]
)
def test_explicit_zero_and_unrelated_axes(axis):
    """A prepared zero answers the question even when the federal input is zero."""
    args = dict(year=2025, state="CA", w2_income=60000)
    with pytest.warns(tf.MarginalFactWarning, match="taxable_other_income"):
        tf.marginal_rate(**args, wrt=axis)
    with warnings.catch_warnings():
        warnings.simplefilter("error", tf.MarginalFactWarning)
        tf.marginal_rate(**args, wrt="w2_income")
        tf.marginal_rate(
            **args, wrt=axis, state_facts=tf.state_facts.CA(taxable_other_income=0)
        )
        tf.marginal_rates(year=2025, w2_income=60000)
        tf.marginal_rate(
            year=2025,
            state="VA",
            w2_income=60000,
            standard_or_itemized="Standard",
            wrt="state_and_local_taxes",
            eitc_eligible=False,
        )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "state", "AZ CA IL IN MA ME MI MS NC NJ NY OH OR PA VA".split()
)
def test_state_vector_qualifies_both_federal_aggregates(year, state):
    """Check the common pair across every admitted income-tax state."""
    args = dict(year=year, state=state, w2_income=60000, eitc_eligible=False)
    if state == "IN":
        args["state_facts"] = tf.state_facts.IN(county_code=49)
    with pytest.warns(tf.MarginalFactWarning) as vector:
        tf.marginal_rates(**args)
    assert len(vector) == 1
    message = str(vector[0].message)
    assert "tax_exempt_interest needs taxable_exempt_interest" in message
    assert "schedule_1_income needs taxable_other_income" in message
