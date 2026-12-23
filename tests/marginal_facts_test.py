"""Withhold rates where a planning axis immediately needs an extra state fact."""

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
def test_unavailable_slope_at_missing_fact_boundary(year, state, axis, fact):
    """The named field must correspond to a real preflight refusal on the right."""
    args = dict(year=year, state=state, w2_income=60000, eitc_eligible=False)
    with pytest.raises(tf.UnsupportedInputError) as exc:
        tf.evaluate_return(**args, **{axis: 0.01})
    assert exc.value.code == "required_fact"
    with pytest.raises(tf.UnsupportedInputError) as scalar:
        tf.marginal_rate(**args, wrt=axis)
    assert scalar.value.code == "required_fact"
    assert scalar.value.identifier == exc.value.identifier
    assert scalar.value.details == exc.value.details
    assert fact in str(scalar.value)
    rates = tf.marginal_rates(**args)
    assert rates[axis] is None
    assert rates["w2_income"] == pytest.approx(tf.marginal_rate(**args))
    assert tf.marginal_rates(**args, output="state_total_tax")[axis] is None
    federal = dict(**args, output="federal_total_tax")
    assert tf.marginal_rates(**federal)[axis] == pytest.approx(
        tf.marginal_rate(**federal, wrt=axis)
    )


@pytest.mark.parametrize(
    "axis", ["schedule_1_income", "us_schedule_1_L8z_other_income"]
)
def test_explicit_zero_and_unrelated_axes(axis):
    """A prepared zero answers the question even when the federal input is zero."""
    args = dict(year=2025, state="CA", w2_income=60000)
    with pytest.raises(tf.UnsupportedInputError, match="taxable_other_income"):
        tf.marginal_rate(**args, wrt=axis)
    supplied = dict(**args, state_facts=tf.state_facts.CA(taxable_other_income=0))
    rates = tf.marginal_rates(**supplied)
    assert rates["schedule_1_income"] == pytest.approx(
        tf.marginal_rate(**supplied, wrt="schedule_1_income")
    )
    assert tf.marginal_rate(**supplied, wrt=axis) == pytest.approx(
        tf.marginal_rate(**supplied, wrt=axis, output="federal_total_tax")
        + tf.marginal_rate(**supplied, wrt=axis, output="state_total_tax")
    )
    assert rates["tax_exempt_interest"] is None
    assert all(
        r is not None for r in tf.marginal_rates(year=2025, w2_income=60000).values()
    )


def test_standard_election_skips_itemized_requirements():
    """An explicit standard deduction keeps the itemized trigger inactive."""
    args = dict(
        year=2025,
        state="VA",
        w2_income=60000,
        standard_or_itemized="Standard",
        eitc_eligible=False,
    )
    assert tf.marginal_rates(**args)["state_and_local_taxes"] == pytest.approx(
        tf.marginal_rate(**args, wrt="state_and_local_taxes")
    )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "state", "AZ CA IL IN MA ME MI MS NC NJ NY OH OR PA VA".split()
)
def test_state_vector_withholds_both_federal_aggregates(year, state):
    """Check the common pair across every admitted income-tax state."""
    args = dict(year=year, state=state, w2_income=60000, eitc_eligible=False)
    if state == "IN":
        args["state_facts"] = tf.state_facts.IN(county_code=49)
    rates = tf.marginal_rates(**args)
    assert rates["tax_exempt_interest"] is None
    assert rates["schedule_1_income"] is None
    assert rates["w2_income"] == pytest.approx(tf.marginal_rate(**args))
