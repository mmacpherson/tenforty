"""Structural rate checks on the same arguments admitted for values."""

import pytest

from tenforty import UnsupportedReturnError, marginal_rates
from tenforty import evaluate_return as project_2026
from tenforty import marginal_rate as projected_marginal_rate
from tenforty import marginal_rates as projected_marginal_rates

pytestmark = pytest.mark.requires_graph

JOINT = "Married/Joint"
SPLIT = dict(
    filing_status=JOINT,
    w2_income=180000,
    filer_social_security_wages=175000,
    spouse_social_security_wages=5000,
    filer_self_employment_income=30000,
    spouse_self_employment_income=40000,
)


@pytest.mark.parametrize(
    ("inputs", "axes"),
    [
        (
            dict(
                w2_income=140000,
                taxable_interest=100,
                ordinary_dividends=5000,
                qualified_dividends=2000,
                long_term_capital_gains=3400,
                schedule_1_income=-1000,
                qualified_tips=1000,
            ),
            (
                "w2_income",
                "taxable_interest",
                "ordinary_dividends",
                "qualified_dividends",
                "long_term_capital_gains",
                "schedule_1_income",
                "qualified_tips",
            ),
        ),
        (
            dict(w2_income=180000, self_employment_income=25000),
            ("w2_income", "self_employment_income"),
        ),
        (
            dict(w2_income=185000, self_employment_income=25000),
            ("w2_income", "self_employment_income"),
        ),
        (
            dict(filing_status=JOINT, w2_income=180000, self_employment_income=25000),
            ("w2_income", "self_employment_income"),
        ),
        (SPLIT, tuple(k for k in SPLIT if k != "filing_status")),
        (
            dict(
                w2_income=215000,
                self_employment_income=25000,
                qbi_w2_wages=500,
                qbi_ubia=15000,
                qbi_is_sstb=False,
            ),
            ("qbi_w2_wages", "qbi_ubia"),
        ),
        (
            dict(
                w2_income=145000,
                pensions=9000,
                taxable_pensions=7000,
                social_security_benefits=6000,
            ),
            ("pensions", "taxable_pensions", "social_security_benefits"),
        ),
    ],
)
def test_scalar_and_multi_match_smooth_value_changes(inputs, axes):
    """Compare planning tangents with symmetric differences away from steps."""
    rates = projected_marginal_rates(2026, **inputs)
    for axis in axes:
        rate = projected_marginal_rate(2026, **inputs, wrt=axis)
        assert rate == rates[axis]
        lower, upper = (
            project_2026(2026, **(inputs | {axis: inputs[axis] + delta})).total_tax
            for delta in (-1, 1)
        )
        # Two final binary64 tax amounts below 2**17, divided by $2.
        assert rate == pytest.approx((upper - lower) / 2, abs=2**-35, rel=0)


def test_exact_gain_tie():
    """Rev. Proc. 2025-32 §§4.01 and 4.03. See projection-results-2026.md."""
    inputs = dict(
        w2_income=65550,
        ordinary_dividends=465.02,
        qualified_dividends=465.02,
        long_term_capital_gains=42987.34,
    )
    assert (
        projected_marginal_rate(2026, **inputs)
        == projected_marginal_rates(2026, **inputs)["w2_income"]
        == 0.12
    )


def test_scalar_axis_names_and_output_units():
    """Use released axis names and express tax rates as fractions."""
    inputs = dict(w2_income=140000)
    assert set(projected_marginal_rates(2026, **inputs)) == set(
        marginal_rates(year=2025, **inputs)
    )
    assert (
        projected_marginal_rate(2026, **inputs, output="federal_adjusted_gross_income")
        == 1
    )
    assert projected_marginal_rate(
        2026, **inputs, output="federal_total_tax"
    ) == projected_marginal_rate(2026, **inputs)


def test_eic_rate_requires_a_determined_credit():
    """A barred credit is constant. An unknown credit has no projected rate."""
    inputs = dict(year=2026, output="federal_earned_income_credit", w2_income=12000)
    for f in (projected_marginal_rate, projected_marginal_rates):
        with pytest.raises(UnsupportedReturnError) as error:
            f(**inputs)
        assert error.value.identifier == "eitc_eligible"
    for eligible in (False, True):
        args = inputs | dict(eitc_eligible=eligible, num_eitc_children=1)
        scalar = projected_marginal_rate(**args)
        assert scalar == projected_marginal_rates(**args)["w2_income"]
        if not eligible:
            assert scalar == 0


@pytest.mark.parametrize(
    ("inputs", "axis"),
    [
        (dict(w2_income=140000), "self_employment_income"),
        (
            dict(
                filing_status=JOINT,
                filer_self_employment_income=30000,
                spouse_self_employment_income=40000,
            ),
            "w2_income",
        ),
        (dict(filing_status="Married/Sep"), "social_security_benefits"),
        (dict(w2_income=1000, qualified_tips=1000), "qualified_overtime"),
        (dict(filer_claimable_as_dependent=True), "incentive_stock_option_gains"),
        (SPLIT, "qbi_ubia"),
    ],
)
def test_unavailable_direction(inputs, axis):
    """A missing direction gives a named refusal and an empty multi-axis entry."""
    assert projected_marginal_rates(2026, **inputs)[axis] is None
    with pytest.raises(UnsupportedReturnError) as error:
        projected_marginal_rate(2026, **inputs, wrt=axis)
    expected = {
        "w2_income": "filer_social_security_wages",
        "social_security_benefits": "lived_with_spouse",
    }.get(axis, axis)
    assert (error.value.details["stage"], error.value.identifier) == ("rate", expected)


def test_rate_admission_matches_value():
    """The value and rate paths require the same business facts."""
    for f in (project_2026, projected_marginal_rate, projected_marginal_rates):
        with pytest.raises(UnsupportedReturnError) as error:
            f(2026, w2_income=250000, self_employment_income=30000)
        assert error.value.identifier == "qbi_is_sstb"
    inputs = dict(w2_income=50000, self_employment_income=1500)
    assert "federal.form_8995.line_16.material_participation" in {
        a.id for a in project_2026(2026, **inputs).assumptions
    }
    axis = "self_employment_income"
    rate = projected_marginal_rate(2026, **inputs, wrt=axis)
    assert projected_marginal_rates(2026, **inputs)[axis] == rate


def test_long_loss_only_blocks_the_special_components():
    """A net loss is signed. Only the special gain components need positive room."""
    inputs = dict(w2_income=140000, long_term_capital_gains=-1000)
    rates = projected_marginal_rates(2026, **inputs)
    assert rates["w2_income"] == projected_marginal_rate(2026, **inputs)
    assert rates["long_term_capital_gains"] == rates["w2_income"]
    assert rates["collectibles_gain"] is rates["unrecaptured_section_1250_gain"] is None


@pytest.mark.parametrize("gross", ["ira_distributions", "pensions"])
@pytest.mark.parametrize("amount", [None, 0, 20_000])
def test_distribution_rate_at_full_taxability(gross, amount):
    """Structural check against the same taxable dollar with spare gross room."""
    taxable = "taxable_" + gross
    other = "pensions" if gross == "ira_distributions" else "ira_distributions"
    case = dict(year=2026, filer_65_or_older=True, social_security_benefits=30_000)
    case.update(
        {other: 60_000, "taxable_" + other: 60_000, gross: amount or 0, taxable: amount}
    )
    inside = case | {gross: (amount or 0) + 1, taxable: amount or 0}
    rates = projected_marginal_rates(**case, with_assumptions=True).rates
    for axis in (gross, taxable):
        point = projected_marginal_rate(**case, wrt=axis, with_assumptions=True)
        adjacent = projected_marginal_rate(**inside, wrt=axis, with_assumptions=True)
        assert rates[axis] == point.rate == adjacent.rate
    assert rates[taxable] > rates[gross] == 0


@pytest.mark.parametrize("gross", ["ira_distributions", "pensions"])
def test_first_taxable_distribution_records_worksheet(gross):
    """The rate reaches the distribution worksheet even with no current payments."""
    result = projected_marginal_rate(
        2026, wrt="taxable_" + gross, with_assumptions=True
    )
    assert any(r.id.endswith("DistributionLines") for r in result.assumptions)
