"""Private planning conventions and exact decision checks, separate from filed values."""

from dataclasses import replace
from decimal import Decimal

import pytest
from hypothesis import given
from hypothesis import strategies as st

from tenforty import UnsupportedReturnError, marginal_rate, marginal_rates
from tests import active_business_2026_test as business
from tests import family_credits_2026_test as family
from tests import gains_2026_test as gains
from tests.development_runner import DevelopmentRefusalError, load_development_year
from tests.fixtures.development_preparation import result_2026
from tests.fixtures.development_rates import marginal_rate_2026, marginal_rates_2026
from tests.fixtures.ordinary_lines_2026 import ordinary_request

pytestmark = pytest.mark.requires_graph


@pytest.fixture(scope="module")
def loaded():
    """Authenticate the development graph once for all directions."""
    return load_development_year(2026)


def _wages(loaded, wages, status="S"):
    return ordinary_request(loaded, dict(status=status, W=str(wages)))


@given(wages=st.integers(130001, 149999))
def test_smooth_segment(loaded, wages):
    """Single, inside the same computed bracket throughout the $2 interval."""

    def tax(w):
        facts, args = _wages(loaded, w)
        return result_2026(loaded, facts, **args).total_tax

    facts, args = _wages(loaded, wages)
    actual = marginal_rate_2026(loaded, facts, **args)
    # The two exact values round once to binary64, both below 2**16.
    assert actual == pytest.approx(
        (tax(wages + 1) - tax(wages - 1)) / 2, rel=0, abs=2**-36
    )


@pytest.mark.parametrize(
    "year,standard,edge", [(2025, 15750, 48450), (2026, 16100, 50400)]
)
def test_paired_table_convention(loaded, year, standard, edge):
    """Published row midpoint slopes on each side of the Single 12/22% boundary.

    https://www.irs.gov/pub/irs-drop/rp-24-40.pdf and
    https://www.irs.gov/pub/irs-drop/rp-25-32.pdf, section 4.01 Table 3.
    Each boundary starts a $50 row. Check increasing wages and decreasing
    taxable income via an extra dollar of vehicle interest.
    """
    wage = standard + edge
    if year == 2025:
        args = dict(year=year, w2_income=wage)
        rates = marginal_rates(**args)
        one = marginal_rate(**args)
    else:
        facts, args = _wages(loaded, wage)
        rates = marginal_rates_2026(loaded, facts, **args)
        one = marginal_rate_2026(loaded, facts, **args)
    assert one == rates["w2_income"] == pytest.approx(0.22)
    assert rates["vehicle_loan_interest"] == pytest.approx(-0.12)


@pytest.mark.parametrize("year", [2025, 2026])
def test_composed_wage_at_medicare_threshold(loaded, year):
    """Both years use the increasing side. Compare planning conventions only."""

    def rate(w):
        if year == 2025:
            return marginal_rate(year=year, w2_income=w)
        facts, args = _wages(loaded, w)
        return marginal_rate_2026(loaded, facts, **args)

    assert rate(199999) < rate(200000) == rate(200001)


@pytest.mark.parametrize(
    "wage,profit",
    [("43223.17", "45565.11"), ("39925.91", "50000"), ("36628.65", "54434.89")],
)
def test_subcent_family(loaded, wage, profit):
    """#680. Single table row at 60,000 and ±2 billionths, both midpoints in 22%."""
    facts, args = business._sole_business(loaded, "S", wage, profit)
    args["vehicle_loan_interest"] = 1000
    rates = marginal_rates_2026(loaded, facts, **args)
    if rates["w2_income"] is None:
        with pytest.raises(DevelopmentRefusalError, match="NodeId") as refused:
            marginal_rate_2026(loaded, facts, **args)
        assert (refused.value.stage, refused.value.field) == ("rate", "w2_income")
        assert rates["incentive_stock_option_gains"] == 0
    else:
        assert rates["w2_income"] == pytest.approx(0.22)
    result_2026(loaded, facts, **args)


def test_exact_gain_tie_refuses_only_affected_axes(loaded):
    """#674. Decimal cancellation at the worksheet's ordinary Tax Table edge."""
    facts, args = business.phase_in_request(
        loaded,
        dict(
            status="S",
            W="50.91",
            filer_box5="50.91",
            F=40000,
            B="",
            mode="Standard",
            F_class="nonSSTB",
            O="123.45",
            QD="123.45",
            ST=0,
            LT=0,
            X=0,
            I=0,
            T=0,
        ),
    )
    with pytest.raises(DevelopmentRefusalError, match="NodeId") as exc:
        marginal_rate_2026(loaded, facts, **args)
    assert exc.value.field == "w2_income"
    rates = marginal_rates_2026(loaded, facts, **args)
    assert rates["w2_income"] is None
    assert rates["incentive_stock_option_gains"] == 0
    assert (
        marginal_rate_2026(
            loaded, facts, output="federal_adjusted_gross_income", **args
        )
        == 1
    )


@pytest.mark.parametrize(
    "status,wage,div,loss,gain",
    [
        ("H", 90350, "6085.53", "-10685.35", "317480.23"),
        ("M", 65550, "15438.84", "-9677.90", "323229.22"),
    ],
)
def test_large_gain_edge(loaded, status, wage, div, loss, gain):
    """#674. Increasing wages at the 0% ceiling follows the same branch as one cent above."""

    def rate(w):
        facts, args = gains._request(
            loaded,
            dict(status=status, W=w, O=div, QD=div, ST=loss, LT=gain, C=0, U=0, X=0),
        )
        return marginal_rate_2026(loaded, facts, **args)

    assert rate(wage) == rate(Decimal(wage) + Decimal("0.01"))


def test_income_limit_switch_and_owner_axes(loaded):
    """A minimum switch changes the value by a jump, never a per-cent rate."""
    values = []
    for profit in ("1076.01", "1076.02"):
        facts, args = business._sole_business(loaded, "S", 60000, profit)
        values.append(result_2026(loaded, facts, **args).total_tax)
        assert (
            0
            < marginal_rate_2026(loaded, facts, wrt="self_employment_income", **args)
            < 1
        )
    assert values[1] < values[0]
    facts, args = business._sole_business(loaded, "J", 60000, 10000)
    rates = marginal_rates_2026(loaded, facts, **args)
    assert "filer_self_employment_income" in rates
    for key in ("spouse_self_employment_income", "self_employment_income"):
        assert key not in rates
        with pytest.raises(DevelopmentRefusalError, match="axis"):
            marginal_rate_2026(loaded, facts, wrt=key, **args)


def test_child_credit_step_and_eic(loaded):
    """Do not turn an actual credit jump into a planning rate."""
    allowed = []
    for row in family.CHILDREN:
        if row["status"] == "S" and row["in_W"] in ("200000.00", "200000.01"):
            facts, args = family._request(loaded, row)
            allowed.append(result_2026(loaded, facts, **args).federal_child_tax_credit)
            assert (
                marginal_rate_2026(
                    loaded, facts, output="federal_child_tax_credit", **args
                )
                == 0
            )
    assert len(allowed) == 2 and allowed[0] > allowed[1]
    row = next(r for r in family.CHILDREN if r["case_id"] == "A-S-20k-c5")
    facts, args = family._request(loaded, row)
    assert (
        marginal_rate_2026(loaded, facts, output="federal_earned_income_credit", **args)
        == 0
    )


def test_auto_tie(loaded):
    """An extra dollar of deductions selects Schedule A at an exact tie."""
    facts, args = gains._request(
        loaded,
        dict(
            status="S",
            W=140000,
            O=0,
            QD=0,
            ST=0,
            LT=0,
            C=0,
            U=0,
            X=0,
            election="Auto",
            R=0,
            A=0,
        ),
    )
    args.update(federal_itemized=None, state_and_local_taxes=16100)
    key = "state_and_local_taxes"
    rate = marginal_rate_2026(loaded, facts, wrt=key, **args)
    more = args | {key: 16101}
    assert rate < 0
    assert rate == marginal_rate_2026(loaded, facts, wrt=key, **more)
    # Taxable income alone has no planning table. Its finite forward
    # fallback cannot certify the infinitesimal increasing branch.
    with pytest.raises(DevelopmentRefusalError, match="forward difference"):
        marginal_rate_2026(
            loaded, facts, output="federal_taxable_income", wrt=key, **args
        )


def test_rate_admission(loaded):
    """Unanswered living arrangements can matter for slopes at zero tax."""
    facts, args = _wages(loaded, 10000, "M")
    args["filer_65_or_older"] = True
    result_2026(loaded, facts, **args)
    for fn in (marginal_rate_2026, marginal_rates_2026):
        with pytest.raises(DevelopmentRefusalError) as caught:
            fn(loaded, facts, **args)
        assert caught.value.field == "lived_with_spouse"
        with pytest.raises(UnsupportedReturnError):
            fn(loaded, facts, **args, state="MA", allow_unvalidated=True)
        with pytest.raises(DevelopmentRefusalError, match="year"):
            fn(loaded, facts, **(args | dict(year=2025)))


@pytest.mark.parametrize("ordinary,qualified", [(2000, 1000), (1000, 1000), (0, 1000)])
def test_dividend_fanout(loaded, ordinary, qualified):
    """One extra dollar of qualified dividends can also raise the total."""
    facts, args = gains._request(
        loaded,
        dict(status="S", W=140000, O=ordinary, QD=qualified, ST=0, LT=0, C=0, U=0, X=0),
    )
    output = "federal_adjusted_gross_income"
    rates = marginal_rates_2026(loaded, facts, output=output, **args)
    assert rates["qualified_dividends"] == int(qualified >= ordinary)
    assert rates["ordinary_dividends"] == int(ordinary >= qualified)


def test_covered_wage_and_signed_other_directions(loaded):
    """Changing wages reduces SE tax while the wage base constrains line 10."""
    facts, args = business._sole_business(loaded, "S", 180000, 10000)
    assert marginal_rate_2026(loaded, facts, output="federal_se_tax", **args) < 0
    facts, args = _wages(loaded, 150000)
    facts = replace(
        facts, confirmations=dict(facts.confirmations, SignedLine9Verified=True)
    )
    args["schedule_1_income"] = -3000
    assert (
        marginal_rate_2026(
            loaded,
            facts,
            output="federal_adjusted_gross_income",
            wrt="schedule_1_income",
            **args,
        )
        == 1
    )


def test_missing_record_refuses_even_when_float_slope_is_available(loaded, monkeypatch):
    """A new decision, a missing stage or a changed tie must all fail closed."""
    from tests.fixtures import development_rates

    original = development_rates._checked_rate

    class MoreDecisions:
        def __init__(self, runtime):
            self.runtime = runtime

        def _decision_trace(self, *args):
            trace = self.runtime._decision_trace(*args)
            return trace | {max(trace) + 1: {"planning": ("future", "eq", "left")}}

    def check(exact, *args):
        return original(MoreDecisions(exact), *args)

    facts, args = _wages(loaded, 140000)
    monkeypatch.setattr(development_rates, "_checked_rate", check)
    with pytest.raises(DevelopmentRefusalError, match="NodeId"):
        marginal_rate_2026(loaded, facts, **args)
