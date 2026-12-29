"""Private planning conventions and exact decision checks, separate from filed values."""

from dataclasses import replace
from decimal import Decimal

import pytest
from hypothesis import given
from hypothesis import strategies as st

from tenforty import UnsupportedReturnError, marginal_rate, marginal_rates
from tests import active_business_2026_test as business
from tests import credit_order_2026_test as credit
from tests import family_credits_2026_test as family
from tests import gains_2026_test as gains
from tests import mixed_business_2026_test as mixed
from tests.development_runner import DevelopmentRefusalError, load_development_year
from tests.fixtures.development_preparation import result_2026
from tests.fixtures.development_rates import (
    diagnose_rate_2026,
    marginal_rate_2026,
    marginal_rates_2026,
)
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
    assert rates["w2_income"] == marginal_rate_2026(loaded, facts, **args) == 0.22
    assert rates["incentive_stock_option_gains"] == 0
    result_2026(loaded, facts, **args)


def test_quantizer_at_exact_row(loaded):
    """#680 shifted down $12,000 to the $48,000 row. Both midpoints are in 12%."""
    facts, args = business._sole_business(loaded, "S", "27925.91", "50000")
    args["vehicle_loan_interest"] = 1000
    check = diagnose_rate_2026(loaded, facts, **args)
    assert check.differences
    assert check.exact == marginal_rate_2026(loaded, facts, **args) == 0.12
    assert check.floating == pytest.approx(check.exact)


@pytest.mark.parametrize("div,special", [("123.45", 0), ("0.01", 0), ("123.45", 40)])
def test_exact_gain_ties(loaded, div, special):
    """#674. Q12 and Q17 are zero throughout the 0% band, including their ties.

    Moving $50 from wages and adding $40 of collectibles keeps D21 at 16,900.
    The 20% QBI income limit leaves 80% of each wage dollar in the 12% band.
    See active-business-2026/evidence.md and Rev. Proc. 2025-32 §4.01 Table 3.
    """
    wage = "0.91" if special else "50.91"
    facts, args = business.phase_in_request(
        loaded,
        dict(
            status="S",
            W=wage,
            filer_box5=wage,
            F=40000,
            B="",
            mode="Standard",
            F_class="nonSSTB",
            O=div,
            QD=div,
            ST=0,
            LT=special,
            X=0,
            I=0,
            T=0,
        ),
    )
    args["collectibles_gain"] = special
    check = diagnose_rate_2026(loaded, facts, **args)
    assert check.differences
    rates = marginal_rates_2026(loaded, facts, **args)
    assert (
        check.exact
        == rates["w2_income"]
        == marginal_rate_2026(loaded, facts, **args)
        == 96 / 1000
    )
    assert check.floating == pytest.approx(check.exact)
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
    assert (
        marginal_rate_2026(
            loaded, facts, output="federal_taxable_income", wrt=key, **args
        )
        == -1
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


@pytest.mark.parametrize("iso", [False, True])
def test_separate_schedule_r_stop(loaded, iso):
    """Independent planning slopes at AGI 12,500, from credit-order-2026/evidence.md.

    Schedule R lines 19-22 stop. An extra wage dollar reduces line 19 by
    0.50, so the zero arm of max(0, line 19) stays active. The QBI income
    limit leaves 80 cents taxable. The $9,200 row uses 10% at its midpoint
    (https://www.irs.gov/pub/irs-drop/rp-25-32.pdf §4.01 Table 4).
    With ISO, AMT governs at 28% above $122,250 on Form 6251 line 7
    (https://www.irs.gov/pub/irs-pdf/f6251.pdf). The 15% elderly credit
    on the other side would add 0.15 times 0.50 to the wage slope.
    """
    key = "C-M-MIX-X200000-apart" if iso else "C-M-MIX-W1000.06-apart"
    row = next(r for r in credit.ROWS if r["case_id"] == key)
    facts, args = credit._request(loaded, row)
    check = diagnose_rate_2026(loaded, facts, **args)
    assert check.differences
    expected = 80 * (28 if iso else 10) / 10000
    assert check.exact == marginal_rate_2026(loaded, facts, **args) == expected
    assert marginal_rates_2026(loaded, facts, **args)["w2_income"] == expected
    assert check.floating == pytest.approx(expected + 0.075)
    if iso:
        base = result_2026(loaded, facts, **args).total_tax
        for step in (Decimal("0.01"), Decimal("0.02")):
            wage = args["w2_income"] + step
            more = replace(facts, owners=replace(facts.owners, primary_box5=wage))
            moved = result_2026(loaded, more, **(args | {"w2_income": wage})).total_tax
            # Two final binary64 conversions below 2**16, divided by the step.
            assert (moved - base) / float(step) == pytest.approx(
                expected, rel=0, abs=2**-36 / float(step)
            )


@pytest.mark.parametrize(
    "row",
    [r for r in mixed.ROWS if r["id"].endswith("-limit-at")],
    ids=lambda r: r["id"],
)
def test_qbi_minimum_chooses_lower_increasing_slope(loaded, row):
    """Form 8995 line 15, mixed-business-2026 group 3a.

    At equality the constants cancel. Interest raises the taxable limit
    by 1/5 per dollar and leaves the component fixed, so the smaller
    increasing slope is zero. On the left the limit still binds.
    """
    facts, args = mixed._request(loaded, row)
    axis = "taxable_interest"
    options = dict(wrt=axis, output="federal_qbi_deduction")
    check = diagnose_rate_2026(loaded, facts, **args, **options)
    assert check.differences
    assert check.exact == check.floating == 0
    assert marginal_rate_2026(loaded, facts, **args, **options) == 0
    assert (
        marginal_rates_2026(loaded, facts, output=options["output"], **args)[axis] == 0
    )

    def deduction(offset):
        moved = args | {axis: args[axis] + offset}
        return result_2026(loaded, facts, **moved).federal_qbi_deduction

    for step in (Decimal("0.01"), Decimal("0.02")):
        assert deduction(step) == deduction(0)
        # Two final binary64 views below 2**12.
        assert (deduction(0) - deduction(-step)) / float(step) == pytest.approx(
            1 / 5, rel=0, abs=2**-40 / float(step)
        )


def test_float_diagnostics_are_optional(loaded, monkeypatch):
    """A private rate needs only the exact runtime."""
    from tenforty import graphlib

    def unavailable(*args):
        raise AssertionError("Unexpected float runtime")

    facts, args = _wages(loaded, 140000)
    monkeypatch.setattr(graphlib, "Runtime", unavailable)
    assert (
        marginal_rate_2026(loaded, facts, **args)
        == marginal_rates_2026(loaded, facts, **args)["w2_income"]
    )


def test_released_2025_diagnostic():
    """Increasing wages at the top of the Single 0% gain band.

    Rev. Proc. 2024-40 §§4.01, 4.03. Ordinary taxable income is 48,350,
    still in the 12% bracket. More wages displace no 0% gains to the right.
    A left-side calculation also charges 15% on displaced gains.
    """
    from tenforty.backends.graph import GraphBackend, _input_runtime
    from tenforty.models import TaxReturnInput

    args = dict(
        year=2025,
        w2_income=64100,
        ordinary_dividends=465.02,
        qualified_dividends=465.02,
        long_term_capital_gains=42987.34,
    )
    request = TaxReturnInput(**args)
    exact = _input_runtime(request, exact=True)[0]
    axes = GraphBackend()._input_nodes(request, "w2_income")
    assert exact._planning_rate(["us_1040_L24_total_tax"], axes) == 0.12
    assert marginal_rate(**args) == 0.12
    raw = _input_runtime(request, exact=False)[0]
    assert raw.gradient_multi_output(["us_1040_L24_total_tax"], axes) == pytest.approx(
        0.12 + 0.15
    )


def test_positive_gain_inside_fifteen_percent_band(loaded):
    """Worksheet lines 12 and 16 equal the gain throughout the interval.

    No zero-rate room and ample 15% room leave both gains slopes zero.
    Ordinary income 63,900 stays in the 22% band (Rev. Proc. 2025-32
    sections 4.01 Table 3 and 4.03).
    """
    facts, args = gains._request(
        loaded,
        dict(
            status="S",
            W=80000,
            O="123.45",
            QD="123.45",
            ST=0,
            LT="10000.07",
            C=0,
            U=0,
            X=0,
        ),
    )
    check = diagnose_rate_2026(loaded, facts, **args)
    assert check.differences
    assert check.exact == marginal_rate_2026(loaded, facts, **args) == 0.22
    assert check.floating == pytest.approx(check.exact)


def test_direction_failure_is_local(loaded, monkeypatch):
    """Only the failing direction is unavailable in a multi-axis response."""
    from tests.fixtures import development_rates

    original = development_rates._point

    class Limited:
        def __init__(self, runtime):
            self.runtime = runtime

        def _planning_rate(self, outputs, seeds):
            if len(seeds) > 1:
                raise ValueError("work limit")
            return self.runtime._planning_rate(outputs, seeds)

    def limited(*args):
        prepared, exact, outputs, axes = original(*args)
        return prepared, Limited(exact), outputs, axes

    monkeypatch.setattr(development_rates, "_point", limited)
    facts, args = _wages(loaded, 140000)
    with pytest.raises(DevelopmentRefusalError, match="work limit") as err:
        marginal_rate_2026(loaded, facts, **args)
    assert (err.value.stage, err.value.field) == ("rate", "w2_income")
    rates = marginal_rates_2026(loaded, facts, **args)
    assert rates["w2_income"] is None
    assert rates["taxable_interest"] == marginal_rate_2026(
        loaded, facts, wrt="taxable_interest", **args
    )
