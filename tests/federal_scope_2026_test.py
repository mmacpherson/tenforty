"""Structural checks on facts shared by private federal value and rate requests."""

from collections import defaultdict
from dataclasses import replace
from datetime import date

import pytest

from tests import family_gaps_2026_test as family
from tests.development_runner import DevelopmentRefusalError, load_development_year
from tests.fixtures.development_preparation import result_2026
from tests.fixtures.development_rates import marginal_rate_2026, marginal_rates_2026
from tests.fixtures.ordinary_lines_2026 import ordinary_request
from tests.fixtures.retirement_request_2026 import retirement_request

pytestmark = pytest.mark.requires_graph


@pytest.fixture(scope="module")
def loaded():
    """Load the authenticated year once for these boundary checks."""
    return load_development_year(2026)


def _family(loaded, status, wages, **fields):
    row = defaultdict(str, in_status=status, in_W=wages, w2_p_box5=wages, **fields)
    return family._request(loaded, row)


def _retirement(loaded, wages="50000", status="S", **fields):
    row = defaultdict(
        str, in_filing_status=status, in_W=wages, in_W_filer=wages, **fields
    )
    return retirement_request(loaded, row)


def test_reported_tips_are_in_wages(loaded):
    """Form 1040 line 1a includes employee tips deducted on Schedule 1-A line 4."""
    facts, args = _family(loaded, "S", "40000", in_kids="(8)", in_tips="5000")
    policy = replace(facts.investment_eic, filer_birth=date(1990, 1, 1))
    key = "OrdinaryWagesOnlyNoCombatClergyOrExcludedPay"
    assert policy.confirmations[key]
    assert (
        "including any separately supplied qualified tips"
        in loaded.coverage["confirmation_descriptions"][key]
    )
    assert (
        result_2026(
            loaded, replace(facts, investment_eic=policy), **args
        ).federal_earned_income_credit
        is not None
    )


def _blocked(loaded, facts, args, field, expected_field=None):
    result_2026(loaded, facts, **args)
    with pytest.raises(DevelopmentRefusalError) as refusal:
        result_2026(loaded, facts, **(args | {field: args.get(field, 0) + 1}))
    assert refusal.value.field == (expected_field or field)
    with pytest.raises(DevelopmentRefusalError) as err:
        marginal_rate_2026(loaded, facts, wrt=field, **args)
    assert err.value.field == field
    rates = marginal_rates_2026(loaded, facts, **args)
    assert rates.get(field) is None
    assert rates["w2_income"] is not None


@pytest.mark.parametrize("status", ["S", "M"])
def test_benefits_need_new_facts(loaded, status):
    """A first benefit needs worksheet confirmations and possibly residence facts."""
    facts, args = _retirement(loaded, status=status)
    _blocked(
        loaded,
        facts,
        args,
        "social_security_benefits",
        "lived_with_spouse"
        if status == "M"
        else "retirement.AgeRouteOnlyNoDisabilityCredit",
    )


@pytest.mark.parametrize(
    "axis",
    ["social_security_benefits", "schedule_1_income", "incentive_stock_option_gains"],
)
def test_claimable_exclusions(loaded, axis):
    """Dependent worksheet exclusions also apply to increases from zero."""
    facts, args = _retirement(loaded)
    del facts.ordinary["NotClaimable"]
    facts.ordinary["ClaimableStatusVerified"] = True
    _blocked(
        loaded,
        facts,
        args | {"filer_claimable_as_dependent": True},
        axis,
        "retirement.AgeRouteOnlyNoDisabilityCredit"
        if axis == "social_security_benefits"
        else axis,
    )


@pytest.mark.parametrize("axis", ["qualified_tips", "qualified_overtime"])
@pytest.mark.parametrize(
    "wages,tips,ot", [("0", "0", "0"), ("50000", "30000", "20000")]
)
def test_wages_fully_allocated(loaded, axis, wages, tips, ot):
    """With all box 1 wages allocated, neither deduction can rise independently."""
    facts, args = ordinary_request(
        loaded,
        dict(status="S", W=wages, taxable_interest="50000", tips=tips, overtime=ot),
    )
    _blocked(loaded, facts, args, axis, "w2_income")


@pytest.mark.parametrize(
    "axis", ["collectibles_gain", "unrecaptured_section_1250_gain"]
)
def test_special_gains_fully_allocated(loaded, axis):
    """Neither special amount may grow beyond the remaining long-term gain."""
    facts, args = _family(
        loaded,
        "S",
        "40000",
        in_kids="(8)",
        in_LT="10000",
        in_sd18="4000",
        in_sd19="6000",
    )
    _blocked(loaded, facts, args, axis, "long_term_capital_gains")


def test_separate_without_eic_children(loaded):
    """Without a qualifying child, separate-filer EIC does not depend on residence."""
    facts, args = _family(loaded, "M", "50000")
    policy = replace(
        facts.investment_eic,
        filer_birth=date(1985, 1, 1),
        shared_last_six_months=None,
        apart_at_year_end=None,
    )
    without = replace(facts, investment_eic=policy)
    assert (
        result_2026(loaded, without, **args).federal_earned_income_credit
        == result_2026(loaded, facts, **args).federal_earned_income_credit
    )


@pytest.mark.parametrize(
    "missing",
    [
        "NoPuertoRicoResidency",
        "NoDisallowanceOrForm8862",
        "OrdinaryWagesOnlyNoCombatClergyOrExcludedPay",
        "USMainHomeAllYear",
    ],
)
def test_retirement_credit_requires_facts(loaded, missing):
    """Verify each ACTC condition separately from child identification."""
    facts, args = _retirement(
        loaded, "20000", in_ira_gross="5000", in_ira_taxable="5000"
    )
    del facts.ordinary["NoCreditsBeyondAgeOrOtherTaxes"]
    facts.retirement.update(
        dict.fromkeys(loaded.coverage["retirement"]["child_confirmations"], True)
    )
    args.update(num_dependents=1, num_ctc_dependents=1)
    result_2026(loaded, facts, **args)
    facts.retirement.pop(missing, None)
    with pytest.raises(DevelopmentRefusalError) as err:
        result_2026(loaded, facts, **args)
    assert err.value.field == "retirement." + missing


@pytest.mark.parametrize("gross", ["ira_distributions", "pensions"])
def test_fully_taxable_distribution(loaded, gross):
    """Only gross can rise when all of the distribution is taxable."""
    facts, args = _retirement(loaded)
    taxable = "taxable_" + gross
    args.update({gross: 10000, taxable: 10000})
    _blocked(loaded, facts, args, taxable)
    assert marginal_rate_2026(loaded, facts, wrt=gross, **args) == 0
    args[gross] += 1
    assert marginal_rate_2026(loaded, facts, wrt=taxable, **args) is not None


@pytest.mark.parametrize("profit", [-5000, 0])
def test_no_positive_qbi_needs_no_business_type(loaded, profit):
    """Business type first matters when there is positive QBI above the limit."""
    facts, args = _retirement(loaded, "250000", in_F="-5000")
    args.update(self_employment_income=profit)

    def tax(**kwargs):
        return result_2026(loaded, facts, **(args | kwargs)).total_tax

    assert tax(qbi_is_sstb=True) == tax(qbi_is_sstb=False) == tax()
    if not profit:
        _blocked(loaded, facts, args, "self_employment_income", "qbi_is_sstb")
    with pytest.raises(DevelopmentRefusalError) as err:
        tax(self_employment_income=1)
    assert err.value.field == "qbi_is_sstb"
