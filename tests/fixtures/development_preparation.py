"""Exercise the scalar public argument contract against the private 2026 graph."""

from collections.abc import Iterator, Mapping
from dataclasses import dataclass, field, replace
from datetime import date
from decimal import Decimal
from inspect import signature
from itertools import product
from math import prod
from typing import Any, NoReturn

import polars as pl

from tenforty import core, evaluate_return, evaluate_returns, state_facts
from tenforty.models import FederalItemized, InterpretedTaxReturn
from tests.development_runner import (
    DevelopmentRefusalError,
    DevelopmentReturnRequest,
    LoadedDevelopmentYear,
    PreparedDevelopmentInputs,
    _bind_inputs,
    _check_all_true_flags,
    _evaluate_prepared,
    _exact_cents_or_none,
    _parse_amount,
    admit_and_prepare,
)
from tests.fixtures.projection_policy import SEPARATION_INPUTS, Estimate


@dataclass(frozen=True)
class HouseholdFacts:
    """Additional facts needed to admit the ordinary wage households."""

    confirmations: Mapping[str, bool]
    exclusions: Mapping[str, bool]
    primary_box5: Decimal | float | int
    spouse_confirmations: Mapping[str, bool] = field(default_factory=dict)
    spouse_box1: Decimal | float | int | None = None
    spouse_box5: Decimal | float | int | None = None
    supplied_limit: Decimal | float | int | None = None


@dataclass(frozen=True)
class OrdinaryFacts:
    """Standard deduction and substantiated amounts, age route only on Schedule R."""

    confirmations: Mapping[str, bool]
    primary_box5: Decimal | float | int
    spouse_box1: Decimal | float | int | None = None
    spouse_box5: Decimal | float | int | None = None


@dataclass(frozen=True)
class _PreferentialFacts(OrdinaryFacts):
    """Ordinary inputs with eligible dividends and net Schedule D components."""


@dataclass(frozen=True)
class ActiveBusinessFacts(OrdinaryFacts):
    """One active Schedule C per owner, with explicit acceptance of draft 8995."""


@dataclass(frozen=True)
class ItemizedFacts(OrdinaryFacts):
    """Wages and ISO with explicit Schedule A election and confirmed SALT facts."""


@dataclass(frozen=True)
class _OrdinaryWithScheduleA(ItemizedFacts):
    """Ordinary income and optional gains share the Schedule A election."""

    preferential: bool = False


LegacyFacts = HouseholdFacts | OrdinaryFacts | ActiveBusinessFacts | ItemizedFacts
Flags = Mapping[str, bool]


@dataclass(frozen=True)
class WageOwners:
    """Box 1 total stays on the scalar call. Joint callers supply the split."""

    primary_box5: Decimal | float | int
    spouse_box1: Decimal | float | int | None = None
    spouse_box5: Decimal | float | int | None = None


@dataclass(frozen=True)
class HouseholdPolicy:
    """Wage household evidence, including the optional provisional credit limit."""

    confirmations: Flags
    exclusions: Flags
    spouse_confirmations: Flags
    supplied_limit: Decimal | float | int | None = None


@dataclass(frozen=True)
class BusinessPolicy:
    """One active business per declared owner. A zero profit still counts."""

    confirmations: Flags
    spouse_business: bool
    filer_business: bool = True

    @property
    def two_businesses(self) -> bool:
        """Whether the return contains a business for each spouse."""
        return self.filer_business and self.spouse_business


@dataclass(frozen=True)
class CreditChain:
    """Current care expenses and eligible W-2 deferrals by owner."""

    confirmations: Flags
    people: int
    expenses: Decimal | float | int
    filer_deferral: Decimal | float | int
    spouse_deferral: Decimal | float | int = 0


@dataclass(frozen=True)
class InvestmentEIC:
    """Wage earners with explicit child counts and Pub 596 Rules 3 and 11 facts."""

    confirmations: Flags
    filer_birth: date
    spouse_birth: date | None = None
    shared_last_six_months: bool | None = None
    # A qualifying document under sections 32(d)(2)(B) and 121(d)(3)(C).
    separation_agreement: bool | None = None
    apart_at_year_end: bool | None = None


@dataclass(frozen=True, kw_only=True)
class FamilyCredits(InvestmentEIC):
    """The dependent, CTC and EIC counts on the call are independently confirmed."""

    family_confirmations: Flags
    chain: CreditChain | None = None


@dataclass(frozen=True)
class CombinedFacts:
    """One set of owners and scoped confirmations. Amounts use the scalar signature."""

    owners: WageOwners
    household: HouseholdPolicy | None = None
    ordinary: Flags | None = None
    business: Flags | BusinessPolicy | None = None
    itemized: Flags | None = None
    gains: Flags | None = None
    investment_eic: InvestmentEIC | None = None
    retirement: Flags | None = None

    @classmethod
    def from_legacy(cls, facts: LegacyFacts) -> "CombinedFacts":
        """Preserve each fixture's evidence without inferring a missing answer."""
        owners = WageOwners(facts.primary_box5, facts.spouse_box1, facts.spouse_box5)
        if isinstance(facts, HouseholdFacts):
            return cls(
                owners,
                household=HouseholdPolicy(
                    facts.confirmations,
                    facts.exclusions,
                    facts.spouse_confirmations,
                    facts.supplied_limit,
                ),
            )
        if isinstance(facts, ActiveBusinessFacts):
            return cls(owners, business=facts.confirmations)
        if isinstance(facts, ItemizedFacts):
            return cls(owners, itemized=facts.confirmations)
        return cls(owners, ordinary=facts.confirmations)


Facts = LegacyFacts | CombinedFacts


SCALAR = signature(evaluate_return)
HANDLED = frozenset(
    {
        "year",
        "filing_status",
        "backend",
        "standard_or_itemized",
        "w2_income",
        "taxable_interest",
        "ordinary_dividends",
        "num_dependents",
        "num_ctc_dependents",
    }
)

# Explicit neutral values prevent a new argument or changed default from
# silently claiming coverage. In particular, a supplied zero can mean a split.
NEUTRAL = {
    "state": None,
    "dependent_exemptions": 0.0,
    "qualified_dividends": 0.0,
    "short_term_capital_gains": 0.0,
    "long_term_capital_gains": 0.0,
    "self_employment_income": 0.0,
    "qbi_w2_wages": 0.0,
    "qbi_ubia": 0.0,
    "qbi_is_sstb": None,
    "rental_income": 0.0,
    "schedule_1_income": 0.0,
    "itemized_deductions": 0.0,
    "state_adjustment": 0.0,
    "incentive_stock_option_gains": 0.0,
    "on_error": "raise",
    "state_and_local_taxes": 0.0,
    "qualified_tips": 0.0,
    "qualified_overtime": 0.0,
    "vehicle_loan_interest": 0.0,
    "filer_65_or_older": False,
    "spouse_65_or_older": False,
    "filer_blind": False,
    "spouse_blind": False,
    "filer_self_employment_income": None,
    "spouse_self_employment_income": None,
    "filer_social_security_wages": None,
    "spouse_social_security_wages": None,
    "collectibles_gain": 0.0,
    "unrecaptured_section_1250_gain": 0.0,
    "filer_claimable_as_dependent": False,
    "spouse_claimable_as_dependent": False,
    "social_security_benefits": 0.0,
    "ira_distributions": 0.0,
    "taxable_ira_distributions": None,
    "pensions": 0.0,
    "taxable_pensions": None,
    "unemployment_compensation": 0.0,
    "apart_last_six_months": None,
    "separation_agreement_or_decree": None,
    "separate_homes_at_year_end": None,
    "lived_with_spouse": None,
    "tax_exempt_interest": 0.0,
    "num_eitc_children": None,
    "eitc_eligible": None,
    "federal_itemized": None,
    "state_facts": None,
    "allow_unvalidated": False,
}


def _refuse(name: str, reason: str) -> NoReturn:
    raise DevelopmentRefusalError(f"{name} {reason}", stage="prepare", field=name)


def _check_neutral(name: str, value: Any) -> None:
    if name not in NEUTRAL:
        _refuse(name, "has no 2026 preparation policy")
    if name == "qbi_is_sstb" and value is False:
        return
    expected = NEUTRAL[name]
    if isinstance(expected, float):
        value, _ = _parse_amount(value, field=name)
    elif type(value) is not type(expected):
        _refuse(name, f"requires {expected!r} in 2026")
    if value != expected:
        _refuse(name, f"requires {expected!r} in 2026")


def _cents(name: str, value: Any) -> int:
    amount, _ = _parse_amount(
        value, field=name, require_nonnegative=True, require_whole_cents=True
    )
    cents = _exact_cents_or_none(amount)
    assert cents is not None
    return cents


def _boxes(facts: Facts, status: str, wages: Any) -> dict:
    total = _cents("w2_income", wages)
    if status != "Married/Joint":
        if facts.spouse_box1 is not None or facts.spouse_box5 is not None:
            _refuse("filing_status", "does not admit spouse wages")
        return {"primary": {1: wages, 5: facts.primary_box5}}
    spouse = _cents("spouse_box1", facts.spouse_box1)
    if spouse > total:
        _refuse("w2_income", "is below spouse_box1")
    primary = Decimal(f"{total - spouse}e-2")
    # Two transportable amounts can differ by a non-transportable cent.
    _cents("primary_box1", primary)
    return {
        "primary": {1: primary, 5: facts.primary_box5},
        "spouse": {1: facts.spouse_box1, 5: facts.spouse_box5},
    }


def _variant(facts: HouseholdFacts, values: dict) -> tuple[str | None, dict]:
    status = values["filing_status"]
    count = values["num_dependents"]
    children = values["num_ctc_dependents"]
    if type(count) is not int or count < 0:
        _refuse("num_dependents", "must be a nonnegative integer")
    if children is not None and (
        type(children) is not int or not 0 <= children <= count
    ):
        _refuse(
            "num_ctc_dependents", "must be an integer between zero and num_dependents"
        )
    for name in ("taxable_interest", "ordinary_dividends"):
        if _cents(name, values[name]) and (
            count or status not in ("Single", "Married/Joint")
        ):
            _refuse(
                name,
                "requires the Single or joint investment household without dependents",
            )
    if count:
        if status == "Married/Sep":
            _refuse("num_dependents", "is outside the separate household")
        if children is None:
            _refuse("num_ctc_dependents", "must be explicit for a dependent household")
        if status == "Widow(er)" and children != count:
            _refuse(
                "num_ctc_dependents",
                "must cover every dependent in the survivor household",
            )
        if facts.supplied_limit is None:
            _refuse(
                "supplied_limit", "is required for provisional Schedule 8812 line 13"
            )
        return "dependents", {
            "return": {
                "qualifying_children": children,
                "other_dependents": count - children,
                "supplied_limit": facts.supplied_limit,
            }
        }
    if facts.supplied_limit is not None:
        _refuse("supplied_limit", "requires dependents")
    if status in ("Head_of_House", "Widow(er)"):
        _refuse("num_dependents", "must be positive for this household")
    if values["taxable_interest"] or values["ordinary_dividends"]:
        return "interest_dividends", {
            "return": {
                name: values[name]
                for name in (
                    "taxable_interest",
                    "ordinary_dividends",
                    "qualified_dividends",
                )
            }
        }
    return None, {}


_AMOUNTS = {
    "incentive_stock_option_gains": "us_form_6251_A2i",
    "rental_income": "us_schedule_1_L5",
    "schedule_1_income": "us_schedule_1_L8z",
    "taxable_interest": "us_schedule_b_L1",
    "ordinary_dividends": "us_schedule_b_L5",
    "tax_exempt_interest": "wages_L2a",
    "qualified_tips": "us_schedule_1a_L4a",
    "qualified_overtime": "us_schedule_1a_L16a",
    "vehicle_loan_interest": "us_schedule_1a_L28a",
}
_GAINS = {
    "qualified_dividends": "wages_L3a",
    "short_term_capital_gains": "us_schedule_d_L7",
    "long_term_capital_gains": "us_schedule_d_L15",
    "collectibles_gain": "us_schedule_d_L18",
    "unrecaptured_section_1250_gain": "us_schedule_d_L19",
}
_BOXES = {
    "filer_65_or_older": "us_schedule_1a_Filer65",
    "spouse_65_or_older": "us_schedule_1a_Spouse65",
    "filer_blind": "wages_FilerBlind",
    "spouse_blind": "wages_SpouseBlind",
}
_CLAIMABLE = "filer_claimable_as_dependent"
ORDINARY = frozenset(
    {_CLAIMABLE, *_AMOUNTS, *_BOXES, "eitc_eligible", "lived_with_spouse"}
)


def _confirm_facts(
    policy, facts, values, *, signed_line9=False, with_credits=False, estimate=None
):
    status = values["filing_status"]
    required = tuple(policy["confirmations"])
    if isinstance(facts, ActiveBusinessFacts) and status != "Married/Joint":
        required += ("CoveredWagesEqualCappedBox1",)
    if (
        isinstance(facts.confirmations, Mapping)
        and "RentalNotBusiness461" in facts.confirmations
    ):
        required += ("RentalNotBusiness461",)
    if signed_line9:
        required += ("SignedLine9Verified",)
    if status == "Married/Sep":
        if isinstance(facts, ItemizedFacts) and "SpouseItemizes" in facts.confirmations:
            required += ("SpouseItemizes",)
        else:
            required += ("SpouseNotItemizing",)
        if values["spouse_65_or_older"] or values["spouse_blind"]:
            required += ("SpouseNoGrossIncomeNotFilingNotClaimable",)
    if estimate is not None:
        estimate.account(required)
        estimate.account(policy.get("gain_confirmations", ()))
        return
    _check_all_true_flags(facts.confirmations, required, bucket="confirmations")
    if with_credits:
        return
    if values["eitc_eligible"] is not False:
        _refuse("eitc_eligible", "requires explicit ineligibility")
    for k in ("num_dependents", "num_ctc_dependents"):
        if k == "num_ctc_dependents" and values[k] is None:
            continue
        if type(values[k]) is not int or values[k] != 0:
            _refuse(k, "requires zero dependents in this calculation")


def _bind_facts(loaded, status, policy, assignments):
    for key in policy["zero_inputs"]:
        if key in assignments:
            _refuse(key, "cannot be both assigned and excluded")
        assignments[key] = 0
    prepared = _bind_inputs(
        loaded, status, assignments, tuple(policy["allow_nonzero"]), {}
    )
    return replace(prepared, eic_ineligible=True)


_BUSINESS = frozenset(
    {
        "self_employment_income",
        "filer_self_employment_income",
        "spouse_self_employment_income",
        "filer_social_security_wages",
        "spouse_social_security_wages",
        "eitc_eligible",
    }
)


_ITEMIZED = frozenset(
    {
        "state_and_local_taxes",
        "federal_itemized",
        "itemized_deductions",
        "filer_65_or_older",
        "filer_blind",
        "incentive_stock_option_gains",
        "eitc_eligible",
    }
)


def _has_gains(facts):
    return isinstance(facts, _PreferentialFacts) or (
        isinstance(facts, _OrdinaryWithScheduleA) and facts.preferential
    )


_BUSINESS_LIMIT_INPUTS = {
    "qbi_w2_wages": "us_form_8995_Paid",
    "qbi_ubia": "us_form_8995_UBIA",
}


def _with_business(handled):
    return handled | _BUSINESS | {"qbi_is_sstb"} | _BUSINESS_LIMIT_INPUTS.keys()


_RETIREMENT = {
    "social_security_benefits": "wages_L6a",
    "ira_distributions": "wages_GrossIRA",
    "taxable_ira_distributions": "wages_L4b",
    "pensions": "wages_GrossPension",
    "taxable_pensions": "wages_L5b",
    "unemployment_compensation": "us_schedule_1_L7",
}


def _retirement_inputs(coverage, flags, values, *, family, estimate=None):
    required = list(coverage["confirmations"])
    benefits = _cents("social_security_benefits", values["social_security_benefits"])
    if benefits:
        required.extend(coverage["benefit_confirmations"])
        if (
            values["filing_status"] == "Married/Sep"
            and values["lived_with_spouse"] is None
        ):
            _refuse(
                "lived_with_spouse", "required for positive Social Security benefits"
            )
    if not family:
        children = values["num_dependents"]
        if type(children) is not int or not 0 <= children <= 2:
            _refuse("num_dependents", "supports at most two qualifying children")
        if children:
            if (
                type(values["num_ctc_dependents"]) is not int
                or values["num_ctc_dependents"] != children
            ):
                _refuse(
                    "num_ctc_dependents",
                    "all dependents must qualify for the child credit",
                )
            if values["eitc_eligible"] is not False:
                _refuse("eitc_eligible", "requires explicit ineligibility")
            required.extend(coverage["child_confirmations"])
    if estimate is None:
        _check_all_true_flags(flags, tuple(required), bucket="retirement")
    else:
        estimate.account(required)
    unemployment = "unemployment_compensation"
    cents = {
        unemployment: _cents(unemployment, values[unemployment]),
        "social_security_benefits": benefits,
    }
    income = cents[unemployment]
    for gross in ("ira_distributions", "pensions"):
        taxable = f"taxable_{gross}"
        cents[gross] = _cents(gross, values[gross])
        value = values[taxable]
        if value is None:
            if cents[gross]:
                _refuse(
                    taxable, "supply the taxable amount, including an explicit zero"
                )
            value = 0
        cents[taxable] = _cents(taxable, value)
        if cents[taxable] > cents[gross]:
            _refuse(taxable, "cannot exceed the gross distribution")
        income += cents[taxable]
    for name, amount in cents.items():
        if amount > 125_000_000:
            _refuse(name, "exceeds the ordinary amount range")
    # Count gross benefits conservatively for the claimable unearned-income screen.
    return {
        node: cents[name] / 100 for name, node in _RETIREMENT.items()
    }, income + benefits


def _handled(facts):
    if isinstance(facts, CombinedFacts) and facts.retirement is not None:
        return _handled(replace(facts, retirement=None)) | _RETIREMENT.keys()
    if isinstance(facts, CombinedFacts) and isinstance(facts.business, BusinessPolicy):
        return _with_business(_handled(replace(facts, business=None)))
    if _has_gains(facts) or (
        isinstance(facts, CombinedFacts) and facts.gains is not None
    ):
        itemizing = isinstance(facts, _OrdinaryWithScheduleA) or (
            isinstance(facts, CombinedFacts) and facts.itemized is not None
        )
        return HANDLED | ORDINARY | _GAINS.keys() | (_ITEMIZED if itemizing else set())
    if isinstance(facts, CombinedFacts):
        if facts.ordinary is not None:
            if facts.itemized is not None and facts.business is None:
                return HANDLED | ORDINARY | _ITEMIZED
            return HANDLED | ORDINARY
        if facts.business is not None:
            return HANDLED | _BUSINESS
        if facts.itemized is not None:
            return HANDLED | _ITEMIZED
        return HANDLED
    if isinstance(facts, _OrdinaryWithScheduleA):
        return HANDLED | ORDINARY | _ITEMIZED
    if isinstance(facts, ItemizedFacts):
        return HANDLED | _ITEMIZED
    if isinstance(facts, ActiveBusinessFacts):
        return HANDLED | _BUSINESS
    if isinstance(facts, OrdinaryFacts):
        return HANDLED | ORDINARY
    return HANDLED


def _schedule_a(facts, values):
    election = values["standard_or_itemized"]
    if election not in ("Standard", "Itemized", "Auto"):
        _refuse("standard_or_itemized", "requires Standard, Itemized or Auto")
    item = values["federal_itemized"]
    if item is not None and not isinstance(item, FederalItemized):
        _refuse("federal_itemized", "requires FederalItemized or None")
    legacy = _cents("itemized_deductions", values["itemized_deductions"])
    if legacy and item is not None:
        _refuse("itemized_deductions", "cannot be combined with federal_itemized")
    # The released graph allows the whole legacy non-tax amount for AMT.
    regular = (
        _cents("federal_itemized.regular_tax", item.regular_tax) if item else legacy
    )
    alternative = _cents("federal_itemized.amt", item.amt) if item else legacy
    unavailable = "SpouseItemizes" in facts.confirmations
    if unavailable and election == "Standard":
        _refuse("standard_or_itemized", "spouse itemizes on a separate return")
    assignments = {
        "us_schedule_a_SpouseItemizes": int(unavailable),
        "us_schedule_a_Alternative": alternative / 100,
        "us_schedule_a_Use": ("Standard", "Itemized", "Auto").index(election),
        "us_schedule_a_L5d": _cents(
            "state_and_local_taxes", values["state_and_local_taxes"]
        )
        / 100,
        "us_schedule_a_Other": regular / 100,
    }
    if _cents("state_and_local_taxes", values["state_and_local_taxes"]) > 500_000_000:
        _refuse("state_and_local_taxes", "outside the five million dollar range")
    if max(regular, alternative) > 500_000_000:
        _refuse(
            "itemized_deductions" if legacy else "federal_itemized",
            "outside the five million dollar range",
        )
    return assignments


def _itemized(
    loaded: LoadedDevelopmentYear, facts: ItemizedFacts, values: dict
) -> PreparedDevelopmentInputs:
    status = values["filing_status"]
    policy = loaded.coverage["itemized"]
    _confirm_facts(policy, facts, values)
    assignments = _schedule_a(facts, values)
    for name in ("taxable_interest", "ordinary_dividends"):
        if _cents(name, values[name]):
            _refuse(name, "outside the itemized household")
    boxes = _boxes(facts, status, values["w2_income"])
    wages = _cents("w2_income", values["w2_income"])
    iso = _cents("incentive_stock_option_gains", values["incentive_stock_option_gains"])

    assignments["us_form_6251_A2i"] = iso / 100
    for name in ("filer_65_or_older", "filer_blind"):
        if type(values[name]) is not bool:
            _refuse(name, "must be boolean")
        if values[name] and (
            wages < 6_000_000 or status not in ("Single", "Married/Joint")
        ):
            _refuse(name, "requires Single or Married/Joint wages of at least 60,000")
        assignments[_BOXES[name]] = int(values[name])
    for person, key in (("primary", "First"), ("spouse", "Second")):
        owner = boxes.get(person, {1: 0, 5: 0})
        amount = _cents(person + "_box1", owner[1])
        if _cents(person + "_box5", owner[5]) != amount:
            _refuse(person + "_box5", "must equal box 1 for this household")
        assignments["wages_" + key] = amount / 100
        assignments["wages_" + key + "Med"] = amount / 100
    return _bind_facts(loaded, status, policy, assignments)


def _business(
    loaded: LoadedDevelopmentYear, facts: ActiveBusinessFacts, values: dict
) -> PreparedDevelopmentInputs:
    status = values["filing_status"]
    policy = loaded.coverage["active_business"]
    _confirm_facts(policy, facts, values)
    for name in ("taxable_interest", "ordinary_dividends"):
        if _cents(name, values[name]):
            _refuse(name, "is outside the active business household")
    boxes = _boxes(facts, status, values["w2_income"])
    assignments = _business_inputs(boxes, status, values)
    return _bind_facts(loaded, status, policy, assignments)


def _business_inputs(
    boxes,
    status,
    values,
    *,
    extension: BusinessPolicy | None = None,
    aggregate_wages: bool = False,
):
    joint = status == "Married/Joint"
    household = "self_employment_income"
    if joint:
        if _cents(household, values[household]):
            _refuse(household, "cannot be combined with two owner amounts")
    else:
        for name in sorted(_BUSINESS - {household, "eitc_eligible"}):
            if values[name] is not None:
                _refuse(name, "requires a joint return")
    if not extension and _cents("w2_income", values["w2_income"]) > 30_000_000:
        _refuse("w2_income", "outside the wage range for active businesses")
    medicare_cents = {
        owner: _cents(owner + "_box5", box[5]) for owner, box in boxes.items()
    }
    if not extension and sum(medicare_cents.values()) > 30_000_000:
        _refuse("box5", "outside the Medicare wage range for active businesses")
    assignments = {"us_form_8995_Active": 1.0}
    if extension:
        if type(extension.filer_business) is not bool or not (
            extension.filer_business or extension.spouse_business
        ):
            _refuse("filer_business", "requires at least one declared business")
        if type(extension.spouse_business) is not bool or (
            extension.spouse_business and not joint
        ):
            _refuse(
                "spouse_business",
                "requires a boolean and a joint return for a spouse business",
            )
        service = values["qbi_is_sstb"]
        if type(service) is not bool or (service and extension.two_businesses):
            _refuse(
                "qbi_is_sstb",
                "requires a boolean and a single business for SSTB treatment",
            )
        assignments.update(
            us_form_8995_One=int(not extension.two_businesses),
            us_form_8995_SSTB=int(service),
        )
    for owner, box_owner, wage_key, profit_key, se in (
        ("filer", "primary", "First", "FirstBusiness", "us_schedule_se"),
        ("spouse", "spouse", "Second", "SecondBusiness", "us_schedule_se_b"),
    ):
        business = f"{owner}_self_employment_income" if joint else household
        wage = _cents(box_owner + "_box1", boxes.get(box_owner, {}).get(1, 0))
        medicare = medicare_cents.get(box_owner, 0)
        field = f"{owner}_social_security_wages"
        covered = _cents(field, values[field]) if joint else min(wage, 18_450_000)
        # A scalar estimate has only a household box 5 proxy. Schedule SE
        # line 8a sums this person's boxes 3 and 7 across all employers.
        if not aggregate_wages and covered > min(medicare, 18_450_000):
            if not joint:
                _refuse("primary_box5", "below the confirmed covered wages")
            _refuse(field, "exceeds box 5 or the Social Security wage base")
        amount, profit = _parse_amount(
            values[business] if box_owner in boxes else 0,
            field=business,
            require_whole_cents=True,
        )
        if extension and amount:
            declared = (
                extension.filer_business
                if owner == "filer"
                else extension.spouse_business
            )
            if not declared:
                _refuse(business, "requires a declared business for this owner")
        if not extension and not -100_000 <= amount <= 400_000:
            _refuse(business, "outside the supported profit and loss range")
        if not extension:
            assignments["wages_" + wage_key] = wage / 100
            assignments["wages_" + wage_key + "Med"] = medicare / 100
        assignments["us_schedule_1_" + profit_key] = profit
        assignments[se + "_L8a"] = covered / 100
    return assignments


def _separate_eic_barred(policy: InvestmentEIC, separate: bool, children: int) -> bool:
    for field_name in (
        "shared_last_six_months",
        "separation_agreement",
        "apart_at_year_end",
    ):
        answer = getattr(policy, field_name)
        if answer is not None and (not separate or type(answer) is not bool):
            _refuse(field_name, "requires a separate return and a boolean")
    if not separate:
        return False
    if policy.shared_last_six_months is False and policy.apart_at_year_end is False:
        _refuse(
            "apart_at_year_end",
            "inconsistent with separate homes for the last six months",
        )
    from tenforty.models import separate_parent_route

    route = separate_parent_route(
        children,
        None
        if policy.shared_last_six_months is None
        else not policy.shared_last_six_months,
        policy.separation_agreement,
        policy.apart_at_year_end,
    )
    missing = {
        "apart_last_six_months": "shared_last_six_months",
        "separation_agreement_or_decree": "separation_agreement",
        "separate_homes_at_year_end": "apart_at_year_end",
    }
    if route in missing:
        _refuse(missing[route], "needed for the separated-spouse test")
    return route in ("no_child", "barred")


def _credit_chain(chain: CreditChain, boxes, values, policy: FamilyCredits):
    if values["filing_status"] not in ("Single", "Married/Joint"):
        _refuse("filing_status", "requires a single or joint care household")
    if values["num_eitc_children"] not in (1, 2):
        _refuse("num_eitc_children", "requires one or two qualifying children")
    if (
        type(chain.people) is not int
        or not 1 <= chain.people <= values["num_eitc_children"]
    ):
        _refuse("people", "requires a count of eligible children within the household")
    inputs = {
        "us_form_2441_Persons": chain.people,
        "us_form_2441_L2d": _cents("expenses", chain.expenses) / 100,
    }
    for owner, who, suffix in (("primary", "filer", "a"), ("spouse", "spouse", "b")):
        key = who + "_deferral"
        amount = _cents(key, getattr(chain, key))
        box1 = _cents(owner + "_box1", boxes.get(owner, {}).get(1, 0))
        box5 = _cents(owner + "_box5", boxes.get(owner, {}).get(5, 0))
        if amount > 100_000 or box5 != box1 + amount:
            _refuse(
                key,
                "requires up to $1,000 per earner and box 5 equal to box 1 plus the deferral",
            )
        # Form 8880 p. 1 applies the birth cutoff separately to each
        # contributor. _investment_credits has validated both birth dates.
        if amount and getattr(policy, who + "_birth") > date(2009, 1, 1):
            _refuse(
                who + "_birth",
                "Form 8880 requires a contributor born on or before January 1, 2009",
            )
        covered = values[who + "_social_security_wages"]
        if (
            covered is not None
            and _cents(who + "_social_security_wages", covered) != box5
        ):
            _refuse(who + "_social_security_wages", "requires box 3 equal to box 5")
        inputs["us_form_8880_L2" + suffix] = amount / 100
    return inputs


def _family_withholding(values, wages):
    """Require ordinary withholding inputs unless Part II-B is unreachable."""
    count = values["num_ctc_dependents"]
    if type(count) is not int or count < 3:
        return False
    # The lowest wage threshold on Form 8959 is $125,000.
    if wages <= 12_500_000:
        return True
    # A profit contributes nonnegative earnings after half SE tax.
    # A loss reduces earnings dollar for dollar. Use this lower bound
    # to prove line 20 covers the full line 16b cap, skipping Part II-B.
    lower = wages
    for key in (
        "self_employment_income",
        "filer_self_employment_income",
        "spouse_self_employment_income",
    ):
        if values[key] is not None:
            amount, _ = _parse_amount(values[key], field=key, require_whole_cents=True)
            loss = _exact_cents_or_none(amount)
            assert loss is not None
            lower += min(0, loss)
    if (lower - 250_000) * 15 < count * 170_000 * 100:
        # Above the separate threshold we can still use verified
        # ordinary withholding through the Social Security wage base
        # on the other statuses (all below their Medicare thresholds).
        if values["filing_status"] != "Married/Sep" and wages <= 18_450_000:
            return True
        _refuse(
            "w2_income",
            "Part II-B may need the Additional Medicare withholding worksheet",
        )
    return False


def _credit_count(name, value):
    # Preserve integer counts through the raw numeric input transport.
    if type(value) is not int or not 0 <= value <= 2**53:
        _refuse(name, "requires a nonnegative exactly representable count")


def _investment_credits(policy, boxes, values, *, withholding):
    status = values["filing_status"]
    children = values["num_eitc_children"]
    family = isinstance(policy, FamilyCredits)
    chain = policy.chain if family else None
    dependents = values["num_dependents"]
    eligible = values["num_ctc_dependents"]
    for name in ("num_dependents", "num_ctc_dependents", "num_eitc_children"):
        _credit_count(name, values[name])
    if chain is not None:
        if not children <= dependents <= 4:
            _refuse("num_dependents", "care requires the linked dependent household")
        if eligible > children:
            _refuse("num_ctc_dependents", "care requires shared child eligibility")
    if eligible > dependents:
        _refuse("num_ctc_dependents", "cannot exceed total dependents")
    if not family:
        if children > 3 or (not children and status not in ("Single", "Married/Joint")):
            _refuse(
                "num_eitc_children", "outside the shared-child investment household"
            )
        for name in ("num_dependents", "num_ctc_dependents"):
            if values[name] != children:
                _refuse(name, "requires the same children for both credits")
    _check_neutral("eitc_eligible", values["eitc_eligible"])
    if not family or chain is not None:
        for name in (
            "qualified_tips",
            "qualified_overtime",
            "vehicle_loan_interest",
            "collectibles_gain",
            "unrecaptured_section_1250_gain",
            "filer_blind",
            "spouse_blind",
        ):
            _check_neutral(name, values[name])
    if not family:
        _check_neutral("lived_with_spouse", values["lived_with_spouse"])
        _check_neutral("schedule_1_income", values["schedule_1_income"])
        _check_neutral(
            "incentive_stock_option_gains", values["incentive_stock_option_gains"]
        )
    elif values["lived_with_spouse"] is False and (
        policy.shared_last_six_months is True or policy.apart_at_year_end is False
    ):
        _refuse("lived_with_spouse", "inconsistent with EIC residence answers")
    elif _parse_amount(values["schedule_1_income"], field="schedule_1_income")[0] < 0:
        _refuse("schedule_1_income", "requires nonnegative, non-earned line 9 income")
    if chain is not None:
        for name in (
            "rental_income",
            "schedule_1_income",
            "taxable_interest",
            "tax_exempt_interest",
            "ordinary_dividends",
            "qualified_dividends",
            "short_term_capital_gains",
            "long_term_capital_gains",
        ):
            if _parse_amount(values[name], field=name)[0]:
                _refuse(name, "requires no other or investment income alongside care")
    wages = _cents("w2_income", values["w2_income"])
    if family:
        if chain is not None and wages > 50_000_000:
            _refuse(
                "w2_income", "care and saver credits require wages through $500,000"
            )
    elif not 100 <= wages <= 9_500_000:
        _refuse("w2_income", "requires ordinary wages from $1 through $95,000")
    barred = _separate_eic_barred(policy, status == "Married/Sep", children)
    inputs = {}
    if family:
        inputs.update(
            us_form_8812_L6=dependents - eligible,
            refunds_SeparateEIC=1,
            refunds_EICChildren=children,
        )
    if status == "Married/Sep":
        inputs.update(
            refunds_Apart=int(policy.shared_last_six_months is False),
            refunds_Agreement=int(policy.separation_agreement is True),
            refunds_Homes=int(policy.apart_at_year_end is True),
        )
    age_ok = False
    for owner, who, suffix in (("primary", "filer", "A"), ("spouse", "spouse", "B")):
        birthday = getattr(policy, who + "_birth")
        if owner in boxes:
            if type(birthday) is not date or birthday > date(2026, 12, 31):
                _refuse(who + "_birth", "requires a birth date through year end")
            # Pub 596 Rule 11 counts age 25 the day before the birthday,
            # but age 65 on the birthday itself.
            age_ok |= date(1961, 12, 31) < birthday < date(2002, 1, 2)
            if values[who + "_65_or_older"] != (birthday < date(1962, 1, 2)):
                _refuse(
                    who + "_65_or_older",
                    "must match the standard deduction birth-date test",
                )
        elif birthday is not None or values["spouse_65_or_older"]:
            _refuse("spouse_birth", "requires joint filing")
        pay = _cents(owner + "_box1", boxes.get(owner, {}).get(1, 0))
        if chain is None and pay != _cents(
            owner + "_box5", boxes.get(owner, {}).get(5, 0)
        ):
            _refuse(owner + "_box5", "requires equal wage boxes for this owner")
        if family and chain is None:
            key = who + "_social_security_wages"
            if values[key] is not None and _cents(key, values[key]) != min(
                pay, 18_450_000
            ):
                _refuse(key, "requires covered wages equal to capped box 1")
        if not withholding:
            # Part II-B cannot use withholding in these cases.
            pay = 0
        # Annual employee amounts in cents under EachW2Boxes1And3And5Equal.
        for box, bps in ((4, 620), (6, 145)):
            inputs[f"refunds_B{box}{suffix}"] = ((pay * bps + 5000) // 10000) / 100
    return inputs, barred or (not children and not age_ok)


def _credit_inputs(coverage, eic, boxes, values, wages, *, business):
    """Bind Schedule 8812 and refunds once, with one source of EIC eligibility."""
    if eic is None:
        # Explicit EIC ineligibility and at most two verified CTC children.
        # The retirement contract needs no extra payroll or age inputs.
        keys = set(coverage["retirement"]["child_inputs"])
        extra, barred = {}, True
    else:
        extension = coverage["investment_eic"]
        required = set(extension["confirmations"])
        keys = set(extension["inputs"])
        chain = None
        withholding = True
        if isinstance(eic, FamilyCredits):
            family_policy = coverage["family_credits"]
            required.remove("OnlySameEligibleChildrenForCTCAndEIC")
            required.remove("EachW2Boxes1And3And5Equal")
            if eic.chain is None:
                required.remove("ChildrenInUSHomeAllYear")
                if (
                    isinstance(eic.confirmations, Mapping)
                    and "EICDisallowedOnly" in eic.confirmations
                ):
                    if "NoDisallowanceOrForm8862" in eic.confirmations:
                        _refuse(
                            "confirmations.EICDisallowedOnly",
                            "conflicts with NoDisallowanceOrForm8862",
                        )
                    required.remove("NoDisallowanceOrForm8862")
                    required.add("EICDisallowedOnly")
            withholding = _family_withholding(values, wages)
            if not withholding:
                required.remove("NoAdditionalMedicareOrRailroadWithholding")
            if eic.chain is None:
                required.add(family_policy["payroll_confirmation"])
            keys.update(family_policy["inputs"])
            _check_all_true_flags(
                eic.family_confirmations,
                tuple(family_policy["confirmations"]),
                bucket="confirmations",
            )
            chain = eic.chain
        if chain is not None:
            chain_policy = coverage["credit_chain"]
            required.remove("NoOtherCreditsOrTaxes")
            if business and values["filing_status"] != "Married/Joint":
                _refuse(
                    "facts.business",
                    "care with Schedule C requires separate owner wages on a joint return",
                )
            _check_all_true_flags(
                chain.confirmations,
                tuple(chain_policy["confirmations"]),
                bucket="confirmations",
            )
        _check_all_true_flags(
            eic.confirmations, tuple(required), bucket="confirmations"
        )
        extra, barred = _investment_credits(eic, boxes, values, withholding=withholding)
        if values["filing_status"] == "Married/Sep":
            keys.update(SEPARATION_INPUTS)
        barred = barred or "EICDisallowedOnly" in required
        if chain is not None:
            keys.update(chain_policy["inputs"])
            extra.update(_credit_chain(chain, boxes, values, eic))
    extra.update(
        us_form_8812_L4=values["num_ctc_dependents"],
        us_form_8812_AutoLimit=1,
        refunds_Barred=int(barred),
        refunds_L18a=wages / 100,
    )
    return keys, extra


def _claimable_policy(loaded, policy, values, cents, retirement_income):
    # Signed other income can include worksheet earnings. Gross benefits
    # alone do not determine the taxable portion for the Form 8615 screen.
    for key in (
        "schedule_1_income",
        "social_security_benefits",
        "incentive_stock_option_gains",
    ):
        if values[key]:
            _refuse(key, "outside the dependent worksheet and child AMT evidence")
    # Whole cents, with qualified dividends already included exactly once.
    # Do not let a business or passive loss shelter positive unearned income.
    gains = cents.get("short_term_capital_gains", 0) + cents.get(
        "long_term_capital_gains", 0
    )
    unearned = (
        retirement_income
        + cents["taxable_interest"]
        + cents["ordinary_dividends"]
        + max(0, cents["rental_income"])
        + max(0, gains)
    )
    if unearned > 270_000:
        _refuse(_CLAIMABLE, "unearned income above $2,700 requires a Form 8615 review")
    return dict(
        policy,
        confirmations=[
            loaded.coverage["claimable"]["confirmation"] if k == "NotClaimable" else k
            for k in policy["confirmations"]
        ],
        zero_inputs=[k for k in policy["zero_inputs"] if k != "wages_Claimable"],
    )


def _screen_business_loss(status, cents, assignments, confirmations):
    """Guard Form 461 line 16 without inferring trade status from passive treatment."""
    # Line 2 uses both Schedule C amounts before the deductible half of SE
    # tax. These assignments have passed the exact cent round-trip check.
    net = sum(
        _exact_cents_or_none(Decimal(str(assignments.get("us_schedule_1_" + key, 0))))
        for key in ("FirstBusiness", "SecondBusiness")
    )
    # No wages or capital losses. Only verified business profits can reduce
    # the possible loss. Signed line 9 has no separate line 8 classification.
    capacity = (51_200_000 if status == "Married/Joint" else 25_600_000) + net
    if capacity < 0:
        field = "self_employment_income"
        if status == "Married/Joint":
            field = (
                "filer_self_employment_income"
                if assignments["us_schedule_1_FirstBusiness"] < 0
                else "spouse_self_employment_income"
            )
        _refuse(field, "aggregate Schedule C loss requires Form 461 line 16")
    capacity += min(0, cents["schedule_1_income"])
    if capacity < 0:
        _refuse("schedule_1_income", "needs the business portion for Form 461 line 8")
    if capacity + cents["rental_income"] < 0 and not (
        isinstance(confirmations, Mapping)
        and confirmations.get("RentalNotBusiness461") is True
    ):
        _refuse(
            "rental_income",
            "may require Schedule 1 line 8p. Confirm RentalNotBusiness461 only if the rental is outside section 461(l)",
        )


def _ordinary(
    loaded: LoadedDevelopmentYear,
    facts: OrdinaryFacts,
    values: dict,
    business: BusinessPolicy | None = None,
    eic: InvestmentEIC | None = None,
    retirement: Flags | None = None,
    *,
    estimate: Estimate | None = None,
) -> PreparedDevelopmentInputs:
    policy = loaded.coverage["ordinary_income"]
    status = values["filing_status"]
    claimable = values[_CLAIMABLE]
    if type(claimable) is not bool:
        _refuse(_CLAIMABLE, "must be boolean")
    if claimable:
        if status == "Married/Joint":
            _refuse(_CLAIMABLE, "joint refund-only filing cannot be established")
        if status == "Widow(er)":
            _refuse(_CLAIMABLE, "no surviving spouse amount on worksheet line 3")
        if eic is not None or values["num_dependents"]:
            _refuse(_CLAIMABLE, "requires no dependents or family credit claims")
    boxes = _boxes(facts, status, values["w2_income"])
    wages = _cents("w2_income", values["w2_income"])
    primary = _cents("primary_box5", facts.primary_box5)
    spouse = _cents("spouse_box5", boxes.get("spouse", {}).get(5, 0))

    assignments = {
        "wages_First": float(boxes["primary"][1]),
        "wages_FirstMed": primary / 100,
        "wages_Second": float(boxes.get("spouse", {}).get(1, 0)),
        "wages_SecondMed": spouse / 100,
    }
    for name, node in _BOXES.items():
        if type(values[name]) is not bool:
            _refuse(name, "must be boolean")
        if (
            name.startswith("spouse_")
            and values[name]
            and status not in ("Married/Sep", "Married/Joint")
        ):
            _refuse(name, "requires a married return")
        assignments[node] = float(values[name])
    cents = {}
    preferential = _has_gains(facts)
    for name, node in (_AMOUNTS | _GAINS if preferential else _AMOUNTS).items():
        amount, assignments[node] = _parse_amount(
            values[name],
            field=name,
            require_whole_cents=True,
            require_nonnegative=name
            not in (
                "rental_income",
                "schedule_1_income",
                "short_term_capital_gains",
                "long_term_capital_gains",
            ),
        )
        cents[name] = _exact_cents_or_none(amount)
        if (
            name
            not in {
                "tax_exempt_interest",
                "taxable_interest",
                "ordinary_dividends",
                "long_term_capital_gains",
                "rental_income",
                "incentive_stock_option_gains",
            }
            and abs(cents[name]) > 125_000_000
        ):
            _refuse(name, "exceeds the ordinary amount range")
    if preferential:
        special = cents["collectibles_gain"] + cents["unrecaptured_section_1250_gain"]
        if special and special > cents["long_term_capital_gains"]:
            _refuse("long_term_capital_gains", "must include both special amounts")
        if special and cents["short_term_capital_gains"] < 0:
            _refuse(
                "short_term_capital_gains", "cannot net a loss against special amounts"
            )
        # As on the released route, qualified dividends are a subset of total dividends.
        cents["ordinary_dividends"] = max(
            cents["qualified_dividends"], cents["ordinary_dividends"]
        )
        assignments["us_schedule_b_L5"] = cents["ordinary_dividends"] / 100
    signed = cents["schedule_1_income"] < 0
    itemizing = isinstance(facts, _OrdinaryWithScheduleA)
    if preferential:
        policy = loaded.coverage[
            "preferential_itemized" if itemizing else "preferential_income"
        ]
    elif itemizing:
        policy = loaded.coverage["ordinary_itemized"]
    if business:
        extension = loaded.coverage["business_extension"]
        required = list(extension["confirmations"])
        if status != "Married/Joint":
            required.append("CoveredWagesEqualCappedBox1")
        extra = _business_inputs(
            boxes,
            status,
            values,
            extension=business,
            aggregate_wages=estimate is not None and status == "Married/Joint",
        )
        use_limits = isinstance(business.confirmations, Mapping) and any(
            k in business.confirmations for k in extension["property_confirmations"]
        )
        if estimate is not None:
            use_limits = any(values[k] for k in _BUSINESS_LIMIT_INPUTS)
        for name, node in _BUSINESS_LIMIT_INPUTS.items():
            amount, extra[node] = _parse_amount(
                values[name],
                field=name,
                require_nonnegative=True,
                require_whole_cents=True,
            )
            if amount and business.two_businesses:
                _refuse(name, "cannot allocate a household amount to two businesses")
            if amount and not use_limits:
                _refuse(name, "requires verified business wages and property basis")
        if use_limits:
            required.remove("NoBusinessWagesOrUBIA")
            required.extend(extension["property_confirmations"])
        if estimate is None:
            _check_all_true_flags(
                business.confirmations, tuple(required), bucket="confirmations"
            )
        else:
            estimate.account(required)
        if set(extra) != set(extension["inputs"]) or extra.keys() & assignments.keys():
            _refuse("facts.business", "invalid business input bindings")
        assignments.update(extra)
        policy = dict(
            policy,
            confirmations=[
                key for key in policy["confirmations"] if key != "NoQBIOrCarryovers"
            ],
            zero_inputs=[key for key in policy["zero_inputs"] if key not in extra],
            allow_nonzero=policy["allow_nonzero"] + extension["allow_nonzero"],
        )
    _screen_business_loss(status, cents, assignments, facts.confirmations)
    retirement_income = 0
    retirement_children = False
    if retirement is not None:
        extension = loaded.coverage["retirement"]
        # Resolve the separate-filer benefits base before testing EIC residence.
        extra, retirement_income = _retirement_inputs(
            extension,
            retirement,
            values,
            family=eic is not None or estimate is not None,
            estimate=estimate,
        )
        expected = set(extension["inputs"])
        replaced = set()
        if extra["wages_L6a"]:
            replaced.add("NoDisabilityOrNontaxableBenefits")
        retirement_children = (
            estimate is None and eic is None and values["num_dependents"] > 0
        )
        if (
            set(extra) != expected
            or extra.keys() & assignments.keys()
            or not extra.keys() <= set(policy["zero_inputs"])
        ):
            _refuse("retirement", "invalid retirement input bindings")
        assignments.update(extra)
        policy = dict(
            policy,
            confirmations=[k for k in policy["confirmations"] if k not in replaced],
            zero_inputs=[k for k in policy["zero_inputs"] if k not in extra],
        )
    if eic is not None or retirement_children or estimate is not None:
        if estimate is None:
            keys, extra = _credit_inputs(
                loaded.coverage, eic, boxes, values, wages, business=business
            )
        else:
            extra = estimate.credit_inputs(values, wages)
            keys = (
                set(loaded.coverage["retirement"]["child_inputs"])
                | SEPARATION_INPUTS.keys()
                | {
                    "us_form_8812_L6",
                    "refunds_EICChildren",
                    "refunds_SeparateEIC",
                }
            )
        if (
            set(extra) != keys
            or extra.keys() & assignments.keys()
            or not keys.issubset(policy["zero_inputs"])
        ):
            _refuse(
                "retirement" if retirement_children else "investment_eic",
                "invalid credit bindings",
            )
        assignments.update(extra)
        policy = dict(
            policy,
            confirmations=[
                k
                for k in policy["confirmations"]
                if k != "NoCreditsBeyondAgeOrOtherTaxes"
            ],
            zero_inputs=[k for k in policy["zero_inputs"] if k not in extra],
        )
    if claimable:
        policy = _claimable_policy(loaded, policy, values, cents, retirement_income)
        assignments["wages_Claimable"] = 1
    _confirm_facts(
        policy,
        facts,
        values,
        signed_line9=signed,
        with_credits=eic is not None or retirement_children,
        estimate=estimate,
    )
    if itemizing:
        schedule_a = _schedule_a(facts, values)
        if schedule_a.keys() & assignments.keys():
            _refuse("facts.itemized", "multiple writers for Schedule A")
        assignments.update(schedule_a)
    if status == "Married/Sep":
        for k in ("qualified_tips", "qualified_overtime"):
            if cents[k]:
                _refuse(k, "requires joint filing if married")
    if cents["qualified_tips"] + cents["qualified_overtime"] > wages:
        _refuse("w2_income", "must include all qualified tips and overtime")
    # A signed total identifies no particular line 8 source or EIC election.
    assignments["us_schedule_1_NetOther"] = (
        assignments["us_schedule_1_L8z"] if signed else 0
    )
    if signed:
        assignments["us_schedule_1_L8z"] = 0
    agi = (
        wages
        + retirement_income
        + sum(
            cents[k]
            for k in (
                "rental_income",
                "schedule_1_income",
                "taxable_interest",
                "ordinary_dividends",
            )
        )
    )
    if preferential:
        agi += max(
            -150_000 if status == "Married/Sep" else -300_000,
            cents["short_term_capital_gains"] + cents["long_term_capital_gains"],
        )
    iso = cents["incentive_stock_option_gains"]
    separate = status == "Married/Sep"

    lived = values["lived_with_spouse"]
    if lived is not None and (not separate or type(lived) is not bool):
        _refuse("lived_with_spouse", "requires a boolean for a separate return")
    # A forced smaller deduction or ISO can leave tax below the age
    # credit cutoff even when the standard deduction alone would not.
    forced = itemizing and (
        values["standard_or_itemized"] == "Itemized"
        or "SpouseItemizes" in facts.confirmations
    )
    missing = (
        separate and values["filer_65_or_older"] and agi < 1_250_000 and lived is None
    )
    if not business and missing and (claimable or iso or forced):
        _refuse("lived_with_spouse", "needed for Schedule R eligibility")
    assignments["us_schedule_r_Apart"] = float(lived is False)
    prepared = _bind_facts(loaded, status, policy, assignments)
    if eic is not None or retirement_children:
        prepared = replace(
            prepared,
            eic_ineligible=retirement_children,
            credit_outputs=loaded.coverage["investment_eic"]["credit_outputs"],
        )
    # Auto's choice is a graph result. Defer only this check instead of
    # reproducing the Schedule A cap and age-box arithmetic in Python.
    return replace(
        prepared,
        # The gross-profit bound above cannot decide Schedule R. Graph
        # AGI includes the owner-specific deductible half of SE tax.
        check_business_schedule_r=business is not None
        and separate
        and values["filer_65_or_older"]
        and lived is None,
        check_auto_for_schedule_r=business is None
        and missing
        and itemizing
        and values["standard_or_itemized"] == "Auto",
    )


def _resolve_groups(loaded, facts: CombinedFacts, values: dict) -> LegacyFacts:
    """Select one writer per input and require scoped confirmations."""
    owners = facts.owners
    if not isinstance(owners, WageOwners):
        _refuse("facts.owners", "requires wage owners")
    boxes = (owners.primary_box5, owners.spouse_box1, owners.spouse_box5)
    if facts.gains is not None:
        if (
            facts.ordinary is None
            or facts.household is not None
            or facts.business is not None
        ):
            _refuse(
                "facts.gains",
                "requires ordinary income without business or household groups",
            )
        policy = loaded.coverage[
            "preferential_itemized"
            if facts.itemized is not None
            else "preferential_income"
        ]
        _check_all_true_flags(
            facts.gains, tuple(policy["gain_confirmations"]), bucket="confirmations"
        )
        if facts.itemized is None:
            return _PreferentialFacts(facts.ordinary, *boxes)
    if facts.household is not None:
        policy = facts.household
        if not isinstance(policy, HouseholdPolicy) or any(
            group is not None
            for group in (facts.ordinary, facts.itemized, facts.business)
        ):
            _refuse("facts.household", "requires an isolated wage household")
        return HouseholdFacts(
            policy.confirmations,
            policy.exclusions,
            owners.primary_box5,
            policy.spouse_confirmations,
            owners.spouse_box1,
            owners.spouse_box5,
            policy.supplied_limit,
        )

    if facts.ordinary is not None:
        if facts.itemized is not None and facts.business is None:
            if not isinstance(facts.ordinary, Mapping) or not isinstance(
                facts.itemized, Mapping
            ):
                _refuse("facts.itemized", "requires two confirmation mappings")
            # The ordinary group owns status, ages and all exclusions shared
            # with Schedule A. The latter owns only its component evidence.
            policy = loaded.coverage[
                "preferential_itemized"
                if facts.gains is not None
                else "ordinary_itemized"
            ]
            _check_all_true_flags(
                facts.itemized,
                tuple(policy["deduction_confirmations"]),
                bucket="confirmations",
            )
            if facts.ordinary.keys() & facts.itemized.keys():
                _refuse("facts.itemized", "duplicate confirmation")
            return _OrdinaryWithScheduleA(
                dict(facts.ordinary) | dict(facts.itemized),
                *boxes,
                preferential=facts.gains is not None,
            )
        # Ordinary admission still checks every non-neutral argument. A second
        # group may contribute only confirmations consistent with that return.
        if facts.business is not None:
            for name in _AMOUNTS:
                if _parse_amount(values[name], field=name)[0]:
                    _refuse(name, "incompatible with the additional confirmations")
            if any(values[name] for name in _BOXES):
                _refuse("facts.business", "requires owners under 65 and not blind")
            _confirm_facts(
                loaded.coverage["active_business"],
                ActiveBusinessFacts(facts.business, *boxes),
                values,
            )
        if facts.itemized is not None:
            if not isinstance(facts.itemized, Mapping):
                _refuse("facts.itemized", "requires a confirmation mapping")
            if "SpouseItemizes" in facts.itemized:
                _refuse("facts.itemized", "spouse itemization changes the election")
            _confirm_facts(
                loaded.coverage["itemized"],
                ItemizedFacts(facts.itemized, *boxes),
                values,
            )
        return OrdinaryFacts(facts.ordinary, *boxes)
    if facts.business is not None:
        if facts.itemized is not None:
            _refuse("facts.itemized", "cannot yet combine with an active business")
        return ActiveBusinessFacts(facts.business, *boxes)
    if facts.itemized is not None:
        return ItemizedFacts(facts.itemized, *boxes)
    _refuse("facts", "requires at least one confirmed group")


def _prepare(
    loaded: LoadedDevelopmentYear,
    facts: Facts,
    values: dict,
    *,
    sstb_supplied: bool = True,
) -> PreparedDevelopmentInputs:
    if values["qbi_is_sstb"] is None:
        values = dict(values, qbi_is_sstb=False)
        sstb_supplied = False
    if (
        values["spouse_claimable_as_dependent"] is True
        and values["filing_status"] == "Married/Joint"
    ):
        _refuse(
            "spouse_claimable_as_dependent",
            "joint refund-only filing cannot be established",
        )
    business = None
    eic = None
    retirement = None
    if isinstance(facts, CombinedFacts):
        retirement = facts.retirement
        if retirement is not None and (
            facts.ordinary is None
            or facts.household is not None
            or (
                facts.investment_eic is not None
                and (
                    not isinstance(facts.investment_eic, FamilyCredits)
                    or facts.investment_eic.chain is not None
                )
            )
            or (
                facts.business is not None
                and not isinstance(facts.business, BusinessPolicy)
            )
        ):
            _refuse(
                "retirement",
                "requires ordinary facts with optional family credits outside the care and saver chain",
            )
        eic = facts.investment_eic
        if eic is not None:
            if (
                not isinstance(eic, InvestmentEIC)
                or facts.ordinary is None
                or facts.household is not None
            ):
                _refuse(
                    "investment_eic",
                    "requires ordinary income without a wage-only household",
                )
            if isinstance(eic, FamilyCredits):
                if eic.chain is not None and not isinstance(eic.chain, CreditChain):
                    _refuse("chain", "requires explicit care and saver facts")
                if facts.business is not None and not isinstance(
                    facts.business, BusinessPolicy
                ):
                    _refuse("facts.business", "requires an active business policy")
            elif (
                facts.gains is None
                or facts.business is not None
                or facts.itemized is not None
            ):
                _refuse(
                    "investment_eic",
                    "requires ordinary income and gains with the standard deduction",
                )
        if isinstance(facts.business, BusinessPolicy):
            if facts.ordinary is None or facts.household is not None:
                _refuse(
                    "facts.business",
                    "requires ordinary facts without household credits",
                )
            business = facts.business
            facts = replace(facts, business=None)
        facts = _resolve_groups(loaded, facts, values)
    if not isinstance(facts, (HouseholdFacts, OrdinaryFacts)):
        _refuse("facts", "requires explicit household facts")
    handled = _handled(facts)
    if retirement is not None:
        handled = handled | _RETIREMENT.keys()
    if eic is not None:
        handled = handled | {"num_eitc_children"}
    if business:
        handled = _with_business(handled)
    for name, value in values.items():
        if name not in handled:
            _check_neutral(name, value)
    if (
        loaded.year != 2026
        or type(values["year"]) is not int
        or values["year"] != loaded.year
    ):
        _refuse("year", "must explicitly select 2026")
    if values["backend"] not in ("auto", "graph"):
        _refuse("backend", "must select auto or graph")
    if not isinstance(facts, ItemizedFacts) and values["standard_or_itemized"] not in (
        "Auto",
        "Standard",
    ):
        _refuse("standard_or_itemized", "must select Auto or Standard")
    status = values["filing_status"]
    if not isinstance(status, str) or status not in {
        h["filing_status"] for h in loaded.coverage["households"]
    }:
        _refuse("filing_status", "has no household")
    if isinstance(facts, ItemizedFacts):
        prepared = (
            _ordinary(loaded, facts, values, business, eic, retirement)
            if isinstance(facts, _OrdinaryWithScheduleA)
            else _itemized(loaded, facts, values)
        )
        return replace(
            prepared,
            legacy_itemized=values["itemized_deductions"] != 0,
            check_business_type=business is not None and not sstb_supplied,
        )
    if isinstance(facts, ActiveBusinessFacts):
        return _business(loaded, facts, values)
    if isinstance(facts, OrdinaryFacts):
        return replace(
            _ordinary(loaded, facts, values, business, eic, retirement),
            check_business_type=business is not None and not sstb_supplied,
        )
    variant, amounts = _variant(facts, values)
    request = DevelopmentReturnRequest(
        filing_status=status,
        route="Ordinary",
        variant=variant,
        confirmations=facts.confirmations,
        exclusions=facts.exclusions,
        spouse_confirmations=facts.spouse_confirmations,
        w2_boxes=_boxes(facts, status, values["w2_income"]),
        variant_amounts=amounts,
    )
    return admit_and_prepare(loaded, request)


_RESULT_NODES = {
    "income_tax": "us_1040_L22_tax_after_credits",
    "agi": "us_1040_L11a_agi",
    "taxable": "us_1040_L15_taxable_income",
    "bracket": "us_1040_L15BracketRate_ordinary_bracket_rate",
    # Line 13b selects the computed or explicitly supplied deduction.
    "qbi": "us_form_8995_Applied",
    "amt": "us_form_6251_A11",
    "niit": "us_form_8960_L17_tax",
    "se": "us_schedule_2_L4_se_tax",
    "medicare_wages": "us_form_8959_L12_additional_medicare_wages_rrta",
    "medicare_se": "us_form_8959_L18_additional_medicare_se",
    "children": "us_form_8812_L14_credit",
}


def _result(
    loaded: LoadedDevelopmentYear,
    prepared: PreparedDevelopmentInputs,
) -> InterpretedTaxReturn:
    nodes = _RESULT_NODES
    if prepared.state_tax_node:
        nodes = nodes | {"state_tax": prepared.state_tax_node}
    if prepared.legacy_itemized:
        nodes = nodes | {"itemizes": "us_schedule_a_Selected"}
    lines = _evaluate_prepared(loaded, prepared, additional_outputs=nodes)
    tax = lines["L24a"]
    state_tax = lines["state_tax"] if prepared.state_tax_node is not None else 0.0
    records = prepared.state_records
    if lines.get("itemizes"):
        records = (state_facts.legacy_itemized_assumption("graph"), *records)
    # The wage variants require actual box 5 and explicit child counts.
    # Credit groups compute EIC. An explicit exclusion also determines zero.
    return InterpretedTaxReturn(
        total_tax=tax + state_tax,
        state_total_tax=state_tax,
        federal_total_tax=tax,
        federal_income_tax=lines["income_tax"],
        federal_adjusted_gross_income=lines["agi"],
        federal_taxable_income=lines["taxable"],
        federal_tax_bracket=100 * lines["bracket"],
        federal_effective_tax_rate=core._effective_rate(tax, lines["taxable"]),
        federal_qbi_deduction=lines["qbi"],
        federal_amt=lines["amt"],
        federal_se_tax=lines["se"],
        federal_niit=lines["niit"],
        federal_additional_medicare_tax=lines["medicare_wages"] + lines["medicare_se"],
        federal_child_tax_credit=lines["children"],
        federal_earned_income_credit=0
        if prepared.eic_ineligible
        else lines.get("L27a"),
        assumptions=records,
    )


def result_2026(
    loaded: LoadedDevelopmentYear, facts: Facts, /, *args, **kwargs
) -> InterpretedTaxReturn:
    """Bind the released scalar signature and map a private return to its result model."""
    bound = SCALAR.bind(*args, **kwargs)
    sstb_supplied = "qbi_is_sstb" in bound.arguments
    bound.apply_defaults()
    core.warn_legacy_itemized([bound.arguments["itemized_deductions"]])
    return _result(
        loaded, _prepare(loaded, facts, bound.arguments, sstb_supplied=sstb_supplied)
    )


def evaluate_2026(
    loaded: LoadedDevelopmentYear, facts: Facts, /, *args, **kwargs
) -> dict[str, float]:
    """Return the admitted total for the line-based fixture replays."""
    return {"L24a": result_2026(loaded, facts, *args, **kwargs).federal_total_tax}


class BatchRefusal(DevelopmentRefusalError):
    """A failure at the original zero-based row in the requested order."""

    def __init__(self, index: int, cause: DevelopmentRefusalError):
        """Preserve the original stage and field."""
        super().__init__(
            f"Row {index}: {cause.reason}", stage=cause.stage, field=cause.field
        )
        self.row_index = index


_BATCH = signature(evaluate_returns)
_CONTROLS = {"mode", "backend", "on_error", "allow_unvalidated", "state_facts"}


def _rows(values: dict) -> tuple[int, Iterator[dict]]:
    mode = values["mode"]
    controls = {name: values[name] for name in _CONTROLS - {"mode"}}
    if mode not in ("zip", "cross"):
        _refuse("mode", "must select zip or cross")
    if controls["backend"] not in ("auto", "graph"):
        _refuse("backend", "must select auto or graph")
    for name in ("allow_unvalidated", "on_error", "state_facts"):
        _check_neutral(name, controls[name])
    axes = {
        name: value if isinstance(value, list) else [value]
        for name, value in values.items()
        if name not in _CONTROLS
    }
    if mode == "cross":
        size = prod(map(len, axes.values()))
        combinations = product(*axes.values())
    else:
        lengths = {name: len(axis) for name, axis in axes.items() if len(axis) != 1}
        if len(set(lengths.values())) > 1:
            detail = ", ".join(f"{k}={v}" for k, v in sorted(lengths.items()))
            raise ValueError(
                f"All list inputs must have the same length, got: {detail}"
            )
        size = next(iter(lengths.values()), 1)
        combinations = zip(
            *(axis * size if len(axis) == 1 else axis for axis in axes.values()),
            strict=True,
        )
    return size, (dict(zip(axes, row, strict=True)) | controls for row in combinations)


def _frame_row(values: dict, result: InterpretedTaxReturn) -> dict:
    # The released year converter intentionally excludes development years.
    echo = values | core._federal_itemized_echo(values)
    row = {
        name: core._COLUMN_CONVERTERS[name](echo[name])
        for name in core._INPUT_COLUMNS
        if name != "year"
    }
    row["year"] = values["year"]
    row.update(result.model_dump(exclude={"assumptions"}))
    row["assumptions"] = (
        None
        if result.assumptions is None
        else [a.to_json() for a in result.assumptions]
    )
    return row


def evaluate_returns_2026(
    loaded: LoadedDevelopmentYear,
    facts: Facts | list[Facts],
    /,
    *args,
    **kwargs,
) -> pl.DataFrame:
    """Apply one household or a fact bundle per expanded row, in request order."""
    bound = _BATCH.bind(*args, **kwargs)
    sstb_supplied = "qbi_is_sstb" in bound.arguments
    bound.apply_defaults()
    # The released batch contract excludes mixed formats across the entire
    # request, even when the two amounts occur on different zipped rows.
    legacy = bound.arguments["itemized_deductions"]
    legacy = legacy if isinstance(legacy, list) else [legacy]
    structured = bound.arguments["federal_itemized"]
    structured = structured if isinstance(structured, list) else [structured]
    if any(x is not None for x in structured) and any(x != 0 for x in legacy):
        _refuse(
            "itemized_deductions", "cannot be combined with federal_itemized in a batch"
        )
    core.warn_legacy_itemized(legacy)
    size, rows = _rows(bound.arguments)
    if not size:
        # No row will run admission. Still enforce year selection and the
        # unsupported-input policy for every supplied axis.
        years = bound.arguments["year"]
        for year in years if isinstance(years, list) else [years]:
            if type(year) is not int or year != 2026 or loaded.year != year:
                _refuse("year", "must explicitly select 2026")
        handled = _handled(facts)
        for name, value in bound.arguments.items():
            if name not in handled and name not in _CONTROLS:
                for entry in value if isinstance(value, list) else [value]:
                    _check_neutral(name, entry)
    if isinstance(facts, list) and len(facts) != size:
        _refuse("facts", f"requires one entry per expanded row ({size})")
    prepared = []
    for index, values in enumerate(rows):
        household = facts[index] if isinstance(facts, list) else facts
        try:
            prepared.append(
                (
                    values,
                    _prepare(loaded, household, values, sstb_supplied=sstb_supplied),
                )
            )
        except DevelopmentRefusalError as error:
            raise BatchRefusal(index, error) from error

    results = []
    for index, (values, inputs) in enumerate(prepared):
        try:
            results.append(_frame_row(values, _result(loaded, inputs)))
        except DevelopmentRefusalError as error:
            raise BatchRefusal(index, error) from error
    return pl.DataFrame(results, schema=core.BATCH_SCHEMA)
