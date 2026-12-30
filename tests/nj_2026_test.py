"""Full-year NJ resident cases. See fixtures/states/nj-2026/evidence.md for common facts."""

import csv
import hashlib
from dataclasses import dataclass, replace
from datetime import date
from decimal import Decimal
from fractions import Fraction
from pathlib import Path

import pytest

from tenforty.federal.projection import _year
from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    _filing_status_to_runtime,
)
from tests.fixtures.ordinary_lines_2026 import STATUS
from tests.fixtures.state_credit_projection import (
    SEPARATION_FIELDS,
    state_credit_projection,
)

pytestmark = pytest.mark.requires_graph
FILE = Path(__file__).parent / "fixtures/states/nj-2026/cases.csv"
with FILE.open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))


def _request(row):
    """Build both input sets solely from resident facts, through share_rule."""

    def amount(key):
        return Decimal(row[key])

    joint = row["status"] == "J"
    separate = row["status"] == "M"
    age = int(row["age_primary"])
    spouse = int(row["age_spouse"]) if joint else None
    students = int(row["college_student_age20"])
    young = int(row["children_age8"])
    children = young + students
    barred_by_age = not (children or 25 <= age < 65 or (joint and 25 <= spouse < 65))
    age_only = age >= 18 and not separate and barred_by_age
    pension = amount("pension_primary") + amount("pension_spouse")
    federal = dict(
        year=2026,
        filing_status=STATUS[row["status"]],
        w2_income=amount("w_primary") + amount("w_spouse"),
        taxable_interest=amount("int_bank") + amount("int_us_treasury"),
        tax_exempt_interest=amount("int_nj_muni") + amount("int_pa_muni"),
        qualified_dividends=amount("div_qualified"),
        ordinary_dividends=amount("div_qualified"),
        short_term_capital_gains=amount("st_gain"),
        long_term_capital_gains=amount("lt_gain"),
        rental_income=amount("rental_net"),
        social_security_benefits=amount("social_security"),
        unemployment_compensation=amount("unemployment"),
        pensions=pension,
        taxable_pensions=pension,
        num_dependents=children,
        num_ctc_dependents=young,
        num_eitc_children=children,
        eitc_eligible=not (separate or barred_by_age),
        filer_blind=bool(int(row["blind_primary"])),
        filer_65_or_older=age >= 65,
        spouse_65_or_older=joint and spouse >= 65,
        lived_with_spouse=True if separate else None,
    )
    if joint and amount("business_net"):
        federal.update(
            filer_self_employment_income=amount("business_net"),
            spouse_self_employment_income=0,
            filer_social_security_wages=amount("w_primary"),
            spouse_social_security_wages=amount("w_spouse"),
        )
    else:
        federal["self_employment_income"] = amount("business_net")
    state = dict(
        same_home=row["share_rule"] == "MFS same main home: line 40a = 1/2 of total",
        pension_plan="fully_taxable_nj" if pension else None,
        box16=amount("w_primary") + amount("w_spouse"),
        Age62=age >= 62,
        Partner62=joint and spouse >= 62,
        PartnerPension=0,
        EligibleOther=0,
        Students=students,
        OtherDependents=students,
        UnderSix=0,
        Treasury=amount("int_us_treasury"),
        OtherMuni=amount("int_pa_muni"),
        Medical=amount("medical_paid"),
        Property=amount("property_tax_total"),
        Rent=amount("rent_total"),
        AgeOnly=age_only,
    )
    if joint and state["Age62"] != state["Partner62"]:
        # The original mixed-age cases stipulate no investment items beyond interest.
        for field in INVESTMENTS:
            assert federal[field] == 0
            del federal[field]
        state["owners"] = dict(
            wages_p=amount("w_primary"),
            wages_s=amount("w_spouse"),
            business_p=amount("business_net"),
            business_s=0,
            pension_p=amount("pension_primary"),
            pension_s=amount("pension_spouse"),
            other_p=amount("int_bank"),
            other_s=0,
            other_joint=0,
        )
    return federal, state


STATE = dict(
    l13="L13_exemptions",
    l16a="L16a_interest",
    l16b="L16b_exempt",
    l18="L18_business",
    l19="L19_dispositions",
    l23="L23_rental",
    l27="L27_total",
    ex28a_lineA="ExA",
    ex28a_lineB_raw="ExB",
    l28a="L28a_pension",
    wsD_1="D1",
    wsD_2="L28a_pension",
    wsD_3="D3",
    wsD_5="L18_business",
    wsD_8="D8",
    wsD_9="D9",
    l28b="L28b_other",
    l28c="L28c_excluded",
    l29="L29_gross",
    l30="L13_exemptions",
    l29_raw="Gross",
    wsF_2="F2",
    wsF_3="L31_medical",
    wsF_6="L31_medical",
    l31="L31_medical",
    bus2_1a="L18_business",
    bus2_4a="L23_rental",
    bus2_6a="B7",
    bus2_6b="B6b",
    bus2_12="B12",
    bus2_7="B7",
    bus2_8="B8",
    bus2_9="B9",
    bus2_11="L35_adjustment",
    l35="L35_adjustment",
    l38="L38_deductions",
    l39="L39_income",
    wsG_rent_line8="G8",
    l40a="L40a_property",
    wsH_1="L40a_property",
    wsH_2="H2",
    wsH_3="L39_income",
    wsH_4A="H2",
    wsH_5A="H5A",
    wsH_5B="L39_income",
    wsH_6A="H6A",
    wsH_6B="H6B",
    wsH_7="H7",
    l41="L41_deduction",
    l42="L42_taxable",
    l43="L43_tax",
    l45="L43_tax",
    l50="L43_tax",
    l54="L43_tax",
    l56="L56_credit",
    l58="L58_eic",
    l66="L66_refunds",
    l67_tax_due="L67_due",
    l68_overpayment="L68_overpayment",
    tax_before_credits="L43_tax",
    tax_after_nonrefundable="L43_tax",
    refundable_credits="L66_refunds",
    net_liability="Net",
)
LINES = {k: "nj_1040_" + v for k, v in STATE.items()} | dict(
    l15="nj_1040_L15_wages",
    l17="us_schedule_b_L6_dividends",
    l20a="nj_1040_L20a_taxable",
    dop_net_raw="us_schedule_d_L16_net",
    wsD_4="nj_1040_L15_wages",
    bus2_1b="us_schedule_1_L3_business",
    bus2_4b="us_schedule_1_L5_rental",
    fed_agi="us_1040_L11a_agi",
    fed_investment_income="refunds_Investment",
    fed_eic="refunds_L27a_eic",
)


OWNER_FIELDS = (
    "wages_p",
    "wages_s",
    "business_p",
    "business_s",
    "pension_p",
    "pension_s",
    "other_p",
    "other_s",
    "other_joint",
)


FEDERAL_FIELDS = set(
    """year filing_status w2_income taxable_interest tax_exempt_interest
qualified_dividends ordinary_dividends short_term_capital_gains long_term_capital_gains
rental_income social_security_benefits unemployment_compensation pensions taxable_pensions ira_distributions taxable_ira_distributions
num_dependents num_ctc_dependents num_eitc_children eitc_eligible filer_blind filer_65_or_older
spouse_65_or_older lived_with_spouse filer_self_employment_income spouse_self_employment_income
filer_social_security_wages spouse_social_security_wages self_employment_income""".split()
)
NJ_FIELDS = set(
    """Age62 Partner62 PartnerPension EligibleOther Students OtherDependents UnderSix Treasury OtherMuni Medical Property Rent AgeOnly OtherUnearned SpecialEligible owners same_home box16 deferral_403b ira_accounts pension_plan""".split()
)


def _refuse(field):
    raise DevelopmentRefusalError(
        f"Unsupported or missing NJ resident fact: {field}",
        stage="prepare",
        field=field,
    )


def _scope(federal, state):
    owners = state.get("owners", {})
    if not isinstance(owners, dict):
        _refuse("owners")
    if federal["filing_status"] == STATUS["J"] and (
        federal.get("self_employment_income")
        or any(k in owners and owners[k] is None for k in ("business_p", "business_s"))
    ):
        _refuse("business_owner")
    for facts, fields in (
        (federal, FEDERAL_FIELDS | SEPARATION_FIELDS),
        (state, NJ_FIELDS),
    ):
        for field in sorted(facts.keys() - fields):
            _refuse(field)
    for field in (
        "SpecialEligible",
        "OtherUnearned",
        "PartnerPension",
        "EligibleOther",
    ):
        if state.get(field):
            _refuse(field)
    if state.get("Rent") and state.get("Property"):
        _refuse("Property")
    for field in ("Medical", "Rent", "Property", "Students"):
        if state.get(field, 0) < 0:
            _refuse(field)
    if _money(state.get("box16"), "box16") != federal["w2_income"] + _money(
        state.get("deferral_403b", 0), "deferral_403b"
    ):
        _refuse("box16")
    for field, amount in (
        ("Treasury", "taxable_interest"),
        ("OtherMuni", "tax_exempt_interest"),
    ):
        if not 0 <= state.get(field, 0) <= federal.get(amount, 0):
            _refuse(field)
    if federal.get("pensions") != federal.get("taxable_pensions"):
        _refuse("taxable_pensions")
    count = federal.get("num_dependents", 0)
    ctc = federal.get("num_ctc_dependents", 0)
    if type(count) is not int or count < 0:
        _refuse("num_dependents")
    if count and ("num_ctc_dependents" not in federal or type(ctc) is not int):
        _refuse("num_ctc_dependents")
    for key in ("OtherDependents", "Students", "UnderSix"):
        if count and key not in state:
            _refuse(key)
        value = state.get(key, 0)
        if type(value) is not int or not 0 <= value <= count:
            _refuse(key)
    if count != ctc + state.get("OtherDependents", 0):
        _refuse("num_dependents")
    if state.get("UnderSix", 0) > ctc:
        _refuse("UnderSix")
    if state.get("Students", 0) > state.get("OtherDependents", 0):
        _refuse("Students")
    if count and "num_eitc_children" not in federal:
        _refuse("num_eitc_children")
    if (
        federal.get("num_dependents", 0) or federal["filing_status"] == STATUS["M"]
    ) and state.get("AgeOnly"):
        _refuse("AgeOnly")
    for key in ("Age62", "Partner62"):
        if type(state.get(key)) is not bool:
            _refuse(key)
    if federal.get("filer_65_or_older") and not state["Age62"]:
        _refuse("Age62")
    if federal.get("spouse_65_or_older") and not state["Partner62"]:
        _refuse("Partner62")
    if federal["filing_status"] != STATUS["J"] and state["Partner62"]:
        _refuse("Partner62")
    if (
        federal["filing_status"] == STATUS["M"]
        and (state.get("Property") or state.get("Rent"))
        and state.get("same_home") is not True
    ):
        _refuse("same_home")


INVESTMENTS = (
    "ordinary_dividends",
    "long_term_capital_gains",
    "short_term_capital_gains",
    "rental_income",
)


def _share(value, field, *, signed=False):
    if type(value) not in (int, Decimal, float) or not Decimal(str(value)).is_finite():
        _refuse(field)
    amount = Decimal(str(value))
    if not signed and amount < 0:
        _refuse(field)
    _money(abs(amount), field)
    return amount


def _eligible_investments(federal, shares, side):
    """Use the older spouse's own net per category, including half of joint items."""
    if federal.get("qualified_dividends", 0) > federal.get("ordinary_dividends", 0):
        _refuse("ordinary_dividends")
    older = {}
    for name in INVESTMENTS:
        total = federal.get(name, 0)
        if name not in shares and name not in federal:
            older[name] = 0
            continue
        split = shares.get(name)
        if not isinstance(split, tuple) or len(split) != 3:
            _refuse(name)
        amounts = [_share(v, name, signed=name != "ordinary_dividends") for v in split]
        if sum(amounts) != Decimal(str(total)):
            _refuse(name)
        older[name] = amounts[side] + amounts[2] / 2
    return (
        older["ordinary_dividends"]
        + max(0, older["long_term_capital_gains"] + older["short_term_capital_gains"])
        + max(0, older["rental_income"])
    )


@dataclass(frozen=True)
class TraditionalIRA:
    """Single-owner traditional IRA with documented New Jersey basis."""

    gross: Decimal
    taxable: Decimal
    basis: Decimal | None
    year_end: Decimal | None


@dataclass(frozen=True)
class LevelPension:
    """Filer's full-year private pension, with level annual receipts."""

    start: date | None
    level_monthly_payment: Decimal | None
    contributed: Decimal
    recovered: Decimal
    employer: bool | None
    expected: Decimal | None


def _money(value, field):
    if type(value) is float:
        value = Decimal(str(value))
    if type(value) not in (Decimal, int) or not Decimal(value).is_finite() or value < 0:
        _refuse(field)
    if (
        Decimal(str(float(Decimal(value)))) != value
        or (Fraction(value) * 100).denominator != 1
    ):
        _refuse(field)
    return value


def _ira_inputs(federal, accounts):
    gross = federal.get("ira_distributions", 0)
    if not accounts and (gross or federal.get("taxable_ira_distributions")):
        _refuse("ira_distributions" if gross else "taxable_ira_distributions")
    if not isinstance(accounts, dict):
        _refuse("ira_accounts")
    amounts = {}
    for owner, account in accounts.items():
        if owner not in ("A", "B") or not isinstance(account, TraditionalIRA):
            _refuse("ira_owner")
        if owner == "B" and federal["filing_status"] != STATUS["J"]:
            _refuse("ira_owner")
        distribution = _money(account.gross, "ira_distributions")
        if (
            not distribution
            or _money(account.taxable, "taxable_ira_distributions") > distribution
        ):
            _refuse("taxable_ira_distributions")
        basis = _money(account.basis, "ira_basis")
        value = _money(account.year_end, "ira_year_end")
        if basis > value + distribution:
            _refuse("ira_basis")
        # Bulletin p.16 uses a three-place ratio. Require agreement with
        # exact arithmetic until the precision of Worksheet C is settled.
        ratio = Fraction(basis) / (Fraction(value) + Fraction(distribution))
        if (ratio * 1000).denominator != 1 or (
            ratio * Fraction(distribution) * 100
        ).denominator != 1:
            _refuse("ira_basis_precision")
        amounts["Ira" + owner] = distribution
        amounts["Basis" + owner] = basis
        amounts["Value" + owner] = value
    if sum(a.gross for a in accounts.values()) != gross:
        _refuse("ira_distributions")
    if sum(a.taxable for a in accounts.values()) != (
        federal.get("taxable_ira_distributions") or 0
    ):
        _refuse("taxable_ira_distributions")
    return amounts


def _pension_inputs(federal, plan):
    annual = federal.get("pensions", 0)
    if plan is None:
        if annual:
            _refuse("pension_basis")
        return {}
    if plan == "fully_taxable_nj" and annual:
        return {}
    if not isinstance(plan, LevelPension) or not annual:
        _refuse("pension_basis")
    if (
        federal["filing_status"] not in (STATUS["S"], STATUS["J"])
        or not federal["filer_65_or_older"]
    ):
        _refuse("pension_owner")
    if plan.start not in (date(2025, 1, 1), date(2026, 1, 1)):
        _refuse("pension_start")
    if 12 * _money(plan.level_monthly_payment, "level_monthly_payment") != annual:
        _refuse("level_monthly_payment")
    basis = _money(plan.contributed, "pension_basis")
    if basis and type(plan.employer) is not bool:
        _refuse("employer_contributed")
    expected = _money(plan.expected, "expected_return")
    if expected < max(annual, basis):
        _refuse("expected_return")
    prior = _money(plan.recovered, "prior_nj_recovery")
    if plan.start == date(2025, 1, 1):
        if not plan.employer or basis > annual * 3 or prior != min(basis, annual):
            _refuse("prior_nj_recovery")
    elif prior:
        _refuse("prior_nj_recovery")
    if (
        not (plan.employer and basis <= annual * 3)
        and (Fraction(basis) * Fraction(annual) * 100 / Fraction(expected)).denominator
        != 1
    ):
        _refuse("expected_return_precision")
    return dict(
        Contributed=basis,
        Recovered=prior,
        Employer=plan.employer is True,
        Expected=expected,
    )


def _state_inputs(federal, state):
    inputs = state.copy()
    box16 = inputs.pop("box16")
    inputs["WageAdd"] = inputs.pop("deferral_403b", 0)
    accounts = inputs.pop("ira_accounts", {})
    plan = inputs.pop("pension_plan", None)
    inputs.update(_ira_inputs(federal, accounts))
    if accounts and plan:
        _refuse("pension_plan")
    if (
        isinstance(plan, LevelPension)
        and state["Age62"] != state["Partner62"]
        and federal["filing_status"] == STATUS["J"]
    ):
        _refuse("pension_owner")
    inputs.update(_pension_inputs(federal, plan))
    inputs.pop("same_home", None)
    shares = inputs.pop("owners", {})
    if (
        federal["filing_status"] == STATUS["J"]
        and inputs["Age62"] != inputs["Partner62"]
    ):
        if shares.keys() - set(OWNER_FIELDS) - set(INVESTMENTS):
            _refuse("owners")
        investments = _eligible_investments(
            federal, shares, 0 if inputs["Age62"] else 1
        )
        shares = {
            key: _share(shares.get(key), key, signed=key.startswith("business_"))
            for key in OWNER_FIELDS
        }
        totals = dict(
            wages=box16,
            pension=federal.get("taxable_pensions", 0),
            business=federal.get("filer_self_employment_income", 0)
            + federal.get("spouse_self_employment_income", 0)
            + federal.get("self_employment_income", 0),
            other=federal.get("taxable_interest", 0)
            - inputs.get("Treasury", 0)
            + inputs.get("OtherMuni", 0)
            + inputs.get("OtherUnearned", 0),
        )
        for kind, total in totals.items():
            if (
                sum(shares[key] for key in OWNER_FIELDS if key.startswith(kind + "_"))
                != total
            ):
                raise DevelopmentRefusalError(
                    "NJ ownership amounts must sum to the household amount",
                    stage="prepare",
                    field=kind,
                )
        for side, owner in (("p", "filer"), ("s", "spouse")):
            if shares["business_" + side] != federal.get(
                owner + "_self_employment_income", 0
            ):
                _refuse("business_" + side)
        inputs["PartnerPension"] = shares["pension_s"]
        eligible = "p" if inputs["Age62"] else "s"
        amount = (
            shares["wages_" + eligible]
            + max(0, shares["business_" + eligible])
            + shares["other_" + eligible]
            + shares["other_joint"] / 2
            + investments
        )
        if Decimal(str(float(amount))) != amount:
            _refuse("owners")
        inputs["EligibleOther"] = amount
    return inputs


def _evaluate(federal, state, *, lines=None):
    """Keep the federal admission checks and bind only the NJ extension."""
    if lines is None and type(federal.get("eitc_eligible")) is not bool:
        _refuse("eitc_eligible")
    _scope(federal, state)
    mixed = (
        federal["filing_status"] == STATUS["J"] and state["Age62"] != state["Partner62"]
    )
    state = _state_inputs(federal, state)
    v, route, prepared, result = state_credit_projection(federal)
    if (
        route == "document"
        and result.federal_earned_income_credit
        and v["apart_last_six_months"] is None
    ):
        _refuse("apart_last_six_months")
    loaded = _year()
    overrides = {
        loaded.coverage["input_nodes"]["nj_1040_" + k]: float(v)
        for k, v in state.items()
    }
    assert all(prepared.node_inputs[k] == 0 for k in overrides)
    values = _evaluate_prepared(
        loaded,
        replace(prepared, node_inputs=prepared.node_inputs | overrides),
        additional_outputs=(lines or LINES) | {"required": "nj_1040_Required"},
    )

    readings = []
    if mixed:
        readings.extend(
            (
                "nj.28a.eligible_pension",
                "nj.worksheet_d.eligible_share",
                "nj.worksheet_d.own_category_floor",
            )
        )
    if state["Age62"] or state["Partner62"]:
        readings.extend(
            ("nj.worksheet_d.total_income", "nj.worksheet_d.unused_exclusion")
        )
    values["readings"] = tuple(readings)
    return values


STATE_ONLY = {f"NJ26-C1-M-TI{income}" for income in (999999, 1000000, 1000001)}


def _separate_wages(federal):
    """Isolate NJ arithmetic on three wages-only federal refusal controls."""
    loaded = _year()
    runtime = loaded.graph.runtime(_filing_status_to_runtime(federal["filing_status"]))
    for key in loaded.graph.input_names():
        runtime.set(key, float(federal["w2_income"]) if key == "wages_First" else 0.0)
    return {
        key: runtime.eval(node)
        for key, node in LINES.items()
        if not key.startswith("fed_")
    } | {"required": runtime.eval("nj_1040_Required")}


# GIT-1 & 2 pp. 21-26 supersede the percentage and owner readings.
# Check earlier lines here and the corrected rules in the bulletin cases.
SUPERSEDED = {
    f"NJ26-C3-J-SPLIT-L27-{total}"
    for total in (100001, 124999, 125000, 125001, 149999, 150000)
} | {f"NJ26-C3-{status}-WSD-W{w}" for status in "SMJHQ" for w in (2999, 3000)}
UPSTREAM = {
    "l13",
    "l15",
    "l16a",
    "l16b",
    "l17",
    "l18",
    "l19",
    "l20a",
    "l23",
    "l27",
    "ex28a_lineA",
}


def _expected(row):
    return {
        key: float(Decimal(row[key].removeprefix("PROV_")))
        for key in LINES
        if row[key]
        and (row["id"] not in STATE_ONLY or not key.startswith("fed_"))
        and (row["id"] not in SUPERSEDED or key in UPSTREAM)
        # The raw chart used the combined pension even if only the
        # younger spouse received one. The actual exclusion is zero.
        and not (key == "ex28a_lineB_raw" and "J-YOUNGER" in row["id"])
    }


def _case(row):
    if row["id"] in SUPERSEDED:
        return "superseded-upstream-only-" + row["id"]
    provisional = any(v.startswith("PROV_") for v in row.values())
    return ("provisional-draft-eic-" if provisional else "") + row["id"]


def test_evidence():
    """Pin the delivered bytes and the number of provisional returns."""
    assert (
        hashlib.sha256(FILE.read_bytes()).hexdigest()
        == "bbf764477aa0f6f7c4f05720f3de8b819cc83e9f91c53a2669b428c52d0efa7f"
    )
    assert len(ROWS) == 380
    assert {
        r["id"] for r in ROWS if "ALT_28A" in r["flags"] or "WSD_CAP" in r["flags"]
    } == SUPERSEDED
    assert sum(_case(r).startswith("provisional-") for r in ROWS) == 50


@pytest.mark.parametrize("row", ROWS, ids=_case)
def test_resident(row):
    """Compare reached lines exactly after a single conversion to float."""
    federal, state = _request(row)
    if row["id"] in STATE_ONLY:
        with pytest.raises(DevelopmentRefusalError) as error:
            _evaluate(federal, state)
        assert (error.value.stage, error.value.field) == (
            "evaluate",
            "us_form_6251_SeparateAdjustment",
        )
        assert not any(value for key, value in state.items() if key != "box16")
        values = _separate_wages(federal)
    else:
        values = _evaluate(federal, state)
    if row["id"] not in SUPERSEDED:
        assert values["required"] == int(row["filing_required_line29"] == "yes")
    expected = _expected(row)
    assert {k: values[k] for k in expected} == expected
    if row["pt_election"]:
        assert (values["l41"] > 0) == row["pt_election"].startswith("deduction")
        assert (values["l56"] > 0) == (row["pt_election"] == "credit")


SUPPLEMENT = FILE.parent / "wsd/cases.csv"
with SUPPLEMENT.open(encoding="utf-8") as stream:
    WORKSHEET = list(csv.DictReader(stream))


def _worksheet_request(row):
    """Assign pension and wages to the primary and split joint interest equally."""
    status = row["status"]
    w = Decimal(row["W_line15"])
    pension = Decimal(row["P_line20a"])
    interest = Decimal(row["I_line16a"])
    children = int(row["qualifying_children"])
    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        w2_income=w,
        pensions=pension,
        taxable_pensions=pension,
        taxable_interest=interest,
        num_dependents=children,
        num_ctc_dependents=children,
        num_eitc_children=children,
        eitc_eligible=status != "M",
        lived_with_spouse=True if status == "M" else None,
    )
    state = dict(
        pension_plan="fully_taxable_nj" if pension else None,
        box16=w,
        Age62=int(row["primary_age"]) >= 62,
        Partner62=status == "J" and int(row["spouse_age"]) >= 62,
        PartnerPension=0,
        EligibleOther=0,
        Students=0,
        OtherDependents=0,
        UnderSix=0,
        Treasury=0,
        OtherMuni=0,
        Medical=0,
        Property=0,
        Rent=0,
        AgeOnly=False,
    )
    if status == "J" and state["Age62"] != state["Partner62"]:
        state["owners"] = dict(
            wages_p=w,
            wages_s=0,
            business_p=0,
            business_s=0,
            pension_p=pension,
            pension_s=0,
            other_p=interest if row["interest_owner"] == "primary" else 0,
            other_s=0,
            other_joint=interest if row["interest_owner"] == "joint" else 0,
        )
    return federal, state


def test_supplement():
    """Pin the independent Worksheet D cases."""
    assert (
        hashlib.sha256(SUPPLEMENT.read_bytes()).hexdigest()
        == "272cb21ea89ff934cd22de55ae8a27d58d68267a52f4fe0387afa91733c15693"
    )
    assert len(WORKSHEET) == 720


@pytest.mark.parametrize("field", OWNER_FIELDS)
def test_mixed_age_requires_ownership(field):
    """Require the spouse share even when it is zero."""
    federal, state = _worksheet_request(
        next(r for r in WORKSHEET if r["config"] == "J62-60-Ijoint")
    )
    del state["owners"][field]
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(federal, state)
    assert error.value.field == field


@pytest.mark.parametrize("kind", ["wages", "business", "pension", "other"])
def test_ownership_must_reconcile(kind):
    """Do not admit an ownership split that contradicts the supplied total."""
    federal, state = _worksheet_request(
        next(r for r in WORKSHEET if r["config"] == "J62-60-Ijoint")
    )
    state["owners"][kind + "_p"] += 1
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(federal, state)
    assert error.value.field == kind


def _worksheet_expected(row):
    columns = dict(
        l27="L27_line27",
        l13="l13_total_exemptions",
        ex28a_lineA="l28a_lineA",
        ex28a_lineB_raw="l28a_lineB_exact",
        wsD_1="wsD1_exact",
        wsD_2="wsD2_CU",
        l28a="l28a_CU",
        wsD_8="wsD8",
    )
    # D1 is exact in the graph. CU rounds the worksheet intermediate,
    # with the same 28b once the entered cents of 28a are subtracted.
    mixed = row["config"] in {"J62-60-Iprim", "J62-60-Ijoint"}
    suffix = "_capB_CU" if mixed else "_CU"
    for key in ("l28b", "l28c", "l29", "l39", "l43"):
        columns[key] = key + suffix
    columns["l42"] = "l39" + suffix if mixed else "l42_CU"
    return {k: float(Decimal(row[col])) for k, col in columns.items() if row[col]}


@pytest.mark.parametrize("row", WORKSHEET, ids=lambda r: r["case_id"])
def test_worksheet_d(row):
    """Compare the entered cents with the qualifying-owner worksheet reading."""
    values = _evaluate(*_worksheet_request(row))
    expected = _worksheet_expected(row)
    assert {k: values[k] for k in expected} == expected


BULLETIN = FILE.parent / "bulletin"
with (BULLETIN / "cases.csv").open(encoding="utf-8") as stream:
    CORRECTIONS = {row["case_id"]: row for row in csv.DictReader(stream)}
with (BULLETIN / "examples.csv").open(encoding="utf-8") as stream:
    PUBLISHED = list(csv.DictReader(stream))


def test_bulletin_files():
    """Pin the independently verified derivation and transcription separately."""
    assert len(CORRECTIONS) == 300
    assert len(PUBLISHED) == 55
    assert (
        hashlib.sha256((BULLETIN / "cases.csv").read_bytes()).hexdigest()
        == "3a847bf1ca159f20442386f40e010a0e98d3ba60fa7bba9c73f95b3084b5dd4f"
    )
    assert (
        hashlib.sha256((BULLETIN / "examples.csv").read_bytes()).hexdigest()
        == "330a30358e15b717e0fafa07bb79c503a460c17adbbf23101d3d3164baaec364"
    )


def _bulletin_request(row):
    status = {"MFJ": "J", "S": "S", "MFS": "M", "HOH": "H"}[row["filing_status"]]

    def amount(name):
        return Decimal(row[name])

    def total(name):
        return sum(amount(name + "_" + k) for k in ("p", "s", "joint"))

    def both(name):
        return amount(name + "_p") + amount(name + "_s")

    pension = both("pension")
    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        w2_income=both("wages"),
        pensions=pension,
        taxable_pensions=pension,
        taxable_interest=total("interest"),
        filer_65_or_older=int(row["age_p"]) >= 65,
        spouse_65_or_older=int(row["age_s"] or 0) >= 65,
        filer_self_employment_income=amount("business_p"),
        spouse_self_employment_income=amount("business_s"),
        filer_social_security_wages=amount("wages_p"),
        spouse_social_security_wages=amount("wages_s"),
    )
    state = dict(
        pension_plan="fully_taxable_nj" if pension else None,
        box16=both("wages"),
        Age62=int(row["age_p"]) >= 62,
        Partner62=int(row["age_s"] or 0) >= 62,
        SpecialEligible=row["special_exclusion_eligible"] == "Y",
        OtherUnearned=total("other_unearned"),
    )
    if status == "J" and state["Age62"] != state["Partner62"]:
        state["owners"] = {
            field: amount(field)
            for field in OWNER_FIELDS
            if not field.startswith("other_")
        }
        for owner in ("p", "s", "joint"):
            state["owners"]["other_" + owner] = amount("interest_" + owner) + amount(
                "other_unearned_" + owner
            )
    return federal, state


BULLETIN_LINES = {
    **{
        key: LINES[key]
        for key in (
            "l15",
            "l16a",
            "l18",
            "l20a",
            "l27",
            "l28a",
            "l28b",
            "l28c",
            "l29",
            "l38",
            "l39",
            "l42",
            "l43",
        )
    },
    "l28a_lineA": LINES["ex28a_lineA"],
    "l28a_lineB": LINES["ex28a_lineB_raw"],
    "wsd1": LINES["wsD_1"],
    "wsd2": LINES["wsD_2"],
    "wsd3": LINES["wsD_3"],
    "wsd4": LINES["l15"],
    "wsd5": LINES["l18"],
    "wsd8": LINES["wsD_8"],
    "wsd9": LINES["wsD_9"],
    "exemptions": LINES["l13"],
    "special": "nj_1040_Special",
    "required": "nj_1040_Required",
}


def _bulletin_values(row):
    federal, state = _bulletin_request(row)
    if row["group"] != "e":
        return _evaluate(federal, state, lines=BULLETIN_LINES)
    # The bulletin leaves the nature of residual unearned income unspecified.
    # Reproduce the state lines without imputing any federal classification.
    status = federal["filing_status"]
    raw = {
        "nj_1040_" + key: value for key, value in _state_inputs(federal, state).items()
    }
    raw.update(
        wages_First=federal["w2_income"],
        wages_L5b_taxable_pension=federal["taxable_pensions"],
        us_schedule_b_L1_interest=federal["taxable_interest"],
        us_schedule_1_FirstBusiness=federal["filer_self_employment_income"],
        us_schedule_1_SecondBusiness=federal["spouse_self_employment_income"],
        us_schedule_1a_Filer65=federal["filer_65_or_older"],
        us_schedule_1a_Spouse65=federal["spouse_65_or_older"],
    )
    graph = _year().graph
    assert raw.keys() <= set(graph.input_names())
    runtime = graph.runtime(_filing_status_to_runtime(status))
    for name in graph.input_names():
        runtime.set(name, float(raw.get(name, 0)))
    return {key: runtime.eval(node) for key, node in BULLETIN_LINES.items()}


def _bulletin_expected(row):
    required = row["required_p21_line29"] == "Y"
    values = {"required": int(required)}
    for key in BULLETIN_LINES:
        if key == "required" or (
            not required and key in ("exemptions", "l38", "l39", "l42", "l43")
        ):
            continue
        if row["qual_28a"] != "Y" and key in ("l28a_lineA", "l28a_lineB"):
            continue
        column = "l28a_lineB_exact" if key == "l28a_lineB" else key
        if row[column]:
            values[key] = float(Decimal(row[column]))
    return values


@pytest.mark.parametrize("case_id", CORRECTIONS)
def test_retirement_derivation(case_id):
    """Independent 2026 derivations, including 15 reconstructions with added facts."""
    row = CORRECTIONS[case_id]
    values = _bulletin_values(row)
    expected = _bulletin_expected(row)
    assert {k: values[k] for k in expected} == expected
    if not expected["required"]:
        assert values["l43"] == 0


def _published_case(row):
    marks = []
    key = row["maps_to_cases_column"] or "l20a"
    if row["example_id"] == "E09" and key == "wsd9":
        marks.append(
            pytest.mark.xfail(
                strict=True,
                raises=AssertionError,
                reason="E09 caps the exclusion at income. Worksheet D line 9 and E14/E15 use the full unused amount.",
            )
        )
    return pytest.param(
        row, id=f"published-{row['example_id']}-p{row['page']}-{key}", marks=marks
    )


@pytest.mark.parametrize("figure", [_published_case(row) for row in PUBLISHED])
def test_published_retirement_example(figure):
    """GIT-1 & 2 (January 2026) concerns an earlier year, with a 2024 chart.

    The 2026 text differs on the eligible pension percentage and the E09 cap.
    """
    row = CORRECTIONS["e-" + figure["example_id"]]
    key = figure["maps_to_cases_column"] or "l20a"
    assert _bulletin_values(row)[key] == float(Decimal(figure["published_value"]))


@pytest.mark.parametrize(
    "field",
    [
        "spouse_blind",
        "taxable_ira_distributions",
        "ira_distributions",
        "schedule_1_income",
        "capital_loss_carryover",
        "num_dependents",
        "ordinary_dividends",
        "long_term_capital_gains",
        "short_term_capital_gains",
        "rental_income",
    ],
)
def test_joint_scope(field):
    """Refuse unmapped transfers and mixed-age amounts without an owner."""
    federal, state = _worksheet_request(
        next(r for r in WORKSHEET if r["config"] == "J62-60-Ijoint")
    )
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(federal | {field: federal.get(field, 0) + 1}, state)
    assert error.value.field == field


@pytest.mark.parametrize(
    "field,value",
    [
        ("same_home", False),
        ("same_home", None),
        ("box16", None),
        ("box16", 1),
        ("SpecialEligible", True),
        ("part_year", True),
        ("Treasury", 1_000_000),
    ],
)
def test_separate_scope(field, value):
    """A half-share requires the same main home and NJ wages must reconcile."""
    federal, state = _request(
        next(r for r in ROWS if r["status"] == "M" and int(r["rent_total"]) > 0)
    )
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(federal, state | {field: value})
    assert error.value.field == field
