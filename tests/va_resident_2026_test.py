"""Virginia 760. Independent derivation and published figures in fixtures/states/va-2026."""

import csv
import hashlib
from dataclasses import dataclass, replace
from decimal import Decimal
from pathlib import Path

import pytest

from tenforty import FederalItemized
from tenforty.federal.projection import _year
from tests.development_runner import DevelopmentRefusalError, _evaluate_prepared
from tests.fixtures.ordinary_lines_2026 import STATUS
from tests.fixtures.state_credit_projection import (
    SEPARATION_FIELDS,
    state_credit_projection,
)

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/states/va-2026"
with (ROOT / "cases.csv").open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))
with (ROOT / "hand_checks.csv").open(encoding="utf-8") as stream:
    CHECKS = {r["check_id"]: r for r in csv.DictReader(stream)}


def _request(row):
    """Use separate amounts and the recorded C2 ownership stipulations."""

    def amount(k):
        return Decimal(row[k] or 0)

    if row["dependent_parent"] == "AS_STATED":
        _refuse("dependent_parent")
    joint = row["fed_status"] == "J"
    separate = row["fed_status"] == "M"
    children = int(row["children"])
    a, b = amount("age_you"), amount("age_spouse")
    paid, property_tax, mortgage = map(
        amount,
        (
            "itemize_state_income_tax",
            "itemize_real_estate_tax",
            "itemize_mortgage_interest",
        ),
    )
    itemize = row["fed_deduction_election"] == "itemized"
    pension = amount("pension_you") + amount("pension_spouse")
    treasury = amount("treasury_interest")
    federal = dict(
        year=2026,
        filing_status=STATUS[row["fed_status"]],
        w2_income=amount("wages_you") + amount("wages_spouse"),
        taxable_interest=treasury + amount("other_taxable_interest"),
        tax_exempt_interest=amount("md_muni_interest") + amount("va_muni_interest"),
        unemployment_compensation=amount("unemployment"),
        social_security_benefits=amount("ss_benefits"),
        pensions=pension,
        taxable_pensions=pension,
        num_dependents=children,
        num_ctc_dependents=children,
        num_eitc_children=children,
        filer_65_or_older=a >= 65,
        spouse_65_or_older=b >= 65,
        filer_blind=row["blind_you"] == "Y",
        spouse_blind=row["blind_spouse"] == "Y",
        lived_with_spouse=True if separate else None,
        eitc_eligible=not separate and bool(children or 25 <= a < 65 or 25 <= b < 65),
        standard_or_itemized=row["fed_deduction_election"].title(),
        state_and_local_taxes=paid + property_tax,
        federal_itemized=FederalItemized(
            regular_tax=float(mortgage), amt=float(mortgage)
        )
        if row["itemize_mortgage_interest"]
        else None,
    )
    if joint and treasury and row["treasury_owner"] not in ("you", "spouse"):
        _refuse("PartnerTreasury")
    # For C2 the derivation expressly assigns bank interest, out-of-state
    # interest, benefits and unemployment to the primary. Only Treasury
    # ownership varies across the resident controls.
    owned = treasury if row["treasury_owner"] == "spouse" else 0
    state = dict(
        Treasury=treasury,
        OtherMuni=amount("md_muni_interest"),
        FlatA=a == 88,
        FlatB=b == 88,
        PartnerWages=amount("wages_spouse")
        if row["wages_spouse"] or not joint
        else None,
        PartnerPension=amount("pension_spouse"),
        PartnerInterest=owned,
        PartnerUI=0,
        PartnerBenefits=0,
        PartnerAddition=0,
        PartnerTreasury=owned,
        SeparateVagi=amount("mfs_other_spouse_vagi")
        if row["mfs_other_spouse_vagi"] or not separate
        else None,
        StatePaid=paid,
        Property=property_tax,
        Mortgage=mortgage,
        election=row["va_deduction_election"].title(),
        spouse_itemizes="MFS spouse claims standard" in row["description"] or itemize,
    )
    if a >= 65 or b >= 65:
        state["age_credit_election"] = "E1"
    return federal, state


def _refuse(field):
    raise DevelopmentRefusalError(
        f"Check Virginia resident fact {field}", stage="prepare", field=field
    )


FEDERAL_FIELDS = set(
    """year filing_status w2_income taxable_interest tax_exempt_interest
unemployment_compensation social_security_benefits pensions taxable_pensions num_dependents
num_ctc_dependents num_eitc_children filer_65_or_older spouse_65_or_older filer_blind
spouse_blind lived_with_spouse eitc_eligible standard_or_itemized state_and_local_taxes federal_itemized""".split()
)
RESIDENT_FIELDS = set(
    """Treasury OtherMuni FlatA FlatB PartnerWages PartnerPension PartnerInterest PartnerUI
PartnerBenefits PartnerAddition PartnerTreasury SeparateVagi StatePaid Property Mortgage election spouse_itemizes""".split()
)


TRANSFERS = {
    "ordinary_dividends",
    "qualified_dividends",
    "short_term_capital_gains",
    "long_term_capital_gains",
    "ira_distributions",
    "taxable_ira_distributions",
}
ALLOCATIONS = {
    "partner_rental",
    "partner_prize",
    "rental_loss_basis",
    "prize_non_earned",
    "active_no_depreciation",
    "PartnerDividends",
    "PartnerIRA",
    "PartnerShort",
    "PartnerLong",
    "spouse_adjusted_federal_agi",
    "separate_spouse_under_65",
    "age_credit_election",
    "family",
}


ACTIVITY = set(
    """self_employment_income filer_self_employment_income spouse_self_employment_income
filer_social_security_wages spouse_social_security_wages rental_income schedule_1_income""".split()
)


def _activity(federal, state):
    joint = federal["filing_status"] == STATUS["J"]
    rent = federal.get("rental_income", 0)
    prize = federal.get("schedule_1_income", 0)
    active = state.pop("active_no_depreciation", None)
    source = state.pop("prize_non_earned", None)
    allowed = state.pop("rental_loss_basis", None)
    if joint and federal.get("self_employment_income"):
        _refuse("self_employment_income")
    if prize and (prize < 0 or source is not True):
        _refuse("schedule_1_income")
    if rent < 0 and allowed != "complete_disposition":
        if (
            allowed != "active_allowance"
            or rent < -25000
            or federal["filing_status"] == STATUS["M"]
        ):
            _refuse("rental_loss_basis")
    business = any(federal.get(k) for k in ACTIVITY if k.endswith("employment_income"))
    if business:
        if active is not True:
            _refuse("active_no_depreciation")
        if joint:
            for owner in ("filer", "spouse"):
                for key in ("_self_employment_income", "_social_security_wages"):
                    if federal.get(owner + key) is None:
                        _refuse(owner + key)
    if business or rent or prize:
        if federal["standard_or_itemized"] != "Standard":
            _refuse("standard_or_itemized")
        for field in (
            *sorted(TRANSFERS),
            "pensions",
            "unemployment_compensation",
            "social_security_benefits",
            "taxable_interest",
            "tax_exempt_interest",
            "filer_blind",
            "spouse_blind",
        ):
            if federal.get(field):
                _refuse(field)
    total = 0
    for key, amount in (("partner_rental", rent), ("partner_prize", prize)):
        part = state.pop(key, None)
        if joint and amount and part is None:
            _refuse(key)
        if part is not None:
            if (not joint and part) or not min(0, amount) <= part <= max(0, amount):
                _refuse(key)
            total += part
    return total


def _partner_investments(federal, state):
    joint = federal["filing_status"] == STATUS["J"]
    investments = 0
    gains = 0
    for key, field in (
        ("ordinary_dividends", "PartnerDividends"),
        ("taxable_ira_distributions", "PartnerIRA"),
        ("short_term_capital_gains", "PartnerShort"),
        ("long_term_capital_gains", "PartnerLong"),
    ):
        total = federal.get(key, 0)
        if total is None:
            _refuse(key)
        share = state.pop(field, None)
        if share is None:
            if joint and total:
                _refuse(key)
            continue
        if (not joint and share) or not min(0, total) <= share <= max(0, total):
            _refuse(field)
        if field in ("PartnerShort", "PartnerLong"):
            gains += share
        else:
            investments += share
    if joint:
        gain = federal.get("short_term_capital_gains", 0) + federal.get(
            "long_term_capital_gains", 0
        )
        # The evidence covers one owner or equal ownership of a limited loss.
        if gain < -3000:
            if gains not in (0, gain, gain / 2):
                _refuse("PartnerLong")
            gains = -3000 * (gains / gain)
    return investments + gains


@dataclass(frozen=True)
class Family:
    """Full-year wage household with dependent income limited to wages or a parent's pension."""

    maintained_home: bool
    dependent_wages: int
    parent_claimed: bool
    parent_pension: int | None
    parent_files: bool | None
    age_or_blind_benefits_elsewhere: bool | None
    apart_last_six_months: bool | None
    separation_agreement_or_decree: bool | None
    separate_homes_at_year_end: bool | None
    credit: str | None
    spouse_claims_age_deduction_or_age_or_blind_exemption: bool | None = None
    spouse_claims_low_income_credit: bool | None = None


def _family_scope(federal, state):
    family = state.get("family")
    if not isinstance(family, Family):
        _refuse("family")
    if federal["standard_or_itemized"] != "Standard":
        _refuse("standard_or_itemized")
    for key in (
        "taxable_interest",
        "tax_exempt_interest",
        "social_security_benefits",
        "unemployment_compensation",
        "pensions",
        *sorted(TRANSFERS | ACTIVITY),
    ):
        if federal.get(key):
            _refuse(key)
    if (
        federal["filing_status"] in (STATUS["H"], STATUS["Q"])
        and family.maintained_home is not True
    ):
        _refuse("maintained_home")
    if type(family.parent_claimed) is not bool:
        _refuse("parent_claimed")
    if family.parent_claimed:
        if (
            type(family.parent_pension) is not int
            or not 0 <= family.parent_pension < 5300
        ):
            _refuse("parent_pension")
        if family.parent_files is not False:
            _refuse("parent_files")
    elif family.parent_pension:
        _refuse("parent_claimed")
    if (
        federal["filing_status"] != STATUS["M"]
        and family.age_or_blind_benefits_elsewhere is not False
    ):
        _refuse("age_or_blind_benefits_elsewhere")
    for key in ("num_dependents", "num_ctc_dependents", "num_eitc_children"):
        if type(federal[key]) is not int or not 0 <= federal[key] <= 4:
            _refuse(key)
    if (
        federal["num_dependents"]
        < federal["num_ctc_dependents"] + family.parent_claimed
    ):
        _refuse("num_dependents")
    if (
        type(family.dependent_wages) is not int
        or family.dependent_wages < 0
        or (
            family.dependent_wages
            and federal["num_dependents"] <= family.parent_claimed
        )
    ):
        _refuse("dependent_wages")
    if federal["filing_status"] == STATUS["M"]:
        # Schedule ADJ counts the couple and their one child. Additional
        # dependents on the separate spouse's return would also affect line 11.
        if family.maintained_home is not False:
            _refuse("maintained_home")
        for key in ("num_dependents", "num_ctc_dependents", "num_eitc_children"):
            if federal[key] != 1:
                _refuse(key)
        for key in (
            "apart_last_six_months",
            "separation_agreement_or_decree",
            "separate_homes_at_year_end",
        ):
            value = getattr(family, key)
            if value is not None and type(value) is not bool:
                _refuse(key)
        if (
            federal["lived_with_spouse"] is False
            and family.apart_last_six_months is False
        ):
            _refuse("lived_with_spouse")
        if (
            federal["eitc_eligible"]
            and family.apart_last_six_months is False
            and family.separate_homes_at_year_end is False
        ):
            # This family input is a claim of eligibility, including Rule 3.
            _refuse("eitc_eligible")
        if type(state["SeparateVagi"]) is not int or state["SeparateVagi"] < 0:
            _refuse("SeparateVagi")

    if family.credit not in ("none", "N", "R"):
        _refuse("credit")


def _scope(federal, state):
    for facts, fields in (
        (federal.keys() - TRANSFERS - ACTIVITY - SEPARATION_FIELDS, FEDERAL_FIELDS),
        (state.keys() - ALLOCATIONS, RESIDENT_FIELDS),
    ):
        for field in sorted(facts ^ fields):
            _refuse(field)
    if federal["filing_status"] != STATUS["J"]:
        for field in ("spouse_65_or_older", "spouse_blind"):
            if federal[field]:
                _refuse(field)
    if "family" in state:
        _family_scope(federal, state)
    else:
        children = federal["num_ctc_dependents"]
        if children != federal["num_dependents"] or children > 3:
            _refuse("num_dependents")
        if federal["num_eitc_children"] != children:
            _refuse("num_eitc_children")
    if type(federal["eitc_eligible"]) is not bool:
        _refuse("eitc_eligible")
    if federal["pensions"] is None:
        _refuse("pensions")
    if (
        federal["taxable_pensions"] is None
        or not 0 <= federal["taxable_pensions"] <= federal["pensions"]
    ):
        _refuse("taxable_pensions")
    for field, base in (
        ("Treasury", "taxable_interest"),
        ("OtherMuni", "tax_exempt_interest"),
    ):
        if not 0 <= state[field] <= federal[base]:
            _refuse(field)
    for field, owner in (
        ("FlatA", "filer_65_or_older"),
        ("FlatB", "spouse_65_or_older"),
    ):
        if type(state[field]) is not bool or (state[field] and not federal[owner]):
            _refuse(field)
    if state["FlatB"]:
        _refuse("FlatB")

    if federal["filing_status"] != STATUS["J"]:
        for field in OWNERS:
            if state[field] != 0:
                _refuse(field)
    if federal["filing_status"] != STATUS["M"] and state["SeparateVagi"]:
        _refuse("SeparateVagi")
    if state["election"] not in ("Standard", "Itemized"):
        _refuse("standard_or_itemized")
    for field in ("StatePaid", "Property", "Mortgage"):
        if state[field] < 0:
            _refuse(field)
    if state["StatePaid"] + state["Property"] != federal["state_and_local_taxes"]:
        _refuse("state_and_local_taxes")
    mortgage = federal["federal_itemized"] or FederalItemized(regular_tax=0, amt=0)
    if mortgage.regular_tax != state["Mortgage"] or mortgage.amt != state["Mortgage"]:
        _refuse("Mortgage")


def _evaluate(federal, state):
    _scope(federal, state)
    state = state.copy()
    family = state.pop("family", None)
    if family:
        state["AdditionalClaims"] = (
            federal["num_dependents"] - federal["num_ctc_dependents"]
        )
        state["DependentVagi"] = family.dependent_wages + (family.parent_pension or 0)
        state["CreditOption"] = {"none": 1, "N": 2, "R": 3}[family.credit]
    allowance = (
        federal.get("rental_income", 0) < 0
        and state.get("rental_loss_basis") == "active_allowance"
    )
    state["PartnerOther"] = _activity(federal, state)
    choice = state.pop("age_credit_election", None)
    if choice not in (None, "E1", "E2"):
        _refuse("age_credit_election")
    older = federal["filer_65_or_older"] or federal["spouse_65_or_older"]
    if not older:
        choice = None
    if federal["standard_or_itemized"] == "Itemized" and (
        any(federal.get(k) for k in TRANSFERS)
        or federal["pensions"] != federal["taxable_pensions"]
        or state["PartnerBenefits"]
        or state.get("spouse_adjusted_federal_agi") is not None
        or (choice == "E2" and older)
    ):
        _refuse("standard_or_itemized")
    state["PartnerInvestments"] = _partner_investments(federal, state)
    for parent, portion in (
        ("ordinary_dividends", "qualified_dividends"),
        ("ira_distributions", "taxable_ira_distributions"),
    ):
        if federal.get(parent, 0) is None or (
            federal.get(portion) and parent not in federal
        ):
            _refuse(parent)
        if federal.get(portion, 0) is None or (
            federal.get(parent) and portion not in federal
        ):
            _refuse(portion)
        if not 0 <= federal.get(portion, 0) <= federal.get(parent, 0):
            _refuse(portion)
    separate_agi = state.pop("spouse_adjusted_federal_agi", None)
    younger = state.pop("separate_spouse_under_65", None)
    state["SeparateAfagi"] = 0
    election = state.pop("election")
    if election != federal["standard_or_itemized"]:
        _refuse("standard_or_itemized")
    spouse_itemizes = state.pop("spouse_itemizes")
    if federal["filing_status"] == STATUS["M"]:
        if spouse_itemizes != (election == "Itemized"):
            _refuse("spouse_itemizes")
        if federal["filer_65_or_older"] and not state["FlatA"]:
            if separate_agi is None or separate_agi < 0:
                _refuse("spouse_adjusted_federal_agi")
            if younger is not True:
                _refuse("separate_spouse_under_65")
            state["SeparateAfagi"] = separate_agi
    elif separate_agi is not None or younger is not None:
        _refuse("spouse_adjusted_federal_agi")
    if federal["filing_status"] == STATUS["J"]:
        for field in OWNERS:
            if state.get(field) is None:
                _refuse(field)
        for field, total in (
            ("PartnerBenefits", federal["social_security_benefits"]),
            ("PartnerWages", federal["w2_income"]),
            ("PartnerPension", federal["taxable_pensions"]),
            ("PartnerInterest", federal["taxable_interest"]),
            ("PartnerUI", federal["unemployment_compensation"]),
            ("PartnerAddition", state["OtherMuni"]),
            ("PartnerTreasury", state["Treasury"]),
        ):
            if not 0 <= state[field] <= total:
                _refuse(field)
        if (
            state["PartnerTreasury"] > state["PartnerInterest"]
            or state["Treasury"] - state["PartnerTreasury"]
            > federal["taxable_interest"] - state["PartnerInterest"]
        ):
            _refuse("PartnerTreasury")
    if state.get("SeparateVagi") is None:
        _refuse("SeparateVagi")
    residence = {k: getattr(family, k) for k in SEPARATION_FIELDS} if family else None
    _, route, prepared, projected = state_credit_projection(federal, residence)
    if (
        allowance
        and Decimal(str(projected.federal_adjusted_gross_income))
        - Decimal(str(federal["rental_income"]))
        >= 100000
    ):
        _refuse("rental_loss_basis")
    loaded = _year()

    def evaluate(claim_credit):
        facts = state | {"ForgoAge": claim_credit}
        inputs = {
            loaded.coverage["input_nodes"]["va_760_" + k]: float(v)
            for k, v in facts.items()
        }
        assert all(prepared.node_inputs[k] == 0 for k in inputs)
        return _evaluate_prepared(
            loaded,
            replace(prepared, node_inputs=prepared.node_inputs | inputs),
            additional_outputs=LINES,
        )

    blind = federal["filer_blind"] or federal["spouse_blind"]
    if choice == "E2" and blind and not family:
        _refuse("age_credit_election")
    values = evaluate(choice == "E2")
    if choice == "E2" and older and not (values["adj_l13"] or values["adj_l14"]):
        _refuse("age_credit_election")
    if older and choice is None and (family or not blind):
        other = evaluate(True)
        if (other["adj_l13"] or other["adj_l14"]) and any(
            values[k] != other[k] for k in ("L4", "L12", "L23_schedule_method")
        ):
            _refuse("age_credit_election")
    values["age_credit_election"] = (choice or "E1") if older else None
    if federal["filing_status"] == STATUS["J"] and any(
        federal.get(k) for k in ("short_term_capital_gains", "long_term_capital_gains")
    ):
        values["gain_reading"] = "va.sta.owner_gains"
    # No Virginia evidence beyond the actual federal cap, including
    # any reduction for income on the Schedule A line 5e worksheet.
    if election == "Itemized" and values["fed_scha_5d"] > values["fed_scha_5e"]:
        _refuse("state_and_local_taxes")
    if federal["filing_status"] == STATUS["J"] and any(
        federal.get(k) for k in ACTIVITY
    ):
        values["activity_reading"] = "va.sta.owner_income_and_half_se"
    if family and federal["filing_status"] == STATUS["M"]:
        # Code 58.1-339.8 B.3.c and D apply across the household.
        if values["adj_l13"] or values["adj_l14"]:
            if (
                family.spouse_claims_age_deduction_or_age_or_blind_exemption
                is not False
            ):
                _refuse("spouse_claims_age_deduction_or_age_or_blind_exemption")
        if values["adj_l14"] and family.spouse_claims_low_income_credit is not False:
            _refuse("spouse_claims_low_income_credit")
    if route in ("apart", "document") and values["adj_l14"]:
        values["separation_route"] = route
        values["eic_reading"] = "va.schedule_adj.separate_federal_earnings"
    if family:
        if family.credit != "none" and values["exB_count"]:
            _refuse("credit")
        values["credit_choice"] = family.credit
    elif values["tie"]:
        values["election_record"] = "va.schedule_adj.line17.refundable_on_tie"
    return values


OWNERS = (
    "PartnerWages",
    "PartnerInterest",
    "PartnerPension",
    "PartnerTreasury",
    "PartnerAddition",
    "PartnerBenefits",
    "PartnerUI",
)
LINES = {
    **{
        "L" + str(i): "va_760_L" + str(i) + "_" + name
        for i, name in {
            1: "agi",
            3: "base",
            4: "age",
            5: "social_security",
            7: "subtractions",
            8: "subtractions",
            9: "vagi",
            10: "itemized",
            11: "standard",
            12: "exemptions",
            14: "deductions",
            15: "income",
        }.items()
    },
    **{
        key: "va_760_" + node
        for key, node in dict(
            L2="OtherMuni",
            L4_you="AgeA",
            L4_spouse="AgeB",
            adj_l4="Treasury",
            agews_l1="Claimants",
            agews_l8_afagi="Afagi",
            agews_l11="Excess",
            agews_l14="Allowed",
            scha_pease_l7="Pease7",
            scha_pease_l9="Pease9",
            scha_17="A17",
            scha_18="A18",
            scha_19="L10_itemized",
            exA_count="Count",
            exB_count="Boxes",
            L16_schedule_method="L16_regular",
            L17_schedule_method="L17_adjustment",
            L18_schedule_method="L18_net",
            sepws_fagi_spouse="FagiB",
            sepws_sub_spouse="SubB",
            sta_l1_you="VagiA",
            sta_l1_spouse="VagiB",
            sta_l5="Sta5",
            sta_l6="Sta6",
            sta_l7="Sta7",
            sta_sched_l8="Sta8",
            sta_sched_l9="Sta9",
            sta_sched_l10="Sta10",
            adj_l10_family_vagi="FamilyVagi",
            adj_family_members="Family",
            poverty_guideline="Poverty",
            adj_l13="Adj13",
            adj_l14="Adj14",
            adj_l16b="Adj16b",
            L23_schedule_method="L23_credit",
            L27_schedule_method="L27_due",
            L28_schedule_method="L28_overpayment",
            tie="Tie",
            required="Required",
            nonrefundable_credits="Nonref",
            tax_after_nonrefundable="After",
            refundable_credits="Refundable",
        ).items()
    },
    "fed_3a": "wages_L3a_qualified",
    "fed_3b": "us_schedule_b_L6_dividends",
    "fed_4b": "wages_L4b_taxable_ira",
    "fed_5b": "wages_L5b_taxable_pension",
    "fed_7a": "us_schedule_d_Allowed",
    "fed_agi": "us_1040_L11a_agi",
    "fed_taxable_ss": "wages_L6b_taxable_benefits",
    "fed_eic": "refunds_L27a_eic",
    "fed_scha_5e": "us_schedule_a_L5e_allowed",
    "fed_scha_5d": "us_schedule_a_L5d_paid",
    "fed_itemized_total": "us_schedule_a_L18_itemized",
}


def _expected(row):
    values = {}
    for key in LINES:
        if not row.get(key):
            continue
        # Only the table chain has separate credit-component columns.
        if key in (
            "nonrefundable_credits",
            "tax_after_nonrefundable",
            "refundable_credits",
        ) and (
            row["L18"] != row["L18_schedule_method"]
            or row["credit_choice"] != row["credit_choice_schedule_method"]
        ):
            continue
        values[key] = float(Decimal(row[key].removeprefix("PROV_")))
    values["required"] = int(row["filing_required"] == "Y")
    values["tie"] = int(row["credit_choice_schedule_method"].startswith("TIE"))
    return values


def test_evidence():
    """Preserve the source rows including the seven invalid parent claims."""
    assert (
        hashlib.sha256((ROOT / "cases.csv").read_bytes()).hexdigest()
        == "adac04d29621ef19f813816ace57e684589701629a43f2130befd2f5a7068b1b"
    )
    assert (
        hashlib.sha256((ROOT / "hand_checks.csv").read_bytes()).hexdigest()
        == "342a33e28412a5c6845b9503e0ba24aac5670acfa07bd1ac27c9896de3fe27be"
    )
    assert sum(r["row_role"] == "CONFLICT_AS_STATED" for r in ROWS) == 7
    assert sum(any(v.startswith("PROV_") for v in r.values()) for r in ROWS) == 36


@pytest.mark.parametrize(
    "row",
    [r for r in ROWS if r["row_role"] != "CONFLICT_AS_STATED"],
    ids=lambda r: (
        (
            "provisional-schedule-a-"
            if any(v.startswith("PROV_") for v in r.values())
            else ""
        )
        + r["case_id"]
    ),
)
def test_form_760(row):
    """Compare with the schedule consistently, including the STA and credits."""
    federal, state = _request(row)
    if row["row_role"] == "INCOMPATIBLE_CONTROL":
        with pytest.raises(DevelopmentRefusalError) as error:
            _evaluate(federal, state)
        assert error.value.field == (
            "spouse_itemizes" if row["fed_status"] == "M" else "standard_or_itemized"
        )
        return
    result = _evaluate(federal, state)
    expected = _expected(row)
    assert {k: result[k] for k in expected} == expected
    if row["credit_block"]:
        assert result["adj_l13"] == result["adj_l16b"] == 0
    if row["fed_status"] == "M":
        assert result["fed_eic"] == result["adj_l16b"] == 0
    assert result.get("election_record") == (
        "va.schedule_adj.line17.refundable_on_tie" if expected["tie"] else None
    )


@pytest.mark.parametrize("field", OWNERS)
def test_spouse_ownership(field):
    """A joint wage split alone cannot allocate the other income."""
    federal, state = _request(next(r for r in ROWS if r["case_id"] == "C2-J-A65-all"))
    del state[field]
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(federal, state)
    assert error.value.field == field


def test_published_schedule_examples():
    """2026 Form 760 instructions pp. 14 and 36, Smiths and rate schedule."""
    federal, state = _request(next(r for r in ROWS if r["case_id"] == "C1-S-W35000"))
    federal["w2_income"] = 90000 + 8750 + 930
    assert _evaluate(federal, state)["L16_schedule_method"] == int(
        CHECKS["H092"]["expected"]
    )
    # Allocate the joint deduction to the larger earner to realize the
    # published $35,000 / $12,000 worksheet amounts after exemptions.
    federal, state = _request(next(r for r in ROWS if r["case_id"] == "C1-J-W35000"))
    federal["w2_income"] = 47000 + 17500 + 2 * 930
    state["PartnerWages"] = 12000 + 930
    result = _evaluate(federal, state)
    for line, key in zip((16, 17, 18), ("H093", "H094", "H095"), strict=True):
        assert result[f"L{line}_schedule_method"] == int(CHECKS[key]["expected"])


@pytest.mark.parametrize(
    "field",
    [
        "num_dependents",
        "ordinary_dividends",
        "self_employment_income",
        "long_term_capital_gains",
        "schedule_1_income",
        "taxable_ira_distributions",
        "state_and_local_taxes",
        "taxable_pensions",
    ],
)
def test_federal_scope(field):
    """No extra ownerless amounts on the spouse adjustment worksheet."""
    federal, state = _request(next(r for r in ROWS if r["case_id"] == "C2-J-A65-all"))
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(federal | {field: federal.get(field, 0) + 1}, state)
    assert error.value.field == field


@pytest.mark.parametrize(
    "field",
    [
        "Treasury",
        "OtherMuni",
        "Mortgage",
        "PartnerWages",
        "PartnerBenefits",
        "part_year",
    ],
)
def test_state_scope(field):
    """Refuse state-only amounts that contradict the federal transfers."""
    federal, state = _request(next(r for r in ROWS if r["case_id"] == "C1-S-W35000"))
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(federal, state | {field: 1})
    assert error.value.field == field


@pytest.mark.parametrize("field", ["spouse_65_or_older", "spouse_blind"])
def test_separate_spouse_boxes(field):
    """Form 760 limits spouse boxes to Virginia filing status 2."""
    federal, state = _request(next(r for r in ROWS if r["case_id"] == "C1-M-W35000"))
    federal.update(w2_income=60000)
    state.update(SeparateVagi=0)
    _evaluate(federal, state)
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(federal | {field: True}, state)
    assert error.value.field == field


@pytest.mark.parametrize(
    "status,wages,paid,cap",
    [
        ("S", 300000, 30000, 40400),
        ("M", 200000, 15000, 20200),
        ("S", 515000, 30000, 37400),
    ],
)
def test_itemized_taxes_must_fit_federal_limit(status, wages, paid, cap):
    """Test admission at Schedule A line 5e and across its boundary."""
    federal, state = _request(
        next(r for r in ROWS if r["case_id"] == f"C1-{status}-W35000")
    )
    federal.update(
        w2_income=wages,
        standard_or_itemized="Itemized",
        federal_itemized=FederalItemized(regular_tax=20000, amt=20000),
    )
    state.update(
        election="Itemized",
        spouse_itemizes=status == "M",
        StatePaid=paid,
        Mortgage=20000,
    )

    def itemize(property_tax):
        return _evaluate(
            federal | {"state_and_local_taxes": paid + property_tax},
            state | {"Property": property_tax},
        )

    itemize(cap - paid)
    for amount in (cap - paid + Decimal("0.01"), 20000):
        with pytest.raises(DevelopmentRefusalError) as error:
            itemize(amount)
        assert error.value.field == "state_and_local_taxes"


@pytest.mark.parametrize(("wages", "children"), [(18000, 1), (14000, 0)])
def test_no_age_election_for_younger_filers(wages, children):
    """Schedule ADJ credits cannot be suppressed by an inapplicable waiver."""
    row = next(r for r in ROWS if r["case_id"] == "C5-S-W18000")
    federal, state = _request(row)
    assert "age_credit_election" not in state
    assert (
        _evaluate(federal, state)["L23_schedule_method"]
        == _expected(row)["L23_schedule_method"]
    )
    federal.update(
        w2_income=wages,
        num_dependents=children,
        num_ctc_dependents=children,
        num_eitc_children=children,
        eitc_eligible=True,
    )
    result = _evaluate(federal, state)
    assert result["age_credit_election"] is None
    assert result["L23_schedule_method"] > 0
    for choice in ("E1", "E2"):
        assert _evaluate(federal, state | {"age_credit_election": choice}) == result


@pytest.mark.parametrize("field", OWNERS)
def test_unknown_spouse_amount_nonjoint(field):
    """A null share cannot be passed through to the graph as a number."""
    federal, state = _request(next(r for r in ROWS if r["case_id"] == "C1-S-W35000"))
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(federal, state | {field: None})
    assert error.value.field == field
