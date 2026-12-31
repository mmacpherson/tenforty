"""Indiana full-year resident controls. See fixtures/states/in-2026/evidence.md."""

import csv
import hashlib
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tenforty.federal.projection import _year
from tests.development_runner import DevelopmentRefusalError, _evaluate_prepared
from tests.fixtures.ordinary_lines_2026 import STATUS
from tests.fixtures.state_credit_projection import (
    SEPARATION_FIELDS,
    state_credit_projection,
)

pytestmark = pytest.mark.requires_graph
FILE = Path(__file__).parent / "fixtures/states/in-2026/cases.csv"
with FILE.open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))


def _request(row, *, transfer=None):
    """Read the stated household facts, including the alternative acquisition date."""

    def amount(key):
        return Decimal(row[key] or 0)

    def county(key):
        code = row[key].split(" ")[0]
        return int(code) if code.isdigit() else None

    joint = row["filing_status"] == "J"
    separate = row["filing_status"] == "M"
    spouse_age = int(row["age_spouse"] or 0)
    age = int(row["age_filer"])
    children = row["dependents"].count("born")
    ohio = amount("ohio_muni_interest")
    acquisition = row["ohio_alternative"].partition(":")[0]
    split = row["wage_split_filer_pct"]
    federal = dict(
        year=2026,
        filing_status=STATUS[row["filing_status"]],
        w2_income=amount("W"),
        standard_or_itemized="Standard",
        taxable_interest=amount("treasury_interest"),
        tax_exempt_interest=ohio + amount("indiana_muni_interest"),
        unemployment_compensation=amount("unemployment"),
        social_security_benefits=amount("ss_gross"),
        num_dependents=children,
        num_ctc_dependents=children,
        num_eitc_children=children,
        filer_65_or_older=age >= 65,
        spouse_65_or_older=joint and spouse_age >= 65,
        filer_blind=row["blind_filer"] == "Y",
        lived_with_spouse=True if separate else None,
        eitc_eligible=not separate
        and bool(children or 25 <= age < 65 or (joint and 25 <= spouse_age < 65)),
    )
    state = dict(
        treasury_interest=amount("treasury_interest"),
        qualifying_children=children,
        dependent_kind="child" if children else None,
        treasury_owner={"T": "f", "S": "s"}.get(row["treasury_owner"]),
        bank_owner=None,
        unemployment_owner=None,
        ss_owner=None,
        joint_housing=None,
        joint_elders_lived_together=None,
        perry_ky_credit=False,
        filer_county=county("county_T_lived_worked"),
        spouse_county=county("county_S_lived_worked"),
        filer_wages=amount("W") * int(split) / 100 if split.isdigit() else None,
        transfer=transfer,
        dependent_placement="minimum",
        ohio=ohio,
        acquired_after_2011={"A": True, "B": False}.get(acquisition),
        first_year=int("Oct 2026" in row["dependents"]),
        rent=amount("rent_paid"),
        property_tax=amount("property_tax_paid"),
    )
    return federal, state


def _refuse(field):
    raise DevelopmentRefusalError(
        f"Supply {field} for this Indiana resident", stage="prepare", field=field
    )


def _county(code, field):
    if type(code) is not int or not 1 <= code <= 92:
        _refuse(field)
    return code


FEDERAL = set(
    """year filing_status w2_income standard_or_itemized taxable_interest
tax_exempt_interest unemployment_compensation social_security_benefits num_dependents
num_ctc_dependents num_eitc_children filer_65_or_older spouse_65_or_older filer_blind
lived_with_spouse eitc_eligible""".split()
)
RESIDENT = set(
    """treasury_interest qualifying_children filer_county spouse_county
filer_wages transfer ohio acquired_after_2011 first_year rent property_tax
bank_owner treasury_owner unemployment_owner ss_owner joint_housing dependent_kind
joint_elders_lived_together perry_ky_credit""".split()
)


TRANSFER_FIELDS = set(
    """ordinary_dividends qualified_dividends short_term_capital_gains long_term_capital_gains
ira_distributions taxable_ira_distributions pensions taxable_pensions""".split()
)
OWNERSHIP_FIELDS = set(
    "dividend_owner ira_recipient pension_recipient filer_net_gain spouse_net_gain".split()
)


ACTIVITY = set(
    """self_employment_income filer_self_employment_income spouse_self_employment_income
filer_social_security_wages spouse_social_security_wages rental_income schedule_1_income""".split()
)
ADDITIONAL = set(
    """business_expenses rental_owner rental_loss_allowed prize_owner
prize_non_earned allocation dependent_placement indiana_dependents parent_income parent_limit""".split()
)


def _activity(federal, state, split):
    """Validate the source and destination of each additional AGI transfer."""
    joint = federal["filing_status"] == STATUS["J"]
    business = any(federal.get(k) for k in ACTIVITY if k.endswith("employment_income"))
    rent = federal.get("rental_income", 0)
    prize = federal.get("schedule_1_income", 0)
    if not (business or rent or prize):
        return 0
    if federal["filing_status"] not in (STATUS["J"], STATUS["S"], STATUS["H"]):
        _refuse("filing_status")
    for key in (
        *sorted(TRANSFER_FIELDS),
        "taxable_interest",
        "tax_exempt_interest",
        "social_security_benefits",
        "unemployment_compensation",
        "filer_65_or_older",
        "spouse_65_or_older",
        "filer_blind",
        "spouse_blind",
    ):
        if federal.get(key):
            _refuse(key)
    if business:
        if state.get("business_expenses") not in ("none", "personal_property_tax"):
            _refuse("business_expenses")
        if joint:
            if federal.get("self_employment_income"):
                _refuse("business_owner")
            for owner in ("filer", "spouse"):
                for suffix in ("_self_employment_income", "_social_security_wages"):
                    if federal.get(owner + suffix) is None:
                        _refuse(owner + suffix)
    if rent < 0 and state.get("rental_loss_allowed") is not True:
        _refuse("rental_loss_allowed")
    if prize and (prize < 0 or state.get("prize_non_earned") is not True):
        _refuse("prize_non_earned")
    share = Decimal(0)
    for field, amount in (("rental_owner", rent), ("prize_owner", prize)):
        if not amount:
            continue
        owner = state.get(field)
        if owner not in ("f", "s") and not (field == "rental_owner" and owner == "j"):
            _refuse(field)
        if not joint and owner != "f":
            _refuse(field)
        if split:
            if state.get("allocation") == "equal" or owner == "j":
                share += Decimal(str(amount)) / 2
            elif owner == "f":
                share += Decimal(str(amount))
    if split:
        if state.get("allocation") not in ("owner", "equal"):
            _refuse("allocation")
        if type(state["transfer"]) is not bool:
            _refuse("transfer")
    return share


def _placement(state, count, split):
    if not split or not count:
        return None
    choice = state.get("dependent_placement")
    if choice == "minimum":
        # CT-40 searches at most four basic and five additional pieces.
        if count > 4 or state["qualifying_children"] + state["first_year"] > 5:
            _refuse("dependent_placement")
        return None
    units = [1000] * count + [1500] * (
        state["qualifying_children"] + state["first_year"]
    )
    if (
        not isinstance(choice, str)
        or len(choice) != len(units)
        or set(choice) - set("AB")
    ):
        _refuse("dependent_placement")
    return sum(
        unit for unit, column in zip(units, choice, strict=True) if column == "A"
    )


def _transfer_scope(federal):
    for gross in ("ira_distributions", "pensions"):
        taxable = "taxable_" + gross
        if federal.get(gross, 0) is None:
            _refuse(gross)
        if federal.get(taxable, 0) is None or (
            federal.get(gross) and taxable not in federal
        ):
            _refuse(taxable)
        if not 0 <= federal.get(taxable, 0) <= federal.get(gross, 0):
            _refuse(taxable)
    if federal.get("qualified_dividends", 0) is None or not 0 <= federal.get(
        "qualified_dividends", 0
    ) <= federal.get("ordinary_dividends", 0):
        _refuse("qualified_dividends")


def _allocated(federal, state, bank):
    if federal.get("short_term_capital_gains"):
        _refuse("short_term_capital_gains")
    long = federal.get("long_term_capital_gains", 0)
    if long < 0:
        _refuse("long_term_capital_gains")
    gain = state.get("filer_net_gain")
    spouse = state.get("spouse_net_gain")
    if long or gain is not None or spouse is not None:
        if gain is None:
            _refuse("filer_net_gain")
        if spouse is None or gain + spouse != long:
            _refuse("spouse_net_gain")
    total = Decimal(str(gain or 0))
    for key, amount, joint in (
        ("bank_owner", bank, True),
        ("dividend_owner", federal.get("ordinary_dividends", 0), True),
        ("ira_recipient", federal.get("ira_distributions", 0), False),
        ("pension_recipient", federal.get("pensions", 0), False),
    ):
        if not amount:
            continue
        owner = state.get(key)
        if owner not in (("f", "s", "j") if joint else ("f", "s")):
            _refuse(key)
        if not joint:
            amount = federal[
                "taxable_"
                + ("pensions" if key == "pension_recipient" else "ira_distributions")
            ]
        if owner != "s":
            total += Decimal(str(amount)) / (2 if owner == "j" else 1)
    return total


def _family_count(federal, state):
    """Use separate Indiana claims and Schedule 3 box counts on wage returns."""
    for field in (
        "taxable_interest",
        "tax_exempt_interest",
        "unemployment_compensation",
        "social_security_benefits",
        "filer_65_or_older",
        "spouse_65_or_older",
        "filer_blind",
        "spouse_blind",
        *sorted(TRANSFER_FIELDS | ACTIVITY),
    ):
        if federal.get(field):
            _refuse(field)
    for key in ("rent", "property_tax"):
        if state[key]:
            _refuse(key)
    if federal["standard_or_itemized"] != "Standard":
        _refuse("standard_or_itemized")
    for key in ("num_dependents", "num_ctc_dependents", "num_eitc_children"):
        if type(federal[key]) is not int or not 0 <= federal[key] <= 5:
            _refuse(key)
    count = state.get("indiana_dependents")
    if type(count) is not int or not 0 <= count <= 5:
        _refuse("indiana_dependents")
    limit = state.get("parent_limit", 5300)
    if limit not in (4400, 5300):
        _refuse("parent_limit")
    income = state.get("parent_income")
    if income is not None:
        if type(income) is not int or income < 0:
            _refuse("parent_income")
        if 4400 <= income < 5300:
            if (
                federal["num_dependents"] != 1
                or federal["num_ctc_dependents"]
                or count != int(income < limit)
            ):
                _refuse("indiana_dependents")
        elif count != federal["num_dependents"]:
            _refuse("indiana_dependents")
    elif count != federal["num_dependents"]:
        _refuse("parent_income")
    children = state["qualifying_children"]
    if type(children) is not int or not 0 <= children <= count:
        _refuse("qualifying_children")
    first = state["first_year"]
    if type(first) is not int or not 0 <= first <= min(3, children):
        _refuse("first_year")
    return count


def _dependent_count(federal, state):
    children = state["qualifying_children"]
    kind = state["dependent_kind"]
    if kind == "family":
        return _family_count(federal, state)
    if (
        "indiana_dependents" in state
        or "parent_income" in state
        or "parent_limit" in state
        or kind not in (None, "child", "student", "relative")
    ):
        _refuse("dependent_kind")
    count = federal["num_dependents"]
    if type(count) is not int or not 0 <= count <= 4 or bool(count) != bool(kind):
        _refuse("num_dependents")
    if kind in ("student", "relative") and (
        count != 1 or federal["filing_status"] != STATUS["H"]
    ):
        _refuse("dependent_kind")
    if type(children) is not int or children != (0 if kind == "relative" else count):
        _refuse("qualifying_children")
    if federal["num_ctc_dependents"] != (count if kind == "child" else 0):
        _refuse("num_ctc_dependents")
    if federal["num_eitc_children"] != children:
        _refuse("num_eitc_children")
    if type(state["first_year"]) is not int or (
        state["first_year"] and kind != "child"
    ):
        _refuse("first_year")
    if state["first_year"] not in (0, 1) or state["first_year"] > children:
        _refuse("first_year")
    return count


def _scope(federal, state):
    for facts, fields in ((federal, FEDERAL), (state, RESIDENT)):
        for field in sorted(facts.keys() ^ fields):
            if facts is state and field in OWNERSHIP_FIELDS | ADDITIONAL:
                continue
            if facts is federal and (
                field
                in {"spouse_blind", "state_and_local_taxes", "federal_itemized"}
                | SEPARATION_FIELDS
                | TRANSFER_FIELDS
                | ACTIVITY
            ):
                continue
            _refuse(field)
    _transfer_scope(federal)
    if not 0 <= state["treasury_interest"] <= federal["taxable_interest"]:
        _refuse("treasury_interest")
    if not 0 <= state["ohio"] <= federal["tax_exempt_interest"]:
        _refuse("ohio")
    count = _dependent_count(federal, state)
    if federal["filing_status"] == STATUS["M"]:
        if federal["lived_with_spouse"] is not True and federal.get(
            "social_security_benefits"
        ):
            _refuse("lived_with_spouse")
    if federal["filing_status"] != STATUS["J"]:
        for field in ("spouse_blind", "spouse_65_or_older"):
            if federal.get(field):
                _refuse(field)
    if state["perry_ky_credit"] is not False:
        _refuse("perry_ky_credit")
    for field in ("rent", "property_tax"):
        if state[field] < 0:
            _refuse(field)
    if state["rent"] and state["property_tax"]:
        _refuse("property_tax")
    if federal["standard_or_itemized"] == "Itemized":
        if federal.get("federal_itemized") is None:
            _refuse("federal_itemized")
        if "state_and_local_taxes" not in federal:
            _refuse("state_and_local_taxes")
    elif federal["standard_or_itemized"] != "Standard":
        _refuse("standard_or_itemized")
    if type(federal["eitc_eligible"]) is not bool:
        _refuse("eitc_eligible")
    return count


def _two_counties(federal, state):
    split = state["filer_wages"]
    if split is None or not 0 <= split <= federal["w2_income"]:
        _refuse("filer_wages")
    if federal["tax_exempt_interest"]:
        _refuse("tax_exempt_interest")
    if (state["rent"] or state["property_tax"]) and state["joint_housing"] is not True:
        _refuse("joint_housing")
    bank = federal["taxable_interest"] - state["treasury_interest"]
    ui = federal["unemployment_compensation"]
    for key, amount, owners in (
        ("treasury_owner", state["treasury_interest"], ("f", "s", "j")),
        ("ss_owner", federal["social_security_benefits"], ("f", "s")),
        ("unemployment_owner", ui, ("f", "s")),
    ):
        if amount and state[key] not in owners:
            _refuse(key)
    # Treasury and taxable benefits cancel in their recipient's column.
    return (
        _allocated(federal, state, bank),
        ui if state["unemployment_owner"] == "f" else 0,
    )


def _evaluate(federal, state):
    """Bind the resident controls after the ordinary federal projection."""
    count = _scope(federal, state)
    joint = federal["filing_status"] == "Married/Joint"
    primary = _county(state["filer_county"], "filer_county")
    spouse = _county(state["spouse_county"], "spouse_county") if joint else primary
    split = state["filer_wages"]
    activity = _activity(federal, state, primary != spouse)
    placement = _placement(state, count, primary != spouse)
    allocated_a, ui_a = _two_counties(federal, state) if primary != spouse else (0, 0)
    if state["ohio"] and type(state["acquired_after_2011"]) is not bool:
        _refuse("acquired_after_2011")
    transfer = state["transfer"]
    if transfer is not None and type(transfer) is not bool:
        _refuse("transfer")
    _, _, prepared, _ = state_credit_projection(federal)
    loaded = _year()
    facts = dict(
        Treasury=state["treasury_interest"],
        Ohio=state["ohio"],
        After2011=state["acquired_after_2011"] if state["ohio"] else False,
        Rent=state["rent"],
        Property=state["property_tax"],
        FirstYear=state["first_year"],
        CountyA=primary,
        CountyB=spouse,
        AllocatedA=allocated_a + activity,
        EqualBusiness=state.get("allocation") == "equal",
        Place=placement is not None,
        UnitsA=placement or 0,
        UiA=ui_a,
        Dependents=count,
        Children=state["qualifying_children"],
        WageA=split if primary != spouse else 0,
        Transfer=transfer is True,
    )
    inputs = {
        loaded.coverage["input_nodes"]["in_it40_" + key]: float(v)
        for key, v in facts.items()
    }
    assert all(prepared.node_inputs[k] == 0 for k in inputs)
    values = _evaluate_prepared(
        loaded,
        replace(prepared, node_inputs=prepared.node_inputs | inputs),
        additional_outputs=LINES,
    )
    if primary != spouse and values["uc_ws_l7"]:
        _refuse("unemployment_compensation")
    if values["it40_l1"] < 10000 and (
        federal["filer_65_or_older"] or federal["spouse_65_or_older"]
    ):
        if joint and federal["filer_65_or_older"] and federal["spouse_65_or_older"]:
            if state["joint_elders_lived_together"] is not True:
                _refuse("joint_elders_lived_together")
        elif joint:
            _refuse("unified_elderly_credit")
    readings = []
    if state["dependent_kind"] == "family":
        readings.append("in.schedule3.first_year_count_supplied")
        if 4400 <= (state.get("parent_income") or 0) < 5300 and count:
            readings.append("in.schedule3.indexed_5300_booklet_prints_4400")
        if 4400 <= (state.get("parent_income") or 0) < 5300:
            readings.append(
                "in.schedule3.conformity_5300" if count else "in.schedule3.booklet_4400"
            )
    if primary != spouse:
        pieces = 1000 * facts["Dependents"] + 1500 * (
            facts["Children"] + facts["FirstYear"]
        )
        if placement is None:
            negative = not pieces <= values["available_a"] <= values["it40_l7"]
        else:
            negative = min(values["raw_a"], values["raw_b"]) < 0
        if negative and transfer is None:
            _refuse("transfer")
        if pieces and state.get("dependent_placement") == "minimum":
            readings.append("in.ct40.minimum_per_box")
        if transfer and pieces:
            readings.append("in.ct40.transfer_after_placement")
        if any(federal.get(k) for k in ACTIVITY if k.endswith("income")):
            readings.append("in.ct40." + state["allocation"] + "_activity")
        if any(federal.get(k) for k in TRANSFER_FIELDS):
            readings.append("in.ct40.owner_transfers")
        if pieces:
            readings.append("in.ct40.independent_dependent_units")
        if state["treasury_interest"] or federal["social_security_benefits"]:
            readings.append("in.ct40.owner_deductions")
        if (
            state["rent"]
            or state["property_tax"]
            or state["bank_owner"] == "j"
            or state.get("dividend_owner") == "j"
            or state["treasury_owner"] == "j"
        ):
            readings.append("in.ct40.equal_joint_split")
        if federal["filer_blind"] or federal.get("spouse_blind"):
            readings.append("in.ct40.blind_with_owner")
    if primary != spouse or readings:
        values["readings"] = tuple(readings)
    return values


def _transfers(**groups):
    return {
        column: "in_it40_" + node
        for node, keys in groups.items()
        for column in keys.split()
    }


LINES = (
    _transfers(
        L1_agi="it40_l1 uc_ws_l2 sch3_l5_test_amount",
        L2_municipal="sch1_l3_oos_muni sch1_l7 it40_l2",
        L3_income="it40_l3",
        S2a="sch2_l1_renter",
        S2b="sch2_l2_homeowner",
        U3="uc_ws_l3",
        U4="uc_ws_l4",
        U5="uc_ws_l5",
        U6="uc_ws_l6",
        U7="uc_ws_l7 sch2_l10",
        L4_deductions="sch2_l12 it40_l4",
        L5_adjusted="it40_l5",
        S31="sch3_l1",
        S32="sch3_l2",
        S33="sch3_l3",
        Boxes="sch3_l4_boxes",
        S34="sch3_l4",
        Cutoff="sch3_l5_limit",
        S35="sch3_l5",
        L6_exemptions="sch3_l7 it40_l6",
        L7_taxable="it40_l7",
        L8_state="it40_l8 state_tax_l8",
        ExA="ct40_exempt_A",
        ExB="ct40_exempt_B",
        Available="available_a",
        RawA="raw_a",
        RawB="raw_b",
        C1A="ct40_1A",
        C1B="ct40_1B",
        C3A="ct40_3A",
        C3B="ct40_3B",
        L9_county="ct40_4 ct40_7 it40_l9 county_tax_l9",
        L11_liability="it40_l11_tax_before_credits tax_after_nonrefundable_credits it40_l15",
        RateA="ct40_2A",
        RateB="ct40_2B",
        S55="sch5_5",
        S56="in_eic_A3 sch5_l6",
        L12_refundable="sch5_l13 refundable_credits it40_l12 it40_l14",
        L16_refund="it40_l16 it40_l18 it40_l21_refund",
        L23_owed="it40_l23 it40_l26_owed",
        Net="net_after_all_credits",
    )
    | dict(
        fed_12e="us_schedule_a_Applied",
        se_f_13="us_schedule_se_L13_se_tax_deduction",
        se_s_13="us_schedule_se_b_L13_se_tax_deduction",
        fed_3a="wages_L3a_qualified",
        fed_3b="us_schedule_b_L6_dividends",
        fed_4b="wages_L4b_taxable_ira",
        fed_5b="wages_L5b_taxable_pension",
        fed_7a="us_schedule_d_Allowed",
        sd_16="us_schedule_d_L16_net",
        fed_wages_1z="wages_L1z_earned",
        fed_tax_exempt_int_2a="wages_L2a_exempt_interest",
        fed_taxable_int_2b="us_schedule_b_L4_taxable_interest",
        fed_sch1_unemployment_l7="us_schedule_1_L7_unemployment",
        fed_ss_6a="wages_L6a_benefits",
        fed_taxable_ss_6b="wages_L6b_taxable_benefits",
        fed_total_income_9="wages_L9_income",
        fed_eic_earned_income="refunds_Earned",
        fed_eic_27a="refunds_L27a_eic",
        in_eic_A1="refunds_L27a_eic",
        sch2_l4_us_gov_interest="in_it40_Treasury",
        sch2_l5="in_it40_S25",
        uc_ws_l1="us_schedule_1_L7_unemployment",
    )
    | dict.fromkeys(
        "fed_agi_11a in_gross_income".split(),
        "us_1040_L11a_agi",
    )
)

MISSING = {
    "IN4-CTRL-S-80000-NOCOUNTY": "filer_county",
    "IN4-CTRL-J-100000-NOSPCOUNTY": "spouse_county",
    "IN4-CTRL-J-100000-NOSPLIT-MH": "filer_wages",
}


def _case(r):
    return ("provisional-" if r["prov_columns"] else "") + r["case_id"]


def test_inventory():
    """Pin the unmodified independent evidence and both draft dependencies."""
    assert (
        hashlib.sha256(FILE.read_bytes()).hexdigest()
        == "d197543767b91643626167d89353a068ddce0a20b22b3c2df55565cdf2c37277"
    )
    assert len(ROWS) == 77
    assert sum(bool(r["prov_columns"]) for r in ROWS) == 19


def _missing(args, field):
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(*args)
    assert (error.value.stage, error.value.field) == ("prepare", field)


@pytest.mark.parametrize("row", ROWS, ids=_case)
def test_resident(row):
    """Compare all populated mapped lines and both explicit transfer elections."""
    key = row["case_id"]
    if key in MISSING:
        _missing(_request(row), MISSING[key])
        return
    if row["ohio_muni_interest"]:
        _missing(_request(row | {"ohio_alternative": ""}), "acquired_after_2011")
    election = "ELECTION_NEGATIVE_COLUMN_TRANSFER" in row["flags"]
    if election:
        _missing(_request(row), "transfer")
        other = _evaluate(*_request(row, transfer=False))
        assert other["it40_l9"] == int(row["county_tax_alt_without_negative_transfer"])
    values = _evaluate(*_request(row, transfer=True if election else None))
    expected = {
        k: float(Decimal(row[k].removeprefix("PROV_")))
        for k in row.keys() & LINES.keys()
        if row[k]
    }
    assert {k: values[k] for k in expected} == expected


@pytest.mark.parametrize(
    ("field", "value"),
    [
        ("filer_county", 0),
        ("spouse_county", 93),
        ("treasury_interest", 3001),
        ("first_year", 2),
        ("qualifying_children", 0),
        ("filer_wages", 100001),
        ("perry_ky_credit", True),
        ("part_year", True),
        ("schedule_6", 1),
    ],
)
def test_resident_scope(field, value):
    """Reject facts outside the full-year resident slice."""
    federal, state = _split()
    _missing((federal, state | {field: value}), field)


def _split(counties="MH"):
    return _request(
        next(
            row
            for row in ROWS
            if row["case_id"] == f"IN4-J-100000-80-20-{counties}-CHILD-TREAS"
        )
    )


@pytest.mark.parametrize(
    ("field", "value"),
    [
        ("taxable_interest", 3001),
        ("unemployment_compensation", 1),
        ("social_security_benefits", 1),
        ("tax_exempt_interest", 1),
        ("ordinary_dividends", 1),
    ],
)
def test_unallocated_income(field, value):
    """Never send unallocated income to the spouse by subtraction."""
    federal, state = _split()
    owner = {
        "taxable_interest": "bank_owner",
        "unemployment_compensation": "unemployment_owner",
        "social_security_benefits": "ss_owner",
        "ordinary_dividends": "dividend_owner",
    }
    _missing((federal | {field: value}, state), owner.get(field, field))


@pytest.mark.parametrize("counties", ["MH", "HM"])
def test_insufficient_marion_income(counties):
    """Whole pieces may now move to the other column when Marion fills."""
    federal, state = _split(counties)
    result = _evaluate(
        federal,
        state
        | {
            "filer_wages": federal["w2_income"] * (2 if counties == "MH" else 98) / 100,
            "transfer": False,
        },
    )
    assert (
        result["ct40_exempt_A" if counties == "MH" else "ct40_exempt_B"]
        < result["it40_l6"] - 1000
    )


def test_separate_interest_and_blindness():
    """Structural checks only. Vary one fact without changing the other."""
    federal, state = _split()
    same = state | {"spouse_county": 49}
    bank = _evaluate(federal | {"taxable_interest": 4000}, same)
    assert bank["sch2_l4_us_gov_interest"] == state["treasury_interest"]
    assert bank["fed_taxable_int_2b"] > bank["sch2_l4_us_gov_interest"]
    ordinary = _evaluate(federal, state)
    blind = _evaluate(federal | {"spouse_blind": True}, state)
    assert blind["ct40_exempt_A"] == ordinary["ct40_exempt_A"]
    assert blind["ct40_exempt_B"] > ordinary["ct40_exempt_B"]
    _missing((federal | {"num_dependents": 2}, state), "qualifying_children")
    _missing((federal, state | {"treasury_owner": None}), "treasury_owner")
    for key in ("rent", "property_tax"):
        _missing((federal, state | {key: 1}), "joint_housing")
