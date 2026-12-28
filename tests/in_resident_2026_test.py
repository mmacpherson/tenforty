"""Indiana full-year resident controls. See fixtures/states/in-2026/evidence.md."""

import csv
import hashlib
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import DevelopmentRefusalError, _evaluate_prepared
from tests.fixtures.development_projection import _checked_projection, _year
from tests.fixtures.ordinary_lines_2026 import STATUS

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
        filer_county=county("county_T_lived_worked"),
        spouse_county=county("county_S_lived_worked"),
        wage_split_filer_pct=int(split) if split.isdigit() else None,
        transfer=transfer,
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
    if code not in (29, 49):
        _refuse(field)
    return code == 49


FEDERAL = set(
    """year filing_status w2_income standard_or_itemized taxable_interest
tax_exempt_interest unemployment_compensation social_security_benefits num_dependents
num_ctc_dependents num_eitc_children filer_65_or_older spouse_65_or_older filer_blind
lived_with_spouse eitc_eligible""".split()
)
RESIDENT = set(
    """treasury_interest qualifying_children filer_county spouse_county
wage_split_filer_pct transfer ohio acquired_after_2011 first_year rent property_tax""".split()
)


def _scope(federal, state):
    for facts, fields in ((federal, FEDERAL), (state, RESIDENT)):
        for field in sorted(facts.keys() ^ fields):
            if field == "spouse_blind" and facts is federal:
                continue
            _refuse(field)
    if not 0 <= state["treasury_interest"] <= federal["taxable_interest"]:
        _refuse("treasury_interest")
    if not 0 <= state["ohio"] <= federal["tax_exempt_interest"]:
        _refuse("ohio")
    children = state["qualifying_children"]
    if children not in (0, 1, 2) or children != federal["num_dependents"]:
        _refuse("qualifying_children")
    for field in ("num_ctc_dependents", "num_eitc_children"):
        if federal[field] != children:
            _refuse(field)
    if state["first_year"] not in (0, 1) or state["first_year"] > children:
        _refuse("first_year")
    for field in ("rent", "property_tax"):
        if state[field] < 0:
            _refuse(field)
    if state["rent"] and state["property_tax"]:
        _refuse("property_tax")
    if federal["standard_or_itemized"] != "Standard":
        _refuse("standard_or_itemized")
    if type(federal["eitc_eligible"]) is not bool:
        _refuse("eitc_eligible")


def _two_counties(federal, state):
    split = state["wage_split_filer_pct"]
    if split is None or not 0 <= split <= 100:
        _refuse("wage_split_filer_pct")
    if federal["taxable_interest"] != state["treasury_interest"]:
        _refuse("taxable_interest")
    for field in (
        "unemployment_compensation",
        "social_security_benefits",
        "tax_exempt_interest",
    ):
        if federal[field]:
            _refuse(field)
    for field in ("rent", "property_tax"):
        if state[field]:
            _refuse(field)


def _evaluate(federal, state):
    """Bind the resident controls after the ordinary federal projection."""
    _scope(federal, state)
    joint = federal["filing_status"] == "Married/Joint"
    primary = _county(state["filer_county"], "filer_county")
    spouse = _county(state["spouse_county"], "spouse_county") if joint else primary
    split = state["wage_split_filer_pct"]
    if primary != spouse:
        _two_counties(federal, state)
    if state["ohio"] and type(state["acquired_after_2011"]) is not bool:
        _refuse("acquired_after_2011")
    transfer = state["transfer"]
    if transfer is not None and type(transfer) is not bool:
        _refuse("transfer")
    _, _, prepared, _, _ = _checked_projection(**federal)
    loaded = _year()
    facts = dict(
        Treasury=state["treasury_interest"],
        Ohio=state["ohio"],
        After2011=state["acquired_after_2011"] if state["ohio"] else False,
        Rent=state["rent"],
        Property=state["property_tax"],
        FirstYear=state["first_year"],
        MarionA=primary,
        MarionB=spouse,
        WageA=federal["w2_income"] * split / 100 if primary != spouse else 0,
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
    if (federal["filer_65_or_older"] or federal["spouse_65_or_older"]) and values[
        "it40_l1"
    ] < 10000:
        _refuse("unified_elderly_credit")
    if (
        primary != spouse
        and state["qualifying_children"]
        and values["raw_a" if primary else "raw_b"] < 0
    ):
        _refuse("dependent_allocation")
    if (
        primary != spouse
        and transfer is None
        and min(values["raw_a"], values["raw_b"]) < 0
    ):
        _refuse("transfer")
    return values


def _transfers(**groups):
    return {
        column: "in_it40_" + node
        for node, keys in groups.items()
        for column in keys.split()
    }


LINES = (
    _transfers(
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
        RawA="raw_a",
        RawB="raw_b",
        C1A="ct40_1A",
        C1B="ct40_1B",
        C3A="ct40_3A",
        C3B="ct40_3B",
        L9_county="ct40_4 ct40_7 it40_l9 county_tax_l9",
        L11_liability="it40_l11_tax_before_credits tax_after_nonrefundable_credits it40_l15",
        L12_refundable="in_eic_A3 sch5_l6 sch5_l13 refundable_credits it40_l12 it40_l14",
        L16_refund="it40_l16 it40_l18 it40_l21_refund",
        L23_owed="it40_l23 it40_l26_owed",
        Net="net_after_all_credits",
    )
    | dict(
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
        sch2_l5="wages_L6b_taxable_benefits",
        uc_ws_l1="us_schedule_1_L7_unemployment",
    )
    | dict.fromkeys(
        "fed_agi_11a in_gross_income it40_l1 uc_ws_l2 sch3_l5_test_amount".split(),
        "us_1040_L11a_agi",
    )
)

MISSING = {
    "IN4-CTRL-S-80000-NOCOUNTY": "filer_county",
    "IN4-CTRL-J-100000-NOSPCOUNTY": "spouse_county",
    "IN4-CTRL-J-100000-NOSPLIT-MH": "wage_split_filer_pct",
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
        ("rent", 1),
        ("property_tax", 1),
        ("treasury_interest", 3001),
        ("first_year", 2),
        ("qualifying_children", 0),
        ("wage_split_filer_pct", 101),
        ("part_year", True),
        ("schedule_6", 1),
    ],
)
def test_resident_scope(field, value):
    """Reject facts outside the two-county full-year slice."""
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
    _missing((federal | {field: value}, state), field)


@pytest.mark.parametrize("counties", ["MH", "HM"])
def test_insufficient_marion_income(counties):
    """Require allocation evidence if the higher-rate base runs out."""
    federal, state = _split(counties)
    _missing(
        (federal, state | {"wage_split_filer_pct": 2 if counties == "MH" else 98}),
        "dependent_allocation",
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
    _missing(
        (federal | {"w2_income": 1000, "filer_65_or_older": True}, same),
        "unified_elderly_credit",
    )
