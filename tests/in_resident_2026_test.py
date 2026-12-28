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


def _evaluate(federal, state):
    """Bind the resident controls after the ordinary federal projection."""
    joint = federal["filing_status"] == "Married/Joint"
    primary = _county(state["filer_county"], "filer_county")
    spouse = _county(state["spouse_county"], "spouse_county") if joint else primary
    split = state["wage_split_filer_pct"]
    if primary != spouse and split is None:
        _refuse("wage_split_filer_pct")
    if state["ohio"] and type(state["acquired_after_2011"]) is not bool:
        _refuse("acquired_after_2011")
    transfer = state["transfer"]
    if transfer is not None and type(transfer) is not bool:
        _refuse("transfer")
    _, _, prepared, _, _ = _checked_projection(**federal)
    loaded = _year()
    facts = dict(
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
        sch2_l4_us_gov_interest="us_schedule_b_L4_taxable_interest",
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
