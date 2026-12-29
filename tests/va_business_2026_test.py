"""Independent Virginia 2026 business returns. See va-2026/business/evidence.md."""

import csv
import hashlib
from decimal import Decimal

import pytest

from tests.development_runner import DevelopmentRefusalError
from tests.va_resident_2026_test import ROOT, STATUS, _evaluate

pytestmark = pytest.mark.requires_graph
SOURCE = ROOT / "business/cases.csv"
with SOURCE.open() as stream:
    ROWS = list(csv.DictReader(stream))

STATUSES = {
    "single": "S",
    "married filing jointly": "J",
    "married filing separately": "M",
    "head of household": "H",
    "qualifying surviving spouse": "Q",
}


def _request(row, choice=None):
    """Bind the owners and elections stated for this full-year household."""

    def money(name):
        text = row["in_" + name]
        return None if text.startswith("unknown") else Decimal(text or 0)

    def total(source):
        a = money(source + "_filer")
        if a is None:
            return Decimal(row["in_" + source + "_filer"].split()[-1].rstrip(")"))
        return a + money(source + "_spouse")

    status = STATUSES[row["federal_filing_status"]]
    joint = status == "J"
    mfs = status == "M"
    a = int(row["age_filer_end_2026"])
    b = int(row["age_spouse_end_2026"] or 0)
    n = int(row["qualifying_children"])
    rental = total("rental")
    prize = total("prize")
    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        w2_income=total("wages"),
        taxable_interest=0,
        tax_exempt_interest=0,
        unemployment_compensation=0,
        social_security_benefits=0,
        pensions=0,
        taxable_pensions=0,
        num_dependents=n,
        num_ctc_dependents=n,
        num_eitc_children=n,
        filer_65_or_older=a >= 65,
        spouse_65_or_older=b >= 65,
        filer_blind=False,
        spouse_blind=False,
        lived_with_spouse=True if mfs else None,
        eitc_eligible=not mfs and bool(n or 25 <= a < 65 or 25 <= b < 65),
        standard_or_itemized="Standard",
        state_and_local_taxes=0,
        federal_itemized=None,
        rental_income=rental,
        schedule_1_income=prize,
    )
    state = dict(
        Treasury=0,
        OtherMuni=0,
        FlatA=False,
        FlatB=False,
        PartnerWages=money("wages_spouse"),
        PartnerPension=0,
        PartnerInterest=0,
        PartnerUI=0,
        PartnerBenefits=0,
        PartnerAddition=0,
        PartnerTreasury=0,
        SeparateVagi=0,
        StatePaid=0,
        Property=0,
        Mortgage=0,
        election="Standard",
        spouse_itemizes=False,
        partner_rental=money("rental_spouse"),
        partner_prize=money("prize_spouse"),
        age_credit_election=choice,
    )
    if prize:
        state["prize_non_earned"] = True
    if rental < 0:
        text = row["in_stipulations"]
        assert "rental loss" in text
        state["rental_loss_basis"] = (
            "active_allowance"
            if "active participation" in text
            else "complete_disposition"
        )
    if row["in_business_owner"]:
        state["active_no_depreciation"] = True
        if joint and row["in_business_owner"] != "unknown":
            for owner in ("filer", "spouse"):
                federal[owner + "_self_employment_income"] = money("schC_" + owner)
                federal[owner + "_social_security_wages"] = money("wages_" + owner)
        else:
            federal["self_employment_income"] = total("schC")
    return federal, state


def test_source():
    """Preserve both readings, including draft cells."""
    assert (
        hashlib.sha256(SOURCE.read_bytes()).hexdigest()
        == "b4e832daa6eaadfbd0d10f8061e60147bfdfa39ad0b057fb780b1f596c2921e3"
    )
    assert len(ROWS) == 229
    assert sum(bool(r["provisional_columns"]) for r in ROWS) == 36


FIELDS = (
    {str(i): f"L{i}" for i in (4, 5, 7, 8, 9, 10, 11, 12, 14, 15)}
    | {f"sched_{i}": f"L{i}_schedule_method" for i in (16, 17, 18, 23)}
    | dict(
        sched_27_tax_you_owe="L27_schedule_method",
        sched_28_overpayment="L28_schedule_method",
        sched_35_amount_you_owe="L27_schedule_method",
        sched_36_refund="L28_schedule_method",
        sep_vagi_filer="sta_l1_you",
        sep_vagi_spouse="sta_l1_spouse",
        adj_10_family_vagi="adj_l10_family_vagi",
        adj_11_family_count="adj_family_members",
        adj_13="adj_l13",
        adj_14="adj_l14",
        adj_16b="adj_l16b",
        sched_sta_l5="sta_l5",
        sched_sta_l6="sta_l6",
        sched_sta_l7="sta_l7",
        sched_sta_l8="sta_sched_l8",
        sched_sta_l9="sta_sched_l9",
        sched_sta_l10="sta_sched_l10",
    )
)


def _check(row, chain):
    prefix = "va" + chain + "_"
    result = _evaluate(*_request(row, {"A": "E1", "B": "E2"}[chain]))
    for key, line in (
        {"va_1": "L1", "va_3": "L3", "fed_1040_27a": "fed_eic"}
        | {prefix + k: v for k, v in FIELDS.items()}
    ).items():
        if row[key]:
            assert result[line] == float(row[key].removeprefix("PROV_")), key
    return result


def _missing(args, key):
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate(*args)
    assert error.value.field == key


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["case_id"])
def test_business(row):
    """Rate schedule throughout. PROV_ amounts are provisional checks only."""
    for key, field in (
        ("in_business_owner", "self_employment_income"),
        ("in_prize_recipient", "partner_prize"),
        ("in_rental_owner", "partner_rental"),
    ):
        if row[key] == "unknown":
            _missing(_request(row), field)
            return
    if row["reading"].startswith("rdB"):
        # Compare the documented alternative with the primary, never as a target.
        pair = next(
            r
            for r in ROWS
            if r["case_id"].startswith(row["case_id"].split("-rdB")[0] + "-rdA")
        )
        field = "L1" if "SE4a" in row["reading"] else "L4"
        assert _check(pair, "A")[field] != int(
            row["va_1" if field == "L1" else "vaA_4"]
        )
        return
    _check(row, "A")
    if row["vaB_chain"]:
        if any(int(row["vaB_adj_" + k].removeprefix("PROV_")) for k in ("13", "14")):
            _check(row, "B")
            _missing(_request(row), "age_credit_election")
        else:
            _missing(_request(row, "E2"), "age_credit_election")


@pytest.mark.parametrize(
    ("case", "fact", "field"),
    [
        ("G1-S-W15000-C-5000", "active_no_depreciation", "active_no_depreciation"),
        ("G1-S-W15000-P5000", "prize_non_earned", "schedule_1_income"),
        ("G1-S-W15000-R-3000", "rental_loss_basis", "rental_loss_basis"),
    ],
)
def test_missing_classification(case, fact, field):
    """Require the fact even when one taxpayer receives the entire amount."""
    federal, state = _request(next(r for r in ROWS if r["case_id"] == case))
    del state[fact]
    _missing((federal, state), field)
