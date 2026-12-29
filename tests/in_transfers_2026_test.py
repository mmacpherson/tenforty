"""Independent 2026 Indiana transfer cases. See in-2026/transfers/evidence.md."""

import csv
import hashlib
from decimal import Decimal

import pytest

from tests.in_resident_2026_test import FILE, STATUS, _evaluate, _missing

pytestmark = pytest.mark.requires_graph
ROOT = FILE.parent / "transfers"
with (ROOT / "cases.csv").open() as stream:
    ROWS = list(csv.DictReader(stream))


def _request(row, *, transfer=None, qualified=None, ira_gross=None):
    """Pass source amounts and ownership without using any computed cells."""

    def money(name):
        return Decimal(row[name] or 0)

    def owner(name):
        return {"filer": "f", "spouse": "s", "joint (equal)": "j"}.get(row[name])

    def county(name):
        return {"Marion": 49, "Hamilton": 29}.get(row[name])

    age = int(row["age_filer"])
    partner = int(row["age_spouse"] or 0)
    kids = int(row["qualifying_children"].split()[0])
    status = row["status"]
    joint = status == "J"
    treasury = money("int_treas")
    gains = {"f": Decimal(0), "s": Decimal(0)}
    for key in ("lt", "lt2"):
        if gain := money(key + "_gain"):
            holder = owner(key + "_owner")
            if holder == "j":
                gains["f"] += gain / 2
                gains["s"] += gain / 2
            else:
                gains[holder] += gain
    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        standard_or_itemized="Standard",
        w2_income=money("wages_filer") + money("wages_spouse"),
        taxable_interest=money("int_bank") + treasury,
        tax_exempt_interest=0,
        ordinary_dividends=money("div_ord"),
        qualified_dividends=qualified
        if row["div_qual"] == "UNSPECIFIED"
        else money("div_qual"),
        short_term_capital_gains=money("st_gain"),
        long_term_capital_gains=sum(gains.values()),
        ira_distributions=ira_gross
        if row["ira_gross"] == "UNSPECIFIED"
        else money("ira_gross"),
        taxable_ira_distributions=money("ira_taxable"),
        pensions=money("pen_gross"),
        taxable_pensions=None
        if row["pen_taxable"] == "UNSPECIFIED"
        else money("pen_taxable"),
        unemployment_compensation=0,
        social_security_benefits=money("ss_gross"),
        num_dependents=kids,
        num_ctc_dependents=kids,
        num_eitc_children=kids,
        filer_65_or_older=age >= 65,
        spouse_65_or_older=partner >= 65,
        filer_blind=False,
        lived_with_spouse=True if status == "M" else None,
        eitc_eligible=status != "M"
        and bool(kids or 25 <= age < 65 or 25 <= partner < 65),
    )
    state = dict(
        treasury_interest=treasury,
        qualifying_children=kids,
        dependent_kind="child" if kids else None,
        treasury_owner=owner("int_treas_owner"),
        bank_owner=owner("int_bank_owner"),
        dividend_owner=owner("div_owner"),
        ira_recipient=owner("ira_recipient"),
        pension_recipient=owner("pen_recipient"),
        filer_net_gain=gains["f"],
        spouse_net_gain=gains["s"],
        unemployment_owner=None,
        ss_owner=owner("ss_recipient"),
        joint_housing=None,
        joint_elders_lived_together=True if joint else None,
        perry_ky_credit=False,
        filer_county=county("county_filer_jan1"),
        spouse_county=county("county_spouse_jan1"),
        filer_wages=money("wages_filer") if joint else None,
        transfer=transfer,
        dependent_placement="minimum",
        ohio=0,
        acquired_after_2011=None,
        first_year=0,
        rent=0,
        property_tax=0,
    )
    return federal, state


FIELDS = dict(
    f_1z="fed_wages_1z",
    f_2a="fed_tax_exempt_int_2a",
    f_2b="fed_taxable_int_2b",
    f_3a="fed_3a",
    f_3b="fed_3b",
    f_4b="fed_4b",
    f_5b="fed_5b",
    f_6a="fed_ss_6a",
    f_6b="fed_taxable_ss_6b",
    f_7a="fed_7a",
    f_9="fed_total_income_9",
    f_11a="fed_agi_11a",
    f_27a="fed_eic_27a",
    sd_16="sd_16",
    sch2_4="sch2_l4_us_gov_interest",
    sch5_5="sch5_5",
    sch5_6="sch5_l6",
    sch5_13="sch5_l13",
    it40_11="it40_l11_tax_before_credits",
    it40_21="it40_l21_refund",
    it40_26="it40_l26_owed",
    net_liability="net_after_all_credits",
    refundable_credits="refundable_credits",
)
for schedule, lines in {
    "it40": "1 2 3 4 5 6 7 8 9 12 14 15 16 18 23",
    "sch1": "7",
    "sch2": "5 12",
    "sch3": "1 2 3 4 5 7",
}.items():
    for line in lines.split():
        FIELDS[f"{schedule}_{line}"] = f"{schedule}_l{line}"
for line in "1A 1B 2A 2B 3A 3B 4 7".split():
    FIELDS["ct_" + line] = "ct40_" + line

MISSING = {
    "G5-DIVOWN-UNK": "dividend_owner",
    "G5-IRAREC-UNK": "ira_recipient",
    "G5-PENTAX-UNK": "taxable_pensions",
}


def _compare(result, row, prefix):
    for column, key in FIELDS.items():
        value = row.get(prefix + column) or row[column]
        if value:
            assert result[key] == float(Decimal(value.removeprefix("PROV_"))), (
                row["id"],
                prefix,
                column,
                value,
                result[key],
            )


@pytest.mark.parametrize(
    "row", ROWS, ids=lambda r: ("provisional-" if r["prov_columns"] else "") + r["id"]
)
def test_transfer(row):
    """Use vOWN and both explicit transfer choices where applicable."""
    # G5 withholds the qualified share or gross IRA amount even on completed
    # ownership rows. Exercise two labelled federal completions for each.
    extras = [{}]
    if row["div_qual"] == "UNSPECIFIED":
        _missing(_request(row), "qualified_dividends")
        extras = [dict(qualified=q) for q in (0, 4000)]
    if row["ira_gross"] == "UNSPECIFIED":
        _missing(_request(row), "ira_distributions")
        extras = [dict(ira_gross=g) for g in (7000, 12000)]
    for extra in extras:
        if row["id"] in MISSING:
            _missing(_request(row, **extra), MISSING[row["id"]])
            continue
        split = row["grid"] in ("G4", "G5")
        for transfer in [False, True] if split else [None]:
            result = _evaluate(*_request(row, transfer=transfer, **extra))
            _compare(result, row, "vOWN_XF_" if transfer else "vOWN_")


def test_inventory():
    """Pin the 211-row handover and its draft markers."""
    assert (
        hashlib.sha256((ROOT / "cases.csv").read_bytes()).hexdigest()
        == "8fa3f5f630c8616baeae0edcacbe4e33dc7c3d096d8704dce742bf2853c77f0b"
    )
    assert len(ROWS) == 211 and sum(bool(r["prov_columns"]) for r in ROWS) == 125


@pytest.mark.parametrize(
    "case,field",
    [
        ("DIV-JT", "dividend_owner"),
        ("IRA-S", "ira_recipient"),
        ("PEN-F", "pension_recipient"),
        ("LTG2", "filer_net_gain"),
        ("LTG2", "spouse_net_gain"),
        ("PEN50-F", "transfer"),
    ],
)
def test_county_transfer_requires_fact(case, field):
    """An owner or election cannot be inferred from a two-county total."""
    f, s = _request(next(r for r in ROWS if r["id"] == "G4-MH-" + case), transfer=True)
    assert "in.ct40.owner_transfers" in _evaluate(f, s)["readings"]
    _missing((f, s | {field: None}), field)


def test_county_gain_reconciliation():
    """Refuse inconsistent splits and losses requiring cross-owner allocation."""
    f, s = _request(next(r for r in ROWS if r["id"] == "G4-MH-LTG2"), transfer=False)
    _missing((f, s | {"spouse_net_gain": 0}), "spouse_net_gain")
    for field in ("short_term_capital_gains", "long_term_capital_gains"):
        _missing((f | {field: -1}, s), field)
