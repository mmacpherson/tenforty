"""Count-given Indiana Schedule 3 and county elections. See families/evidence.md."""

import csv
import gzip
import hashlib
from decimal import Decimal

import pytest

from tests.in_resident_2026_test import FILE, STATUS, _evaluate, _missing

pytestmark = pytest.mark.requires_graph
CASES = FILE.parent / "families" / "cases.csv.gz"
with gzip.open(CASES, "rt", encoding="utf-8", newline="") as stream:
    ROWS = list(csv.DictReader(stream))
COUNTIES = {"Marion": 49, "Hamilton": 29, "": None}


def _placement(row):
    if not row["ct40_placement"]:
        return None
    units = dict(item.split("=") for item in row["ct40_placement"].split(";"))
    return "".join(
        column for key, column in sorted(units.items(), key=lambda x: x[0][-1])
    )


def _request(row, *, alternative=False):
    """Take the given claim populations independently, including both Box F readings."""

    def count(key):
        return int(row[key].removeprefix("PROV_")) if row[key] else None

    def boxes(name):
        keys = [f"p{i}_" + name for i in range(1, 6) if row[f"p{i}_key"]]
        flags = [row.get(k + "_alt") or row[k] if alternative else row[k] for k in keys]
        return sum(map(int, flags)) if all(flags) else None

    status = row["fed_filing_status"].removeprefix("PROV_")
    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        w2_income=int(row["w_total"]),
        standard_or_itemized="Standard",
        taxable_interest=0,
        tax_exempt_interest=0,
        unemployment_compensation=0,
        social_security_benefits=0,
        num_dependents=count("fed_dependents_prov"),
        num_ctc_dependents=count("fed_ctc_children_prov"),
        num_eitc_children=count("fed_eic_qc_count"),
        filer_65_or_older=False,
        spouse_65_or_older=False,
        filer_blind=False,
        lived_with_spouse=True if status == "M" else None,
        eitc_eligible=status != "M",
    )
    state = dict(
        dependent_kind="family",
        indiana_dependents=boxes("in_dependent"),
        parent_income=count("pension_parent"),
        qualifying_children=boxes("in_addl_box_e"),
        first_year=boxes("in_first_box_f"),
        filer_county=COUNTIES[row["county_filer"]],
        spouse_county=COUNTIES[row["county_spouse"]],
        filer_wages=count("w_filer"),
        dependent_placement=_placement(row),
        transfer={
            "not elected": False,
            "transfer elected": True,
            "not available": None,
            "not applicable (one column)": None,
            "": None,
        }[row["ct40_transfer"]],
        treasury_interest=0,
        treasury_owner=None,
        bank_owner=None,
        unemployment_owner=None,
        ss_owner=None,
        joint_housing=None,
        joint_elders_lived_together=None,
        perry_ky_credit=False,
        ohio=0,
        acquired_after_2011=None,
        rent=0,
        property_tax=0,
    )
    if row["rd_main"].startswith("IN_QR") and not alternative:
        state["parent_limit"] = 4400
    return federal, state


COLUMNS = {
    **{f"sch3_l{i}": f"sch3_l{i}" for i in (1, 2, 3, 4, 5, 7)},
    **{f"it40_l{i}": f"it40_l{i}" for i in (*range(1, 10), 12, 14, 15, 16, 18, 23)},
    **{"ct40_l" + k: "ct40_" + k for k in "1A 1B 2A 2B 3A 3B 4 7".split()},
    "ct40_exemptions_A": "ct40_exempt_A",
    "ct40_exemptions_B": "ct40_exempt_B",
    "ct40_pre_transfer_A": "raw_a",
    "ct40_pre_transfer_B": "raw_b",
    "fed_eic": "fed_eic_27a",
    "it40_l11": "it40_l11_tax_before_credits",
    "it40_l21": "it40_l21_refund",
    "it40_l26": "it40_l26_owed",
    "sch5_l6": "sch5_l6",
    "sch5_l13": "sch5_l13",
    "net_liability": "net_after_all_credits",
}


def test_inventory():
    """Pin independent cases, including all 862 placement and election variants."""
    assert (
        hashlib.sha256(gzip.decompress(CASES.read_bytes())).hexdigest()
        == "34d7626b20e931ea834fa6ee166a6d4fb859e7834b3d6536b8d5ab64688bc029"
    )
    assert len(ROWS) == 984
    assert sum(r["grid"] == "4" for r in ROWS) == 862


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_family(row):
    """Compare computed amounts given counts, never infer claims from state tax."""
    args = _request(row)
    if row["missing_fact"] and row["grid"] != "5a":
        _missing(
            args,
            {
                "5b": "num_eitc_children",
                "5c": "num_dependents",
                "5d": "spouse_county",
                "5e": "dependent_placement",
                "5f": "transfer",
            }[row["grid"]],
        )
        return
    for alternative in (
        [False, True] if row["rd_alt"] and row["alt_sch3_l7"] else [False]
    ):
        values = _evaluate(*_request(row, alternative=alternative))
        if row["rd_main"].startswith("IN_QR"):
            assert (
                "in.schedule3.conformity_5300"
                if alternative
                else "in.schedule3.booklet_4400"
            ) in values["readings"]
        for col, key in COLUMNS.items():
            expected = row.get("alt_" + col, "") if alternative else row[col]
            if expected:
                assert values[key] == float(Decimal(expected)), col


def test_explicit_minimum_by_election():
    """Minimize over whole boxes only within the caller's transfer choice."""
    groups = {}
    for row in ROWS:
        if row["grid"] == "4":
            groups.setdefault(row["id"].rsplit("-", 2)[0], []).append(row)
    assert len(groups) == 18
    for group in groups.values():
        f, s = _request(group[0])
        for transfer in (False, True):
            allowed = {
                "not available",
                "transfer elected" if transfer else "not elected",
            }
            candidates = [
                int(r["ct40_l7"])
                for r in group
                if r["ct40_transfer"] in allowed and r["ct_ok_per_box"] == "1"
            ]
            values = _evaluate(
                f, s | dict(dependent_placement="minimum", transfer=transfer)
            )
            assert values["ct40_7"] == min(candidates)
            assert "in.ct40.minimum_per_box" in values["readings"]


@pytest.mark.parametrize(
    "key", ["indiana_dependents", "first_year", "qualifying_children"]
)
def test_explicit_counts(key):
    """Neither the federal claim nor earlier years decide an Indiana answer."""
    f, s = _request(next(r for r in ROWS if r["id"] == "G1-J-62000-par-pen4400"))
    _missing((f, s | {key: None}), key)


def test_supplementary_placement_limit():
    """Refuse an incomplete minimum search beyond the enumerated graph counts."""
    f, s = _request(next(r for r in ROWS if r["id"] == "G1-J-62000-five"))
    _missing(
        (f, s | dict(spouse_county=29, dependent_placement="minimum", transfer=True)),
        "dependent_placement",
    )
