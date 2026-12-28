"""Indiana 2026 county chart and resident extensions. See in-2026/extension/evidence.md."""

import csv
import hashlib
from collections import defaultdict
from decimal import Decimal

import pytest

from tests.in_resident_2026_test import FILE, LINES, STATUS, _evaluate, _missing

pytestmark = pytest.mark.requires_graph
ROOT = FILE.parent / "extension"


def _read(name, digest):
    path = ROOT / name
    assert hashlib.sha256(path.read_bytes()).hexdigest() == digest
    with path.open(encoding="utf-8") as stream:
        return list(csv.DictReader(stream))


CHART = _read(
    "counties.csv", "0b5739b0ebb03a6494a8620acaacee7aec8de38f4e0a40367d2fd2d4710aa35d"
)
ROWS = _read(
    "cases.csv", "c37e46e67dc6c229b61d670dd28c20e76f5df682f09684fd2ba47c340f9daf19"
)
RESIDENTS = [r for r in ROWS if r["group"] != "e"]
PLACEMENTS = defaultdict(list)
for case in ROWS:
    if case["group"] == "e":
        PLACEMENTS[case["id"].split("-a")[0]].append(case)


def _request(row, *, transfer=None):
    """Read the household only. The allocation columns enumerate alternatives."""

    def amount(key):
        return Decimal(row[key] or 0)

    def county(key):
        return int(row[key]) if row[key].isdigit() else None

    status = {"S": "S", "MFJ": "J", "MFS": "M", "HOH": "H"}[row["filing_status"]]
    joint = status == "J"
    primary, spouse = amount("wages_filer"), amount("wages_spouse")
    age, partner = amount("filer_age"), amount("spouse_age")
    dep = row["dependents"]
    minors = dep.count("child age 8") + dep.count("child age 0")
    student = int("FT student" in dep)
    count = minors or int(bool(dep))
    kind = (
        "child" if minors else "student" if student else "relative" if count else None
    )
    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        w2_income=primary + spouse,
        standard_or_itemized="Standard",
        taxable_interest=amount("bank_interest") + amount("treasury_interest"),
        tax_exempt_interest=0,
        unemployment_compensation=amount("unemployment"),
        social_security_benefits=amount("ss_gross"),
        num_dependents=count,
        num_ctc_dependents=minors,
        num_eitc_children=minors + student,
        filer_65_or_older=age >= 65,
        spouse_65_or_older=partner >= 65,
        filer_blind=row["filer_blind"] == "Y",
        spouse_blind=row["spouse_blind"] == "Y",
        lived_with_spouse=row["mfs_lived_with_spouse"] == "Y"
        if status == "M"
        else None,
        eitc_eligible=status != "M"
        and bool(minors or student or 25 <= age < 65 or 25 <= partner < 65),
    )
    state = dict(
        filer_county=county("filer_res_county"),
        spouse_county=county("spouse_res_county"),
        treasury_interest=amount("treasury_interest"),
        ohio=0,
        acquired_after_2011=None,
        rent=amount("rent_paid"),
        property_tax=amount("property_tax_paid"),
        qualifying_children=minors + student,
        first_year=int("first year" in dep),
        dependent_kind=kind,
        filer_wages=primary if joint else None,
        transfer=transfer,
        dependent_placement="minimum",
        perry_ky_credit=False,
        joint_housing=joint
        and bool(amount("rent_paid") or amount("property_tax_paid")),
        joint_elders_lived_together=joint and row["group"] == "g",
        **{
            key: row[key] or None
            for key in (
                "treasury_owner",
                "bank_owner",
                "ss_owner",
                "unemployment_owner",
            )
        },
    )
    return federal, state


def _key(column):
    for prefix in ("sch2_", "sch3_", "it40_", "sch5_", "uc_ws_"):
        if column.startswith(prefix + "l"):
            return (
                column.replace(prefix + "l", prefix)
                .replace("uc_ws_", "ucws_")
                .split("_tax_before")[0]
            )
    return column


COLUMNS = {_key(k): k for k in LINES if "_boxes" not in k}
COLUMNS.update(
    sch2_1="sch2_l1_renter",
    sch2_2="sch2_l2_homeowner",
    sch3_5_compare="sch3_l5_test_amount",
    fed_agi="fed_agi_11a",
    fed_ss_taxable="fed_taxable_ss_6b",
    fed_eic="fed_eic_27a",
    sch2_4="sch2_l4_us_gov_interest",
    ineic_A1="in_eic_A1",
    ineic_A2="fed_agi_11a",
    ineic_A3="in_eic_A3",
    it40_21="it40_l21_refund",
    it40_26="it40_l26_owed",
    net_due="net_after_all_credits",
)


def _assert_lines(result, row):
    for column, key in COLUMNS.items():
        if row.get(column):
            assert result[key] == float(Decimal(row[column].removeprefix("PROV_"))), (
                row["id"],
                column,
            )


def test_chart():
    """Published table, CT-40 p. 2. Check every printed rate at its code."""
    assert len(ROWS) == 638 and len(CHART) == 92 and len(PLACEMENTS) == 16
    assert sum(bool(r["prov_columns"]) for r in ROWS) == 33
    for code, entry in enumerate(CHART, 1):
        assert entry["county_code"] == f"{code:02}"
        row = next(r for r in RESIDENTS if r["id"] == f"A-{code:02}")
        value = _evaluate(*_request(row))
        assert value["ct40_2A"] == float(entry["rate_decimal"]), entry["county_code"]


@pytest.mark.parametrize(
    "row",
    RESIDENTS,
    ids=lambda r: ("provisional-" if r["prov_columns"] else "") + r["id"],
)
def test_resident_extension(row):
    """Independent derivation, primary owner readings and populated cells only."""
    args = _request(row)
    if row["id"] == "AP6":
        _missing(args, "filer_county")
        return
    result = _evaluate(*args)
    _assert_lines(result, row)
    if row["group"] == "d" and (row["treasury_owner"] or row["ss_owner"]):
        assert "in.ct40.owner_deductions" in result["readings"]


@pytest.mark.parametrize("name", sorted(PLACEMENTS))
@pytest.mark.parametrize("offset", [False, True])
def test_whole_exemptions(name, offset):
    """Compare each election with the minimum of all applicable placements."""
    rows = PLACEMENTS[name]
    candidates = [
        r for r in rows if r["offset_election"] != ("none" if offset else "offset")
    ]
    minimum = min(int(r["ct40_7"]) for r in candidates)
    assert all(int(r["e_config_min_county_tax"]) == minimum for r in rows)
    result = _evaluate(*_request(rows[0], transfer=offset))
    assert result["ct40_7"] == minimum
    assert "in.ct40.independent_dependent_units" in result["readings"]
    best = next(
        r
        for r in candidates
        if int(r["ct40_7"]) == minimum and int(r["ct40_1A"]) == result["ct40_1A"]
    )
    _assert_lines(result, best)


@pytest.mark.parametrize(
    "field", ["bank_owner", "treasury_owner", "ss_owner", "unemployment_owner"]
)
def test_missing_owner(field):
    """An ownership answer is necessary even for fully subtracted income."""
    federal, state = _request(
        next(r for r in RESIDENTS if r["group"] == "d" and r[field])
    )
    _missing((federal, state | {field: None}), field)


def test_published_columns():
    """IT-40 booklet pp. 52-53, Jacob and Becca, then Sam and Molly.

    https://forms.in.gov/Download.aspx?id=17336. Use chart codes with the
    example rates for unnamed counties A and B. Rent and property amounts
    realize the printed deductions. Only the published column bases are tested.
    """
    f, s = _request(next(r for r in ROWS if r["id"] == "D-MH-80-base"))

    def columns(a, b, counties, **state):
        total = a + b
        value = _evaluate(
            f | dict(w2_income=total),
            s
            | dict(
                filer_county=counties[0],
                spouse_county=counties[1],
                filer_wages=a,
                joint_housing=True,
                **state,
            ),
        )
        return value["ct40_1A"], value["ct40_1B"]

    f.update(taxable_interest=80)
    assert columns(23000, 21000, (28, 11), bank_owner="j", rent=3000) == (20540, 18540)
    f.update(
        taxable_interest=0, num_dependents=1, num_ctc_dependents=1, num_eitc_children=1
    )
    assert columns(
        49000,
        45000,
        (31, 5),
        property_tax=2500,
        qualifying_children=1,
        dependent_kind="child",
    ) == (46750, 40250)


def test_offset_requires_an_election_before_optimizing():
    """Ask even when the best no-transfer placement avoids a negative column."""
    _missing(_request(PLACEMENTS["E-MH-n4"][0]), "transfer")


@pytest.mark.parametrize("two_counties,children", [(True, False), (False, True)])
def test_placement_reading_only_for_split_dependent_returns(two_counties, children):
    """The allocation choice requires both dependent units and separate columns."""
    federal, state = _request(PLACEMENTS["E-MH-n1"][0], transfer=False)
    if not two_counties:
        state["spouse_county"] = state["filer_county"]
    if not children:
        federal.update(num_dependents=0, num_eitc_children=0, num_ctc_dependents=0)
        state.update(qualifying_children=0, dependent_kind=None)
    result = _evaluate(federal, state)
    assert "in.ct40.independent_dependent_units" not in result.get("readings", ())
