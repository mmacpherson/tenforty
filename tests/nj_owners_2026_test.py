"""Independent mixed-owner NJ-1040 derivations. See nj-2026/owners/evidence.md."""

import csv
import hashlib
from decimal import Decimal

import pytest

from tests.nj_2026_test import FILE, STATUS, DevelopmentRefusalError, _evaluate

pytestmark = pytest.mark.requires_graph
CASES = FILE.parent / "owners" / "cases.csv"
with CASES.open() as stream:
    ROWS = list(csv.DictReader(stream))


def _parts(row, kind, term=None):
    total = Decimal(0)
    shares = dict.fromkeys("ABJ", Decimal(0))
    missing = False
    for n in ("1", "2"):
        prefix = kind + n + "_"
        owner = row[prefix + "owner"]
        if not owner or (term and row[prefix + "term"] != term):
            continue
        if kind == "cap":
            amount = Decimal(row[prefix + "proceeds"]) - Decimal(row[prefix + "basis"])
        else:
            amount = Decimal(row[prefix + ("amt" if kind in ("div", "int") else "net")])
        total += amount
        if owner == "S":
            for side in "AB":
                shares[side] += Decimal(row["stated_share_" + side])
        elif owner == "U":
            missing = True
        else:
            shares[owner] += amount
    return total, None if missing else tuple(shares.values())


def _request(row):
    """Use only the supplied household and ownership facts."""
    wa, wb, pa, pb = (
        Decimal(row[k]) for k in ("wages_A", "wages_B", "pension_A", "pension_B")
    )
    interest, (ia, ib, ij) = _parts(row, "int")
    a, b = (int(row["age_" + s]) >= 62 for s in "AB")
    f = dict(
        year=2026,
        filing_status=STATUS["J"],
        w2_income=wa + wb,
        pensions=pa + pb,
        taxable_pensions=pa + pb,
        taxable_interest=interest,
        eitc_eligible=True,
    )
    total, business = _parts(row, "bus")
    if business is None:
        f["self_employment_income"] = total
        business = (None, None, 0)
    ba, bb, joint = business
    assert not joint
    if ba or bb:
        f.update(
            filer_self_employment_income=ba,
            spouse_self_employment_income=bb,
            filer_social_security_wages=wa,
            spouse_social_security_wages=wb,
        )
    owners = dict(
        wages_p=wa,
        wages_s=wb,
        pension_p=pa,
        pension_s=pb,
        business_p=ba,
        business_s=bb,
        other_p=ia,
        other_s=ib,
        other_joint=ij,
    )
    state = dict(box16=wa + wb, Age62=a, Partner62=b, pension_plan="fully_taxable_nj")
    for key, kind, term in (
        ("ordinary_dividends", "div", None),
        ("rental_income", "rent", None),
        ("long_term_capital_gains", "cap", "LT"),
        ("short_term_capital_gains", "cap", "ST"),
    ):
        f[key], owners[key] = _parts(row, kind, term)
    if a != b or ba is None:
        state["owners"] = owners
    return f, state


COLUMNS = {
    k: k.capitalize()
    for k in "l13 l15 l16a l17 l18 l19 l20a l23 l27 l28a l28b l28c l29 l30 l38 l39 l42 l43 l45 l50 l54 l66".split()
}
COLUMNS.update(
    l29_raw="L29_raw",
    required="file_required",
    wsD_1="cmb_wd1",
    wsD_2="cmb_wd2",
    wsD_3="cmb_wd3",
    wsD_8="cmb_wd8",
    l67_tax_due="L67",
    l68_overpayment="L68",
    fed_eic="fed_eic",
    l58="L58_njeitc",
)


def test_owner_inventory():
    """Pin the independent file and all four grids."""
    assert (
        hashlib.sha256(CASES.read_bytes()).hexdigest()
        == "f650e4f405b78267bcba7bc3ed316bd699c240ccc8169053369241fb96df85eb"
    )
    assert len(ROWS) == 158


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_mixed_owners(row):
    """Compare entered lines or the precise missing or inconsistent fact."""
    mixed = (int(row["age_A"]) >= 62) != (int(row["age_B"]) >= 62)
    unknown = row["owner_unknown_item"]
    if row["input_valid"] == "0" or (unknown and (mixed or unknown.startswith("bus"))):
        field = (unknown or row["stated_item"])[:3]
        expected = dict(
            bus="business_owner",
            ren="rental_income",
            cap="long_term_capital_gains"
            if unknown == "cap1"
            else "short_term_capital_gains",
            div="ordinary_dividends",
            int="other",
        )[field]
        with pytest.raises(DevelopmentRefusalError) as caught:
            _evaluate(*_request(row))
        assert caught.value.field == expected
        return
    federal, state = _request(row)
    _compare(row, _evaluate(federal, state | dict(category_reading="S1")), mixed)
    actual = _evaluate(federal, state)
    if mixed:
        assert "nj.worksheet_d.household_category_cap" in actual["readings"]
    for key, suffix in {
        "l28a": "28a",
        "l28b": "28b",
        "l29": "29",
        "required": "file_required",
        "l42": "42",
        "l43": "43",
        "wsD_1": "wd1",
        "wsD_3": "wd3",
    }.items():
        value = row["s2_" + suffix]
        if value:
            assert actual[key] == float(Decimal(value)), key
    if not row["s2_29"] or row["s2_29"] == row["L29"]:
        _compare(row, actual, False)


def _compare(row, actual, mixed):
    if mixed:
        assert "nj.worksheet_d.own_category_floor" in actual["readings"]
    for key, col in COLUMNS.items():
        if row[col]:
            assert actual[key] == float(Decimal(row[col])), col


@pytest.mark.parametrize(
    "row", [r for r in ROWS if r["owner_unknown_item"]], ids=lambda r: r["id"]
)
def test_named_completions(row):
    """Each supplied alternative is a separate household. Compare invariant lines too."""
    item = row["owner_unknown_item"]
    for entry in row["completion_L29_by_owner"].split(";"):
        owner, raw = entry.split(":")
        if owner == "J" and item.startswith("bus"):
            # A single Schedule C cannot have joint ownership.
            continue
        federal, state = _request(row | {item + "_owner": owner})
        actual = _evaluate(federal, state | dict(category_reading="S1"))
        assert actual["l29_raw"] == float(Decimal(raw))
        _compare(row, actual, (int(row["age_A"]) >= 62) != (int(row["age_B"]) >= 62))


@pytest.mark.parametrize("variant", ["lit", "dalt", "rem", "npen", "s2", "s3"])
def test_contrasting_readings(variant):
    """Compare each distinct published or derived alternative as a contrast."""
    contrasted = set()
    for row in ROWS:
        if row["owner_unknown_item"] or row["input_valid"] == "0":
            continue
        differences = {}
        for line in ("28a", "28b", "29", "43"):
            primary, other = row["L" + line], row[variant + "_" + line]
            if primary and other and Decimal(primary) != Decimal(other):
                differences["l" + line] = float(Decimal(other))
        if differences:
            federal, state = _request(row)
            values = _evaluate(federal, state | dict(category_reading="S1"))
            for key, other in differences.items():
                assert values[key] != other, (row["id"], key)
            contrasted.add(row["id"])
    assert contrasted
    if variant == "s2":
        witness = next(r for r in ROWS if r["id"] == "G3-CAP-PA-LB-3000")
        assert witness["id"] in contrasted
        assert witness["s2_file_required"] != witness["file_required"]


def test_offsetting_rents_need_owners():
    """A zero total can conceal an older spouse's positive category amount."""
    row = next(r for r in ROWS if r["id"] == "G3-RENT-PA-LB-8000")
    federal, state = _request(row)
    assert federal["rental_income"] == 0
    del state["owners"]["rental_income"]
    with pytest.raises(DevelopmentRefusalError) as caught:
        _evaluate(federal, state)
    assert caught.value.field == "rental_income"


@pytest.mark.parametrize(
    "value", [(8001, 0), (-1, 8002, 0), (8001, None, 0), (8000.999, 0.001, 0)]
)
def test_invalid_dividend_split(value):
    """A reconciled total alone cannot validate signed or subcent dividends."""
    federal, state = _request(next(r for r in ROWS if r["id"] == "G1-6360-DIV-A"))
    state["owners"]["ordinary_dividends"] = value
    with pytest.raises(DevelopmentRefusalError) as caught:
        _evaluate(federal, state)
    assert caught.value.field == "ordinary_dividends"


def test_younger_spouse_loss_cancels_older_gain():
    """Independent derivation, Form NJ-1040 Worksheet D line 9, see nj-2026.md."""
    row = next(r for r in ROWS if r["id"] == "G3-CAP-PA-LB-3000")
    f, s = _request(
        row
        | dict(
            age_A="65",
            age_B="58",
            int1_amt="0",
            div1_amt="0",
            pension_A="0",
            pension_B="40000",
            wages_A="0",
            wages_B="0",
            cap1_proceeds="10000",
            cap1_basis="0",
            cap2_proceeds="0",
            cap2_basis="10000",
        )
    )
    f["filer_65_or_older"] = True
    assert _evaluate(f, s)["l43"] == 578
    assert _evaluate(f, s | dict(category_reading="S1"))["l43"] == 403
