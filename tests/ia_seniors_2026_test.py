"""Independent IA 1040 and 41-145 derivations, see validation/state-fixtures/ia-2026.md."""

import csv
from decimal import ROUND_HALF_UP, Decimal
from pathlib import Path

import pytest

from tests.fixtures.iowa_2026 import STATUS, evaluate_iowa

pytestmark = pytest.mark.requires_graph
with open(Path(__file__).parent / "fixtures/states/ia-2026/cases-c.csv") as source:
    ROWS = [r for r in csv.DictReader(source) if r["tax_year"] == "2026"]


def _entered(value):
    return int(Decimal(value).to_integral_value(rounding=ROUND_HALF_UP))


def _request(r, second=False, capped=False):
    st = r["household"][0]
    first, other = ("second", "first") if second else ("first", "second")
    senior = int(r["age_" + first]) >= 65
    partner = int(r["age_" + other] or 0) >= 65
    n = int(r["dependent_children"])
    wages = float(r["wages_" + first])
    extra = float(r["wages_" + other])
    pension = int(r["taxable_private_pension_" + first])
    f = dict(
        year=2026,
        filing_status=STATUS[st],
        w2_income=wages + (extra if st == "J" else 0),
        filer_65_or_older=senior,
        spouse_65_or_older=st == "J" and partner,
        num_dependents=n,
        num_ctc_dependents=n,
        num_eitc_children=n,
        eitc_eligible=bool(n)
        or (st == "S" and not senior)
        or (st == "J" and not (senior and partner)),
        pensions=pension,
        taxable_pensions=pension,
    )
    s = dict(
        resident=True,
        county=r["county_number"],
        district=r["school_district_number"],
        senior_dec31=senior or (st == "J" and partner),
        eligible_pension=pension,
    )
    if st == "M":
        partner_wages = _entered(str(extra))
        deduction = 16100 + 1650 * partner
        partner_line4 = partner_wages - deduction
        restored = min(partner_wages, deduction) if capped else deduction
        s.update(
            partner_senior=partner,
            partner_income=partner_line4 + restored,
            partner_taxable=partner_line4,
            worksheet_column="B" if second else "A",
        )
    if not capped:
        s["addback"] = "IA_ADDBACK_FULL"
    return f, s


lines = {
    f"L{k}": f"ia1040_{k}" for k in "1d 1f 2 3 4 5 8 9 11 12 18 19 20 24 25".split()
} | {"Net": "net_liability"}

SEPARATE = [r for r in ROWS if r["household"].startswith("M")]


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_senior_worksheet(row):
    """Compare populated whole-dollar lines for both worksheet columns."""
    for second in [False, True] if row["household"].startswith("M") else [False]:
        result = evaluate_iowa(*_request(row, second))
        assert "IA_ADDBACK_FULL" in result["readings"]
        prefix = "wd_sp_" if second else "wd_"
        for key, col in lines.items():
            expected = row[prefix + col]
            if not expected:
                continue
            if row["id"] in ("IA26-H67-W31999.99", "IA26-H67-W32199.99") and key in (
                "L25",
                "Net",
            ):
                # The wd_ election also rounds federal wages. Keep federal cents.
                assert result[key] != Decimal(expected)
                assert result[key] == _entered(row[col])
            else:
                assert result[key] == Decimal(expected), key


@pytest.mark.parametrize("row", SEPARATE, ids=lambda r: r["id"])
def test_capped_joint_worksheet(row):
    """Check both net amounts with the line 1c cap."""
    for second in (False, True):
        result = evaluate_iowa(*_request(row, second, capped=True))
        assert "IA_ADDBACK_CAPPED" in result["readings"]
        assert result["Net"] == Decimal(
            row["wd_capped_sp_net_liability" if second else "wd_capped_net_liability"]
        )


def test_worksheet_remainder_preserves_joint_tax():
    """Structural check at a line 10 half-dollar, where rounding twice adds a dollar."""
    request = next(r for r in SEPARATE if r["household"] == "M6767") | dict(
        wages_first="33617", wages_second="10000"
    )
    a, b = (evaluate_iowa(*_request(request, second)) for second in (False, True))
    assert a["Alternate"] < a["Regular"] + b["Regular"]
    assert a["L5"] + b["L5"] == a["Alternate"]


@pytest.mark.parametrize(
    "year,municipal,paired", [(2025, 26950, 321), (2026, 27300, 298)]
)
def test_negative_agi_addback(year, municipal, paired):
    """Independent worksheet 41-146 and 41-145 examples in ia-2026.md."""
    federal = dict(
        year=year,
        filing_status="Single",
        short_term_capital_gains=-2000,
        tax_exempt_interest=municipal,
        eitc_eligible=False,
    )
    separate = dict(
        year=year, filing_status="Married/Sep", w2_income=35000, eitc_eligible=False
    )
    spouse = -17250 if year == 2025 else -17600
    partner = dict(partner_senior=False, partner_income=spouse, partner_taxable=spouse)
    if year == 2025:
        from tests.ia_resident_2025_test import _run

        facts = dict(county=77, district=1737)
        single = _run(federal, facts | dict(municipal=municipal))
        assert single.state_taxable_income == 9200
        assert single.state_total_tax == 200
        assert (
            _run(separate, facts | partner | dict(column_b=False)).state_total_tax
            == paired
        )
    else:
        facts = dict(resident=True, county="77", district="1737")
        single = evaluate_iowa(federal, facts | dict(municipal=municipal))
        assert single["L4"] == single["Adjusted"] == 9200
        assert single["L12"] == 200
        assert evaluate_iowa(separate, facts | partner)["L12"] == paired
        couple = dict(
            partner_senior=False, partner_income=-10100, partner_taxable=-13100
        )
        assert (
            evaluate_iowa(separate | dict(w2_income=25000), facts | couple)["L12"] == 61
        )
        assert (
            evaluate_iowa(
                separate | dict(w2_income=25000),
                facts | couple | dict(partner_income=3000, addback="IA_ADDBACK_FULL"),
            )["L12"]
            == 298
        )
