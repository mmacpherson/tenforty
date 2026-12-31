"""Iowa independent derivations documented in validation/state-fixtures/ia-2026.md."""

import csv
from datetime import date
from decimal import Decimal
from pathlib import Path

import pytest

import tenforty as tf
from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.iowa_2026 import STATUS, evaluate_iowa

pytestmark = pytest.mark.requires_graph


def _rows():
    for letter in "ab":
        with (
            Path(__file__).parent / f"fixtures/states/ia-2026/cases-{letter}.csv"
        ).open() as f:
            yield from (r for r in csv.DictReader(f) if r["tax_year"] == "2026")


ROWS = list(_rows())


def _request(r):
    a = "filing_status" in r
    y = int(r["tax_year"])
    st = r["filing_status" if a else "status_code"]

    def i(k):
        return float(r[k]) if "." in r.get(k, "") else int(r.get(k) or 0)

    n = i("n_dependents" if a else "dependents")
    ages = (
        [int(x) for x in r["child_ages"].split("/") if x]
        if a
        else [i(k) for k in ("child1_age", "child2_age") if i(k)]
    )
    w = (
        i("wages_filer") + i("wages_spouse_joint")
        if a
        else i("filer_wages") + (i("spouse_wages") if st == "J" else 0)
    )
    dob = (
        date.fromisoformat(r["filer_dob"])
        if a
        else date(i("filer_birth_year"), i("filer_birth_month"), i("filer_birth_day"))
    )
    sdob = (
        date.fromisoformat(r["spouse_dob"])
        if a and r["spouse_dob"]
        else date(1985, 7, 1)
    )
    senior = dob <= date(y - 65, 12, 31) or (st == "J" and sdob <= date(y - 65, 12, 31))
    adult = dob <= date(y - 64, 1, 1)
    spouse = st == "J" and sdob <= date(y - 64, 1, 1)
    eligible = bool(ages) or (st != "M" and (not adult or (st == "J" and not spouse)))
    f = dict(
        year=y,
        filing_status=STATUS[st],
        w2_income=w,
        num_dependents=n,
        num_ctc_dependents=sum(age < 17 for age in ages),
        num_eitc_children=len(ages),
        eitc_eligible=eligible,
        filer_65_or_older=adult,
        spouse_65_or_older=spouse,
        filer_blind=bool(i("filer_blind")),
        spouse_blind=bool(i("spouse_blind")),
        standard_or_itemized="Standard",
    )
    s = dict(
        county=r["county_no" if a else "county_entered"],
        district=r["district_no" if a else "district_entered"],
        resident=True,
        senior_dec31=senior,
    )
    if st == "M":
        s["partner_senior"] = sdob <= date(y - 65, 12, 31)
        if ages:
            s["apart_last_six_months"] = bool(i("spouses_lived_apart_all_year"))
    if st == "M" and (a or i("spouse_wages_known")):
        partner = i("wages_mfs_spouse" if a else "spouse_wages")
        s.update(
            partner_income=partner,
            partner_taxable=partner - (16100),
            partner_senior=False,
        )
    if i("private_pension_taxable"):
        f.update(
            pensions=i("private_pension_taxable"),
            taxable_pensions=i("private_pension_taxable"),
            social_security_benefits=i("social_security_gross"),
        )
        s["eligible_pension"] = f["pensions"]
    if i("il_municipal_interest"):
        s["municipal"] = f["tax_exempt_interest"] = i("il_municipal_interest")
    if i("us_treasury_interest"):
        s["treasury"] = f["taxable_interest"] = i("us_treasury_interest")
    if i("k12_textbooks_paid"):
        s["textbooks"] = i("k12_textbooks_paid")
    if i("day_care_paid"):
        s["day_care"] = i("day_care_paid")
        if st == "J":
            s["filer_wages"] = i("wages_filer")
    if i("elect_federal_itemized"):
        m = i("mortgage_interest_paid")
        f.update(
            standard_or_itemized="Itemized",
            federal_itemized=tf.FederalItemized(regular_tax=m, amt=m),
            state_and_local_taxes=i("real_estate_taxes_paid")
            + i("state_income_taxes_paid"),
        )
    # The grid derives both spouses with the full deduction.
    s["addback"] = "IA_ADDBACK_FULL"
    return f, s


def _col(r, k):
    if "filing_status" in r:
        return "ia_" + k + ("_wd" if int(k) >= 5 else "")
    return "IA_" + (
        k if int(k) < 5 else "L" + k + ("_w" if "IA_L" + k + "_w" in r else "")
    )


@pytest.mark.parametrize("row", ROWS, ids=lambda row: row["id"])
def test_ia1040(row):
    """Compare populated lines including draft-dependent wiring cells."""
    f, s = _request(row)
    if not s["county"] or not s["district"]:
        with pytest.raises(DevelopmentRefusalError) as error:
            evaluate_iowa(f, s)
        assert error.value.field == ("county" if not s["county"] else "district")
        return
    if "-SUNK-" in row["id"] and int(row["filer_wages"]) in (5000, 12000):
        # Set B has no spouse amount. Compare only independent lines on
        # two structural completions, without asserting the couple's tax.
        with pytest.raises(DevelopmentRefusalError) as error:
            evaluate_iowa(f, s)
        assert error.value.field == "partner_income"
        for income in (0, 32000):
            entered = evaluate_iowa(
                f, s | dict(partner_income=income, partner_taxable=income - 16100)
            )
            for k in ("2", "3", "4", "8", "9", "11", "24", "25"):
                expected = row[_col(row, k)]
                if expected:
                    assert entered["L" + k] == Decimal(expected)
        return
    result = evaluate_iowa(f, s)
    for k in "2 3 4 5 8 9 11 12 18 19 20 24 25".split():
        expected = row[_col(row, k)]
        if expected:
            assert Decimal(str(result["L" + k])) == Decimal(
                expected.removeprefix("PROV_")
            ), k


@pytest.mark.parametrize(
    "row", [r for r in ROWS if r.get("IA_L20_w2")], ids=lambda r: r["id"]
)
def test_round_once(row):
    """Trace the round-once reading to Iowa tax and settlement."""
    f, s = _request(row)
    if "-SUNK-" in row["id"] and int(row["filer_wages"]) in (5000, 12000):
        with pytest.raises(DevelopmentRefusalError) as error:
            evaluate_iowa(f, s | dict(rounding="W2"))
        assert error.value.field == "partner_income"
        return
    result = evaluate_iowa(f, s | dict(rounding="W2"))
    for key in ("L19", "L20"):
        if row["IA_" + key + "_w2"]:
            assert result[key] == Decimal(row["IA_" + key + "_w2"]), key
    assert result["Net"] == Decimal(row["IA_L34_w2"]) - Decimal(row["IA_L31a_w2"])
