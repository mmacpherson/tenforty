"""Iowa independent derivations documented in validation/state-fixtures/IA-2024-2025.md."""

import csv
import json
from datetime import date
from decimal import ROUND_HALF_UP, Decimal
from pathlib import Path

import pytest

import tenforty as tf
from tests.fixtures.ordinary_lines_2026 import STATUS

pytestmark = pytest.mark.requires_graph


def _rows():
    for letter in "ab":
        with (
            Path(__file__).parent / f"fixtures/states/ia-2026/cases-{letter}.csv"
        ).open() as f:
            yield from (r for r in csv.DictReader(f) if r["tax_year"] == "2025")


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
        senior_dec31=senior,
    )
    if st == "M":
        s["partner_senior"] = sdob <= date(y - 65, 12, 31)

    if st == "M" and (a or i("spouse_wages_known")):
        partner = i("wages_mfs_spouse" if a else "spouse_wages")
        s.update(
            partner_income=partner,
            partner_taxable=partner - (15750),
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
    if i("elect_federal_itemized"):
        m = i("mortgage_interest_paid")
        f.update(
            standard_or_itemized="Itemized",
            federal_itemized=tf.FederalItemized(regular_tax=m, amt=m),
            state_and_local_taxes=i("real_estate_taxes_paid")
            + i("state_income_taxes_paid"),
        )
    for key in ("county", "district"):
        if s[key]:
            s[key] = int(s[key])
        else:
            del s[key]
    # Sets A and B derive line 1g with the full deduction for both spouses.
    s["cap_deduction"] = False
    return f, s


def _col(r, k):
    if "filing_status" in r:
        return "ia_" + k + ("_wd" if int(k) >= 5 else "")
    return "IA_" + (
        k if int(k) < 5 else "L" + k + ("_w" if "IA_L" + k + "_w" in r else "")
    )


def _run(f, s):
    return tf.evaluate_return(
        state="IA",
        backend="graph",
        allow_unvalidated=True,
        state_facts=tf.state_facts.IA(**s),
        **f,
    )


@pytest.mark.parametrize("r", ROWS, ids=lambda r: r["id"])
def test_resident(r):
    """Check signed taxable income and line 20 before refundable credits."""
    f, s = _request(r)
    for k in ("county", "district"):
        if k not in s:
            with pytest.raises(tf.UnsupportedInputError) as exc:
                _run(f, s)
            assert exc.value.identifier == "state_facts.IA." + k
            return
    if "-SUNK-" in r["id"] and int(r["filer_wages"]) in (5000, 12000):
        # Set B leaves Step 2 blank and excludes the alternate calculation.
        # Use two structural completions for the independent line 4 only.
        with pytest.raises(tf.UnsupportedInputError) as error:
            _run(f, s)
        assert error.value.identifier == "state_facts.IA.partner_income"
        for income in (0, 32000):
            entered = _run(
                f,
                s
                | dict(
                    partner_income=income,
                    partner_taxable=income - 15750,
                    column_b=False,
                ),
            )
            assert entered.state_taxable_income == Decimal(r["IA_4"])
        return
    result = _run(f, s)
    assert result.state_taxable_income == Decimal(r[_col(r, "4")])
    assert result.state_total_tax == Decimal(r[_col(r, "20")])
    if r.get("IA_L20_w2"):
        assert _run(f, s | dict(round_once=True)).state_total_tax == Decimal(
            r["IA_L20_w2"]
        )


with open(Path(__file__).parent / "fixtures/states/ia-2026/cases-c.csv") as source:
    OLDER = [r for r in csv.DictReader(source) if r["tax_year"] == "2025"]


def _entered(value):
    return int(Decimal(value).to_integral_value(rounding=ROUND_HALF_UP))


def _senior(r, second=False, capped=False):
    st = r["household"][0]
    first, other = ("second", "first") if second else ("first", "second")
    senior = int(r["age_" + first]) >= 65
    partner = int(r["age_" + other] or 0) >= 65
    n = int(r["dependent_children"])
    wages = float(r["wages_" + first])
    extra = float(r["wages_" + other])
    pension = int(r["taxable_private_pension_" + first])
    f = dict(
        year=2025,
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
        county=int(r["county_number"]),
        district=int(r["school_district_number"]),
        senior_dec31=senior or (st == "J" and partner),
        eligible_pension=pension,
    )
    if st == "M":
        partner_wages = _entered(str(extra))
        deduction = 15750 + 1600 * partner
        partner_line4 = partner_wages - deduction
        restored = min(partner_wages, deduction) if capped else deduction
        s.update(
            partner_senior=partner,
            partner_income=partner_line4 + restored,
            partner_taxable=partner_line4,
            column_b=second,
        )
    if not capped:
        s["cap_deduction"] = False
    return f, s


@pytest.mark.parametrize("r", OLDER, ids=lambda r: r["id"])
def test_senior(r):
    """Each spouse uses the same 41-145 and receives their own share."""
    for b in [False, True] if r["household"].startswith("M") else [False]:
        result = _run(*_senior(r, b))
        prefix = "wd_sp_" if b else "wd_"
        assert result.state_taxable_income == Decimal(r[prefix + "ia1040_4"])
        assert result.state_total_tax == Decimal(r[prefix + "ia1040_20"])
        if r["household"].startswith("M"):
            other = _run(*_senior(r, b, True))
            assert other.state_total_tax == Decimal(
                r["wd_capped_sp_net_liability" if b else "wd_capped_net_liability"]
            )


def test_iowa_opt_in():
    """The public graph still requires explicit opt-in."""
    with pytest.raises(tf.UnsupportedReturnError):
        tf.evaluate_return(year=2025, state="IA", w2_income=50000)
    assert {"county", "district"} <= {
        d.name for d in tf.state_facts.available("IA", 2025)
    }


@pytest.mark.parametrize("district", [0, 1736, 1738, 10000])
def test_unknown_pair(district):
    """A missing chart row must never select a nearby district."""
    with pytest.raises(tf.UnsupportedInputError, match="district"):
        _run(dict(year=2025, w2_income=50000), dict(county=77, district=district))


@pytest.mark.parametrize(
    "key", ["partner_income", "partner_taxable", "partner_senior", "column_b"]
)
def test_pair_facts(key):
    """A couple using 41-145 must identify the partner and worksheet column."""
    row = next(
        r
        for r in OLDER
        if r["household"] == "M6767"
        and 32000 < int(float(r["wages_first"])) < 90000
        and r["wages_second"] == "0"
    )
    f, s = _senior(row)
    del s[key]
    if key == "partner_senior":
        assert (
            _run(f, s)
            == _run(f, s | dict(partner_senior=True))
            == _run(f, s | dict(partner_senior=False))
        )
        f["filer_65_or_older"] = False
        s["senior_dec31"] = False
    with pytest.raises(tf.UnsupportedInputError) as error:
        _run(f, s)
    assert error.value.identifier == "state_facts.IA." + key


def test_readings():
    """The result names both choices on either path."""
    f = dict(year=2025, w2_income=50000)
    s = dict(county=77, district=1737)
    assert {"ia.round.by_line", "ia.addback.capped"} <= {
        a.id for a in _run(f, s).assumptions
    }
    assert {"ia.round.once", "ia.addback.full"} <= {
        a.id
        for a in _run(f, s | dict(round_once=True, cap_deduction=False)).assumptions
    }


def test_refundable_credits_follow_line_20():
    """Separate state disclosures from the reported tax in scalar and batch calls."""
    earned = "ia.ia_1040.line_25.earned_income_credit_refundable"
    care = "ia.ia_1040.line_24.care_credit_refundable"
    inputs = dict(
        year=2025,
        state="IA",
        backend="graph",
        allow_unvalidated=True,
        state_facts=tf.state_facts.IA(county=77, district=1737),
        num_dependents=1,
        num_eitc_children=1,
        eitc_eligible=True,
    )
    wages = [18000, 105749, 105750]
    batch = tf.evaluate_returns(w2_income=wages, **inputs)
    for i, w in enumerate(wages):
        result = tf.evaluate_return(w2_income=w, **inputs)
        ids = {a.id for a in result.assumptions}
        assert (earned in ids) == (result.federal_earned_income_credit > 0) == (i == 0)
        assert (care in ids) == (result.state_taxable_income < 90000) == (i < 2)
        assert {
            json.loads(record)["id"] for record in batch["assumptions"].to_list()[i]
        } == ids
        assert result.state_total_tax == batch["state_total_tax"][i]
    denied = tf.evaluate_return(
        w2_income=wages[0], **(inputs | dict(eitc_eligible=False))
    )
    assert earned not in {a.id for a in denied.assumptions}
    assert denied.state_total_tax == batch["state_total_tax"][0]
    childless = tf.evaluate_return(
        w2_income=15000, **(inputs | dict(num_dependents=0, num_eitc_children=0))
    )
    assert {a.id for a in childless.assumptions} & {earned, care} == {earned}
