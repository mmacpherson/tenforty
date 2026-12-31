"""Independent Georgia resident derivations. See docs/validation/state-fixtures/ga-2026.md."""

import csv
from datetime import date
from decimal import Decimal
from pathlib import Path

import pytest

import tenforty as tf
from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.georgia_2026 import STATUS, evaluate_georgia

pytestmark = pytest.mark.requires_graph
CASES = Path(__file__).parent / "fixtures/states/ga-resident/cases.csv"
with CASES.open() as source:
    ROWS = [row for row in csv.DictReader(source) if row["year"] == "2026"]


def _request(r):
    y = int(r["year"])

    def inp(k):
        return int(r["in_" + k] or 0)

    def total(k):
        return inp("tp_" + k) + inp("sp_" + k)

    f = dict(
        year=y,
        filing_status=STATUS[r["filing_status"]],
        w2_income=total("wages"),
        pensions=inp("pension_total"),
        taxable_pensions=inp("pension_total"),
        ira_distributions=total("taxable_traditional_ira"),
        taxable_ira_distributions=total("taxable_traditional_ira"),
        taxable_interest=total("taxable_bank_interest") + total("us_treasury_interest"),
        ordinary_dividends=total("ordinary_dividends"),
        tax_exempt_interest=total("ga_municipal_interest")
        + total("fl_municipal_interest"),
        social_security_benefits=total("gross_social_security"),
        long_term_capital_gains=total("long_term_stock_gain"),
        standard_or_itemized="Itemized" if inp("federal_itemize") else "Standard",
        num_dependents=inp("dependents"),
    )
    s = dict(
        ordinary_resident=bool(inp("full_year_resident")),
        children=0,
        low_credit=False,
        treasury=total("us_treasury_interest"),
        other_muni=total("fl_municipal_interest"),
        private_retirement=True,
    )
    if r["filing_status"] == "M" and r["in_spouse_itemizes"]:
        s["spouse_itemizes"] = bool(inp("spouse_itemizes"))
    if inp("federal_itemize"):
        salt = sum(
            inp(k)
            for k in (
                "state_income_tax_paid_georgia",
                "state_income_tax_paid_other_states",
                "sales_tax_elected",
                "real_property_tax",
                "total_taxes_without_breakdown",
            )
        )
        # All gift cases are wages only, with no other adjustments to AGI.
        other = inp("acquisition_mortgage_interest") + max(
            0, inp("cash_gifts_public_charity") - total("wages") // 200
        )
        f.update(
            federal_itemized=tf.FederalItemized(regular_tax=other, amt=other),
            state_and_local_taxes=salt,
        )
        if not (
            inp("total_taxes_without_breakdown")
            or inp("state_income_tax_paid_other_states")
        ):
            s["ga_or_sales_only"] = True

    for who, form in [("tp", "filer"), ("sp", "spouse")]:
        dob = r["in_" + who + "_dob"]
        if dob:
            birth = date.fromisoformat(dob)
            f[form + "_65_or_older"] = birth <= date(y - 64, 1, 1)
            s[form + "_birth"] = birth
        a = r["in_" + who + "_permanently_disabled_all_year"]
        if a:
            s[form + "_disability"] = a == "1"
    if r["filing_status"] == "J":
        s["filer_share"] = {
            k: inp("tp_" + v)
            for k, v in dict(
                w2_income="wages",
                bank_interest="taxable_bank_interest",
                other_muni="fl_municipal_interest",
                taxable_pensions="taxable_private_pension",
            ).items()
            if r["in_tp_" + v]
        }
    return f, s


MISSING = {
    "owner of each part": "filer_share.taxable_pensions",
    "taxpayer date": "filer_birth",
    "spouse date": "spouse_birth",
    "spouse permanent": "spouse_disability",
    "taxpayer permanent": "filer_disability",
    "whether the spouse": "spouse_itemizes",
    "breakdown of": "ga_or_sales_only",
}


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_form_500(row):
    """Compare the reached lines and the field for each missing fact."""
    federal, facts = _request(row)
    if row["missing_fact"]:
        (expected,) = (
            field
            for prefix, field in MISSING.items()
            if row["missing_fact"].startswith(prefix)
        )
        with pytest.raises(DevelopmentRefusalError) as error:
            evaluate_georgia(federal, facts)
        assert error.value.field == expected
        return
    if "AGE_ANNIVERSARY" in row["primary_readings"]:
        facts["age_reading"] = "AGE_ANNIVERSARY"
    raw = evaluate_georgia(federal, facts)
    values = {
        "ga_" + ("L0" + k[1:] if k in ["L8", "L9"] else k): v
        for k, v in raw.items()
        if k.startswith("L") and k not in ("L17a", "L17b")
    }
    values.update(
        ga_RIE_tp_L17=raw["RetirementA"],
        ga_RIE_sp_L17=raw["RetirementB"],
        ga_S1_social_security=raw["Benefits"],
    )
    for key, value in values.items():
        expected = row[key]
        if expected:
            # Draft Schedule A transfers test wiring only.
            assert Decimal(str(value)) == Decimal(expected.removeprefix("PROV_")), key
    for reading in filter(None, row["primary_readings"].split("+")):
        assert reading in raw["readings"]
    if row["ga_L16_half_dollar_tie"] == "1":
        assert "HALF_UP" in raw["readings"]


@pytest.mark.parametrize(
    "row,prefix",
    [
        pytest.param(row, prefix, id=row["id"] + prefix)
        for row in ROWS
        for prefix in ("alt1_", "alt2_")
        if row[prefix + "reading"]
    ],
)
def test_alternative_reading(row, prefix):
    """Run each labelled alternative through the balance on line 23."""
    federal, facts = _request(row)
    reading = row[prefix + "reading"]
    key = {"AGE_DAYBEFORE": "age_reading", "CREDIT_PER_RETURN": "credit_reading"}[
        reading
    ]
    result = evaluate_georgia(
        federal, facts if key == "age_reading" else facts | {key: reading}
    )
    assert reading in result["readings"]
    for field in (
        "L09",
        "L10",
        "L12b",
        "L12c",
        "L13",
        "L15c",
        "L16",
        "L19",
        "L22",
        "L23",
    ):
        value = row[prefix + "ga_" + field]
        if value:
            assert result["L9" if field == "L09" else field] == Decimal(
                value.removeprefix("PROV_")
            ), field


@pytest.mark.parametrize(
    "row",
    [r for r in ROWS if r["ga_L16_half_dollar_tie"] == "1"],
    ids=lambda r: r["id"],
)
def test_half_down(row):
    """Compare the two published-form lines under the alternate tie rule."""
    federal, facts = _request(row)
    facts["age_reading"] = "AGE_ANNIVERSARY"
    result = evaluate_georgia(federal, facts | dict(rounding="HALF_DOWN"))
    assert "HALF_DOWN" in result["readings"]
    for field in ("L16", "L23"):
        assert result[field] == Decimal(row["ga_" + field + "_if_half_dropped"])
