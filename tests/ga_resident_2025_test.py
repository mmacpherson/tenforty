"""Independent Georgia resident derivations. See docs/validation/state-fixtures/ga-2025.md."""

import csv
import json
from datetime import date
from decimal import Decimal
from pathlib import Path

import pytest

import tenforty as tf
from tests.fixtures.ordinary_lines_2026 import STATUS

pytestmark = pytest.mark.requires_graph
CASES = Path(__file__).parent / "fixtures/states/ga-resident/cases.csv"
with CASES.open() as source:
    ROWS = [row for row in csv.DictReader(source) if row["year"] == "2025"]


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
    s = {}
    if r["filing_status"] == "M" and r["in_spouse_itemizes"]:
        s["spouse_itemizes"] = bool(inp("spouse_itemizes"))
    if f["taxable_interest"]:
        s["treasury_interest"] = total("us_treasury_interest")
    if f["tax_exempt_interest"]:
        s["taxable_exempt_interest"] = total("fl_municipal_interest")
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
        other = inp("acquisition_mortgage_interest") + inp("cash_gifts_public_charity")
        f.update(
            federal_itemized=tf.FederalItemized(regular_tax=other, amt=other),
            state_and_local_taxes=salt,
        )
        if not inp("total_taxes_without_breakdown"):
            s["georgia_or_sales_only"] = not inp("state_income_tax_paid_other_states")
    for who, form in [("tp", "filer"), ("sp", "spouse")]:
        dob = r["in_" + who + "_dob"]
        if dob:
            birth = date.fromisoformat(dob)
            f[form + "_65_or_older"] = birth <= date(y - 64, 1, 1)
            if birth == date(y - 61, 1, 1):
                s[form + "_turns_62_january_1"] = True
                s["use_anniversary"] = True
            if birth == date(y - 64, 1, 1):
                s[form + "_turns_65_january_1"] = True
                s["use_anniversary"] = True
            s[form + "_62_or_older"] = birth.year <= y - 62
        disability = r["in_" + who + "_permanently_disabled_all_year"]
        if disability:
            s[form + "_disabled"] = bool(int(disability))
    if r["filing_status"] == "J":
        s["filer_earned_income"] = inp("tp_wages")
        if r["in_tp_taxable_private_pension"]:
            s["filer_investment_income"] = sum(
                inp("tp_" + k)
                for k in (
                    "taxable_bank_interest",
                    "ordinary_dividends",
                    "taxable_traditional_ira",
                    "taxable_private_pension",
                    "long_term_stock_gain",
                    "fl_municipal_interest",
                )
            )
    return f, s


MISSING = {
    "owner of each part": "filer_investment_income",
    "taxpayer date": "filer_62_or_older",
    "spouse date": "spouse_62_or_older",
    "spouse permanent": "spouse_disabled",
    "taxpayer permanent": "filer_disabled",
    "whether the spouse": "spouse_itemizes",
    "breakdown of": "georgia_or_sales_only",
}


def _run(f, s):
    return tf.evaluate_return(
        state="GA",
        backend="graph",
        allow_unvalidated=True,
        state_facts=tf.state_facts.GA(**s),
        **f,
    )


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_georgia(row):
    """Compare resident balances and missing facts through the opt-in route."""
    f, s = _request(row)
    if row["missing_fact"]:
        (expected,) = (
            v for k, v in MISSING.items() if row["missing_fact"].startswith(k)
        )
        with pytest.raises(tf.UnsupportedInputError) as exc:
            _run(f, s)
        assert exc.value.identifier == "state_facts.GA." + expected
        return
    result = _run(f, s)
    assert result.state_adjusted_gross_income == Decimal(row["ga_L10"])
    assert result.state_taxable_income == Decimal(row["ga_L15c"])
    assert result.state_total_tax == Decimal(row["ga_L23"])


@pytest.mark.parametrize(
    "row,prefix",
    [(r, f"alt{i}_") for r in ROWS for i in range(1, 4) if r[f"alt{i}_reading"]],
    ids=lambda r: r["id"] if isinstance(r, dict) else r,
)
def test_ga_alternative(row, prefix):
    """Compare each labelled derivation through the balance."""
    f, s = _request(row)
    for choice in row[prefix + "reading"].split("+"):
        if choice == "AGE_DAYBEFORE":
            del s["use_anniversary"]
        elif choice == "SALT_FEDERAL_AMOUNT":
            s["use_federal_salt"] = True
        else:
            assert choice == "CREDIT_PER_RETURN"
            s["one_itemizer_credit"] = True
    result = _run(f, s)
    if "AGE_DAYBEFORE" in row[prefix + "reading"]:
        assert "ga.retirement.day_before" in {a.id for a in result.assumptions}
    assert result.state_taxable_income == Decimal(row[prefix + "ga_L15c"])
    assert result.state_total_tax == Decimal(row[prefix + "ga_L23"])


@pytest.mark.parametrize(
    "row",
    [r for r in ROWS if r["ga_L16_half_dollar_tie"] == "1"],
    ids=lambda r: r["id"],
)
def test_ga_half_down(row):
    """The independent alternative drops exactly half a dollar."""
    f, s = _request(row)
    assert _run(f, s | dict(drop_half_dollar=True)).state_total_tax == Decimal(
        row["ga_L23_if_half_dropped"]
    )


@pytest.mark.parametrize("income", ["w2_income", "self_employment_income"])
def test_earned_convention(income):
    """Only a tax-bearing earned-only estimate uses the bounded convention."""
    key = "ga.retirement.filer_earned"

    def ids(x):
        return {a.id for a in x.assumptions}

    inputs = dict(year=2025) | {income: 60000}
    result = _run(inputs, {})
    explicit = _run(inputs, dict(filer_62_or_older=False, filer_disabled=False))
    assert key in ids(result) and key not in ids(explicit)
    assert result.state_total_tax == explicit.state_total_tax
    older = _run(inputs | dict(filer_65_or_older=True), {})
    assert key not in ids(older)
    assert older.state_total_tax < result.state_total_tax
    assert key not in ids(_run(inputs | {income: 3000}, {}))


def test_georgia_opt_in():
    """Facts can be discovered while the default route stays closed."""
    assert "filer_62_or_older" in {d.name for d in tf.state_facts.available("GA", 2025)}
    with pytest.raises(tf.UnsupportedReturnError):
        tf.evaluate_return(year=2025, state="GA", w2_income=60000)


def test_joint_records_are_per_earner():
    """A known senior needs no convention, and the split identifies the earner."""
    f = dict(
        year=2025,
        filing_status="Married/Joint",
        w2_income=80000,
        spouse_65_or_older=True,
    )
    for pay, present in [(0, False), (40000, True)]:
        result = _run(f, dict(filer_earned_income=pay))
        ids = {a.id for a in result.assumptions}
        assert ("ga.retirement.filer_earned" in ids) is present
        assert "ga.retirement.spouse_earned" not in ids


def test_wage_batch_assumptions():
    """Preserve scalar amounts and record membership row by row."""
    wages = [3000, 60000]
    result = tf.evaluate_returns(
        year=2025, w2_income=wages, state="GA", backend="graph", allow_unvalidated=True
    )
    for i, wage in enumerate(wages):
        scalar = _run(dict(year=2025, w2_income=wage), {})
        assert result["state_total_tax"][i] == scalar.state_total_tax
        assert {json.loads(r)["id"] for r in result["assumptions"].to_list()[i]} == {
            a.id for a in scalar.assumptions
        }


def test_low_credit_choice():
    """Disclose an omitted claim only where a positive balance could change."""
    key = "ga.low_income_credit.not_claimed"
    f = dict(year=2025, w2_income=15000)
    omitted = _run(f, {})
    assert key in {a.id for a in omitted.assumptions}
    declined = _run(f, dict(low_income_credit=False))
    assert key not in {a.id for a in declined.assumptions}
    assert omitted.state_total_tax == declined.state_total_tax
    assert (
        _run(f, dict(low_income_credit=True)).state_total_tax < omitted.state_total_tax
    )
    for amount in (0, 20000):
        assert key not in {
            a.id for a in _run(f | dict(w2_income=amount), {}).assumptions
        }


def test_low_credit_claim_facts():
    """Child status and a separate filer's joint credit limit can change line 17."""
    f = dict(year=2025, w2_income=19999)
    claim = dict(low_income_credit=True)
    with pytest.raises(tf.UnsupportedInputError) as error:
        _run(f | dict(num_dependents=1), claim)
    assert error.value.identifier == "state_facts.GA.low_credit_children"
    with pytest.raises(tf.UnsupportedInputError) as error:
        _run(f | dict(filing_status="Married/Sep"), claim | dict(spouse_itemizes=False))
    assert error.value.identifier == "state_facts.GA.low_credit_joint_limit"
