"""Independent Arizona Form 140 returns, grids 5-8. See docs/validation/state-fixtures/az-2026.md."""

import csv
import hashlib
from decimal import Decimal
from pathlib import Path

import pytest

from tenforty import FederalItemized
from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.arizona_2026 import LINES, evaluate_arizona
from tests.fixtures.ordinary_lines_2026 import STATUS

CASES = Path(__file__).parent / "fixtures/states/az-2026/deductions.csv"
with CASES.open(encoding="utf-8", newline="") as stream:
    ROWS = list(csv.DictReader(stream))


def _request(row):
    """Federal Schedule A and Form 2441 entries serve as upstream transfers only."""

    def n(k):
        return Decimal(row[k].removeprefix("PROV_") or 0)

    status = row["status"]

    pension = n("pension_private") + n("pension_az_public")
    young = int(row["n_dep_u17"])
    older = int(row["n_dep_17p"])
    parents = int(row["n_parent_11a"])
    expenses = n("mortgage_interest") + n("fsa_l4") + n("fsa_l15")
    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        w2_income=n("w_total"),
        tax_exempt_interest=n("muni_az") + n("muni_ohio"),
        pensions=pension,
        taxable_pensions=pension,
        num_dependents=young + older + parents,
        num_ctc_dependents=young,
        filer_65_or_older=n("age_filer") >= 65,
        spouse_65_or_older=n("age_spouse") >= 65,
        filer_blind=row["blind_filer"] == "1",
        spouse_blind=row["blind_spouse"] == "1",
        standard_or_itemized="Itemized"
        if row["fed_itemize_elect"] == "1"
        else "Standard",
        state_and_local_taxes=n("property_tax"),
        federal_itemized=FederalItemized(
            regular_tax=float(expenses), amt=float(expenses)
        )
        if expenses
        else None,
        qualified_tips=n("tips"),
        qualified_overtime=n("overtime"),
        vehicle_loan_interest=n("vehicle_interest"),
        lived_with_spouse=True if status == "M" else None,
    )
    state = dict(
        resident_scope=True,
        excise_household=True,
        election="Itemized" if row["az_itemize_elect"] == "1" else "Standard",
        other_muni=n("muni_ohio"),
        public_filer=n("pension_az_public"),
        public_spouse=0,
        military=0,
        private=n("pension_private"),
        parents=parents,
        under17=young,
        older=older,
        medical=n("medical"),
        allowed_medical=n("fsa_l4"),
        gifts=n("cash_gifts") + n("noncash_gifts"),
        care_expenses=n("care_expenses"),
        federal_care_credit=n("f2441_l11"),
        withheld=n("az_withholding"),
        estimated=n("az_estimated"),
        extension=n("az_extension"),
    )
    if row["parent_age"]:
        state.update(
            parent_assistance=n("parent_adl_categories") >= 2,
            household_costs=row["filer_pays_household_costs"] == "1",
            parent_profile=tuple(
                n(k)
                for k in (
                    "parent_age",
                    "parent_months_in_home",
                    "parent_support_pct",
                    "parent_gross_income",
                    "parent_az_care_costs_paid",
                )
            ),
        )
    if row["fed_status"] == "M" and row["case_group"].startswith("8A"):
        state.update(community_wages=(n("w_filer"), n("w_spouse")))
    if status == "M":
        state.update(community_allocated=True)
        if row["spouse_az_itemize_elect"]:
            state.update(spouse_itemizes=row["spouse_az_itemize_elect"] == "1")
    return federal, state


def _expected(row, prefix=""):
    for line in LINES:
        key = prefix + (line.lower() if line.startswith("L") else "azsa_l" + line[1:])
        if row.get(key):
            yield (
                line,
                Decimal(row[key].removeprefix("PROV_")),
                row[key].startswith("PROV_"),
            )


def test_arizona_deductions_source():
    """Pin the original independent deduction grid."""
    assert (
        hashlib.sha256(CASES.read_bytes()).hexdigest()
        == "11033c938fc7bf51770353de60d2f3e844e3ae1fb6bc3340e8b6f0b2a28094a4"
    )


def _alternative(row, reading):
    if reading == "SALT_B":
        return dict(salt_reading=reading)
    if reading == "INC_B":
        return dict(separate_reading=reading)
    if reading == "CH_FLOOR":
        return dict(
            charity_reading=reading,
            allowed_gifts=Decimal(row["fsa_l15"].removeprefix("PROV_")),
        )
    if reading == "X_A2":
        return dict(care_reading=reading, tentative_credit=Decimal(row["f2441_l9c"]))
    assert reading == "X_B"
    return dict(care_reading=reading, expenses_used=Decimal(row["f2441_l6"]))


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_deductions_and_elections(row):
    """Compare each populated Arizona line for each labelled reading."""
    federal, state = _request(row)
    if row["id"] == "G5-155":
        with pytest.raises(DevelopmentRefusalError) as exc:
            evaluate_arizona(federal, state)
        assert exc.value.field == "spouse_itemizes"
        return
    for prefix in ("", "alt1_", "alt2_"):
        reading = row[prefix + "reading"] if prefix else row["reading_main"]
        if prefix and not reading:
            continue
        options = _alternative(row, reading) if prefix else {}
        result = evaluate_arizona(federal, state | options)
        if reading:
            assert reading in result["readings"]
        for line, value, provisional in _expected(row, prefix):
            assert result[line] == value, (
                prefix,
                line,
                "provisional" if provisional else "final",
            )


@pytest.mark.parametrize(
    "number,field",
    [(7, "other_muni"), (8, "other_muni"), (9, "public_filer"), (10, "public_filer")],
)
def test_missing_classification(number, field):
    """Neither the issuer nor the plan type can be inferred from the total."""
    federal, state = _request(next(r for r in ROWS if r["id"] == f"G8-{number:03}"))
    del state[field]
    with pytest.raises(DevelopmentRefusalError) as exc:
        evaluate_arizona(federal, state)
    assert exc.value.field == field


@pytest.mark.parametrize(
    "field", ["parent_assistance", "household_costs", "parent_profile"]
)
def test_parent_requires_household_facts(field):
    """Box 11a requires support and personal care facts."""
    federal, state = _request(next(r for r in ROWS if r["id"] == "G7-020"))
    del state[field]
    with pytest.raises(DevelopmentRefusalError) as exc:
        evaluate_arizona(federal, state)
    assert exc.value.field == field
