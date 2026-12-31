"""Composite 2026 projection checks. See fixtures/composite-2026/evidence.md."""

import csv
import hashlib
from decimal import ROUND_HALF_UP, Decimal
from pathlib import Path

import pytest

from tenforty import FederalItemized, UnsupportedReturnError, evaluate_return

pytestmark = pytest.mark.requires_graph


def _inputs(row):
    def number(column):
        return int(row[column])

    # Box 5 follows box 1 in the projection.
    for owner in ("1", "2"):
        assert row["w2_box1_" + owner] == row["w2_box5_" + owner]
    status = row["status"]
    ages = list(map(int, row["child_ages"].split()))
    args = dict(
        year=2026,
        filing_status=dict(
            S="Single",
            J="Married/Joint",
            M="Married/Sep",
            Q="Widow(er)",
            H="Head_of_House",
        )[status],
        filer_65_or_older=row["tp_birth"] < "1962-01-02",
        spouse_65_or_older=bool(row["sp_birth"] and row["sp_birth"] < "1962-01-02"),
        num_dependents=len(ages),
        num_ctc_dependents=sum(x < 17 for x in ages),
        num_eitc_children=len(ages),
        eitc_eligible=True,
        w2_income=number("w2_box1_1") + number("w2_box1_2"),
        qualified_tips=number("qual_tips") * number("tips_occupation_qualifies"),
        qualified_overtime=number("qual_overtime"),
        vehicle_loan_interest=number("vehicle_loan_interest"),
        long_term_capital_gains=number("long_term_gain"),
        taxable_interest=number("taxable_interest"),
        tax_exempt_interest=number("tax_exempt_interest"),
        qualified_dividends=number("qualified_dividends"),
        ordinary_dividends=number("ordinary_dividends"),
        incentive_stock_option_gains=number("iso_bargain_element"),
        social_security_benefits=number("ss_benefits_1") + number("ss_benefits_2"),
        ira_distributions=number("ira_taxable"),
        taxable_ira_distributions=number("ira_taxable"),
        standard_or_itemized="Itemized" if number("itemize") else "Standard",
    )
    if status == "M":
        args.update(lived_with_spouse=False, apart_last_six_months=True)
    profit = number("sch_c_profit")
    if profit:
        args["qbi_is_sstb"] = bool(number("sch_c_sstb"))
        if status == "J":
            for i, owner in enumerate(("filer", "spouse"), 1):
                args[owner + "_self_employment_income"] = (
                    profit if number("sch_c_owner") == i else 0
                )
                args[owner + "_social_security_wages"] = number("w2_box3_" + str(i))
        else:
            args["self_employment_income"] = profit
    if number("itemize"):
        # All grid 9 profits belong to the wage earner and fit under
        # the Social Security wage base. Reconstruct only the gift input.
        assert number("grid") == 9 and number("sch_c_owner") == 1
        agi = (
            Decimal(
                args["w2_income"]
                + profit
                + number("taxable_interest")
                + number("ordinary_dividends")
                + number("long_term_gain")
            )
            - profit * Decimal("0.9235") * Decimal("0.153") / 2
        )
        gift = max(
            Decimal(0), Decimal(number("cash_gifts")) - agi * Decimal(".005")
        ).quantize(Decimal(".01"), rounding=ROUND_HALF_UP)
        net = number("mortgage_interest") + gift
        args.update(
            state_and_local_taxes=number("state_income_tax") + number("property_tax"),
            federal_itemized=FederalItemized(regular_tax=net, amt=net),
        )
    return args


FIELDS = dict(
    adjusted_gross_income="f1040_11a",
    taxable_income="f1040_15",
    qbi_deduction="f1040_13b",
    amt="f6251_11",
    income_tax="f1040_22",
    se_tax="sch2_4",
    niit="sch2_6",
    additional_medicare_tax="sch2_11 sch2_17b",
    child_tax_credit="f1040_19",
    earned_income_credit="f1040_27a",
    total_tax="f1040_24a",
)
pytestmark = pytest.mark.requires_graph
FILE = Path(__file__).parent / "fixtures/composite-2026/returns.csv"
with FILE.open(encoding="utf-8", newline="") as stream:
    # The source repeats itemize in the input and output sections.
    header, *records = csv.reader(stream)
    first = header.index("itemize")
    second = header.index("itemize", first + 1)
    assert all(row[first] == row[second] for row in records)
    ROWS = [dict(zip(header, row, strict=True)) for row in records]


def _amount(row, key):
    return Decimal(row[key].removeprefix("PROV_"))


def _expected(row):
    for field, columns in FIELDS.items():
        if _amount(row, "f1040_12f") and field in ("income_tax", "total_tax"):
            continue
        amount = sum(_amount(row, c) for c in columns.split())
        if field == "taxable_income":
            # Remove the unsupported standard-filer gift and account for the
            # cents grid on the caller's after-floor Schedule A amount.
            amount += _amount(row, "f1040_12f")
            if row["itemize"] == "1":
                gift = _amount(row, "scha_15")
                amount += gift - gift.quantize(Decimal(".01"), rounding=ROUND_HALF_UP)
        yield field, amount


def test_composite_identity():
    """Keep the independent bytes, number of returns and compared fields fixed."""
    assert (
        hashlib.sha256(FILE.read_bytes()).hexdigest()
        == "4e6971af668fe4ab6243a3109f60f08edd05345b8e24bb0933994cd6733603cb"
    )
    assert len({row["id"] for row in ROWS}) == len(ROWS) == 421
    reached = [row for row in ROWS if row["id"] not in REFUSED]
    assert len(reached) == 419
    assert sum(bool(_amount(row, "f1040_12f")) for row in reached) == 9
    assert sum(int(row["itemize"]) for row in reached) == 9
    cells = [
        (row, FIELDS[field].split()) for row in reached for field, _ in _expected(row)
    ]
    assert len(cells) == 4591
    assert (
        sum(
            any(row[key].startswith("PROV_") for key in columns)
            for row, columns in cells
        )
        == 1125
    )


REFUSED = {"g9-M-item-primary", "g9-M-std-primary"}


@pytest.mark.parametrize("row", ROWS, ids=lambda row: row["id"])
def test_composite_return(row):
    """Check projection dollars and keep unsupported line 12f visible."""
    facts = _inputs(row)
    if row["id"] in REFUSED:
        with pytest.raises(UnsupportedReturnError) as caught:
            evaluate_return(**facts)
        assert caught.value.identifier == "qualified_tips"
        return
    result = evaluate_return(**facts)
    if _amount(row, "f1040_12f"):
        assert any(
            record.id == "federal.form_1040.line_12f.no_charity"
            for record in result.assumptions
        )
    for field, amount in _expected(row):
        assert getattr(result, "federal_" + field) == float(amount), field
