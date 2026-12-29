"""Independent Arizona resident returns, grids 1-4. See docs/validation/state-fixtures/az-2026.md."""

import csv
import hashlib
from decimal import Decimal
from pathlib import Path

import pytest

from tests.fixtures.arizona_2026 import LINES, evaluate_arizona
from tests.fixtures.ordinary_lines_2026 import STATUS

CASES = Path(__file__).parent / "fixtures/states/az-2026/cases.csv"
with CASES.open(encoding="utf-8", newline="") as stream:
    ROWS = list(csv.DictReader(stream))


def _request(row):
    """Use only the input columns and the stated resident household conventions."""

    def number(name):
        return Decimal(row[name] or 0)

    status = row["fed_status"]
    ages = [int(row[f"child{i}_age"]) for i in range(1, int(row["n_dependents"]) + 1)]
    young = sum(age < 17 for age in ages)
    first = number("pension_az_public_filer") + number("pension_fed_civil_service")
    second = number("pension_az_public_spouse")
    private = number("pension_private")
    military = number("pension_military")
    pension = first + second + private + military
    treasury = number("int_us_treasury")
    muni = number("int_muni_ohio_fed_exempt")
    early = late = Decimal(0)
    for lot in ("lot1", "lot2"):
        if (
            row[lot + "_acq_date_recorded"] == "1"
            and int(row[lot + "_acq_date"]) > 20111231
        ):
            late += number(lot + "_gain")
        else:
            early += number(lot + "_gain")
    federal = dict(
        year=2026,
        filing_status=STATUS[status],
        w2_income=number("wages_total"),
        taxable_interest=treasury + number("int_bank"),
        tax_exempt_interest=muni + number("int_muni_az_fed_exempt"),
        ordinary_dividends=number("div_ordinary"),
        qualified_dividends=number("div_qualified"),
        unemployment_compensation=number("unemployment"),
        schedule_1_income=number("prize_cash"),
        self_employment_income=number("business_net"),
        ira_distributions=number("ira_taxable"),
        taxable_ira_distributions=number("ira_taxable"),
        pensions=pension,
        taxable_pensions=pension,
        social_security_benefits=number("ss_benefits_filer"),
        short_term_capital_gains=number("st_gain"),
        long_term_capital_gains=early + late,
        num_dependents=len(ages),
        num_ctc_dependents=young,
        filer_65_or_older=number("filer_age") >= 65,
        spouse_65_or_older=number("spouse_age") >= 65,
        filer_blind=row["filer_blind"] == "1",
        spouse_blind=row["spouse_blind"] == "1",
        standard_or_itemized="Standard"
        if row["elect_fed_standard"] == "1"
        else "Itemized",
        lived_with_spouse=True if status == "M" else None,
    )
    state = dict(
        resident_scope=row["elect_az_sbi"] == "0",
        excise_household=row["claimed_by_another"] == "0",
        election="Standard" if row["elect_az_standard"] == "1" else "Itemized",
        treasury=treasury,
        other_muni=muni,
        public_filer=first,
        public_spouse=second,
        military=military,
        private=private,
        parents=0,
        under17=young,
        older=len(ages) - young,
        ordinary_business=bool(number("business_net")),
        cash_prize=bool(number("prize_cash")),
        withheld=number("az_withholding"),
        estimated=number("az_estimated"),
        extension=number("az_extension"),
    )
    if row["grid"] == "4":
        state.update(later_net=late, earlier_net=early)
    if status == "M":
        state.update(community_allocated=True, spouse_itemizes=False)
    return federal, state


def _expected(row, prefix=""):
    for line in LINES:
        key = prefix + "az_" + line.lower()
        if row.get(key):
            yield line, Decimal(row[key])


def test_arizona_income_source():
    """Pin the original independent income grid."""
    assert (
        hashlib.sha256(CASES.read_bytes()).hexdigest()
        == "5ee261f3443ab99fa7055a43f50cfd99d839f75925a25c57f61178fa7fd0059d"
    )


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_income_and_acquisition_pools(row):
    """Compare the cents method and both long-term gain readings."""
    federal, state = _request(row)
    result = evaluate_arizona(federal, state)
    assert "E-CENTS" in result["readings"]
    for line, value in _expected(row):
        assert result[line] == value, line
    if row["grid"] == "4":
        assert "R4-A" in result["readings"]
        alternate = evaluate_arizona(federal, state | dict(gain_reading="R4-B"))
        assert "R4-B" in alternate["readings"]
        for line, value in _expected(row, "alt_"):
            assert alternate[line] == value, line
