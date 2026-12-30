"""Independent derivations, IT-511 Form 500. See docs/validation/state-fixtures/ga-2025.md."""

import csv
from datetime import date
from decimal import Decimal
from pathlib import Path

import pytest

import tenforty as tf
from tests.fixtures.ordinary_lines_2026 import STATUS
from tests.ga_resident_2025_test import _run

pytestmark = pytest.mark.requires_graph
with (
    Path(__file__)
    .with_name("fixtures")
    .joinpath("states/ga-resident/families.csv")
    .open() as source
):
    ROWS = [r for r in csv.DictReader(source) if r["year"] == "2025"]


def _request(r):
    joint = r["filing_status"] == "J"
    ages = [int(age) for age in r["dependent_ages"].split(";") if age]
    # The roster identifies natural/adopted children separately from the parent.
    children = sum(
        member.startswith(("c", "s")) for member in r["dependent_roster"].split("_")
    )
    wages = float(r["wages_total"])
    f = dict(
        year=2025,
        filing_status=STATUS[r["filing_status"]],
        w2_income=wages,
        standard_or_itemized="Standard",
        num_dependents=len(ages),
    )
    s = dict(low_income_credit=wages < 20000, low_credit_children=children)
    if joint:
        s["filer_earned_income"] = float(r["wages_tp"])
    if r["filing_status"] == "M":
        s["spouse_itemizes"] = r["spouse_deduction_election"] == "itemized"
    for who, p in [("tp", "filer"), ("sp", "spouse")]:
        if who == "sp" and not joint:
            continue
        f[p + "_blind"] = bool(int(r[who + "_blind"]))
        disabled = bool(int(r[who + "_disabled"]))
        s[p + "_62_or_older"] = date.fromisoformat(r[who + "_dob"]).year <= 1963
        s[p + "_disabled"] = disabled
    return f, s


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_georgia_family(row):
    """Compare the public opt-in outputs and both disability readings."""
    f, s = _request(row)
    if row["filing_status"] == "M" and not row["ga_L23"]:
        with pytest.raises(tf.UnsupportedInputError) as exc:
            _run(f, s)
        assert exc.value.identifier == "state_facts.GA.low_credit_joint_limit"
        return
    if row["tp_disabled"] == "1" or row["sp_disabled"] == "1":
        for prefix, reading in [
            ("altA_", "DIS_WAGES_EXCLUDED"),
            ("altB_", "DIS_WAGES_NOT_EXCLUDED"),
        ]:
            result = _run(f, s | dict(disabled_wages_gainful=prefix == "altB_"))
            assert any(reading in a.text for a in result.assumptions)
            assert result.state_adjusted_gross_income == Decimal(row[prefix + "ga_L10"])
            assert result.state_taxable_income == Decimal(row[prefix + "ga_L15c"])
            assert result.state_total_tax == Decimal(row[prefix + "ga_L23"])
        return
    result = _run(f, s)
    assert result.state_adjusted_gross_income == Decimal(row["ga_L10"])
    assert result.state_taxable_income == Decimal(row["ga_L15c"])
    assert result.state_total_tax == Decimal(row["ga_L23"])
    if row["altDown_ga_L23"]:
        assert _run(f, s | dict(drop_half_dollar=True)).state_total_tax == Decimal(
            row["altDown_ga_L23"]
        )
