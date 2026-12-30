"""Independent derivations, IT-511 Form 500. See docs/validation/state-fixtures/ga-2026.md."""

import csv
from datetime import date
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.georgia_2026 import evaluate_georgia as _run
from tests.fixtures.ordinary_lines_2026 import STATUS

pytestmark = pytest.mark.requires_graph
with (
    Path(__file__)
    .with_name("fixtures")
    .joinpath("states/ga-resident/families.csv")
    .open() as source
):
    ROWS = [r for r in csv.DictReader(source) if r["year"] == "2026"]


def _request(r):
    joint = r["filing_status"] == "J"
    ages = [int(age) for age in r["dependent_ages"].split(";") if age]
    # The roster identifies natural/adopted children separately from the parent.
    children = sum(
        member.startswith(("c", "s")) for member in r["dependent_roster"].split("_")
    )
    wages = float(r["wages_total"])
    f = dict(
        year=2026,
        filing_status=STATUS[r["filing_status"]],
        w2_income=wages,
        standard_or_itemized="Standard",
        num_dependents=len(ages),
    )
    s = dict(
        ordinary_resident=True,
        low_credit=wages < 20000,
        children=children,
        qualifying_under_six=sum(age < 6 for age in ages),
    )
    if joint:
        s["filer_share"] = dict(w2_income=float(r["wages_tp"]))
    if r["filing_status"] == "M":
        s["spouse_itemizes"] = r["spouse_deduction_election"] == "itemized"
    for who, p in [("tp", "filer"), ("sp", "spouse")]:
        if who == "sp" and not joint:
            continue
        f[p + "_blind"] = bool(int(r[who + "_blind"]))
        disabled = bool(int(r[who + "_disabled"]))
        s[p + "_birth"] = date.fromisoformat(r[who + "_dob"])
        s[p + "_disability"] = disabled
    return f, s


@pytest.mark.parametrize("row", ROWS, ids=lambda r: r["id"])
def test_georgia_family(row):
    """PROV_ cells check wiring only, including dependent-driven tax."""
    f, s = _request(row)

    if row["tp_disabled"] == "1" or row["sp_disabled"] == "1":
        for prefix, reading in [
            ("altA_", "DIS_WAGES_EXCLUDED"),
            ("altB_", "DIS_WAGES_NOT_EXCLUDED"),
        ]:
            result = _run(f, s | dict(disability_reading=reading))
            assert reading in result["readings"]
            for key in ["L10", "L15c", "L16", "L23"]:
                assert result[key] == Decimal(row[prefix + "ga_" + key])
        return
    result = _run(f, s)
    for key in [
        "L8",
        "L9",
        "L10",
        "L11",
        "L13",
        "L14",
        "L15c",
        "L16",
        "L17c",
        "L20",
        "L22",
        "L23",
    ]:
        cell = row["ga_" + {"L8": "L08", "L9": "L09"}.get(key, key)]
        if cell:
            assert result[key] == Decimal(cell.removeprefix("PROV_")), key
    if row["altDown_ga_L23"]:
        other = _run(f, s | dict(rounding="HALF_DOWN"))
        for key in ["L16", "L23"]:
            assert other[key] == Decimal(row["altDown_ga_" + key].removeprefix("PROV_"))
        assert "HALF_DOWN" in other["readings"]


def test_child_count_only_if_tax_remains():
    """Require the IND-CR 215 count only for dependents with remaining tax."""
    f, s = _request(next(r for r in ROWS if r["dependent_roster"] == "c2_c6_c9_c12"))
    del s["qualifying_under_six"]
    with pytest.raises(DevelopmentRefusalError) as error:
        _run(f | dict(w2_income=120000), s)
    assert error.value.field == "qualifying_under_six"
    _run(f | dict(w2_income=0), s | dict(filer_share={"w2_income": 0}))
