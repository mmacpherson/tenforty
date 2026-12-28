"""Form 760 age worksheet, see fixtures/states/va-age-2024-2025/evidence.md."""

import csv
import hashlib
from pathlib import Path

import pytest

from tenforty import evaluate_return
from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput, UnsupportedInputError

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/states/va-age-2024-2025"
with (ROOT / "cases.csv").open(encoding="utf-8") as stream:
    CASES = list(csv.DictReader(stream))


def test_source():
    """Preserve both independently derived readings and published examples."""
    assert (
        hashlib.sha256((ROOT / "cases.csv").read_bytes()).hexdigest()
        == "7aa81acb212d21021b15869cfc1242d60177e94e6b6cdfea8e52f388c4d402cc"
    )
    assert (
        hashlib.sha256((ROOT / "hand_checks.csv").read_bytes()).hexdigest()
        == "bac886a6e554b3c6a5e010cacf5ebb735dd7ab1bc6823546593fea0c74f9b3cc"
    )


LINES = {
    "l1": "L1_federal_agi",
    "l4_A": "L4_age_deduction",
    "l8_A": "L8_total_subtractions",
    "l9_A": "L9_va_agi",
    "l11": "L11_standard_deduction",
    "l12": "L12_exemptions",
    "l14": "L14_total_deductions",
    "l15_A": "L15_va_taxable_income",
    "l16_rs_A": "L16_va_tax",
    "l17_rs_A": "L17_spouse_tax_adjustment",
    "l18_rs_A": "L18_net_tax",
}


@pytest.mark.parametrize("row", CASES, ids=lambda row: row["id"])
def test_age_worksheet(row):
    """Compare reading A and schedule tax, preserving the separate-return refusal."""
    year = int(row["tax_year"])
    if row["filing_status"] == "3":
        with pytest.raises(UnsupportedInputError, match="married filing separately"):
            evaluate_return(
                year=year,
                backend="graph",
                state="VA",
                filing_status="Married/Sep",
                w2_income=int(row[row["return_of"] + "_wages"]),
                filer_65_or_older=True,
                spouse_65_or_older=True,
            )
        return
    joint = row["filing_status"] == "2"
    facts = {}
    if joint:
        facts["spouse_virginia_adjusted_gross_income"] = int(row["spouse_vagi_box_A"])
    if row["you_age_class"] == "flat":
        facts["filer_born_on_or_before_january_1_1939"] = True
    request = TaxReturnInput(
        year=year,
        state="VA",
        filing_status="Married/Joint" if joint else "Single",
        w2_income=int(row["you_wages"]) + int(row["spouse_wages"]),
        filer_65_or_older=row["you_65_exemption"] == "1",
        spouse_65_or_older=row["spouse_65_exemption"] == "1",
    )
    request._state_facts = facts
    runtime, _ = GraphBackend()._create_evaluator(request)
    for column, node in LINES.items():
        assert runtime.eval("va_760_" + node) == int(row[column]), column


@pytest.mark.parametrize("year", [2024, 2025])
def test_smiths(year):
    """Published worked example, Form 760 instructions p. 13, line 17."""
    with (ROOT / "hand_checks.csv").open(encoding="utf-8") as stream:
        smiths = {
            r["field"]: int(r["hand_value"])
            for r in csv.DictReader(stream)
            if r["tax_year"] == str(year) and r["case_id"] == "EX-STA-SMITH"
        }
    # Place the joint standard deduction on the higher earner to realize
    # the published taxable split of 35,000 / 12,000 after exemptions.
    request = TaxReturnInput(
        year=year,
        state="VA",
        filing_status="Married/Joint",
        w2_income=47000 + 2 * 930 + (17000 if year == 2024 else 17500),
    )
    request._state_facts = {"spouse_virginia_adjusted_gross_income": 12000 + 930}
    runtime, _ = GraphBackend()._create_evaluator(request)
    assert runtime.eval("va_760_L16_va_tax") == smiths["tax_without_sta"]
    assert runtime.eval("va_760_L17_spouse_tax_adjustment") == smiths["sta"]
    assert runtime.eval("va_760_L18_net_tax") == smiths["tax_with_sta"]
