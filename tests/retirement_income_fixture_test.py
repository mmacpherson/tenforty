"""Social Security, IRA, pension and unemployment income, 2024-2025.

Every expected value comes from tests/fixtures/retirement-income/, copied
unchanged from an independent derivation made from IRS publications only (no
tenforty code or output); its evidence.md names the sources and evidence kinds.
cases.csv is an independent derivation per row; published_examples.csv is Pub.
915 Worksheet 1, Examples 1-4 for each year, as published.

Lines checked: every Social Security Benefits Worksheet line the graph keeps
(lines 1-18; line 1 is Form 1040 line 6a, line 4 line 2a and line 6 the
Schedule 1 adjustments it names), line 6b, Schedule 1 line 7, Form 1040 lines 9, 11, 12, 15, 16 and 24, and the 2025
Schedule 1-A senior deduction (line 37, Form 1040 line 13b).

Tolerance: half a cent (abs=0.005) on every line. The derivation keeps exact
cents on the worksheet, AGI and taxable income (whole-dollar rounding is
optional and no line requires it); the tax on Form 1040 line 16 is the Tax
Table's whole dollars below $100,000 and the Tax Computation Worksheet's cents
above, both kept exactly by the derivation.
"""

from __future__ import annotations

import csv
from pathlib import Path

import pytest

import tenforty
from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput
from tests.fixtures import ots_reference

FIXTURES = Path(__file__).parent / "fixtures" / "retirement-income"
TOLERANCE = 0.005
STATUS = {
    "S": "Single",
    "MFJ": "Married/Joint",
    "MFSA": "Married/Sep",
    "MFSW": "Married/Sep",
    "HOH": "Head_of_House",
    "QSS": "Widow(er)",
}
LINE_NODES = {
    "SSWS_L1": "us_1040_L6a_social_security_gross",
    **{f"SSWS_L{n}": f"us_1040_SSWS_L{n}" for n in (2, 3, 5, 7, 8, 9, 10, 11)},
    **{f"SSWS_L{n}": f"us_1040_SSWS_L{n}" for n in range(12, 19)},
    "SSWS_L4": "us_1040_L2a_tax_exempt_interest",
    "SSWS_L6": "us_schedule_1_SSWorksheetAdjustments",
    "L6b": "us_1040_L6b_social_security_taxable",
    "S1_L7": "us_schedule_1_L7_unemployment",
    "L9": "us_1040_L9_total_income",
    "L11": "us_1040_L11_agi",
    "L12": "us_1040_L12Final_deduction_amount",
    "L15": "us_1040_L15_taxable_income",
    "L16": "us_1040_L16_tax",
    "L24": "us_1040_L24_total_tax",
}
SENIOR_NODE = "us_schedule_1a_L37_senior_deduction"


def _read(name: str) -> list[dict[str, str]]:
    with (FIXTURES / name).open(newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle))


CASES = _read("cases.csv")
PUBLISHED = _read("published_examples.csv")


def _amount(text: str) -> float:
    return float(text) if text else 0.0


def _kwargs(row: dict[str, str]) -> dict:
    kwargs = dict(
        year=int(row["year"]),
        filing_status=STATUS[row["status"]],
        w2_income=_amount(row["in_wages"]),
        tax_exempt_interest=_amount(row["in_tax_exempt_interest"]),
        social_security_benefits=_amount(row["in_ss_box5"]),
        unemployment_compensation=_amount(row["in_unemployment"]),
        filer_65_or_older=row["taxpayer_65_or_older"] == "yes",
        spouse_65_or_older=row["spouse_65_or_older"] == "yes",
    )
    if gross := _amount(row["in_ira_gross_box1"]):
        kwargs["ira_distributions"] = gross
        kwargs["taxable_ira_distributions"] = _amount(row["in_ira_taxable"])
    if gross := _amount(row["in_pension_gross_box1"]):
        kwargs["pensions"] = gross
        kwargs["taxable_pensions"] = _amount(row["in_pension_taxable"])
    if row["status"].startswith("MFS"):
        kwargs["lived_with_spouse"] = row["status"] == "MFSW"
    return kwargs


def _expected_lines(row: dict[str, str]) -> dict[str, float]:
    expected = {
        line: float(row[line]) for line in LINE_NODES if row.get(line, "") != ""
    }
    if row["year"] == "2025":
        expected["S1A_L37"] = _amount(row["S1A_L37"])
    return expected


def _graph_lines(kwargs: dict, lines) -> dict[str, float]:
    evaluator, _ = GraphBackend()._create_evaluator(TaxReturnInput(**kwargs))
    return {
        line: evaluator.eval(SENIOR_NODE if line == "S1A_L37" else LINE_NODES[line])
        for line in lines
    }


def _ids(rows: list[dict[str, str]]) -> list[str]:
    return [row["id"] for row in rows]


def test_fixture_is_the_derivation_as_given():
    """864 rows, 432 a year, unique ids; 8 published examples, 4 a year."""
    assert len(CASES) == 864
    assert {
        year: sum(row["year"] == year for row in CASES) for year in ("2024", "2025")
    } == {
        "2024": 432,
        "2025": 432,
    }
    assert len({row["id"] for row in CASES}) == len(CASES)
    assert len(PUBLISHED) == 8


@pytest.mark.requires_graph
@pytest.mark.parametrize("row", CASES, ids=_ids(CASES))
def test_graph_matches_every_line(row):
    """The graph reproduces every worksheet and Form 1040 line of each row."""
    expected = _expected_lines(row)
    observed = _graph_lines(_kwargs(row), expected)
    assert observed == pytest.approx(expected, abs=TOLERANCE), row["id"]
    result = tenforty.evaluate_return(**_kwargs(row), backend="graph")
    assert result.federal_adjusted_gross_income == pytest.approx(
        float(row["L11"]), abs=TOLERANCE
    )
    assert result.federal_taxable_income == pytest.approx(
        float(row["L15"]), abs=TOLERANCE
    )
    assert result.federal_total_tax == pytest.approx(float(row["L24"]), abs=TOLERANCE)


def _published_kwargs(row: dict[str, str]) -> dict:
    """Map a Pub. 915 Worksheet 1 example to inputs.

    Line 1 benefits, line 3 other income (as wages: the worksheet only sums
    it) and line 4 tax-exempt interest. No example has line 5 exclusions,
    which the test asserts.
    """
    assert _amount(row["P915_WS1_L5"]) == 0
    status = row["status"]
    kwargs = dict(
        year=int(row["year"]),
        social_security_benefits=float(row["P915_WS1_L1"]),
        w2_income=float(row["P915_WS1_L3"]),
        tax_exempt_interest=_amount(row["P915_WS1_L4"]),
    )
    if status == "Single":
        kwargs["filing_status"] = "Single"
    elif status == "Married filing jointly":
        kwargs["filing_status"] = "Married/Joint"
    else:
        assert status.startswith("Married filing separately")
        kwargs["filing_status"] = "Married/Sep"
        kwargs["lived_with_spouse"] = "lived with spouse" in status
    return kwargs


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "row", PUBLISHED, ids=[f"{row['year']}-{row['example']}" for row in PUBLISHED]
)
def test_graph_reproduces_the_published_pub_915_examples(row):
    """Pub. 915 Worksheet 1: lines 1-4 and 6 as given, and the taxable benefits.

    Pub. 915 line 19 (line 18 of the Form 1040 worksheet) is the taxable
    amount; an example that stops early (Example 2) publishes none, and the
    taxable amount is then 0 by the worksheet's stop rule. Example 2's line 7
    is a $1,000 IRA deduction (Schedule 1 line 20), which no public input
    carries: the test sets that graph input line directly.
    """
    kwargs = _published_kwargs(row)
    evaluator, _ = GraphBackend()._create_evaluator(TaxReturnInput(**kwargs))
    if adjustments := _amount(row["P915_WS1_L7"]):
        evaluator.set("us_schedule_1_L20_ira_deduction", adjustments)
    assert evaluator.eval("us_schedule_1_SSWorksheetAdjustments") == pytest.approx(
        adjustments, abs=TOLERANCE
    )
    assert evaluator.eval("us_1040_SSWS_L2") == pytest.approx(
        float(row["P915_WS1_L2"]), abs=TOLERANCE
    )
    assert evaluator.eval("us_1040_SSWS_L5") == pytest.approx(
        float(row["P915_WS1_L6"]), abs=TOLERANCE
    )
    taxable = _amount(row["P915_WS1_L19"])
    assert evaluator.eval("us_1040_L6b_social_security_taxable") == pytest.approx(
        taxable, abs=TOLERANCE
    )


MFSW_WITH_BENEFITS = [
    row for row in CASES if row["status"] == "MFSW" and _amount(row["in_ss_box5"]) > 0
]
OTS_ROWS = [row for row in CASES if row not in MFSW_WITH_BENEFITS]


@pytest.mark.requires_ots_reference
@pytest.mark.requires_ots
@pytest.mark.parametrize("row", OTS_ROWS, ids=_ids(OTS_ROWS))
def test_ots_reference_matches_the_derivation(row):
    """OTS gives the AGI, taxable income and total tax of every row it can express.

    It runs through the test-only reference entry.
    """
    result = ots_reference.evaluate_return(**_kwargs(row), backend="ots")
    observed = (
        result.federal_adjusted_gross_income,
        result.federal_taxable_income,
        result.federal_total_tax,
    )
    expected = (float(row["L11"]), float(row["L15"]), float(row["L24"]))
    assert observed == pytest.approx(expected, abs=TOLERANCE), row["id"]


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    "row", MFSW_WITH_BENEFITS[:4], ids=_ids(MFSW_WITH_BENEFITS[:4])
)
def test_ots_reference_refuses_a_separate_filer_who_lived_with_the_spouse(row):
    """OTS has no input for the $0 base amount (upstream OTS report 32)."""
    assert len(MFSW_WITH_BENEFITS) == 64
    with pytest.raises(tenforty.UnsupportedInputError, match="report 32"):
        ots_reference.evaluate_return(**_kwargs(row), backend="ots")


@pytest.mark.requires_graph
def test_batch_matches_the_derivation():
    """evaluate_returns zips every row and gives each its figures."""
    names = sorted({name for row in CASES for name in _kwargs(row)})
    columns = {name: [_kwargs(row).get(name) for row in CASES] for name in names}
    for name in ("ira_distributions", "pensions"):
        columns[name] = [value or 0.0 for value in columns[name]]
    frame = tenforty.evaluate_returns(**columns, mode="zip", backend="graph")
    assert frame["federal_adjusted_gross_income"].to_list() == pytest.approx(
        [float(row["L11"]) for row in CASES], abs=TOLERANCE
    )
    assert frame["federal_total_tax"].to_list() == pytest.approx(
        [float(row["L24"]) for row in CASES], abs=TOLERANCE
    )
