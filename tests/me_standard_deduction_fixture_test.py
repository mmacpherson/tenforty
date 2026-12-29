"""Maine Form 1040ME 2024-2025, lines 16-24, against an independent derivation.

Every expected value comes from tests/fixtures/me-standard-deduction/cases.csv,
copied unchanged from an independent derivation made from Maine Revenue
Services and IRS publications only (no tenforty code or output);
tests/fixtures/me-standard-deduction/evidence.md names the sources, the
evidence kind of each line and the readings the derivation chose.

Line 17 counts every box checked on lines 12a-12d, age 65 and blindness alike:
2024 is federal Form 1040 line 12, 2025 is Maine's own Standard Deduction
Chart, then the phase-out worksheet. The graph takes the derivation's primary
readings: worksheet line 5 rounded half up to four places, and line 20 from the
tax table below $100,000 and the printed rate schedule at and above it. The
alternative columns (unrounded line 5, schedule tax below $100,000, the
table's "and over" row) are not compared.

Line 19 has no printed floor; the derivation reports it negative for the
group e rows, and tenforty's line 19 (`state_taxable_income`) is not below 0,
so the expected line 19 is compared as max(line 19, 0). The tax is 0 either way.

Tolerance: every expected figure is whole dollars (printed chart, exemption
and table amounts, whole-dollar rounding of worksheet line 7 and schedule tax,
1040ME instructions p.3), so each is compared within half a cent.

OTS has no Maine program in any year, so the graph engine is the only one.
"""

from __future__ import annotations

import csv
from pathlib import Path

import pytest

import tenforty
from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput

pytestmark = pytest.mark.requires_graph

CASES_PATH = Path(__file__).parent / "fixtures" / "me-standard-deduction" / "cases.csv"
TOLERANCE = 0.005
PREFIX = "me_1040me"
STATUS = {
    "single": "Single",
    "mfj": "Married/Joint",
    "mfs": "Married/Sep",
    "hoh": "Head_of_House",
    "qss": "Widow(er)",
}
INTERIOR = {
    "me_l16_maine_agi": "L16_me_agi",
    "me_l17_std_before_phaseout": "DeductionBeforePhaseout",
    "me_l17_deduction": "L19_deduction",
    "me_l18_exemption": "L21_allowed",
    "me_l19_taxable_income": "L22_me_taxable_income",
    "me_l20_tax": "L24_me_bracket_tax",
    "me_l24_net_tax": "L32_me_total_tax",
}
EXEMPTION = {2024: 5_000, 2025: 5_150}


def _cases() -> list[dict[str, str]]:
    with CASES_PATH.open(newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle))


CASES = _cases()


def _kwargs(row: dict[str, str]) -> dict:
    return dict(
        year=int(row["year"]),
        state="ME",
        filing_status=STATUS[row["filing_status"]],
        w2_income=float(row["wages"]),
        filer_65_or_older=row["you_65"] == "1",
        spouse_65_or_older=row["spouse_65"] == "1",
        filer_blind=row["you_blind"] == "1",
        spouse_blind=row["spouse_blind"] == "1",
    )


def _expected(row: dict[str, str], column: str) -> float:
    value = float(row[column])
    return max(value, 0.0) if column == "me_l19_taxable_income" else value


def test_fixture_is_the_derivation_as_given():
    """308 rows, 154 per year, unique ids, groups a-e as the evidence lists."""
    per_year: dict[tuple[str, str], int] = {}
    for row in CASES:
        key = (row["year"], row["group"])
        per_year[key] = per_year.get(key, 0) + 1
    assert per_year == {
        (year, group): count
        for year in ("2024", "2025")
        for group, count in (("a", 15), ("b", 54), ("c", 40), ("d", 40), ("e", 5))
    }
    assert len({row["case_id"] for row in CASES}) == len(CASES)


@pytest.mark.parametrize("row", CASES, ids=[row["case_id"] for row in CASES])
def test_graph_lines_match_the_derivation(row):
    """Lines 16-24 and the line 18 exemption before phase-out, row by row."""
    runtime, _ = GraphBackend()._create_evaluator(TaxReturnInput(**_kwargs(row)))
    observed = {
        column: runtime.eval(f"{PREFIX}_{node}") for column, node in INTERIOR.items()
    }
    observed["exemption_before_phaseout"] = runtime.eval(f"{PREFIX}_L21_total")
    expected = {column: _expected(row, column) for column in INTERIOR}
    expected["exemption_before_phaseout"] = (
        float(row["me_l13_exemptions"]) * EXEMPTION[int(row["year"])]
    )
    assert observed == pytest.approx(expected, abs=TOLERANCE), row["case_id"]


@pytest.mark.parametrize("row", CASES, ids=[row["case_id"] for row in CASES])
def test_public_result_matches_the_derivation(row):
    """The public state fields carry lines 16, 19 and 24, with no blind record."""
    result = tenforty.evaluate_return(**_kwargs(row), backend="graph")
    observed = (
        result.state_adjusted_gross_income,
        result.state_taxable_income,
        result.state_total_tax,
    )
    expected = (
        _expected(row, "me_l16_maine_agi"),
        _expected(row, "me_l19_taxable_income"),
        _expected(row, "me_l24_net_tax"),
    )
    assert observed == pytest.approx(expected, abs=TOLERANCE), row["case_id"]
    assert not [a.id for a in result.assumptions if "blind" in a.id]


def test_batch_matches_the_derivation():
    """evaluate_returns zips every row and gives each its line 19 and line 24."""
    frame = tenforty.evaluate_returns(
        **{name: [_kwargs(row)[name] for row in CASES] for name in _kwargs(CASES[0])},
        mode="zip",
        backend="graph",
    )
    assert frame["state_taxable_income"].to_list() == pytest.approx(
        [_expected(row, "me_l19_taxable_income") for row in CASES], abs=TOLERANCE
    )
    assert frame["state_total_tax"].to_list() == pytest.approx(
        [_expected(row, "me_l24_net_tax") for row in CASES], abs=TOLERANCE
    )


BLIND_ROWS_BELOW_PHASEOUT = [
    row for row in CASES if row["l17_differs_age_only_vs_with_blind"] == "YES"
]


@pytest.mark.parametrize(
    "row",
    BLIND_ROWS_BELOW_PHASEOUT,
    ids=[row["case_id"] for row in BLIND_ROWS_BELOW_PHASEOUT],
)
def test_without_the_blind_boxes_line_17_is_the_age_only_figure(row):
    """Regression: dropping the blind flags gives the derivation's age-only line 17.

    Guards the fix: line 17 used to count the age boxes only, which is the
    derivation's comparison column me_l17_if_age_boxes_only.
    """
    kwargs = {**_kwargs(row), "filer_blind": False, "spouse_blind": False}
    runtime, _ = GraphBackend()._create_evaluator(TaxReturnInput(**kwargs))
    assert runtime.eval(f"{PREFIX}_L19_deduction") == pytest.approx(
        float(row["me_l17_if_age_boxes_only"]), abs=TOLERANCE
    )
    with_blind, _ = GraphBackend()._create_evaluator(TaxReturnInput(**_kwargs(row)))
    assert with_blind.eval(f"{PREFIX}_L19_deduction") > runtime.eval(
        f"{PREFIX}_L19_deduction"
    )
