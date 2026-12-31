"""Blind filers, federal 2018-2025, against independently derived returns.

Every expected value comes from tests/fixtures/blind-filers/cases.csv, copied
unchanged from an independent derivation made from IRS publications only (no
tenforty code or output); tests/fixtures/blind-filers/evidence.md names the
sources and evidence kinds. Per row: the standard deduction is a published
table row (the age-65/blind chart, or the base amount), the tax is a published
Tax Table row, and taxable income and total tax are an independent derivation
from them.

Each row is a wages-only return, so Form 1040 line 11 is the wages and
line 15 = line 11 - line 12 - line 13. The standard deduction (line 12; 12e
for 2025) is not a result field; it is checked as AGI - taxable income - the
2025 Schedule 1-A senior deduction (line 13b), the only other deduction these
returns take.

Tolerance: the Tax Table amounts, the chart amounts and the wages are whole
dollars, so every figure is compared within half a cent (abs=0.005), which
admits binary floating point and nothing a rounding rule could produce.

Engines: the graph backend serves 2024-2025; OTS serves 2018-2023 on the
public route and 2024-2025 through the tests' reference entry.
"""

from __future__ import annotations

import csv
from pathlib import Path

import pytest

import tenforty
from tests.fixtures import ots_reference

CASES_PATH = Path(__file__).parent / "fixtures" / "blind-filers" / "cases.csv"
TOLERANCE = 0.005


def _cases() -> list[dict[str, str]]:
    with CASES_PATH.open(newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle))


CASES = _cases()


def _kwargs(row: dict[str, str]) -> dict:
    return dict(
        year=int(row["year"]),
        filing_status=row["status"],
        w2_income=float(row["wages"]),
        filer_blind=row["filer_blind"] == "1",
        spouse_blind=row["spouse_blind"] == "1",
        filer_65_or_older=row["filer_65"] == "1",
        spouse_65_or_older=row["spouse_65"] == "1",
    )


def _ids(rows: list[dict[str, str]]) -> list[str]:
    return [row["id"] for row in rows]


def _check(result: tenforty.InterpretedTaxReturn, row: dict[str, str]) -> None:
    wages = float(row["wages"])
    senior = float(row["senior_deduction_2025"] or 0)
    deduction = (
        result.federal_adjusted_gross_income - result.federal_taxable_income - senior
    )
    observed = {
        "adjusted_gross_income": result.federal_adjusted_gross_income,
        "standard_deduction": deduction,
        "taxable_income": result.federal_taxable_income,
        "total_tax": result.federal_total_tax,
    }
    expected = {
        "adjusted_gross_income": wages,
        "standard_deduction": float(row["standard_deduction"]),
        "taxable_income": float(row["taxable_income"]),
        "total_tax": float(row["total_tax"]),
    }
    assert observed == pytest.approx(expected, abs=TOLERANCE), row["id"]


def test_fixture_is_the_derivation_as_given():
    """180 rows: 21 per year for 2018-2023, 27 per year for 2024-2025."""
    counts = {year: 0 for year in range(2018, 2026)}
    for row in CASES:
        counts[int(row["year"])] += 1
    assert counts == {
        **dict.fromkeys(range(2018, 2024), 21),
        **dict.fromkeys((2024, 2025), 27),
    }
    assert len({row["id"] for row in CASES}) == len(CASES)


GRAPH_ROWS = [row for row in CASES if int(row["year"]) >= 2024]
OTS_PUBLIC_ROWS = [row for row in CASES if int(row["year"]) < 2024]


@pytest.mark.requires_graph
@pytest.mark.parametrize("row", GRAPH_ROWS, ids=_ids(GRAPH_ROWS))
def test_graph_matches_the_derivation(row):
    """The graph backend reproduces each 2024-2025 row."""
    _check(tenforty.evaluate_return(**_kwargs(row), backend="graph"), row)


@pytest.mark.requires_ots
@pytest.mark.parametrize("row", OTS_PUBLIC_ROWS, ids=_ids(OTS_PUBLIC_ROWS))
def test_ots_public_route_matches_the_derivation(row):
    """OTS, on the public route, reproduces each 2018-2023 row."""
    _check(tenforty.evaluate_return(**_kwargs(row), backend="ots"), row)


@pytest.mark.requires_ots_reference
@pytest.mark.requires_ots
@pytest.mark.parametrize("row", GRAPH_ROWS, ids=_ids(GRAPH_ROWS))
def test_ots_reference_matches_the_derivation(row):
    """OTS, through the test-only reference entry, reproduces each 2024-2025 row."""
    _check(ots_reference.evaluate_return(**_kwargs(row), backend="ots"), row)


@pytest.mark.requires_graph
def test_batch_matches_the_derivation():
    """evaluate_returns zips the 2024-2025 rows and gives each row its figures."""
    frame = tenforty.evaluate_returns(
        **{
            name: [_kwargs(row)[name] for row in GRAPH_ROWS]
            for name in _kwargs(GRAPH_ROWS[0])
        },
        mode="zip",
        backend="graph",
    )
    assert frame["filer_blind"].to_list() == [
        row["filer_blind"] == "1" for row in GRAPH_ROWS
    ]
    assert frame["spouse_blind"].to_list() == [
        row["spouse_blind"] == "1" for row in GRAPH_ROWS
    ]
    assert frame["federal_taxable_income"].to_list() == pytest.approx(
        [float(row["taxable_income"]) for row in GRAPH_ROWS], abs=TOLERANCE
    )
    assert frame["federal_total_tax"].to_list() == pytest.approx(
        [float(row["total_tax"]) for row in GRAPH_ROWS], abs=TOLERANCE
    )


@pytest.mark.requires_ots
def test_ots_batch_matches_the_derivation():
    """The OTS batch path reads the blind flags as the scalar path does."""
    frame = tenforty.evaluate_returns(
        **{
            name: [_kwargs(row)[name] for row in OTS_PUBLIC_ROWS]
            for name in _kwargs(OTS_PUBLIC_ROWS[0])
        },
        mode="zip",
        backend="ots",
    )
    assert frame["federal_taxable_income"].to_list() == pytest.approx(
        [float(row["taxable_income"]) for row in OTS_PUBLIC_ROWS], abs=TOLERANCE
    )
    assert frame["federal_total_tax"].to_list() == pytest.approx(
        [float(row["total_tax"]) for row in OTS_PUBLIC_ROWS], abs=TOLERANCE
    )
