"""Published 2026 ordinary table intervals on the private exact graph.

FederalTaxTable2026Spec.hs also checks all 21 worksheet bands in Haskell.
"""

import csv
import itertools
from pathlib import Path

import pytest

from tenforty.graph_scope import GRAPH_SCOPE_YEARS
from tenforty.models import OTSYear
from tests.development_runner import _filing_status_to_runtime, load_development_year

FIXTURE = (
    Path(__file__).parent / "fixtures" / "federal_tax_table" / "irs_tax_table_2026.csv"
)
EXPECTED_SHA256 = "c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9"
EXPECTED_ROWS = 2062


def _load_2026_fixture() -> tuple[dict[str, str], list[dict[str, int]]]:
    lines = FIXTURE.read_text(encoding="utf-8").splitlines()
    provenance = dict(
        line[2:].split(": ", 1)
        for line in lines
        if line.startswith("# ") and ": " in line
    )
    records = csv.DictReader(line for line in lines if not line.startswith("#"))
    rows = [{k: int(v) for k, v in rec.items()} for rec in records]
    return provenance, rows


def test_2026_tax_table_fixture_provenance_and_tiling() -> None:
    """irs_tax_table_2026.csv carries Pub. 1040 (2026) provenance and tiles $0-$100,000."""
    provenance, rows = _load_2026_fixture()
    assert provenance["source_url"] == "https://www.irs.gov/pub/irs-pdf/p1040.pdf"
    assert provenance["source_sha256"] == EXPECTED_SHA256
    assert provenance["source_pdf_pages"] == "2-13"
    assert len(rows) == EXPECTED_ROWS == int(provenance["rows"])
    assert [(r["at_least"], r["less_than"]) for r in rows[:4]] == [
        (0, 5),
        (5, 15),
        (15, 25),
        (25, 50),
    ]
    assert all(a["less_than"] == b["at_least"] for a, b in itertools.pairwise(rows))
    assert {
        r["less_than"] - r["at_least"] for r in rows if 25 <= r["at_least"] < 3000
    } == {25}
    assert {r["less_than"] - r["at_least"] for r in rows if r["at_least"] >= 3000} == {
        50
    }
    assert rows[-1]["less_than"] == 100_000


def test_2026_published_sample_rows_and_worked_lookup() -> None:
    """Spot-check published Pub. 1040 (2026) pp. 2, 5, 13 rows and worked lookup."""
    # Evidence kind: Published table rows + published worked example (Pub. 1040
    # (2026) p. 2: $25,300 joint -> $2,543; pp. 2, 5, 13; SHA-256 above).
    _, rows = _load_2026_fixture()
    by_start = {r["at_least"]: r for r in rows}
    expected = {
        0: (0, 0, 0, 0),
        5: (1, 1, 1, 1),
        25_300: (2_791, 2_543, 2_791, 2_685),
        99_900: (16_696, 11_495, 16_696, 14_885),
        99_950: (16_707, 11_501, 16_707, 14_896),
    }
    for at_least, (single, joint, mfs, hoh) in expected.items():
        row = by_start[at_least]
        assert (
            row["single"],
            row["married_joint"],
            row["married_separate"],
            row["head_of_household"],
        ) == (single, joint, mfs, hoh)


def test_2026_is_not_activated_in_public_routing() -> None:
    """tenforty-aqx.2.2 keeps TY2026 isolated with no year activation or routing."""
    assert 2026 not in GRAPH_SCOPE_YEARS
    assert 2026 not in {year.value for year in OTSYear}


@pytest.mark.requires_graph
def test_exact_line_16_published_intervals_and_worksheet_seam():
    """Publication 1040 (2026), pp. 2-13 and first worksheet bands pp. 14-15.

    Published table rows and worksheet coefficients from the same PDF
    authenticated above. Elect itemizing with zero deductions to set line 15
    directly from wages. A surviving spouse uses the joint column.
    """
    loaded = load_development_year(2026)
    inputs = loaded.coverage["input_nodes"]
    _, rows = _load_2026_fixture()
    for status, column, percent, subtract in (
        ("Single", "single", 22, 5288),
        ("Married/Joint", "married_joint", 12, 496),
        ("Married/Sep", "married_separate", 22, 5288),
        ("Head_of_House", "head_of_household", 22, 7099),
        ("Widow(er)", "married_joint", 12, 496),
    ):
        runtime = loaded.graph.runtime(_filing_status_to_runtime(status))
        for node in loaded.graph.input_names():
            runtime.set(node, 0)
        runtime.set(inputs["us_schedule_a_Use"], 1)
        for row in rows:
            lo, hi = row["at_least"], row["less_than"]
            for income in (lo, (lo + hi) / 2, hi - 0.01):
                runtime.set(inputs["wages_First"], income)
                assert runtime.eval("us_1040_L15_taxable_income") == income
                assert runtime.eval("us_1040_L16_ordinary_tax") == row[column], (
                    status,
                    income,
                )
        for cents in (10_000_000, 10_000_001):
            runtime.set(inputs["wages_First"], cents / 100)
            assert runtime.eval("us_1040_L15_taxable_income") == cents / 100
            expected = (cents * percent - 10_000 * subtract) / 10_000
            assert runtime.eval("us_1040_L16_ordinary_tax") == expected, (status, cents)
