"""Fixture provenance and non-activation checks for TY2026 ordinary federal table (tenforty-aqx.2.2).

Live lookup verification against every published 2026 row, the $100,000 seam,
and all 21 Tax Computation Worksheet bands runs in Haskell directly against
compileForm + ReferenceEvaluator (tenforty-spec/test/FederalTaxTable2026Spec.hs),
avoiding any generated 2026 graph fixture before year activation.
"""

import csv
import itertools
from pathlib import Path

from tenforty.graph_scope import GRAPH_SCOPE_YEARS
from tenforty.models import OTSYear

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
