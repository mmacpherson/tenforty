"""Pennsylvania PA-40 official-value cases, 2024 and 2025 (tenforty-b72.12).

Transcribed from docs/validation/derivations/pa-2024-2025.md (summary table).
The graph reports PA-40 line 11 as state taxable income and, as state tax, line
12 less the line 21 Tax Forgiveness Credit, so the pinned tax is the record's
"PA tax (L12 - L21)" column. It equals "Line 12 tax" in every scenario but 9.
"""

from __future__ import annotations

from ..evidence import EvidenceKind, TaxEvidence
from ..state_official_model import (
    GraphDefect,
    OfficialCase,
    UnpinnedCase,
    case,
    register_evidence,
)

EVIDENCE = register_evidence(
    "PA",
    TaxEvidence(
        EvidenceKind.INDEPENDENT,
        "docs/validation/derivations/pa-2024-2025.md",
        "Blind Claude subagent, 2026-11-11; Pennsylvania Department of Revenue "
        "PA-40 forms, instruction booklets and Schedule SP only, no repository "
        "access or software output",
    ),
)

# Lines 4 and 5 are stipulated in the record as PA class amounts equal to the
# federal figures, which is what these inputs are documented to carry for PA.
# s2 and s8 have line 12 products of exactly $x.50, which PA-40 IN p. 4
# ("Rounding Numbers") raises to the next dollar.


def _scenarios(year: int) -> list[OfficialCase]:
    return [
        case("PA", year, "s1", "S", (40_000, 1_228), w2_income=40_000),
        case("PA", year, "s2", "S", (85_000, 2_610), w2_income=85_000),
        case("PA", year, "s3", "S", (150_000, 4_605), w2_income=150_000),
        case("PA", year, "s4", "MFJ", (100_000, 3_070), w2_income=100_000),
        case(
            "PA",
            year,
            "s5",
            "MFJ",
            (100_000, 3_070),
            w2_income=100_000,
            num_dependents=2,
        ),
        case(
            "PA",
            year,
            "s6",
            "S",
            (70_000, 2_149),
            w2_income=60_000,
            long_term_capital_gains=10_000,
        ),
        case(
            "PA",
            year,
            "s7",
            "S",
            (80_000, 2_456),
            w2_income=60_000,
            self_employment_income=20_000,
        ),
        case(
            "PA",
            year,
            "s8",
            "S",
            (65_000, 1_996),
            w2_income=60_000,
            taxable_interest=3_000,
            ordinary_dividends=2_000,
        ),
        case(
            "PA",
            year,
            "s9",
            "MFJ",
            (20_000, 0),
            note=(
                "Changed from 614 (line 12) to 0 (line 12 less the line 21 "
                "forgiveness of 614, the record's 'PA tax' column) on "
                "2026-12-16, with Mike's approval, when state_total_tax became "
                "tax after Schedule SP Tax Forgiveness"
            ),
            w2_income=20_000,
            num_dependents=2,
        ),
        case(
            "PA",
            year,
            "s10",
            "S",
            (60_000, 1_842),
            w2_income=60_000,
            long_term_capital_gains=-5_000,
        ),
    ]


CASES: list[OfficialCase] = [
    scenario for year in (2024, 2025) for scenario in _scenarios(year)
]

UNPINNED: list[UnpinnedCase] = []


DEFECTS: dict[str, dict[str, GraphDefect]] = {}
