"""New York IT-201 official-value cases, 2024 and 2025 (tenforty-b72.12).

Values are transcribed from the summary table and per-scenario arithmetic of
docs/validation/derivations/ny-2024-2025-whole-returns.md. The record's figures
are identical for both years.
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
    "NY",
    TaxEvidence(
        EvidenceKind.INDEPENDENT,
        "docs/validation/derivations/ny-2024-2025-whole-returns.md",
        "Blind Claude subagent, 2026-11-11; NYS Department of Taxation and "
        "Finance IT-201 forms, instructions and tax tables, and IRS Form 1040 "
        "only, no repository access or software output",
    ),
)

YEARS = (2024, 2025)

# IT-201 line 38 (equal to line 37, the graph's state_taxable_income) and line
# 46 (state_total_tax). IT-201-I p. 2 fixes whole dollars, 50 cents up, so each
# return has one outcome. Dependents are item H, the total on the return.
_SCENARIOS: tuple[tuple[str, str, int, int, dict[str, float]], ...] = (
    ("S40", "S", 32_000, 1_597, {"w2_income": 40_000}),
    ("S85", "S", 77_000, 4_071, {"w2_income": 85_000}),
    ("S150", "S", 142_000, 8_433, {"w2_income": 150_000}),
    ("MFJ100", "MFJ", 83_950, 4_285, {"w2_income": 100_000}),
    (
        "MFJ100dep2",
        "MFJ",
        81_950,
        4_175,
        {"w2_income": 100_000, "num_dependents": 2},
    ),
    ("HoH60dep1", "HoH", 47_800, 2_382, {"w2_income": 60_000, "num_dependents": 1}),
    ("S50age67", "S", 42_000, 2_147, {"w2_income": 50_000, "filer_65_or_older": True}),
    (
        "S60gain",
        "S",
        62_000,
        3_247,
        {"w2_income": 60_000, "long_term_capital_gains": 10_000},
    ),
    (
        "MFJ250dep2",
        "MFJ",
        231_950,
        13_917,
        {"w2_income": 250_000, "num_dependents": 2},
    ),
)

CASES: list[OfficialCase] = [
    case("NY", year, label, status, (taxable, tax), **inputs)
    for year in YEARS
    for label, status, taxable, tax, inputs in _SCENARIOS
]

LINE_39_WORKSHEETS = TaxEvidence(
    EvidenceKind.INDEPENDENT,
    "docs/validation/derivations/ny-2024-2025-line39-worksheets.md",
    "Open-weight GLM-5.3-Flash and DeepSeek-V4.1-Flash-1017, run cold "
    "2026-12-16 on NYS and IRS documents only, no repository access or "
    "software output; disagreements adjudicated by the conductor (Claude "
    "Fable 5.2) from the same documents",
)


def _blind(year, label, status, outcome, **inputs):
    return case(
        "NY", year, label, status, outcome, own_evidence=LINE_39_WORKSHEETS, **inputs
    )


CASES += [
    _blind(2025, "N1", "MFJ", (111_950, 5_973), w2_income=130_000, num_dependents=2),
    _blind(2024, "N2", "MFJ", (111_950, 5_973), w2_income=130_000, num_dependents=2),
    _blind(2025, "N3", "S", (112_000, 6_292), w2_income=120_000),
    _blind(2024, "N4", "HoH", (127_800, 7_390), w2_income=140_000, num_dependents=1),
    _blind(2025, "N5", "S", (392_000, 26_852), w2_income=400_000),
    _blind(
        2025,
        "N6",
        "MFJ",
        (330_000, 21_880),
        w2_income=360_000,
        state_facts={"itemized_deductions": 30_000},
    ),
    # Rounding every worksheet money line gives 18,830 (adjudication.md).
    _blind(
        2024,
        "N7",
        "HoH",
        ((287_800, 18_831), (287_800, 18_830)),
        w2_income=300_000,
        num_dependents=1,
    ),
    _blind(2025, "N8", "S", (152_000, 9_120), w2_income=160_000),
    _blind(
        2024,
        "N9",
        "S",
        (70_000, 3_686),
        w2_income=90_000,
        state_facts={"itemized_deductions": 20_000},
    ),
    _blind(2025, "N10", "MFJ", (80_950, 4_120), w2_income=100_000, num_dependents=3),
    _blind(2024, "N11", "QW", (97_950, 5_104), w2_income=115_000, num_dependents=1),
    _blind(2025, "N12", "S", (8_000, 276), w2_income=16_000),
]

UNPINNED: list[UnpinnedCase] = []

DEFECTS: dict[str, dict[str, GraphDefect]] = {}
