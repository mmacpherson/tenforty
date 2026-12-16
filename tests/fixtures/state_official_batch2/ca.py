"""California Form 540 official-value cases, 2024 and 2025 (tenforty-b72.12).

Transcribed from docs/validation/derivations/ca-2024-2025.md (summary table).
The graph reports Form 540 line 19 as state taxable income and line 64 as
state tax, so the pinned columns are the record's "CA taxable income (line
19)" and "Total tax (line 64)".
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
    "CA",
    TaxEvidence(
        EvidenceKind.INDEPENDENT,
        "docs/validation/derivations/ca-2024-2025.md",
        "Blind Claude subagent, 2026-11-11; FTB Form 540, booklets, Tax Tables, "
        "Tax Rate Schedules, Schedule CA and Schedule P, and IRS Form 1040 "
        "only, no repository access or software output",
    ),
)

# Line 64 for scenario 10 with the line 62 product truncated instead of rounded
# to the nearest dollar: the record's uncertainty 1 found no stated rule for
# that worksheet ("whole dollars only"), so both are permitted.
LINE_62_TRUNCATED = {2025: 129_677, 2024: 130_257}

CASES: list[OfficialCase] = [
    case("CA", 2025, "s1", "S", (34_294, 583), w2_income=40_000),
    case("CA", 2024, "s1", "S", (34_460, 613), w2_income=40_000),
    case("CA", 2025, "s2", "S", (79_294, 3_661), w2_income=85_000),
    case("CA", 2024, "s2", "S", (79_460, 3_787), w2_income=85_000),
    case("CA", 2025, "s3", "S", (144_294, 9_705), w2_income=150_000),
    case("CA", 2024, "s3", "S", (144_460, 9_828), w2_income=150_000),
    case("CA", 2025, "s4", "MFJ", (88_588, 2_080), w2_income=100_000),
    case("CA", 2024, "s4", "MFJ", (88_920, 2_191), w2_income=100_000),
    case("CA", 2025, "s5", "MFJ", (88_588, 1_130), w2_income=100_000, num_dependents=2),
    case("CA", 2024, "s5", "MFJ", (88_920, 1_269), w2_income=100_000, num_dependents=2),
    case("CA", 2025, "s6", "HoH", (48_588, 122), w2_income=60_000, num_dependents=1),
    case("CA", 2024, "s6", "HoH", (48_920, 153), w2_income=60_000, num_dependents=1),
    case(
        "CA", 2025, "s7", "S", (44_294, 887), w2_income=50_000, filer_65_or_older=True
    ),
    case(
        "CA", 2024, "s7", "S", (44_460, 950), w2_income=50_000, filer_65_or_older=True
    ),
    case(
        "CA",
        2025,
        "s8",
        "S",
        (64_294, 2_375),
        w2_income=60_000,
        long_term_capital_gains=10_000,
    ),
    case(
        "CA",
        2024,
        "s8",
        "S",
        (64_460, 2_471),
        w2_income=60_000,
        long_term_capital_gains=10_000,
    ),
    case(
        "CA", 2025, "s9", "MFJ", (488_588, 37_060), w2_income=500_000, num_dependents=2
    ),
    case(
        "CA", 2024, "s9", "MFJ", (488_920, 37_454), w2_income=500_000, num_dependents=2
    ),
    case(
        "CA",
        2025,
        "s9b",
        "MFJ",
        (508_588, 39_088),
        w2_income=520_000,
        num_dependents=2,
    ),
    case(
        "CA",
        2025,
        "s10",
        "S",
        ((1_194_294, 129_678), (1_194_294, LINE_62_TRUNCATED[2025])),
        w2_income=1_200_000,
    ),
    case(
        "CA",
        2024,
        "s10",
        "S",
        ((1_194_460, 130_258), (1_194_460, LINE_62_TRUNCATED[2024])),
        w2_income=1_200_000,
    ),
]

# docs/validation/derivations/ca-2024-2025-qbi-itemized-boundary.md: QBI below
# AGI (Q), California itemizing (I) and the line 31 table boundary (B). Q1 and
# Q2 rest on one derivation plus the conductor's adjudication of Schedule SE.
QBI_ITEMIZED_BOUNDARY = TaxEvidence(
    EvidenceKind.INDEPENDENT,
    "docs/validation/derivations/ca-2024-2025-qbi-itemized-boundary.md",
    "Open-weight GLM-5.3 (primary) and DeepSeek v4.1 flash, run cold "
    "2026-12-16 on FTB and IRS documents only, no repository access or "
    "software output; Q1/Q2 Schedule SE adjudicated by the conductor",
)


def _blind(year, label, status, outcome, **inputs):
    return case(
        "CA", year, label, status, outcome, own_evidence=QBI_ITEMIZED_BOUNDARY, **inputs
    )


CASES += [
    _blind(
        2025,
        "Q1",
        "S",
        (72_881, 3_065),
        w2_income=60_000,
        self_employment_income=20_000,
    ),
    _blind(
        2024,
        "Q2",
        "S",
        (73_047, 3_182),
        w2_income=60_000,
        self_employment_income=20_000,
    ),
    _blind(
        2024,
        "I1",
        "MFJ",
        (110_000, 2_535),
        w2_income=150_000,
        num_dependents=2,
        state_facts={"itemized_deductions": 40_000},
    ),
    _blind(
        2025,
        "I2",
        "MFJ",
        (110_000, 2_414),
        w2_income=150_000,
        num_dependents=2,
        state_facts={"itemized_deductions": 40_000},
    ),
    _blind(
        2025,
        "I3",
        "S",
        (84_294, 4_126),
        w2_income=90_000,
        state_facts={"itemized_deductions": 3_000},
    ),
    _blind(
        2025,
        "I4",
        "HoH",
        (55_000, 300),
        w2_income=70_000,
        num_dependents=1,
        state_facts={"itemized_deductions": 15_000},
    ),
    _blind(
        2025,
        "B1",
        "MFJ",
        (100_000, 1_981),
        w2_income=111_412,
        filer_65_or_older=True,
        spouse_65_or_older=True,
        num_dependents=1,
    ),
    _blind(
        2025,
        "B2",
        "MFJ",
        (100_001, 1_983),
        w2_income=111_413,
        filer_65_or_older=True,
        spouse_65_or_older=True,
        num_dependents=1,
    ),
    _blind(
        2024, "B3", "S", (100_000, 5_542), w2_income=105_540, filer_65_or_older=True
    ),
    _blind(
        2024, "B4", "S", (100_001, 5_544), w2_income=105_541, filer_65_or_older=True
    ),
]

SCHEDULE_CA_COLUMNS = TaxEvidence(
    EvidenceKind.INDEPENDENT,
    "docs/validation/derivations/ca-2024-2025-schedule-ca-columns.md",
    "Open-weight GLM-5.3 (primary) and DeepSeek v4.1 flash, run cold "
    "2026-12-16 on FTB and IRS documents only, no repository access or "
    "software output; the two agree on every figure",
)


def _columns(year, label, status, outcome, subtractions, additions, **inputs):
    return case(
        "CA",
        year,
        label,
        status,
        outcome,
        own_evidence=SCHEDULE_CA_COLUMNS,
        state_facts={
            "income_subtractions": subtractions,
            "income_additions": additions,
        },
        **inputs,
    )


CASES += [
    _columns(2025, "A1", "S", (68_294, 2_695), 6_000, 0, w2_income=80_000),
    _columns(2025, "A2", "S", (83_294, 4_033), 0, 9_000, w2_income=80_000),
    _columns(
        2024,
        "A3",
        "MFJ",
        (122_920, 3_995),
        20_000,
        4_000,
        w2_income=150_000,
        num_dependents=1,
    ),
    _columns(2025, "A4", "S", (346_496, 28_510), 0, 100_000, w2_income=252_202),
    _columns(
        2025, "A5", "HoH", (51_088, 172), -2_500, 0, w2_income=60_000, num_dependents=1
    ),
    _columns(2024, "A6", "S", (0, 0), 50_000, 0, w2_income=40_000),
    _columns(2024, "A7", "S", (81_460, 3_973), 0, -3_000, w2_income=90_000),
]

UNPINNED: list[UnpinnedCase] = []

DEFECTS: dict[str, dict[str, GraphDefect]] = {}
