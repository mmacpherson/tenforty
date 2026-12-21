"""New Jersey NJ-1040 lines 28a-28c: the pension and other retirement income exclusions.

Value evidence: independent derivation, docs/validation/derivations/
nj-retirement-exclusion-2024-2025.md (a blind deriver working only from the
2024 and 2025 NJ-1040 booklets and forms, retrieved 2026-12-20; no tenforty
access or output). Every figure is the same in both years: lines 28a-28c,
Worksheet D, the Tax Table and the Tax Rate Schedules print the same text and
numbers. Rate-schedule tax keeps cents, half a cent up (instructions p. 4).
"""

from dataclasses import dataclass, field

import pytest

from tenforty import evaluate_return, state_facts
from tenforty.models import UnsupportedInputError

pytestmark = pytest.mark.requires_graph

YEARS = (2024, 2025)
PENSION_NOT_APPLIED = "nj.nj_1040.line_28a.pension_exclusion_not_applied"
OTS_NOT_COMPUTED = "nj.nj_1040.line_28b.not_computed"


@dataclass(frozen=True)
class ExclusionCase:
    """One scenario of the derivation: inputs, facts, lines 27-29, 42 and 43."""

    name: str
    filing_status: str
    inputs: dict
    facts: dict
    total_income: float
    exclusion: float
    gross_income: float
    taxable_income: float
    tax: float
    note: str = ""
    extra: dict = field(default_factory=dict)


SENIOR = {"filer_65_or_older": True}
BOTH_SENIOR = {"filer_65_or_older": True, "spouse_65_or_older": True}

# Derivation table, sections 3 and 4; line 28a and line 41 are 0 throughout.
CASES = [
    # The audit case: line 27 60,000 under the 75,000 maximum; line 29 no entry.
    ExclusionCase(
        "A-audit",
        "Single",
        SENIOR
        | {
            "taxable_interest": 30_000,
            "ordinary_dividends": 20_000,
            "qualified_dividends": 20_000,
            "long_term_capital_gains": 10_000,
        },
        {},
        60_000,
        75_000,
        0,
        0,
        0,
    ),
    # Full exclusion, tax remaining. Tax Table p. 55, 13,000-13,050, col. 1.
    ExclusionCase(
        "B-full",
        "Single",
        SENIOR | {"taxable_interest": 90_000},
        {},
        90_000,
        75_000,
        15_000,
        13_000,
        182,
    ),
    # First band: 37.5% of line 27. Tax Table p. 60, 66,750-66,800, col. 1.
    ExclusionCase(
        "C-band-1",
        "Single",
        SENIOR | {"taxable_interest": 110_000},
        {},
        110_000,
        41_250,
        68_750,
        66_750,
        2_197,
    ),
    # Second band: 18.75% of line 27. Schedule A: 111,750 x .0637 - 2,126.25 = 4,992.225.
    ExclusionCase(
        "D-band-2",
        "Single",
        SENIOR | {"taxable_interest": 140_000},
        {},
        140_000,
        26_250,
        113_750,
        111_750,
        4_992.23,
    ),
    # At the limit: 150,000 is not more than $150,000. 119,875 x .0637 - 2,126.25.
    ExclusionCase(
        "E-at-limit",
        "Single",
        SENIOR | {"taxable_interest": 150_000},
        {},
        150_000,
        28_125,
        121_875,
        119_875,
        5_509.79,
    ),
    # Just over the limit: no exclusion. 148,001 x .0637 - 2,126.25.
    ExclusionCase(
        "F-over-limit",
        "Single",
        SENIOR | {"taxable_interest": 150_001},
        {},
        150_001,
        0,
        150_001,
        148_001,
        7_301.41,
    ),
    # Joint first band: 50% of line 27. Tax Table p. 59, 56,000-56,050, col. 2.
    ExclusionCase(
        "G-joint-band-1",
        "Married/Joint",
        BOTH_SENIOR | {"taxable_interest": 120_000},
        {},
        120_000,
        60_000,
        60_000,
        56_000,
        953,
    ),
    # Joint second band: 25% of line 27. Tax Table p. 62, 93,500-93,550, col. 2.
    ExclusionCase(
        "H-joint-band-2",
        "Married/Joint",
        BOTH_SENIOR | {"taxable_interest": 130_000},
        {},
        130_000,
        32_500,
        97_500,
        93_500,
        2_392,
    ),
    # Head of household: 75,000; line 29 5,000 is under the $20,000 threshold.
    ExclusionCase(
        "I-head-of-household",
        "Head_of_House",
        SENIOR | {"taxable_interest": 80_000},
        {},
        80_000,
        75_000,
        5_000,
        3_000,
        0,
    ),
    # Separate: 50,000. Tax Table p. 56, 18,000-18,050, col. 1.
    ExclusionCase(
        "J-separate",
        "Married/Sep",
        SENIOR | {"taxable_interest": 70_000},
        {},
        70_000,
        50_000,
        20_000,
        18_000,
        252,
    ),
    # Separate first band: 25% of line 27. Tax Table p. 61, 80,500-80,550, col. 1.
    ExclusionCase(
        "K-separate-band-1",
        "Married/Sep",
        SENIOR | {"taxable_interest": 110_000},
        {},
        110_000,
        27_500,
        82_500,
        80_500,
        3_003,
    ),
    # Worksheet D line 8 = 2,999. Tax Table p. 55, 15,950-16,000, col. 1.
    ExclusionCase(
        "L-earned-under",
        "Single",
        SENIOR | {"w2_income": 2_999, "taxable_interest": 90_000},
        {"state_wages": 2_999},
        92_999,
        75_000,
        17_999,
        15_999,
        224,
    ),
    # Line 8 = 3,000 is not more than $3,000. Tax Table p. 56, 16,000-16,050.
    ExclusionCase(
        "M-earned-at-limit",
        "Single",
        SENIOR | {"w2_income": 3_000, "taxable_interest": 90_000},
        {"state_wages": 3_000},
        93_000,
        75_000,
        18_000,
        16_000,
        224,
    ),
    # Line 8 = 3,001: no line 28b. Tax Table p. 62, 91,000-91,050, col. 1.
    ExclusionCase(
        "N-earned-over",
        "Single",
        SENIOR | {"w2_income": 3_001, "taxable_interest": 90_000},
        {"state_wages": 3_001},
        93_001,
        0,
        93_001,
        91_001,
        3_672,
    ),
    # Business profit (line 18) counts in line 8. Tax Table p. 59, 61,500-61,550.
    ExclusionCase(
        "O-business-over",
        "Single",
        SENIOR | {"self_employment_income": 3_500, "taxable_interest": 60_000},
        {},
        63_500,
        0,
        63_500,
        61_500,
        1_907,
    ),
    # Under 62: no exclusion. Tax Table p. 62, 89,000-89,050, col. 1.
    ExclusionCase(
        "P-under-62",
        "Single",
        {"taxable_interest": 90_000},
        {"filer_62_or_older": False},
        90_000,
        0,
        90_000,
        89_000,
        3_545,
    ),
    # 62 to 64: the exclusion without the 65 exemption. Tax Table p. 55, 14,000-14,050.
    ExclusionCase(
        "Q-age-63",
        "Single",
        {"taxable_interest": 90_000},
        {"filer_62_or_older": True},
        90_000,
        75_000,
        15_000,
        14_000,
        196,
    ),
    # Joint, only the filer 62 or older: only the filer's 50,000 can be
    # excluded (instructions p. 20; Worksheet D line 9 note). The literal
    # worksheet, without that cap, gives 100,000, line 29 0 and tax 0
    # (derivation, ambiguity 1). Tax Table p. 57, 37,000-37,050, col. 2.
    ExclusionCase(
        "R-joint-one-eligible",
        "Married/Joint",
        SENIOR | {"ordinary_dividends": 50_000, "taxable_interest": 40_000},
        {"spouse_62_or_older": False, "eligible_spouse_income": 50_000},
        90_000,
        50_000,
        40_000,
        37_000,
        578,
    ),
    # Joint, both 63: the full 100,000 ($0-$100,000 band). Line 29 no entry.
    ExclusionCase(
        "S-joint-both-63",
        "Married/Joint",
        {"taxable_interest": 100_000},
        {"filer_62_or_older": True, "spouse_62_or_older": True},
        100_000,
        100_000,
        0,
        0,
        0,
    ),
]


def _graph(year, case, **overrides):
    inputs = case.inputs | overrides
    facts = case.facts
    return evaluate_return(
        year=year,
        state="NJ",
        filing_status=case.filing_status,
        backend="graph",
        state_facts=state_facts.NJ(**facts) if facts else None,
        **inputs,
    )


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("case", CASES, ids=lambda case: case.name)
def test_derived_return(year, case):
    """Lines 29 and 42 and the tax equal the derivation, both years."""
    result = _graph(year, case)
    assert result.state_adjusted_gross_income == pytest.approx(
        case.gross_income, abs=0.005
    )
    assert result.state_taxable_income == pytest.approx(case.taxable_income, abs=0.005)
    assert result.state_total_tax == pytest.approx(case.tax, abs=0.005)


def _case(name):
    return next(case for case in CASES if case.name == name)


@pytest.mark.parametrize("year", YEARS)
def test_age_62_required_without_the_65_flag(year):
    """Without the 65 flag, an investment-only return needs filer_62_or_older."""
    case = _case("Q-age-63")
    with pytest.raises(UnsupportedInputError) as raised:
        evaluate_return(
            year=year,
            state="NJ",
            filing_status="Single",
            backend="graph",
            taxable_interest=90_000,
        )
    assert raised.value.identifier == "state_facts.NJ.filer_62_or_older"
    assert case.facts == {"filer_62_or_older": True}


@pytest.mark.parametrize("year", YEARS)
def test_spouse_facts_required_on_a_joint_return(year):
    """A joint return needs the spouse's age, then the eligible spouse's income."""
    common = dict(
        year=year,
        state="NJ",
        filing_status="Married/Joint",
        backend="graph",
        filer_65_or_older=True,
        ordinary_dividends=50_000,
        taxable_interest=40_000,
    )
    with pytest.raises(UnsupportedInputError) as raised:
        evaluate_return(**common)
    assert raised.value.identifier == "state_facts.NJ.spouse_62_or_older"
    with pytest.raises(UnsupportedInputError) as raised:
        evaluate_return(**common, state_facts=state_facts.NJ(spouse_62_or_older=False))
    assert raised.value.identifier == "state_facts.NJ.eligible_spouse_income"


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "inputs",
    [
        {"w2_income": 50_000},
        {"w2_income": 2_000, "taxable_interest": 160_000},
        {"taxable_interest": 9_000},
    ],
    ids=["wages", "over-limit", "under-threshold"],
)
def test_age_62_not_required_where_it_cannot_matter(year, inputs):
    """Wages over $3,000, line 27 over $150,000 or under the threshold: no fact needed."""
    evaluate_return(
        year=year, state="NJ", filing_status="Single", backend="graph", **inputs
    )


@pytest.mark.parametrize("year", YEARS)
def test_age_62_false_contradicting_the_65_flag_is_refused(year):
    """filer_62_or_older=False cannot override filer_65_or_older."""
    with pytest.raises(
        UnsupportedInputError, match="filer_62_or_older cannot be False"
    ):
        evaluate_return(
            year=year,
            state="NJ",
            filing_status="Single",
            backend="graph",
            filer_65_or_older=True,
            taxable_interest=90_000,
            state_facts=state_facts.NJ(filer_62_or_older=False),
        )


@pytest.mark.parametrize("year", YEARS)
def test_pension_exclusion_not_applied_is_reported(year):
    """Wages rule out line 28b; other income could be a pension: reported."""
    result = evaluate_return(
        year=year,
        state="NJ",
        filing_status="Single",
        backend="graph",
        filer_65_or_older=True,
        w2_income=5_000,
        schedule_1_income=20_000,
        taxable_interest=40_000,
        state_facts=state_facts.NJ(state_wages=5_000, taxable_other_income=20_000),
    )
    assert PENSION_NOT_APPLIED in {record.id for record in result.assumptions}


@pytest.mark.parametrize("year", YEARS)
def test_pension_exclusion_not_reported_without_other_income(year):
    """With no other income there is nothing line 28a could exclude."""
    result = _graph(year, _case("N-earned-over"))
    assert PENSION_NOT_APPLIED not in {record.id for record in result.assumptions}


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", (2023, *YEARS))
def test_ots_reports_the_exclusion_it_does_not_compute(year):
    """OTS leaves out lines 28a and 28b and says so where the income tests hold."""
    case = _case("A-audit")
    result = evaluate_return(
        year=year, state="NJ", filing_status="Single", backend="ots", **case.inputs
    )
    assert OTS_NOT_COMPUTED in {record.id for record in result.assumptions}


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", YEARS)
def test_ots_does_not_report_on_a_wage_return(year):
    """Wages over $3,000 rule out line 28b, so OTS reports nothing."""
    result = evaluate_return(
        year=year, state="NJ", filing_status="Single", backend="ots", w2_income=60_000
    )
    assert OTS_NOT_COMPUTED not in {record.id for record in result.assumptions}
