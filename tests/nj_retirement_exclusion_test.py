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
from hypothesis import given
from hypothesis import strategies as st

from tenforty import state_facts
from tenforty.models import UnsupportedInputError
from tests.fixtures.ots_reference import evaluate_return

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


@dataclass(frozen=True)
class BandEdgeCase:
    """A line 27 at or just above a chart band edge, in cents."""

    name: str
    filing_status: str
    interest: float
    gross_income: float
    taxable_income: float
    tax: float


# Independent derivation under a stated convention: line 27 above $100,000.00
# is in the "$100,001-$125,000" band and above $125,000.00 in the
# "$125,001-$150,000" band; a percentage of line 27 is entered to the cent,
# half up; entries keep cents. docs/validation/derivations/
# nj-retirement-exclusion-2024-2025.md, band-edge section (T1-T6). Filers 66.
BAND_EDGE_CASES = [
    # 75,000; Tax Table p. 56, 23,000-23,050, col. 1.
    BandEdgeCase("T1-100000.00", "Single", 100_000.00, 25_000.00, 23_000.00, 333),
    # 37.5% x 100,000.01 = 37,500.00375 -> 37,500.00; p. 59, 60,500-60,550.
    BandEdgeCase("T2-100000.01", "Single", 100_000.01, 62_500.01, 60_500.01, 1_852),
    # 37.5% x 125,000 = 46,875; p. 61, 76,100-76,150.
    BandEdgeCase("T3-125000.00", "Single", 125_000.00, 78_125.00, 76_125.00, 2_723),
    # 18.75% x 125,000.01 = 23,437.501875 -> 23,437.50; p. 62, 99,550-99,600.
    BandEdgeCase("T4-125000.01", "Single", 125_000.01, 101_562.51, 99_562.51, 4_217),
    # 50% x 100,000.01 = 50,000.005 -> 50,000.01; p. 58, 46,000-46,050, col. 2.
    BandEdgeCase(
        "T5-joint-100000.01", "Married/Joint", 100_000.01, 50_000.00, 46_000.00, 735
    ),
    # 25% x 125,000.01 = 31,250.0025 -> 31,250.00; p. 62, 89,750-89,800, col. 2.
    BandEdgeCase(
        "T6-joint-125000.01", "Married/Joint", 125_000.01, 93_750.01, 89_750.01, 2_185
    ),
]


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("case", BAND_EDGE_CASES, ids=lambda case: case.name)
def test_band_edges_in_cents(year, case):
    """Line 27 above $100,000.00 or $125,000.00 enters the next band."""
    joint = case.filing_status == "Married/Joint"
    result = evaluate_return(
        year=year,
        state="NJ",
        filing_status=case.filing_status,
        backend="graph",
        filer_65_or_older=True,
        spouse_65_or_older=joint,
        taxable_interest=case.interest,
    )
    assert result.state_adjusted_gross_income == pytest.approx(
        case.gross_income, abs=0.005
    )
    assert result.state_taxable_income == pytest.approx(case.taxable_income, abs=0.005)
    assert result.state_total_tax == pytest.approx(case.tax, abs=0.005)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("over_62", [True, False])
def test_age_62_not_required_when_deductions_cover_the_income(year, over_62):
    """Interest 15,000, medical deduction 20,000: tax 0 whatever the age, so no fact."""
    base = dict(
        year=year,
        state="NJ",
        filing_status="Single",
        backend="graph",
        taxable_interest=15_000,
    )
    unasked = evaluate_return(
        **base, state_facts=state_facts.NJ(medical_expense_deduction=20_000)
    )
    told = evaluate_return(
        **base,
        state_facts=state_facts.NJ(
            medical_expense_deduction=20_000, filer_62_or_older=over_62
        ),
    )
    assert unasked.state_total_tax == told.state_total_tax == 0


@pytest.mark.parametrize("year", YEARS)
def test_pension_gap_reported_when_age_is_unknown(year):
    """Wages over $3,000 mean the age is never asked; a 62-or-older pension could still be excluded."""
    common = dict(
        year=year,
        state="NJ",
        filing_status="Single",
        backend="graph",
        w2_income=5_000,
        schedule_1_income=20_000,
    )
    unknown = evaluate_return(
        **common, state_facts=state_facts.NJ(taxable_other_income=20_000)
    )
    under_62 = evaluate_return(
        **common,
        state_facts=state_facts.NJ(
            taxable_other_income=20_000, filer_62_or_older=False
        ),
    )
    assert PENSION_NOT_APPLIED in {record.id for record in unknown.assumptions}
    assert PENSION_NOT_APPLIED not in {record.id for record in under_62.assumptions}


@pytest.mark.parametrize("year", YEARS)
def test_raw_joint_pension_with_one_spouse_eligible_is_refused(year):
    """Raw line 20a, older spouse's 10,000 wages, younger spouse's 100,000 pension.

    Line A is the eligible spouse's pension, here 0, which no input carries;
    the invariant refuses the return rather than cap the pension by income.
    """
    from tenforty.graphlib import FilingStatus, ResolvedRuntime

    runtime = ResolvedRuntime(year, FilingStatus.married_joint())
    for node, value in {
        "nj_1040_L15_wages": 10_000,
        "nj_1040_L20a_taxable_pensions": 100_000,
        "nj_1040_Filer65": True,
        "nj_1040_Spouse62": False,
        "nj_1040_Spouse62Given": True,
        "nj_1040_EligibleSpouseIncome": 10_000,
    }.items():
        runtime.set(node, value)
    with pytest.raises(ValueError) as refused:
        runtime.check_invariants(["nj_joint_pension_owner"])
    assert refused.value.code == "invariant_failed"
    runtime.set("nj_1040_Spouse62", True)
    runtime.check_invariants(["nj_joint_pension_owner"])


@pytest.mark.parametrize("year", YEARS)
def test_removed_raw_line_28c_is_refused(year):
    """Line 28c is computed now; the old raw input name is not writable."""
    from tenforty import GraphInputError
    from tenforty.graphlib import FilingStatus, ResolvedRuntime

    runtime = ResolvedRuntime(year, FilingStatus.single())
    with pytest.raises(GraphInputError, match="nj_1040_L28c_retirement_exclusions"):
        runtime.set("nj_1040_L28c_retirement_exclusions", 5_000)


@given(
    year=st.sampled_from(YEARS),
    status=st.sampled_from(["Single", "Married/Sep", "Head_of_House"]),
    interest=st.integers(0, 200_000),
    wages=st.integers(0, 6_000),
    medical=st.integers(0, 60_000),
)
def test_age_62_required_exactly_when_it_changes_tax(
    year, status, interest, wages, medical
):
    """One person on the return: the fact is asked iff True and False give different tax."""
    common = dict(
        year=year,
        state="NJ",
        filing_status=status,
        backend="graph",
        taxable_interest=interest,
        w2_income=wages,
    )

    def tax(**facts):
        return evaluate_return(
            **common,
            state_facts=state_facts.NJ(
                state_wages=wages, medical_expense_deduction=medical, **facts
            ),
        ).state_total_tax

    changes = tax(filer_62_or_older=True) != tax(filer_62_or_older=False)
    try:
        tax()
        asked = False
    except UnsupportedInputError as error:
        assert error.identifier == "state_facts.NJ.filer_62_or_older"
        asked = True
    assert asked == changes


FACTS_ASSUMED = "nj.nj_1040.line_29.retirement_facts_assumed"
COVERED = dict(year=2025, state="NJ", backend="graph", taxable_interest=15_000)


def _covered_facts(**facts):
    return state_facts.NJ(medical_expense_deduction=20_000, **facts)


@pytest.mark.parametrize(
    ("facts", "gross_income", "reported"),
    [
        ({}, 15_000, True),
        ({"filer_62_or_older": True}, 0, False),
        ({"filer_62_or_older": False}, 15_000, False),
    ],
    ids=["unset", "62-or-older", "under-62"],
)
def test_unrequired_age_is_reported_where_it_moves_gross_income(
    facts, gross_income, reported
):
    """Deductions cover the income, so tax is 0 at any age, but line 29 is not."""
    result = evaluate_return(**COVERED, state_facts=_covered_facts(**facts))
    assert result.state_total_tax == 0
    assert result.state_adjusted_gross_income == gross_income
    assert (FACTS_ASSUMED in {record.id for record in result.assumptions}) == reported


def test_unrequired_cap_is_reported_on_a_joint_return():
    """One spouse 65, the other under 62, no eligible_spouse_income: reported."""
    result = evaluate_return(
        year=2025,
        state="NJ",
        filing_status="Married/Joint",
        backend="graph",
        filer_65_or_older=True,
        taxable_interest=30_000,
        state_facts=state_facts.NJ(
            medical_expense_deduction=40_000, spouse_62_or_older=False
        ),
    )
    assert result.state_total_tax == 0
    assert FACTS_ASSUMED in {record.id for record in result.assumptions}


def test_wage_earner_reports_no_retirement_assumption():
    """Wages over $3,000 and no pension: lines 28a-28c are 0 at any age."""
    result = evaluate_return(
        year=2025, state="NJ", filing_status="Single", backend="graph", w2_income=60_000
    )
    ids = {record.id for record in result.assumptions}
    assert FACTS_ASSUMED not in ids
    assert PENSION_NOT_APPLIED not in ids


def test_batches_report_rather_than_refuse():
    """evaluate_returns gets the assumption on each row, not a refusal."""
    from tests.fixtures.ots_reference import evaluate_returns

    frame = evaluate_returns(
        year=2025,
        state="NJ",
        backend="graph",
        taxable_interest=[15_000, 20_000],
        state_facts=_covered_facts(),
    )
    assert frame["state_total_tax"].to_list() == [0, 0]
    assert all(
        any(FACTS_ASSUMED in record for record in row)
        for row in frame["assumptions"].to_list()
    )


# Targets every age can reach: with the filer 62 or older, line 27 above
# $100,000 jumps from line 29 of $25,000 to $62,500, so a taxable income of
# $15,000 has no input there.
@pytest.mark.parametrize(
    ("output", "target"),
    [("state_adjusted_gross_income", 15_000), ("state_taxable_income", 2_000)],
)
def test_planning_on_gross_income_requires_the_age(output, target):
    """A solve or marginal rate of a figure the exclusion moves needs the age."""
    from tenforty import marginal_rate, solve_for_income

    for call in (
        lambda facts: solve_for_income(
            target,
            **{k: v for k, v in COVERED.items() if k != "backend"},
            for_input="taxable_interest",
            output=output,
            state_facts=facts,
        ),
        lambda facts: marginal_rate(
            **{k: v for k, v in COVERED.items() if k != "backend"},
            wrt="taxable_interest",
            output=output,
            state_facts=facts,
        ),
    ):
        with pytest.raises(UnsupportedInputError) as raised:
            call(_covered_facts())
        assert raised.value.code == "required_fact"
        assert raised.value.identifier == "state_facts.NJ.filer_62_or_older"
        assert "Pass state_facts=tenforty.state_facts.NJ(filer_62_or_older=...)" in str(
            raised.value
        )
        call(_covered_facts(filer_62_or_older=True))
        call(_covered_facts(filer_62_or_older=False))


def test_planning_figures_with_the_age_given():
    """With the filer 62 or older, gross income is 0 up to 75,000 of interest."""
    from tenforty import marginal_rate, solve_for_income

    common = {k: v for k, v in COVERED.items() if k != "backend"}
    facts = _covered_facts(filer_62_or_older=True)
    assert (
        marginal_rate(
            **common,
            wrt="taxable_interest",
            output="state_adjusted_gross_income",
            state_facts=facts,
        )
        == 0
    )
    solved = solve_for_income(
        15_000,
        **common,
        for_input="taxable_interest",
        output="state_adjusted_gross_income",
        state_facts=facts,
    )
    assert (
        evaluate_return(
            **common | {"taxable_interest": solved}, backend="graph", state_facts=facts
        ).state_adjusted_gross_income
        == 15_000
    )


def test_planning_on_tax_keeps_the_tax_rule():
    """Tax is 0 at any age here, so a tax marginal rate needs no age."""
    from tenforty import marginal_rate

    common = {k: v for k, v in COVERED.items() if k != "backend"}
    for output in ("state_total_tax", "total_tax"):
        marginal_rate(
            **common,
            wrt="taxable_interest",
            output=output,
            state_facts=_covered_facts(),
        )


@given(
    year=st.sampled_from(YEARS),
    filer_65=st.booleans(),
    spouse_65=st.booleans(),
    filer_62=st.sampled_from([None, True, False]),
    spouse_62=st.sampled_from([None, True, False]),
    cap=st.sampled_from([None, 0, 20_000, 1_000_000]),
    interest=st.sampled_from(
        [15_000, 60_000, 100_000, 100_001, 125_000, 125_001, 150_000]
    ),
    medical=st.sampled_from([0, 200_000]),
)
def test_joint_requiredness_matches_completions(
    year, filer_65, spouse_65, filer_62, spouse_62, cap, interest, medical
):
    """Joint: a request is refused iff some completion of its missing facts changes tax."""
    if (filer_65 and filer_62 is False) or (spouse_65 and spouse_62 is False):
        return
    given_facts = {
        name: value
        for name, value in (
            ("filer_62_or_older", filer_62),
            ("spouse_62_or_older", spouse_62),
            ("eligible_spouse_income", cap),
        )
        if value is not None
    }
    common = dict(
        year=year,
        state="NJ",
        filing_status="Married/Joint",
        backend="graph",
        filer_65_or_older=filer_65,
        spouse_65_or_older=spouse_65,
        taxable_interest=interest,
    )

    def tax(**facts):
        return evaluate_return(
            **common,
            state_facts=state_facts.NJ(medical_expense_deduction=medical, **facts),
        ).state_total_tax

    choices = {
        "filer_62_or_older": [True] if filer_65 else [True, False],
        "spouse_62_or_older": [True] if spouse_65 else [True, False],
        "eligible_spouse_income": [0, 1_000_000],
    }
    completions = [{}]
    for name, values in choices.items():
        options = [given_facts[name]] if name in given_facts else values
        completions = [
            completion | {name: value}
            for completion in completions
            for value in options
        ]
    taxes = {tax(**completion) for completion in completions}
    try:
        tax(**given_facts)
        refused = False
    except UnsupportedInputError as error:
        assert error.code == "required_fact"
        refused = True
    assert refused == (len(taxes) > 1)


def test_raw_axis_solve_checks_its_answer():
    """Over the raw line 15 node the answer is wages 0, where age moves gross income."""
    from tenforty import solve_for_income

    common = dict(
        year=2025,
        state="NJ",
        w2_income=5_000,
        taxable_interest=15_000,
        output="state_adjusted_gross_income",
        for_input="nj_1040_L15_wages",
    )
    with pytest.raises(UnsupportedInputError) as raised:
        solve_for_income(15_000, **common, state_facts=_covered_facts())
    assert raised.value.code == "required_fact"
    assert raised.value.identifier == "state_facts.NJ.filer_62_or_older"
    assert (
        solve_for_income(
            15_000, **common, state_facts=_covered_facts(filer_62_or_older=False)
        )
        == 0
    )


def test_bracket_exhausted_checks_its_endpoints():
    """The reported ends straddle $150,000 of line 27, where the spouse's age moves the output."""
    from tenforty import GraphSolverError, solve_for_income

    common = dict(
        year=2025,
        state="NJ",
        filing_status="Married/Joint",
        taxable_interest=200_000,
        output="state_adjusted_gross_income",
        for_input="taxable_interest",
    )
    facts = dict(
        filer_62_or_older=True,
        eligible_spouse_income=20_000,
        medical_expense_deduction=200_000,
    )
    with pytest.raises(UnsupportedInputError) as raised:
        solve_for_income(140_000, **common, state_facts=state_facts.NJ(**facts))
    assert raised.value.code == "required_fact"
    assert raised.value.identifier == "state_facts.NJ.spouse_62_or_older"
    with pytest.raises(GraphSolverError) as exhausted:
        solve_for_income(
            140_000,
            **common,
            state_facts=state_facts.NJ(**facts, spouse_62_or_older=False),
        )
    assert exhausted.value.code == "bracket_exhausted"


def test_closer_step_end_checks_its_facts():
    """on_step="closer" returns a step end, whose output the spouse's age moves."""
    from tenforty import solve_for_income

    common = dict(
        year=2025,
        state="NJ",
        filing_status="Married/Joint",
        taxable_interest=200_000,
        output="state_adjusted_gross_income",
        for_input="taxable_interest",
        on_step="closer",
    )
    facts = dict(
        filer_62_or_older=True,
        eligible_spouse_income=20_000,
        medical_expense_deduction=200_000,
    )
    with pytest.raises(UnsupportedInputError) as raised:
        solve_for_income(140_000, **common, state_facts=state_facts.NJ(**facts))
    assert raised.value.code == "required_fact"
    assert raised.value.identifier == "state_facts.NJ.spouse_62_or_older"
    result = solve_for_income(
        140_000, **common, state_facts=state_facts.NJ(**facts, spouse_62_or_older=False)
    )
    assert not result.hit
    assert result.step is not None


def test_closer_hit_checks_its_facts():
    """on_step="closer" on a target the solve reaches: the hit is checked too."""
    from tenforty import solve_for_income

    common = dict(
        year=2025,
        state="NJ",
        taxable_interest=15_000,
        output="state_adjusted_gross_income",
        for_input="taxable_interest",
        on_step="closer",
    )
    with pytest.raises(UnsupportedInputError) as raised:
        solve_for_income(12_000, **common, state_facts=_covered_facts())
    assert raised.value.code == "required_fact"
    result = solve_for_income(
        12_000, **common, state_facts=_covered_facts(filer_62_or_older=True)
    )
    assert result.hit
