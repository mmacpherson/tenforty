"""Maine Form 1040ME Schedule 1A, Schedule 1S, age-65 and credit readings.

Expected values E1-E6 are an independent derivation archived in
docs/validation/derivations/me-no-surprises-2024-2025.md: derived by hand from
the Maine Revenue Services 2024 and 2025 Form 1040ME booklets, Schedules 1A
and 1S and the Maine Income Tax Tables before tenforty was run, then
rederived blind by two models from the same documents only. Line 20 below
$100,000 is the published table row the derivation quotes; E5 uses the printed
rate schedule. None was computed with tenforty.
"""

from pathlib import Path

import pytest

from tenforty import evaluate_return, evaluate_returns, state_facts
from tenforty.models import UnsupportedInputError
from tenforty.state_facts import ME

pytestmark = pytest.mark.requires_graph

PAGE = Path(__file__).resolve().parents[1] / "docs" / "states" / "ME.md"
US_INTEREST = "me.schedule_1s.line_1.us_obligation_interest_taxed"
DEPENDENT_CREDIT = "me.schedule_a.line_1.dependent_credit_refundable"
EARNED_INCOME_CREDIT = "me.schedule_a.line_4.earned_income_credit_refundable"
FEDERAL_OPTIMUM = "me.itemized_deductions.federal_optimum"
MAINEPERS = "me.schedule_1a.line_3.no_mainepers_contributions"
EXEMPT_NOT_ADDED = "state.tax_exempt_interest.not_added"


def _me(year, status="Single", **inputs):
    return evaluate_return(
        year=year, state="ME", filing_status=status, backend="graph", **inputs
    )


def _ids(result):
    return {record.id for record in result.assumptions}


# Scenarios E1-E6: (inputs, {year: (line 16, line 19, line 20)}).
CASES = {
    "E1": (
        {
            "w2_income": 60_000,
            "tax_exempt_interest": 2_000,
            "state_facts": ME(taxable_exempt_interest=1_500),
        },
        {2024: (61_500, 41_900, 2_584), 2025: (61_500, 41_350, 2_536)},
    ),
    "E2": (
        {
            "w2_income": 60_000,
            "schedule_1_income": 5_000,
            "state_facts": ME(taxable_other_income=3_000),
        },
        {2024: (63_000, 43_400, 2_686), 2025: (63_000, 42_850, 2_637)},
    ),
    "E3": (
        {"w2_income": 60_000, "filer_65_or_older": True},
        {2024: (60_000, 38_450, 2_348), 2025: (60_000, 37_850, 2_300)},
    ),
    "E4": (
        {
            "filing_status": "Married/Joint",
            "w2_income": 90_000,
            "filer_65_or_older": True,
            "spouse_65_or_older": True,
        },
        {2024: (90_000, 47_700, 2_770), 2025: (90_000, 46_500, 2_700)},
    ),
    "E5": (
        {"w2_income": 130_000, "filer_65_or_older": True},
        {2024: (130_000, 115_699, 7_779), 2025: (130_000, 114_650, 7_689)},
    ),
    "E6": (
        {
            "filing_status": "Married/Joint",
            "w2_income": 50_000,
            "schedule_1_income": 8_000,
            "state_facts": ME(taxable_other_income=0),
        },
        {2024: (50_000, 10_800, 629), 2025: (50_000, 9_700, 566)},
    ),
}


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("case", sorted(CASES))
def test_derived_returns(case, year):
    """Lines 16, 19 and 20 match the independent derivation exactly."""
    inputs, expected = CASES[case]
    inputs = dict(inputs)
    status = inputs.pop("filing_status", "Single")
    result = _me(year, status, **inputs)
    assert (
        result.state_adjusted_gross_income,
        result.state_taxable_income,
        result.state_total_tax,
    ) == expected[year]


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("case", sorted(CASES))
def test_derived_returns_survive_batch_evaluation(case, year):
    """The batch path reads the same facts and flags as the scalar path."""
    inputs, expected = CASES[case]
    frame = evaluate_returns(year=year, state="ME", backend="graph", **inputs)
    assert (
        frame["state_adjusted_gross_income"].to_list()[0],
        frame["state_taxable_income"].to_list()[0],
        frame["state_total_tax"].to_list()[0],
    ) == expected[year]


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "inputs,field",
    [
        ({"tax_exempt_interest": 1_000}, "taxable_exempt_interest"),
        ({"schedule_1_income": 1_000}, "taxable_other_income"),
        ({"schedule_1_income": -1_000}, "taxable_other_income"),
    ],
)
def test_federal_aggregates_require_the_maine_taxed_part(year, inputs, field):
    """The federal amount does not say what Maine taxes; the refusal says so."""
    with pytest.raises(UnsupportedInputError) as refusal:
        _me(year, w2_income=50_000, **inputs)
    message = str(refusal.value)
    assert refusal.value.identifier == f"state_facts.ME.{field}"
    assert f"state_facts=tenforty.state_facts.ME({field}=...)" in message
    assert "explicit zero" in message


@pytest.mark.parametrize("year", [2024, 2025])
def test_zero_is_a_valid_taxed_part(year):
    """All of the federal amount exempt: Maine bonds and a Maine refund."""
    result = _me(
        year,
        w2_income=50_000,
        tax_exempt_interest=1_000,
        schedule_1_income=1_000,
        state_facts=ME(taxable_exempt_interest=0, taxable_other_income=0),
    )
    plain = _me(year, w2_income=50_000)
    assert result.state_adjusted_gross_income == 50_000
    assert result.state_total_tax == plain.state_total_tax
    assert EXEMPT_NOT_ADDED not in _ids(result)


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "inputs,facts",
    [
        ({"tax_exempt_interest": 1_000}, {"taxable_exempt_interest": 1_001}),
        ({"schedule_1_income": 1_000}, {"taxable_other_income": 1_001}),
        ({"schedule_1_income": -1_000}, {"taxable_other_income": 1}),
    ],
)
def test_taxed_part_cannot_exceed_the_federal_amount(year, inputs, facts):
    """A taxed part above the federal amount is refused, not silently clamped."""
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        _me(year, w2_income=50_000, state_facts=ME(**facts), **inputs)


@pytest.mark.parametrize("year", [2024, 2025])
def test_negative_other_income_stays_in_maine_income(year):
    """Schedule 1S subtracts nothing from a negative schedule_1_income."""
    result = _me(
        year,
        w2_income=50_000,
        schedule_1_income=-2_000,
        state_facts=ME(taxable_other_income=0),
    )
    assert result.state_adjusted_gross_income == 48_000


@pytest.mark.parametrize(
    "year,status,per_box",
    [
        (2024, "Single", 1_950),
        (2024, "Married/Joint", 1_550),
        (2024, "Married/Sep", 1_550),
        (2024, "Head_of_House", 1_950),
        (2024, "Widow(er)", 1_550),
        (2025, "Single", 2_000),
        (2025, "Married/Joint", 1_600),
        (2025, "Married/Sep", 1_600),
        (2025, "Head_of_House", 2_000),
        (2025, "Widow(er)", 1_600),
    ],
)
def test_filer_age_box_adds_the_chart_amount(year, status, per_box):
    """2025 chart (booklet p. 4) and 2024 federal line 12: one box, one amount.

    Wages of $60,000 keep Maine AGI under every line 17 phase-out threshold.
    """
    plain = _me(year, status, w2_income=60_000)
    flagged = _me(year, status, w2_income=60_000, filer_65_or_older=True)
    assert plain.state_taxable_income - flagged.state_taxable_income == per_box


@pytest.mark.parametrize("year,per_box", [(2024, 1_550), (2025, 1_600)])
def test_separate_return_spouse_box_counts_as_the_federal_chart_reads_it(year, per_box):
    """MFS: the spouse's box counts only when the spouse's exemption is claimed.

    spouse_65_or_older on a separate return already means that federally (the
    spouse has no income and is not another's dependent), and the Maine chart's
    note allows the box on the same condition.
    """
    plain = _me(year, "Married/Sep", w2_income=60_000)
    flagged = _me(year, "Married/Sep", w2_income=60_000, spouse_65_or_older=True)
    assert plain.state_taxable_income - flagged.state_taxable_income == per_box


@pytest.mark.parametrize("year", [2024, 2025])
def test_us_obligation_interest_is_reported_where_it_can_matter(year):
    """Interest or dividends with Maine tax due: reported; otherwise silent."""
    assert US_INTEREST in _ids(_me(year, w2_income=50_000, taxable_interest=1_000))
    assert US_INTEREST in _ids(
        _me(year, w2_income=50_000, ordinary_dividends=1_000, qualified_dividends=0)
    )
    assert US_INTEREST not in _ids(_me(year, w2_income=50_000))
    assert US_INTEREST not in _ids(_me(year, taxable_interest=1_000))


@pytest.mark.parametrize("year", [2024, 2025])
def test_dependents_report_the_refundable_credit_only_when_present(year):
    """num_dependents does not change net tax; the refundable credit is reported."""
    with_children = _me(year, "Head_of_House", w2_income=60_000, num_dependents=2)
    without = _me(year, "Head_of_House", w2_income=60_000)
    assert with_children.state_total_tax == without.state_total_tax
    assert DEPENDENT_CREDIT in _ids(with_children)
    assert DEPENDENT_CREDIT not in _ids(without)
    record = next(r for r in with_children.assumptions if r.id == DEPENDENT_CREDIT)
    assert record.input_path == "num_dependents"
    assert ("$300" if year == 2024 else "$610") in record.text


@pytest.mark.parametrize("year", [2024, 2025])
def test_federal_earned_income_credit_reports_the_refundable_maine_credit(year):
    """EIC eligibility means a refundable Maine EIC, which net tax leaves out."""
    eic = _me(
        year,
        "Head_of_House",
        w2_income=20_000,
        num_dependents=1,
        eitc_eligible=True,
        num_eitc_children=1,
    )
    record = next(r for r in eic.assumptions if r.id == EARNED_INCOME_CREDIT)
    assert record.input_path == "eitc_eligible"
    assert EARNED_INCOME_CREDIT not in _ids(_me(year, w2_income=20_000))
    assert EARNED_INCOME_CREDIT not in _ids(
        _me(year, w2_income=20_000, eitc_eligible=False)
    )


@pytest.mark.parametrize("year", [2024, 2025])
def test_mainepers_contributions_are_added_like_wages(year):
    """Schedule 1A line 3 adds the W-2 amount federal wages leave out.

    Metamorphic: $60,000 of wages plus $4,590 of MainePERS contributions gives
    the Maine AGI, taxable income and tax of $64,590 of wages.
    """
    member = _me(
        year,
        w2_income=60_000,
        state_facts=ME(public_employee_414h_contributions=4_590),
    )
    wages_only = _me(year, w2_income=64_590)
    assert member.state_adjusted_gross_income == 64_590
    assert member.state_taxable_income == wages_only.state_taxable_income
    assert member.state_total_tax == wages_only.state_total_tax
    assert MAINEPERS not in _ids(member)


@pytest.mark.parametrize("year", [2024, 2025])
def test_mainepers_reading_is_reported_on_wage_returns_until_supplied(year):
    """Absent with wages: reported; supplied (0 included) or no wages: silent."""
    record = next(
        r for r in _me(year, w2_income=60_000).assumptions if r.id == MAINEPERS
    )
    assert record.input_path == "state_facts.ME.public_employee_414h_contributions"
    supplied = _me(
        year, w2_income=60_000, state_facts=ME(public_employee_414h_contributions=0)
    )
    assert MAINEPERS not in _ids(supplied)
    assert MAINEPERS not in _ids(_me(year, taxable_interest=30_000))


@pytest.mark.parametrize("year", [2024, 2025])
def test_tax_exempt_addition_fact_is_registered(year):
    """ME joins the states whose bond-interest addition is a required fact."""
    assert state_facts.TAX_EXEMPT_ADDITION_FACTS["ME"] == "taxable_exempt_interest"
    names = {descriptor.name for descriptor in state_facts.available("ME", year)}
    assert {"taxable_exempt_interest", "taxable_other_income"} <= names


def test_page_names_the_new_records():
    """docs/states/ME.md documents every Maine record this pass added."""
    page = PAGE.read_text()
    for name in (
        US_INTEREST,
        DEPENDENT_CREDIT,
        EARNED_INCOME_CREDIT,
        FEDERAL_OPTIMUM,
        MAINEPERS,
        "public_employee_414h_contributions",
        "taxable_exempt_interest",
        "taxable_other_income",
    ):
        assert f"`{name}`" in page
