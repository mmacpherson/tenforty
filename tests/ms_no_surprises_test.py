"""Mississippi Form 80-105 readings of the natural inputs, 2024 and 2025.

Expected values come from the blind derivation archived in
docs/validation/derivations/ms-no-surprises-2024-2025.md (two models working
only from the Mississippi Form 80-105 and Form 80-100 instructions), each
rechecked by hand there before tenforty was run. None was computed with
tenforty.

Both years are in graph scope; the derived returns run on graph and auto.
"""

from pathlib import Path

import pytest
from pydantic import ValidationError

import tenforty
from tenforty import evaluate_return, state_facts
from tenforty.models import UnsupportedInputError
from tenforty.state_facts import MS

pytestmark = pytest.mark.requires_graph

PAGE = Path(__file__).resolve().parents[1] / "docs" / "states" / "MS.md"
US_INTEREST = "ms.form_80108.part_ii.us_obligation_interest_taxed"
FEDERAL_WAGES = "ms.form_80105.line_38.federal_wages"
EXEMPT_NOT_ADDED = "state.tax_exempt_interest.not_added"


def _ms(year, backend="graph", **inputs):
    extra = {"allow_unvalidated": True} if backend == "graph" else {}
    return evaluate_return(year=year, state="MS", backend=backend, **inputs, **extra)


def _ids(result):
    return [record.id for record in result.assumptions]


# (id, inputs, {year: (line 13, line 16, line 17)}); derivation cases M1-M5.
CASES = [
    (
        "M1-other-state-bonds",
        {
            "w2_income": 50_000,
            "taxable_interest": 1_000,
            "tax_exempt_interest": 5_000,
            "state_facts": MS(taxable_exempt_interest=2_000, state_wages=50_000),
        },
        {2024: (53_000, 44_700, 1_631), 2025: (53_000, 44_700, 1_527)},
    ),
    (
        "M2-social-security-pension-unemployment",
        {
            "w2_income": 40_000,
            "filer_65_or_older": True,
            # Taxable Social Security 8,000 + PERS pension 12,000 + unemployment 3,000.
            "schedule_1_income": 23_000,
            "state_facts": MS(taxable_other_income=3_000, state_wages=40_000),
        },
        {2024: (43_000, 33_200, 1_090), 2025: (43_000, 33_200, 1_021)},
    ),
    (
        "M3-box-16-wages",
        {"w2_income": 52_000, "state_facts": MS(state_wages=50_000)},
        {2024: (50_000, 41_700, 1_490), 2025: (50_000, 41_700, 1_395)},
    ),
    (
        "M4-itemized-without-state-income-tax",
        {
            "w2_income": 80_000,
            "standard_or_itemized": "Itemized",
            "federal_itemized": tenforty.FederalItemized(
                regular_tax=17_100, amt=11_100
            ),
            "state_facts": MS(itemized_deductions=13_600, state_wages=80_000),
        },
        {2024: (80_000, 60_400, 2_369), 2025: (80_000, 60_400, 2_218)},
    ),
    (
        "M5-gambling-winnings",
        {
            "w2_income": 30_000,
            # Louisiana casino 1,000 (taxable) + Mississippi casino 2,000 (not MS income).
            "schedule_1_income": 3_000,
            "state_facts": MS(taxable_other_income=1_000, state_wages=30_000),
        },
        {2024: (31_000, 22_700, 597), 2025: (31_000, 22_700, 559)},
    ),
]


@pytest.mark.parametrize(
    "year,backend", [(2024, "graph"), (2024, "auto"), (2025, "graph"), (2025, "auto")]
)
@pytest.mark.parametrize("case", CASES, ids=lambda case: case[0])
def test_derived_returns(case, year, backend):
    """Line 13, line 16 and line 17 equal the blind derivation."""
    _label, inputs, expected = case
    result = _ms(year, backend, **inputs)
    assert (
        result.state_adjusted_gross_income,
        result.state_taxable_income,
        result.state_total_tax,
    ) == expected[year]
    assert EXEMPT_NOT_ADDED not in _ids(result)
    assert FEDERAL_WAGES not in _ids(result)


@pytest.mark.parametrize("year", [2024, 2025])
def test_schedule_1_income_requires_the_mississippi_part(year):
    """Nonzero schedule_1_income needs taxable_other_income; 0 is allowed."""
    with pytest.raises(UnsupportedInputError) as refusal:
        _ms(year, w2_income=50_000, schedule_1_income=1_000)
    assert refusal.value.code == "required_fact"
    assert refusal.value.identifier == "state_facts.MS.taxable_other_income"
    assert (
        refusal.value.details["criterion"] == "state.schedule_1_income.federal_amount"
    )
    message = str(refusal.value)
    assert "Social Security" in message
    assert "retirement" in message
    assert "explicit zero" in message
    exempt = _ms(
        year,
        w2_income=50_000,
        schedule_1_income=1_000,
        state_facts=MS(taxable_other_income=0),
    )
    taxed = _ms(
        year,
        w2_income=50_000,
        schedule_1_income=1_000,
        state_facts=MS(taxable_other_income=1_000),
    )
    assert exempt.federal_adjusted_gross_income == 51_000
    assert exempt.state_adjusted_gross_income == 50_000
    assert taxed.state_adjusted_gross_income == 51_000
    for bad in (1_001, 1_000.5):
        with pytest.raises((UnsupportedInputError, ValidationError)):
            _ms(
                year,
                w2_income=50_000,
                schedule_1_income=1_000,
                state_facts=MS(taxable_other_income=bad),
            )
    with pytest.raises(UnsupportedInputError):
        _ms(
            year,
            w2_income=50_000,
            schedule_1_income=-1_000,
            state_facts=MS(taxable_other_income=1),
        )
    with pytest.raises(ValidationError):
        MS(taxable_other_income=-1)
    with pytest.raises(ValidationError):
        MS(taxable_other_income=0.5)


@pytest.mark.parametrize("year", [2024, 2025])
def test_tax_exempt_interest_requires_the_other_state_part(year):
    """Line 43 adds other states' bond interest; Mississippi bonds stay exempt."""
    assert state_facts.TAX_EXEMPT_ADDITION_FACTS["MS"] == "taxable_exempt_interest"
    with pytest.raises(UnsupportedInputError) as refusal:
        _ms(year, w2_income=60_000, tax_exempt_interest=4_500)
    assert refusal.value.code == "required_fact"
    assert refusal.value.identifier == "state_facts.MS.taxable_exempt_interest"
    assert (
        refusal.value.details["criterion"] == "state.tax_exempt_interest.federal_amount"
    )
    mississippi_bonds = _ms(
        year,
        w2_income=60_000,
        tax_exempt_interest=4_500,
        state_facts=MS(taxable_exempt_interest=0),
    )
    assert mississippi_bonds.state_adjusted_gross_income == 60_000
    assert EXEMPT_NOT_ADDED not in _ids(mississippi_bonds)
    with pytest.raises(UnsupportedInputError):
        _ms(
            year,
            w2_income=60_000,
            tax_exempt_interest=4_500,
            state_facts=MS(taxable_exempt_interest=4_501),
        )
    with pytest.raises(ValidationError):
        MS(taxable_exempt_interest=-1)


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "federal",
    [
        {"itemized_deductions": 17_100},
        {"state_and_local_taxes": 6_000},
        {"federal_itemized": tenforty.FederalItemized(regular_tax=17_100, amt=11_100)},
    ],
    ids=["itemized_deductions", "state_and_local_taxes", "federal_itemized"],
)
def test_federal_itemized_amounts_require_the_mississippi_amount(year, federal):
    """Schedule A line 8 leaves out state income tax; 0 means the standard deduction."""
    inputs = {"w2_income": 80_000, "standard_or_itemized": "Itemized", **federal}
    with pytest.raises(UnsupportedInputError) as refusal:
        _ms(year, **inputs)
    assert refusal.value.code == "required_fact"
    assert refusal.value.identifier == "state_facts.MS.itemized_deductions"
    assert (
        refusal.value.details["criterion"]
        == "state.itemized_deductions.federal_expenses"
    )
    standard = _ms(
        year, **inputs, state_facts=MS(itemized_deductions=0, state_wages=80_000)
    )
    # 80,000 - 2,300 standard deduction - 6,000 exemption.
    assert standard.state_taxable_income == 71_700


@pytest.mark.parametrize("field", ["dependent_exemptions", "state_adjustment"])
def test_unread_inputs_say_what_to_pass(field):
    """The refusal names the Mississippi input to use and that 0 is the remedy."""
    with pytest.raises(UnsupportedInputError) as refusal:
        _ms(2024, w2_income=50_000, **{field: 1})
    assert refusal.value.code == "rejected_concept"
    message = str(refusal.value)
    assert f"{field}=0" in message
    assert "num_dependents" in message
    assert "prepared raw" not in message


@pytest.mark.parametrize("year", [2024, 2025])
def test_us_obligation_interest_is_reported_only_where_tax_remains(year):
    """Form 80-108 Part II subtracts U.S. interest; no input separates it."""
    for income in ({"taxable_interest": 1_000}, {"ordinary_dividends": 1_000}):
        taxed = _ms(
            year, w2_income=50_000, state_facts=MS(state_wages=50_000), **income
        )
        assert US_INTEREST in _ids(taxed)
        record = next(r for r in taxed.assumptions if r.id == US_INTEREST)
        assert "tenforty-s48h.91" in record.text
    untaxed = _ms(
        year,
        w2_income=10_000,
        taxable_interest=1_000,
        state_facts=MS(state_wages=10_000),
    )
    assert untaxed.state_total_tax == 0
    assert US_INTEREST not in _ids(untaxed)
    plain = _ms(year, w2_income=50_000, state_facts=MS(state_wages=50_000))
    assert _ids(plain) == ["federal.form_8959.line_1.w2_box_1_used_as_box_5"]


@pytest.mark.parametrize("year", [2024, 2025])
def test_line_38_reading_is_reported_until_state_wages_is_given(year):
    """Line 38 takes W-2 box 16; without it, w2_income is used and reported."""
    reported = _ms(year, w2_income=50_000)
    (record,) = [r for r in reported.assumptions if r.state == "MS"]
    assert record.id == FEDERAL_WAGES
    assert record.input_path == "state_facts.MS.state_wages"
    assert _ids(reported) == [
        "federal.form_8959.line_1.w2_box_1_used_as_box_5",
        FEDERAL_WAGES,
    ]
    assert _ms(year, w2_income=0).assumptions == ()
    stated = _ms(year, w2_income=50_000, state_facts=MS(state_wages=50_000))
    assert _ids(stated) == ["federal.form_8959.line_1.w2_box_1_used_as_box_5"]
    assert stated.state_total_tax == reported.state_total_tax
    assert (
        stated.federal_total_tax
        == _ms(
            year, w2_income=50_000, state_facts=MS(state_wages=48_000)
        ).federal_total_tax
    )


@pytest.mark.parametrize("year", [2024, 2025])
def test_discovery_lists_the_facts_for_both_years(year):
    """state_facts.available names each Mississippi fact and when it is required."""
    descriptors = {d.name: d for d in state_facts.available("MS", year)}
    for name in (
        "taxable_other_income",
        "taxable_exempt_interest",
        "itemized_deductions",
        "state_wages",
    ):
        assert name in descriptors, name
        assert descriptors[name].honoured_by == ("graph",)


def test_page_names_every_new_fact_and_record():
    """docs/states/MS.md documents the facts and readings tested here."""
    page = PAGE.read_text()
    for name in (
        "taxable_other_income",
        "taxable_exempt_interest",
        "itemized_deductions",
        "state_wages",
        US_INTEREST,
        FEDERAL_WAGES,
        "tenforty-s48h.93",
        "local income tax",
    ):
        assert name in page, name


def test_joint_refusal_names_both_columns_in_one_snippet():
    """Both line 13 columns are required, so the snippet shows both (AGY note)."""
    with pytest.raises(UnsupportedInputError) as both:
        _ms(2024, filing_status="Married/Joint", w2_income=50_000)
    assert both.value.code == "required_fact"
    assert both.value.identifier == "state_facts.MS.taxpayer_adjusted_gross_income"
    assert (
        "need taxpayer_adjusted_gross_income and spouse_adjusted_gross_income, "
        "which have no default: pass state_facts=tenforty.state_facts.MS("
        "taxpayer_adjusted_gross_income=<actual whole-dollar amount>, "
        "spouse_adjusted_gross_income=<actual whole-dollar amount>). "
    ) in str(both.value)
    with pytest.raises(UnsupportedInputError) as one:
        _ms(
            2024,
            filing_status="Married/Joint",
            w2_income=50_000,
            state_facts=MS(taxpayer_adjusted_gross_income=50_000),
        )
    assert one.value.identifier == "state_facts.MS.spouse_adjusted_gross_income"
    assert (
        "need spouse_adjusted_gross_income, which has no default: pass "
        "state_facts=tenforty.state_facts.MS("
        "spouse_adjusted_gross_income=<actual whole-dollar amount>). "
    ) in str(one.value)


@pytest.mark.parametrize(
    "state,status,snippet",
    [
        (
            "OH",
            "Married/Joint",
            (
                "need spouses_both_have_qualifying_income, which has no default: pass "
                "state_facts=tenforty.state_facts.OH("
                "spouses_both_have_qualifying_income=True) or =False. "
            ),
        ),
        (
            "MS",
            "Widow(er)",
            (
                "need head_of_family_eligible, which has no default: pass "
                "state_facts=tenforty.state_facts.MS("
                "head_of_family_eligible=True) or =False. "
            ),
        ),
        (
            "VA",
            "Married/Joint",
            (
                "need spouse_virginia_adjusted_gross_income, which has no default: pass "
                "state_facts=tenforty.state_facts.VA("
                "spouse_virginia_adjusted_gross_income=<actual whole-dollar amount>). "
            ),
        ),
    ],
)
def test_single_missing_fact_text_is_unchanged_in_other_states(state, status, snippet):
    """The shared refusal keeps its one-fact wording; only multi-fact refusals list all."""
    with pytest.raises(UnsupportedInputError) as refusal:
        evaluate_return(
            year=2024,
            state=state,
            filing_status=status,
            w2_income=50_000,
            backend="graph",
        )
    assert snippet in str(refusal.value)
