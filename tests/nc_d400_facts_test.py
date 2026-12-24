"""North Carolina D-400 Schedule S facts, refusals and reported readings.

Expected values: independent derivation, docs/validation/derivations/
nc-facts-2024-2025.md (2024 and 2025 D-401 instructions pp. 4, 13, 14 and
17-19), derived by hand and by two blind models (cold-derive run
cold-nc-nc-facts-20261218T183804Z) before tenforty was run on these cases.
"""

import pytest

import tenforty
from tenforty import UnsupportedInputError, state_facts
from tenforty.state_facts import NC
from tests.fixtures import ots_reference

US_INTEREST = "nc.schedule_s.line_18.us_obligation_interest_taxed"
OTS_OTHER_INCOME = "nc.schedule_s.part_b.ots_other_income_taxed"
NOT_ADDED = "state.tax_exempt_interest.not_added"

# (case, year, inputs, facts, line 14, line 15)
DERIVED = [
    (
        "X1",
        2024,
        {"w2_income": 60_000, "tax_exempt_interest": 5_000},
        {"taxable_exempt_interest": 2_000},
        49_250,
        2_216,
    ),
    (
        "X1",
        2025,
        {"w2_income": 60_000, "tax_exempt_interest": 5_000},
        {"taxable_exempt_interest": 2_000},
        49_250,
        2_093,
    ),
    (
        "X2",
        2024,
        {
            "filing_status": "Married/Joint",
            "w2_income": 120_000,
            "num_dependents": 2,
            "tax_exempt_interest": 4_000,
        },
        {"taxable_exempt_interest": 4_000},
        96_500,
        4_343,
    ),
    (
        "X2",
        2025,
        {
            "filing_status": "Married/Joint",
            "w2_income": 120_000,
            "num_dependents": 2,
            "tax_exempt_interest": 4_000,
        },
        {"taxable_exempt_interest": 4_000},
        96_500,
        4_101,
    ),
    (
        "O1",
        2024,
        {"w2_income": 60_000, "schedule_1_income": 7_000},
        {"taxable_other_income": 1_000},
        48_250,
        2_171,
    ),
    (
        "O1",
        2025,
        {"w2_income": 60_000, "schedule_1_income": 7_000},
        {"taxable_other_income": 1_000},
        48_250,
        2_051,
    ),
    (
        "O2",
        2024,
        {
            "filing_status": "Married/Joint",
            "w2_income": 90_000,
            "num_dependents": 1,
            "schedule_1_income": 1_500,
        },
        {"taxable_other_income": 0},
        63_000,
        2_835,
    ),
    (
        "O2",
        2025,
        {
            "filing_status": "Married/Joint",
            "w2_income": 90_000,
            "num_dependents": 1,
            "schedule_1_income": 1_500,
        },
        {"taxable_other_income": 0},
        63_000,
        2_678,
    ),
    (
        "O3",
        2024,
        {
            "filing_status": "Head_of_House",
            "w2_income": 40_000,
            "num_dependents": 1,
            "schedule_1_income": 3_000,
        },
        {"taxable_other_income": 3_000},
        21_375,
        962,
    ),
    (
        "O3",
        2025,
        {
            "filing_status": "Head_of_House",
            "w2_income": 40_000,
            "num_dependents": 1,
            "schedule_1_income": 3_000,
        },
        {"taxable_other_income": 3_000},
        21_375,
        908,
    ),
]


def _ids(result):
    return [record.id for record in result.assumptions]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("case", "year", "inputs", "facts", "taxable", "tax"),
    DERIVED,
    ids=[f"{row[0]}-{row[1]}" for row in DERIVED],
)
def test_schedule_s_facts_match_the_derivation(case, year, inputs, facts, taxable, tax):
    """Schedule S line 1 adds the fact; Part B deducts the rest of Schedule 1."""
    result = ots_reference.evaluate_return(
        year=year,
        state="NC",
        backend="graph",
        **({"filing_status": "Single"} | inputs),
        state_facts=NC(**facts),
    )
    assert result.state_taxable_income == taxable
    assert result.state_total_tax == tax
    assert NOT_ADDED not in _ids(result)


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("inputs", "field", "condition"),
    [
        (
            {"schedule_1_income": 1_000},
            "taxable_other_income",
            "state.schedule_1_income.federal_amount",
        ),
        (
            {"schedule_1_income": -1_000},
            "taxable_other_income",
            "state.schedule_1_income.federal_amount",
        ),
        (
            {"tax_exempt_interest": 1_000},
            "taxable_exempt_interest",
            "state.tax_exempt_interest.federal_amount",
        ),
    ],
)
def test_federal_amounts_need_the_north_carolina_part(year, inputs, field, condition):
    """The refusal names the fact, the Schedule S line, and that 0 is valid."""
    with pytest.raises(UnsupportedInputError) as refusal:
        ots_reference.evaluate_return(
            year=year, state="NC", backend="graph", w2_income=50_000, **inputs
        )
    message = str(refusal.value)
    assert refusal.value.identifier == f"state_facts.NC.{field}"
    assert "Schedule S line" in message
    assert "0 is valid" in message
    descriptor = {d.name: d for d in state_facts.available("NC", year)}[field]
    assert [c.id for c in descriptor.required_when] == [condition]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("inputs", "facts"),
    [
        ({"tax_exempt_interest": 1_000}, {"taxable_exempt_interest": 1_001}),
        ({"schedule_1_income": 1_000}, {"taxable_other_income": 1_001}),
        ({"schedule_1_income": -1_000}, {"taxable_other_income": 1}),
    ],
)
def test_a_part_above_the_federal_amount_is_refused(inputs, facts):
    """A fact above its federal amount, or with a nonpositive one, is refused."""
    with pytest.raises(UnsupportedInputError, match="cannot exceed"):
        ots_reference.evaluate_return(
            year=2025,
            state="NC",
            backend="graph",
            w2_income=50_000,
            **inputs,
            state_facts=NC(**facts),
        )


@pytest.mark.requires_graph
def test_negative_schedule_1_income_deducts_nothing_more():
    """A negative Schedule 1 amount is already in federal AGI; nothing is deducted."""
    base = ots_reference.evaluate_return(
        year=2025, state="NC", backend="graph", w2_income=50_000
    )
    loss = ots_reference.evaluate_return(
        year=2025,
        state="NC",
        backend="graph",
        w2_income=50_000,
        schedule_1_income=-1_000,
        state_facts=NC(taxable_other_income=0),
    )
    assert base.state_taxable_income - loss.state_taxable_income == 1_000


@pytest.mark.requires_graph
def test_itemized_refusal_says_what_north_carolina_itemizes():
    """The refusal names Schedule A line 10 and says that 0 is valid."""
    with pytest.raises(UnsupportedInputError) as refusal:
        ots_reference.evaluate_return(
            year=2025,
            state="NC",
            backend="graph",
            w2_income=90_000,
            federal_itemized=tenforty.FederalItemized(regular_tax=30_000, amt=30_000),
        )
    message = str(refusal.value)
    assert refusal.value.identifier == "state_facts.NC.itemized_deductions"
    assert "Schedule A line 10" in message
    assert "0 is valid" in message


@pytest.mark.parametrize(
    ("backend", "year"),
    [
        pytest.param("graph", 2024, marks=pytest.mark.requires_graph),
        pytest.param("graph", 2025, marks=pytest.mark.requires_graph),
        pytest.param("ots", 2023, marks=pytest.mark.requires_ots),
        pytest.param("ots", 2025, marks=pytest.mark.requires_ots),
    ],
)
@pytest.mark.parametrize("income", ["taxable_interest", "ordinary_dividends"])
def test_us_obligation_interest_is_reported_where_interest_is_taxed(
    backend, year, income
):
    """Both engines tax U.S. obligation interest and report it."""
    with_income = ots_reference.evaluate_return(
        year=year, state="NC", backend=backend, w2_income=50_000, **{income: 1_000}
    )
    without = ots_reference.evaluate_return(
        year=year, state="NC", backend=backend, w2_income=50_000
    )
    assert _ids(with_income).count(US_INTEREST) == 1
    assert US_INTEREST not in _ids(without)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2023, 2024, 2025])
def test_ots_reports_that_it_taxes_all_of_schedule_1_income(year):
    """OTS takes no Schedule S Part B deduction, and says so."""
    result = ots_reference.evaluate_return(
        year=year, state="NC", backend="ots", w2_income=50_000, schedule_1_income=1_000
    )
    assert _ids(result).count(OTS_OTHER_INCOME) == 1


@pytest.mark.requires_graph
def test_graph_does_not_report_the_ots_reading():
    """The graph deducts the untaxed part, so the OTS record does not apply."""
    result = ots_reference.evaluate_return(
        year=2025,
        state="NC",
        backend="graph",
        w2_income=50_000,
        schedule_1_income=1_000,
        state_facts=NC(taxable_other_income=1_000),
    )
    assert OTS_OTHER_INCOME not in _ids(result)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2023, 2024, 2025])
def test_ots_refuses_children_it_would_drop(year):
    """OTS NC_D400 takes no line 10a count; dependents who are not CTC children pass."""
    with pytest.raises(UnsupportedInputError) as refusal:
        ots_reference.evaluate_return(
            year=year, state="NC", backend="ots", w2_income=50_000, num_dependents=1
        )
    assert "num_ctc_dependents=0" in str(refusal.value)
    assert "tenforty-r91.12" in str(refusal.value)
    ots_reference.evaluate_return(
        year=year,
        state="NC",
        backend="ots",
        w2_income=50_000,
        num_dependents=1,
        num_ctc_dependents=0,
    )


# Married filing separately (tenforty-nbkr). D-401 Standard Deduction Chart,
# p. 14 (2024 and 2025): married filing separately $12,750 "If spouse does not
# claim itemized deductions", 0 "If spouse claims itemized deductions"; and
# "If you are not eligible for the federal standard deduction, your N.C.
# standard deduction is ZERO" (a separate filer whose spouse itemizes on the
# federal return, IRC 63(c)(6)(A)). Line 15 rate 4.5% (2024), 4.25% (2025),
# whole dollars half up (p. 4). Independent derivation by hand, checked by a
# blind cold-derive run: docs/validation/derivations/nc-mfs-2024-2025.md.
#   M1 spouse itemizes on neither: 60,000 - 12,750 = 47,250;
#      2024 x .045 = 2,126.25 -> 2,126; 2025 x .0425 = 2,008.125 -> 2,008
#   M2 spouse itemizes, filer Schedule A 0: 60,000; 2,700 and 2,550
#   M3 spouse itemizes, filer Schedule A 8,000: 52,000; 2,340 and 2,210
# (case, year, spouse itemizes, filer N.C. itemized, line 14, line 15)
SEPARATE = [
    ("M1", 2024, False, None, 47_250, 2_126),
    ("M1", 2025, False, None, 47_250, 2_008),
    ("M2", 2024, True, None, 60_000, 2_700),
    ("M2", 2025, True, None, 60_000, 2_550),
    ("M3", 2024, True, 8_000, 52_000, 2_340),
    ("M3", 2025, True, 8_000, 52_000, 2_210),
]


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("case", "year", "spouse_itemizes", "itemized", "line_14", "line_15"),
    SEPARATE,
    ids=[f"{row[0]}-{row[1]}" for row in SEPARATE],
)
def test_married_separate_follows_the_spouse_deduction(
    case, year, spouse_itemizes, itemized, line_14, line_15
):
    """Line 11 is 0 standard deduction when the spouse itemizes on either return."""
    facts = {"spouse_claims_itemized_deductions": spouse_itemizes}
    inputs = {}
    if itemized is not None:
        facts["itemized_deductions"] = itemized
        inputs["state_and_local_taxes"] = itemized
        inputs["standard_or_itemized"] = "Itemized"
    result = ots_reference.evaluate_return(
        year=year,
        state="NC",
        filing_status="Married/Sep",
        w2_income=60_000,
        backend="graph",
        state_facts=NC(**facts),
        **inputs,
    )
    assert result.state_taxable_income == line_14
    assert result.state_total_tax == line_15


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("backend", ["graph", "auto"])
def test_married_separate_requires_the_spouse_fact(year, backend):
    """No default: the refusal names the fact and says False is valid."""
    with pytest.raises(UnsupportedInputError) as refused:
        ots_reference.evaluate_return(
            year=year,
            state="NC",
            filing_status="Married/Sep",
            w2_income=60_000,
            backend=backend,
        )
    message = str(refused.value)
    assert "spouse_claims_itemized_deductions" in message
    assert "False is valid" in message
    assert "backend='ots'" not in message


OTS_SEPARATE = "nc.d400.line_11.ots_separate_standard_deduction"


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2023, 2024, 2025])
def test_ots_separate_return_reports_the_standard_deduction(year):
    """OTS cannot know the spouse itemizes, so it says it took the standard."""
    separate = ots_reference.evaluate_return(
        year=year,
        state="NC",
        filing_status="Married/Sep",
        w2_income=60_000,
        backend="ots",
    )
    single = ots_reference.evaluate_return(
        year=year, state="NC", filing_status="Single", w2_income=60_000, backend="ots"
    )
    assert OTS_SEPARATE in {record.id for record in separate.assumptions}
    assert OTS_SEPARATE not in {record.id for record in single.assumptions}
