"""Michigan MI-1040 input handling; values are in state_official_batch2/mi.py.

MI-1040 2024 and 2025: line 9a counts the filer, the spouse on a joint return
and each dependent; line 13 is "Subtractions from Schedule 1, line 31".
Schedule 1 line 1 adds other states' bond interest, line 2 adds back the
federal self-employment tax deduction, and lines 14 and 16 subtract taxable
Social Security and Michigan refunds that federal other income may hold.
"""

import pytest

from tenforty import evaluate_return, evaluate_returns
from tenforty.models import UnsupportedInputError
from tenforty.state_facts import MI

pytestmark = pytest.mark.requires_graph

EXEMPTION = {2024: 5_600, 2025: 5_800}


def _mi(year, **inputs):
    return evaluate_return(
        year=year, state="MI", w2_income=100_000, backend="graph", **inputs
    )


@pytest.mark.parametrize("year", EXEMPTION)
@pytest.mark.parametrize(
    "status,persons",
    [
        ("Single", 1),
        ("Married/Joint", 2),
        ("Married/Sep", 1),
        ("Head_of_House", 1),
        ("Widow(er)", 1),
    ],
)
def test_line_9a_counts_persons(year, status, persons):
    """Filing status and num_dependents set the exemption count."""
    result = _mi(year, filing_status=status, num_dependents=3)
    assert result.state_taxable_income == 100_000 - (persons + 3) * EXEMPTION[year]


@pytest.mark.parametrize("year", EXEMPTION)
@pytest.mark.parametrize("flag", ["filer_65_or_older", "spouse_65_or_older"])
def test_age_65_requires_the_line_13_total(year, flag):
    """The deduction starts at 67, so a 65+ flag cannot decide it."""
    with pytest.raises(UnsupportedInputError, match="starts at 67"):
        _mi(year, filing_status="Married/Joint", **{flag: True})


@pytest.mark.parametrize("year", EXEMPTION)
@pytest.mark.parametrize("subtractions", [0, 14_400])
def test_line_13_total_is_subtracted(year, subtractions):
    """Line 14 is AGI less the supplied line 13, with or without an age flag."""
    facts = MI(subtractions=subtractions)
    expected = 100_000 - subtractions - EXEMPTION[year]
    for flag in (True, False):
        result = _mi(year, filer_65_or_older=flag, state_facts=facts)
        assert result.state_taxable_income == expected


def _assumption_ids(result):
    return {record.id for record in result.assumptions}


@pytest.mark.parametrize("year", EXEMPTION)
@pytest.mark.parametrize(
    "inputs,field",
    [
        ({"tax_exempt_interest": 1_000}, "taxable_exempt_interest"),
        ({"schedule_1_income": 1_000}, "taxable_other_income"),
        ({"schedule_1_income": -1_000}, "taxable_other_income"),
    ],
)
def test_federal_aggregates_require_the_michigan_part(year, inputs, field):
    """Schedule 1 lines 1, 14 and 16: the federal amount does not say what Michigan taxes."""
    with pytest.raises(UnsupportedInputError) as raised:
        _mi(year, **inputs)
    assert raised.value.code == "required_fact"
    assert raised.value.identifier == f"state_facts.MI.{field}"
    assert "explicit zero" in str(raised.value)
    _mi(year, state_facts=MI(**{field: 0}), **inputs)


@pytest.mark.parametrize("year", EXEMPTION)
@pytest.mark.parametrize(
    "inputs,facts",
    [
        ({"tax_exempt_interest": 1_000}, {"taxable_exempt_interest": 1_001}),
        ({"schedule_1_income": 1_000}, {"taxable_other_income": 1_001}),
        ({"schedule_1_income": -1_000}, {"taxable_other_income": 1}),
    ],
)
def test_michigan_part_cannot_exceed_the_federal_amount(year, inputs, facts):
    """The Michigan-taxed part is part of the federal amount."""
    with pytest.raises(UnsupportedInputError):
        _mi(year, state_facts=MI(**facts), **inputs)


@pytest.mark.parametrize("year", EXEMPTION)
def test_exempt_other_income_adds_to_the_supplied_subtractions(year):
    """Line 13 is the supplied rest of line 31 plus the exempt other income."""
    result = _mi(
        year,
        schedule_1_income=8_000,
        state_facts=MI(taxable_other_income=3_000, subtractions=2_000),
    )
    assert (
        result.state_taxable_income
        == 100_000 + 8_000 - 5_000 - 2_000 - (EXEMPTION[year])
    )
    assert NET_OF_ENTERED in _assumption_ids(result)


US_INTEREST = "mi.schedule_1.line_10.us_obligation_interest_taxed"
NET_OF_ENTERED = "mi.schedule_1.line_31.net_of_entered_amounts"
CITY_TAX = "mi.city_income_tax_not_included"


@pytest.mark.parametrize("year", EXEMPTION)
@pytest.mark.parametrize(
    "income,facts,reported",
    [
        ({"taxable_interest": 1_000}, None, True),
        ({"ordinary_dividends": 1_000}, None, True),
        ({"taxable_interest": 1_000}, MI(subtractions=0), False),
        ({}, None, False),
    ],
)
def test_us_obligation_interest_is_reported(year, income, facts, reported):
    """Line 10 has no input of its own; supplying line 31 settles it."""
    result = _mi(year, state_facts=facts, **income)
    assert (US_INTEREST in _assumption_ids(result)) is reported


@pytest.mark.parametrize("year", EXEMPTION)
@pytest.mark.parametrize(
    "schedule_1_income,facts,reported",
    [
        (8_000, MI(taxable_other_income=3_000, subtractions=2_000), True),
        (8_000, MI(taxable_other_income=3_000, subtractions=0), False),
        (8_000, MI(taxable_other_income=8_000, subtractions=2_000), False),
        (0, MI(subtractions=2_000), False),
    ],
)
def test_net_of_entered_is_reported_only_where_both_are_nonzero(
    year, schedule_1_income, facts, reported
):
    """A double count is possible only when both subtractions are nonzero."""
    result = _mi(year, schedule_1_income=schedule_1_income, state_facts=facts)
    assert (NET_OF_ENTERED in _assumption_ids(result)) is reported


@pytest.mark.parametrize("year", EXEMPTION)
def test_city_income_tax_is_reported_on_every_return(year):
    """Detroit and the other city income taxes are a separate return."""
    assert CITY_TAX in _assumption_ids(_mi(year))


def test_assumptions_are_reported_by_row():
    """Each batch row carries its own record."""
    frame = evaluate_returns(
        year=2025,
        state="MI",
        w2_income=[60_000.0] * 3,
        taxable_interest=[1_000.0, 0.0, 0.0],
        ordinary_dividends=[0.0, 0.0, 500.0],
        backend="graph",
        mode="zip",
    )
    rows = frame["assumptions"].to_list()
    assert [any(US_INTEREST in record for record in row) for row in rows] == [
        True,
        False,
        True,
    ]
    assert all(any(CITY_TAX in record for record in row) for row in rows)


# Independent derivation, docs/validation/derivations/mi-schedule-1-2024-2025.md:
# Schedule 1 line 1 (other-state bond interest added), line 2 (federal
# self-employment tax deduction added back), line 14 (taxable Social Security
# subtracted) and line 16 (Michigan refund subtracted); line 17 is 4.25%,
# rounded half up. Values are (line 14, line 16, line 17).
SCHEDULE_1_CASES = {
    "M1": (
        dict(filing_status="Single", self_employment_income=60_000),
        None,
        {2024: (60_000, 54_400, 2_312), 2025: (60_000, 54_200, 2_304)},
    ),
    "M2": (
        dict(filing_status="Single", w2_income=50_000, tax_exempt_interest=2_000),
        MI(taxable_exempt_interest=2_000),
        {2024: (52_000, 46_400, 1_972), 2025: (52_000, 46_200, 1_964)},
    ),
    "M3": (
        dict(filing_status="Single", w2_income=30_000, schedule_1_income=6_000),
        MI(taxable_other_income=5_000),
        {2024: (35_000, 29_400, 1_250), 2025: (35_000, 29_200, 1_241)},
    ),
    "M4": (
        dict(filing_status="Married/Joint", w2_income=60_000, schedule_1_income=8_000),
        MI(taxable_other_income=0),
        {2024: (60_000, 48_800, 2_074), 2025: (60_000, 48_400, 2_057)},
    ),
}


@pytest.mark.parametrize("year", EXEMPTION)
@pytest.mark.parametrize("case", sorted(SCHEDULE_1_CASES))
def test_schedule_1_lines_match_the_derivation(case, year):
    """Lines 14, 16 and 17 of the derived returns."""
    inputs, facts, expected = SCHEDULE_1_CASES[case]
    result = evaluate_return(
        year=year, state="MI", backend="graph", state_facts=facts, **inputs
    )
    assert (
        result.state_adjusted_gross_income,
        result.state_taxable_income,
        result.state_total_tax,
    ) == expected[year]
