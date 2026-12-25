"""Assumption records where OTS 2018-2023 leaves out a credit, an election or a tax.

Decision (Mike, 2026-12-24): these returns report what was left out in
``result.assumptions`` instead of being refused or computed. The records carry
no computed figure; these tests pin where each appears and what it says.

Thresholds are statutory and not indexed, and every expected value here is
transcribed from IRS instructions (retrieved 2026-12-24 from irs.gov):

- Form 8960 instructions, "Who Must File" (2019, p. 1:
  https://www.irs.gov/pub/irs-prior/i8960--2019.pdf) and line 14 (2023, p. 20:
  https://www.irs.gov/pub/irs-prior/i8960--2023.pdf): Married Filing Jointly and
  Qualifying Widow(er) / Surviving Spouse $250,000; Married Filing Separately
  $125,000; Single or Head of Household $200,000.
- Form 8959 instructions, threshold chart (2019, p. 1:
  https://www.irs.gov/pub/irs-prior/i8959--2019.pdf; 2023, p. 1:
  https://www.irs.gov/pub/irs-prior/i8959--2023.pdf): Married filing jointly
  $250,000; Married filing separately $125,000; Single, Head of household and
  Qualifying widow(er) $200,000.
- 2021 Schedule 8812 (https://www.irs.gov/pub/irs-prior/f1040s8--2021.pdf,
  p. 1, lines 13-14i) and its instructions
  (https://www.irs.gov/pub/irs-prior/i1040s8--2021.pdf, p. 1 "Enhanced child
  tax credit" and "Simplified refundable child tax credit"; p. 4 line 13 and
  Part I-B): with a U.S. main home for more than half of 2021 (or bona fide
  Puerto Rico residence), line 14h, the credit for other dependents, goes to
  Form 1040 line 19 and line 14i, the refundable child tax credit, to line 28.
"""

import json

import pytest

from tenforty import FederalItemized
from tenforty.state_facts import (
    OTS_ADDITIONAL_MEDICARE_ID,
    OTS_DEPENDENT_CREDITS_ID,
    OTS_ITEMIZED_ELECTION_ID,
    OTS_NIIT_ID,
)
from tests.fixtures import ots_reference

OTS_YEAR_IDS = {
    OTS_DEPENDENT_CREDITS_ID,
    OTS_ITEMIZED_ELECTION_ID,
    OTS_NIIT_ID,
    OTS_ADDITIONAL_MEDICARE_ID,
}

NIIT_THRESHOLD = {
    "Single": 200_000,
    "Head_of_House": 200_000,
    "Married/Joint": 250_000,
    "Widow(er)": 250_000,
    "Married/Sep": 125_000,
}
ADDITIONAL_MEDICARE_THRESHOLD = {
    "Single": 200_000,
    "Head_of_House": 200_000,
    "Widow(er)": 200_000,
    "Married/Joint": 250_000,
    "Married/Sep": 125_000,
}

SEPARATE_ITEMIZER = {
    "filing_status": "Married/Sep",
    "w2_income": 60_000,
    "state_and_local_taxes": 5_000,
    "standard_or_itemized": "Itemized",
}
"""Schedule A of $5,000 is below the 2018 and 2019 standard deduction."""


def _ids(result) -> list[str]:
    return [record.id for record in result.assumptions]


def _record(result, record_id):
    (record,) = [r for r in result.assumptions if r.id == record_id]
    return record


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2018, 2019, 2020, 2022])
@pytest.mark.parametrize("backend", ["ots", "auto"])
def test_dependents_record_no_dependent_credits(year, backend):
    """Dependents on OTS 2018-2020 and 2022 record that neither credit is applied."""
    result = ots_reference.evaluate_return(
        year=year,
        backend=backend,
        filing_status="Married/Joint",
        w2_income=60_000,
        num_dependents=2,
    )
    record = _record(result, OTS_DEPENDENT_CREDITS_ID)
    assert record.state is None
    assert record.input_path is None
    assert record.value == "not_applied"
    assert "neither credit is applied" in record.text
    assert "$2,000 per qualifying child and $500 per other dependent" in record.text
    assert "backend='graph' covers 2024-2025 only" in record.text
    assert result.federal_child_tax_credit == 0


@pytest.mark.requires_ots
@pytest.mark.parametrize("num_ctc_dependents", [None, 0, 2])
def test_2021_record_names_the_other_dependent_credit_and_refundability(
    num_ctc_dependents,
):
    """2021 records whatever the child count: the abode and advance payments are unknown."""
    result = ots_reference.evaluate_return(
        year=2021,
        backend="ots",
        filing_status="Married/Joint",
        w2_income=60_000,
        num_dependents=2,
        num_ctc_dependents=num_ctc_dependents,
    )
    record = _record(result, OTS_DEPENDENT_CREDITS_ID)
    assert record.value == "not_applied"
    assert "line 14h, Form 1040 line 19" in record.text
    assert "$500 per eligible other dependent" in record.text
    assert "line 14i, Form 1040 line 28" in record.text
    assert "Part I-C" in record.text
    assert "Letter 6419" in record.text
    assert "$2,000" not in record.text


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", range(2018, 2023))
def test_no_dependents_record_nothing(year):
    """Without dependents there is no credit to leave out."""
    result = ots_reference.evaluate_return(
        year=year, backend="ots", filing_status="Married/Joint", w2_income=60_000
    )
    assert OTS_DEPENDENT_CREDITS_ID not in _ids(result)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2023, 2024, 2025])
def test_ots_years_with_schedule_8812_record_nothing(year):
    """OTS orchestrates Schedule 8812 from 2023."""
    result = ots_reference.evaluate_return(
        year=year,
        backend="ots",
        filing_status="Married/Joint",
        w2_income=60_000,
        num_dependents=2,
    )
    assert OTS_DEPENDENT_CREDITS_ID not in _ids(result)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2018, 2019])
@pytest.mark.parametrize("backend", ["ots", "auto"])
def test_unapplied_itemized_election_is_recorded(year, backend):
    """'Itemized' below the standard deduction on 2018-2019 records the election."""
    result = ots_reference.evaluate_return(
        year=year, backend=backend, **SEPARATE_ITEMIZER
    )
    record = _record(result, OTS_ITEMIZED_ELECTION_ID)
    assert record.state is None
    assert record.value == "larger_deduction"
    assert "Schedule A line 18" in record.text
    assert "standard_or_itemized='Itemized' was not applied" in record.text
    assert "IRC 63(c)(6)(A)" in record.text


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2018, 2019])
def test_itemized_election_that_itemized_anyway_records_nothing(year):
    """Schedule A above the standard deduction is taken, so the election held."""
    result = ots_reference.evaluate_return(
        year=year,
        backend="ots",
        filing_status="Single",
        w2_income=60_000,
        state_and_local_taxes=10_000,
        federal_itemized={"regular_tax": 20_000, "amt": 20_000},
        standard_or_itemized="Itemized",
    )
    assert OTS_ITEMIZED_ELECTION_ID not in _ids(result)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2018, 2019])
@pytest.mark.parametrize("election", ["Auto", "Standard"])
def test_other_elections_record_nothing(year, election):
    """'Auto' and 'Standard' are applied on 2018-2019."""
    result = ots_reference.evaluate_return(
        year=year,
        backend="ots",
        **SEPARATE_ITEMIZER | {"standard_or_itemized": election},
    )
    assert OTS_ITEMIZED_ELECTION_ID not in _ids(result)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", range(2020, 2026))
def test_ots_years_with_the_election_record_nothing(year):
    """OTS takes the Schedule A line 18 election from 2020."""
    result = ots_reference.evaluate_return(
        year=year, backend="ots", **SEPARATE_ITEMIZER
    )
    assert OTS_ITEMIZED_ELECTION_ID not in _ids(result)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", range(2018, 2024))
@pytest.mark.parametrize("status", list(NIIT_THRESHOLD))
def test_niit_recorded_above_the_threshold(year, status):
    """Investment income with income inputs over the Form 8960 threshold records NIIT.

    Thresholds: Form 8960 instructions (module docstring).
    """
    threshold = NIIT_THRESHOLD[status]
    above = ots_reference.evaluate_return(
        year=year,
        backend="ots",
        filing_status=status,
        w2_income=threshold - 10_000,
        taxable_interest=10_001,
    )
    record = _record(above, OTS_NIIT_ID)
    assert record.state is None
    assert record.value == "not_computed"
    assert f"${threshold:,}" in record.text
    assert "3.8%" in record.text
    assert "can be zero" in record.text

    at = ots_reference.evaluate_return(
        year=year,
        backend="ots",
        filing_status=status,
        w2_income=threshold - 10_000,
        taxable_interest=10_000,
    )
    assert OTS_NIIT_ID not in _ids(at)


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    "investment",
    [
        {"ordinary_dividends": 1, "qualified_dividends": 1},
        {"qualified_dividends": 1},
        {"short_term_capital_gains": 1},
        {"long_term_capital_gains": 1},
        {"rental_income": 1},
        {"schedule_1_income": 1},
    ],
)
def test_each_investment_input_triggers_niit(investment):
    """Every input that can carry net investment income triggers the record."""
    result = ots_reference.evaluate_return(
        year=2019, backend="ots", w2_income=300_000, **investment
    )
    assert OTS_NIIT_ID in _ids(result)


@pytest.mark.requires_ots
def test_losses_do_not_lower_the_niit_bound():
    """Losses are left out of the bound, so the record can appear at zero NIIT."""
    result = ots_reference.evaluate_return(
        year=2019,
        backend="ots",
        w2_income=195_000,
        taxable_interest=10_000,
        long_term_capital_gains=-3_000,
    )
    assert OTS_NIIT_ID in _ids(result)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", range(2018, 2024))
def test_qualified_dividends_count_once_toward_the_niit_bound(year):
    """Qualified dividends are part of ordinary dividends, not added to them."""
    at = ots_reference.evaluate_return(
        year=year,
        backend="ots",
        w2_income=191_000,
        ordinary_dividends=9_000,
        qualified_dividends=9_000,
    )
    assert OTS_NIIT_ID not in _ids(at)
    over = ots_reference.evaluate_return(
        year=year,
        backend="ots",
        w2_income=191_001,
        ordinary_dividends=9_000,
        qualified_dividends=9_000,
    )
    assert OTS_NIIT_ID in _ids(over)


@pytest.mark.requires_ots
@pytest.mark.parametrize(("year", "itemized"), [(2018, 12_000), (2019, 12_200)])
def test_itemized_election_text_claims_no_larger_deduction_or_tax_owed(year, itemized):
    """A tie with the standard deduction still records, so the text asserts neither."""
    result = ots_reference.evaluate_return(
        year=year,
        backend="ots",
        w2_income=60_000,
        standard_or_itemized="Itemized",
        federal_itemized=FederalItemized(regular_tax=itemized, amt=itemized),
    )
    text = _record(result, OTS_ITEMIZED_ELECTION_ID).text
    assert "OTS did not report taking Schedule A" in text
    assert "can be understated" in text
    assert "which was larger" not in text
    assert "owes more" not in text


@pytest.mark.requires_ots
def test_wages_alone_record_no_niit():
    """Without an investment input there is no net investment income."""
    result = ots_reference.evaluate_return(year=2019, backend="ots", w2_income=300_000)
    assert OTS_NIIT_ID not in _ids(result)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", range(2018, 2024))
@pytest.mark.parametrize("status", list(ADDITIONAL_MEDICARE_THRESHOLD))
def test_additional_medicare_recorded_above_the_threshold(year, status):
    """Wages over the Form 8959 threshold record Additional Medicare Tax.

    Thresholds: Form 8959 instructions (module docstring); Widow(er) is
    $200,000 here, not the $250,000 of Form 8960.
    """
    threshold = ADDITIONAL_MEDICARE_THRESHOLD[status]
    above = ots_reference.evaluate_return(
        year=year, backend="ots", filing_status=status, w2_income=threshold + 1
    )
    record = _record(above, OTS_ADDITIONAL_MEDICARE_ID)
    assert record.state is None
    assert record.value == "not_computed"
    assert f"${threshold:,}" in record.text
    assert "0.9%" in record.text
    assert "W-2 box 5" in record.text

    at = ots_reference.evaluate_return(
        year=year, backend="ots", filing_status=status, w2_income=threshold
    )
    assert OTS_ADDITIONAL_MEDICARE_ID not in _ids(at)


HIGH_INCOME_RETURN = {"w2_income": 300_000, "taxable_interest": 100_000}


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2024, 2025])
def test_ots_2024_and_2025_record_neither_tax(year):
    """OTS orchestrates Forms 8959 and 8960 from 2024."""
    result = ots_reference.evaluate_return(
        year=year, backend="ots", **HIGH_INCOME_RETURN
    )
    assert not {OTS_NIIT_ID, OTS_ADDITIONAL_MEDICARE_ID} & set(_ids(result))
    assert result.federal_niit > 0
    assert result.federal_additional_medicare_tax > 0


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_graph_records_none_of_them(year):
    """The graph computes all four; none of the OTS-year records appears."""
    for inputs in (
        HIGH_INCOME_RETURN,
        SEPARATE_ITEMIZER,
        {"filing_status": "Married/Joint", "w2_income": 60_000, "num_dependents": 2},
    ):
        result = ots_reference.evaluate_return(year=year, backend="graph", **inputs)
        assert not OTS_YEAR_IDS & set(_ids(result))


@pytest.mark.requires_ots
@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
@pytest.mark.requires_ots_reference
def test_batch_rows_agree_with_scalar(on_error):
    """Each batch row carries the records exactly where the scalar does."""
    rows = {
        "year": [2018, 2019, 2021, 2022, 2023, 2024],
        "filing_status": [
            "Married/Sep",
            "Married/Joint",
            "Single",
            "Single",
            "Single",
            "Single",
        ],
        "w2_income": [60_000.0, 260_000.0, 60_000.0, 300_000.0, 150_000.0, 300_000.0],
        "taxable_interest": [0.0, 1_000.0, 0.0, 100_000.0, 0.0, 100_000.0],
        "num_dependents": [0, 2, 1, 0, 0, 0],
        "state_and_local_taxes": [5_000.0, 0.0, 0.0, 0.0, 0.0, 0.0],
        "standard_or_itemized": ["Itemized", "Auto", "Auto", "Auto", "Auto", "Auto"],
    }
    frame = ots_reference.evaluate_returns(
        backend="ots", mode="zip", on_error=on_error, **rows
    )
    expected_by_year = {
        2018: {OTS_ITEMIZED_ELECTION_ID},
        2019: {OTS_DEPENDENT_CREDITS_ID, OTS_NIIT_ID, OTS_ADDITIONAL_MEDICARE_ID},
        2021: {OTS_DEPENDENT_CREDITS_ID},
        2022: {OTS_NIIT_ID, OTS_ADDITIONAL_MEDICARE_ID},
        2023: set(),
        2024: set(),
    }
    assert frame.height == len(expected_by_year)
    for row in frame.iter_rows(named=True):
        scalar = ots_reference.evaluate_return(
            backend="ots",
            on_error=on_error,
            **{name: row[name] for name in rows},
        )
        encoded = [json.loads(item)["id"] for item in row["assumptions"]]
        assert encoded == _ids(scalar)
        assert OTS_YEAR_IDS & set(encoded) == expected_by_year[row["year"]]
