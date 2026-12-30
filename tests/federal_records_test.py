"""Record triggers only. Tax values are checked separately by the form fixtures."""

import json

import pytest

import tenforty as tf
from tests.fixtures.ots_reference import evaluate_return, evaluate_returns

SPOUSE = "federal.form_1040.line_12e.spouse_eligibility"
LOSS = "federal.form_8995.qbi_loss_carryforward_not_tracked"
SEPARATE = "Married/Sep"
JOINT = "Married/Joint"


def _check(backend, year, record_id, expected, **facts):
    args = dict(backend=backend, year=year, w2_income=65000, **facts)
    result = evaluate_return(**args)
    records = [record for record in result.assumptions if record.id == record_id]
    assert len(records) == int(expected)
    if records:
        assert records[0].state is None
    frame = evaluate_returns(**args)
    assert list(frame["assumptions"][0]) == [a.to_json() for a in result.assumptions]
    return records


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "age,blind", [(True, False), (False, True), (True, True), (False, False)]
)
def test_standard_deduction_spouse_boxes(year, age, blind):
    """Follow the actual deduction choice, including both automatic outcomes."""
    for status, election, standard in (
        (SEPARATE, "Auto", True),
        (SEPARATE, "Auto", False),
        (SEPARATE, "Standard", True),
        (SEPARATE, "Itemized", False),
        (JOINT, "Standard", True),
    ):
        facts = dict(
            filing_status=status,
            standard_or_itemized=election,
            spouse_65_or_older=age,
            spouse_blind=blind,
        )
        if election == "Auto" and not standard:
            facts["federal_itemized"] = tf.FederalItemized(regular_tax=30000, amt=30000)
        records = _check(
            "graph",
            year,
            SPOUSE,
            status == SEPARATE and standard and (age or blind),
            **facts,
        )
        if records:
            assert records[0].input_path == (
                "spouse_65_or_older" if age else "spouse_blind"
            )
            assert "no gross income" in records[0].text


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "status", ["Single", JOINT, SEPARATE, "Head_of_House", "Widow(er)"]
)
def test_one_business_loss(year, status):
    """Losses carry the notice for every status, including an unsplit joint business."""
    for profit in (-1000, 0, 1000):
        records = _check(
            "graph",
            year,
            LOSS,
            profit < 0,
            filing_status=status,
            self_employment_income=profit,
        )
        if records:
            assert records[0].value == "not_tracked"


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_combined_business_loss(year):
    """The two businesses can net to a loss only after the SE deduction."""
    for loss, expected in ((-999, True), (-100, False)):
        _check(
            "graph",
            year,
            LOSS,
            expected,
            filing_status=JOINT,
            filer_self_employment_income=1000,
            spouse_self_employment_income=loss,
            filer_social_security_wages=65000,
            spouse_social_security_wages=0,
        )


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2023, 2024, 2025])
def test_ots_record_years(year):
    """Check both new conventions and the older-year boundary."""
    for key in (SPOUSE, LOSS):
        _check(
            "ots",
            year,
            key,
            year >= 2024,
            filing_status=SEPARATE,
            spouse_blind=True,
            self_employment_income=-1000 if year >= 2024 else 0,
        )


@pytest.mark.requires_graph
def test_batch_records_follow_each_rows_election_and_loss():
    """A previous row must never supply a record to the next one."""
    frame = evaluate_returns(
        year=[2024, 2025, 2024, 2025],
        filing_status=SEPARATE,
        spouse_blind=True,
        w2_income=65000,
        standard_or_itemized=["Standard", "Itemized", "Standard", "Itemized"],
        self_employment_income=[0, -500, -500, 0],
        mode="zip",
    )
    for row, expected in zip(
        frame["assumptions"], [{SPOUSE}, {LOSS}, {SPOUSE, LOSS}, set()], strict=True
    ):
        assert {json.loads(item)["id"] for item in row} & {SPOUSE, LOSS} == expected
