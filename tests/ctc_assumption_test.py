"""Tests for the omitted num_ctc_dependents qualifying-child assumption."""

import json

import pytest

from tenforty import evaluate_return, evaluate_returns
from tenforty.state_facts import CTC_QUALIFYING_CHILDREN_ID


def _assumption_ids(result) -> list[str]:
    return [assumption.id for assumption in result.assumptions]


def _batch_assumption_ids(row_assumptions: list[str]) -> list[str]:
    return [json.loads(entry)["id"] for entry in row_assumptions]


@pytest.mark.parametrize("backend", ["graph", "ots"])
@pytest.mark.parametrize(
    ("year", "expected_two_children", "expected_two_other"),
    [
        # IRS 2024 & 2025 Form 1040 Tax Table + Schedule 8812 lines 4-14:
        # 2024 MFJ $100k wages -> TI $70,800 -> tax $8,035; -$4,000 = $4,035; -$1,000 = $7,035.
        # 2025 MFJ $100k wages -> TI $68,500 -> tax $7,746; -$4,400 = $3,346; -$1,000 = $6,746.
        (2024, 4035.0, 7035.0),
        (2025, 3346.0, 6746.0),
    ],
)
def test_scalar_omitted_vs_explicit_ctc_dependents(
    backend: str,
    year: int,
    expected_two_children: float,
    expected_two_other: float,
) -> None:
    """Omitted num_ctc_dependents records the assumption; explicit values do not."""
    omitted = evaluate_return(
        year=year,
        filing_status="Married/Joint",
        num_dependents=2,
        w2_income=100_000,
        backend=backend,
    )
    assert omitted.federal_total_tax == expected_two_children
    assert CTC_QUALIFYING_CHILDREN_ID in _assumption_ids(omitted)
    rec = next(a for a in omitted.assumptions if a.id == CTC_QUALIFYING_CHILDREN_ID)
    assert rec.input_path == "num_ctc_dependents"
    assert "num_ctc_dependents" in rec.text

    explicit_all = evaluate_return(
        year=year,
        filing_status="Married/Joint",
        num_dependents=2,
        num_ctc_dependents=2,
        w2_income=100_000,
        backend=backend,
    )
    assert explicit_all.federal_total_tax == expected_two_children
    assert CTC_QUALIFYING_CHILDREN_ID not in _assumption_ids(explicit_all)

    explicit_zero = evaluate_return(
        year=year,
        filing_status="Married/Joint",
        num_dependents=2,
        num_ctc_dependents=0,
        w2_income=100_000,
        backend=backend,
    )
    assert explicit_zero.federal_total_tax == expected_two_other
    assert CTC_QUALIFYING_CHILDREN_ID not in _assumption_ids(explicit_zero)

    no_dependents = evaluate_return(
        year=year,
        filing_status="Married/Joint",
        num_dependents=0,
        w2_income=100_000,
        backend=backend,
    )
    assert CTC_QUALIFYING_CHILDREN_ID not in _assumption_ids(no_dependents)


def test_ots_year_boundary_2022_vs_2023() -> None:
    """The assumption fires starting in 2023 when Schedule 8812 is modeled, not 2022."""
    # Schedule 8812 is modeled starting in 2023, not in 2022.
    r2022 = evaluate_return(
        year=2022,
        filing_status="Married/Joint",
        num_dependents=2,
        w2_income=100_000,
        backend="ots",
    )
    assert CTC_QUALIFYING_CHILDREN_ID not in _assumption_ids(r2022)

    r2023 = evaluate_return(
        year=2023,
        filing_status="Married/Joint",
        num_dependents=2,
        w2_income=100_000,
        backend="ots",
    )
    assert CTC_QUALIFYING_CHILDREN_ID in _assumption_ids(r2023)

    r2023_explicit = evaluate_return(
        year=2023,
        filing_status="Married/Joint",
        num_dependents=2,
        num_ctc_dependents=0,
        w2_income=100_000,
        backend="ots",
    )
    assert CTC_QUALIFYING_CHILDREN_ID not in _assumption_ids(r2023_explicit)


def test_nc_dependent_child_deduction_omitted_vs_explicit_zero() -> None:
    """NC child deduction reflects omitted vs explicit zero num_ctc_dependents."""
    # NC 2025 Single $30,000 wages, 1 dependent:
    # With 1 qualifying child (omitted or explicit 1): D-400 line 10b child deduction $2,500 -> $627.
    # With 0 qualifying children (explicit 0): no child deduction -> $733.
    omitted = evaluate_return(
        year=2025,
        state="NC",
        filing_status="Single",
        num_dependents=1,
        w2_income=30_000,
    )
    assert omitted.state_total_tax == 627.0
    assert CTC_QUALIFYING_CHILDREN_ID in _assumption_ids(omitted)

    explicit_one = evaluate_return(
        year=2025,
        state="NC",
        filing_status="Single",
        num_dependents=1,
        num_ctc_dependents=1,
        w2_income=30_000,
    )
    assert explicit_one.state_total_tax == 627.0
    assert CTC_QUALIFYING_CHILDREN_ID not in _assumption_ids(explicit_one)

    explicit_zero = evaluate_return(
        year=2025,
        state="NC",
        filing_status="Single",
        num_dependents=1,
        num_ctc_dependents=0,
        w2_income=30_000,
    )
    assert explicit_zero.state_total_tax == 733.0
    assert CTC_QUALIFYING_CHILDREN_ID not in _assumption_ids(explicit_zero)


@pytest.mark.parametrize("backend", ["graph", "ots"])
def test_batch_distinguishes_omitted_and_explicit_ctc_dependents(backend: str) -> None:
    """Batch evaluation records the assumption only on rows where num_ctc_dependents is omitted."""
    df = evaluate_returns(
        year=2025,
        filing_status="Married/Joint",
        num_dependents=[2, 2, 2, 0],
        num_ctc_dependents=[None, 2, 0, None],
        w2_income=100_000,
        mode="zip",
        backend=backend,
    )
    rows = df.to_dicts()
    assert len(rows) == 4

    # Row 0: num_dependents=2, num_ctc_dependents=None -> assumes all qualifying children
    assert rows[0]["federal_total_tax"] == 3346.0
    assert CTC_QUALIFYING_CHILDREN_ID in _batch_assumption_ids(rows[0]["assumptions"])

    # Row 1: num_dependents=2, num_ctc_dependents=2 -> explicit, no assumption
    assert rows[1]["federal_total_tax"] == 3346.0
    assert CTC_QUALIFYING_CHILDREN_ID not in _batch_assumption_ids(
        rows[1]["assumptions"]
    )

    # Row 2: num_dependents=2, num_ctc_dependents=0 -> explicit zero, no assumption
    assert rows[2]["federal_total_tax"] == 6746.0
    assert CTC_QUALIFYING_CHILDREN_ID not in _batch_assumption_ids(
        rows[2]["assumptions"]
    )

    # Row 3: num_dependents=0, num_ctc_dependents=None -> no dependents, no assumption
    assert CTC_QUALIFYING_CHILDREN_ID not in _batch_assumption_ids(
        rows[3]["assumptions"]
    )
