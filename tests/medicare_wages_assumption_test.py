"""Tests for the Form 8959 W-2 box 5 Medicare wages assumption (tenforty-mhuy)."""

import json

import pytest

from tenforty.state_facts import FEDERAL_MEDICARE_WAGES_ID
from tests.fixtures.ots_reference import evaluate_return, evaluate_returns


def _assumption_ids(result) -> list[str]:
    return [assumption.id for assumption in result.assumptions]


def _batch_assumption_ids(row_assumptions: list[str]) -> list[str]:
    return [json.loads(entry)["id"] for entry in row_assumptions]


@pytest.mark.parametrize("backend", ["graph", "ots"])
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("w2_income", "expected_present"),
    [
        (0, False),
        (0.0, False),
        (0.01, True),
        (1, True),
        (199_000, True),
        (201_000, True),
    ],
)
def test_scalar_positive_wage_boundary(
    backend: str,
    year: int,
    w2_income: float,
    expected_present: bool,
) -> None:
    """Positive wages in 2024-2025 record the Form 8959 box 5 assumption; zero does not."""
    result = evaluate_return(
        year=year,
        filing_status="Single",
        w2_income=w2_income,
        taxable_interest=1_000,
        backend=backend,
    )
    ids = _assumption_ids(result)
    assert (FEDERAL_MEDICARE_WAGES_ID in ids) is expected_present
    if expected_present:
        rec = next(a for a in result.assumptions if a.id == FEDERAL_MEDICARE_WAGES_ID)
        assert rec.state is None
        assert rec.input_path is None
        assert rec.value == "w2_box_1"
        assert "Form 8959" in rec.text
        assert "box 5" in rec.text


@pytest.mark.parametrize("backend", ["graph", "ots"])
@pytest.mark.requires_ots_reference
def test_form_8959_threshold_controls_2025(backend: str) -> None:
    """Equal-box 2025 controls match independent IRS Form 8959/8960 derivation with no numeric change."""
    # Evidence kind: Independent derivation (retrieved 2026-12-22).
    # Sources:
    #   - IRS 2025 Form 1040 Instructions (Tax Computation Worksheet Section A):
    #     https://www.irs.gov/instructions/i1040gi
    #   - IRS 2025 Form 8959 (lines 1, 5-7; 0.9% over $200,000 Single):
    #     https://www.irs.gov/pub/irs-prior/f8959--2025.pdf
    #   - IRS 2025 Form 8960 (lines 12-17; 3.8% NIIT over $200,000 Single):
    #     https://www.irs.gov/pub/irs-prior/f8960--2025.pdf
    # Arithmetic (2025 Single, $15,750 std ded, $1,000 taxable bank interest):
    #   - $199,000 wages: AGI $200,000, TI $184,250, income tax $37,067,
    #     Form 8959 $0, NIIT $0 -> line 24 = $37,067.
    #   - $201,000 wages: AGI $202,000, TI $186,250, income tax $37,547,
    #     Form 8959 $9 (0.9% * $1,000), NIIT $38 (3.8% * min($1,000, $2,000)) -> $37,594.
    below = evaluate_return(
        year=2025,
        filing_status="Single",
        w2_income=199_000,
        taxable_interest=1_000,
        backend=backend,
    )
    assert below.federal_total_tax == 37_067.0
    assert FEDERAL_MEDICARE_WAGES_ID in _assumption_ids(below)

    above = evaluate_return(
        year=2025,
        filing_status="Single",
        w2_income=201_000,
        taxable_interest=1_000,
        backend=backend,
    )
    assert above.federal_total_tax == 37_594.0
    assert FEDERAL_MEDICARE_WAGES_ID in _assumption_ids(above)


@pytest.mark.parametrize("backend", ["graph", "ots"])
@pytest.mark.requires_ots_reference
def test_form_8959_threshold_controls_2024(backend: str) -> None:
    """Equal-box 2024 controls match independent IRS Form 8959 derivation with no numeric change."""
    # Evidence kind: Independent derivation (retrieved 2026-12-22).
    # Sources:
    #   - IRS 2024 Form 1040 Instructions (Tax Computation Worksheet Section A, p. 76):
    #     https://www.irs.gov/pub/irs-prior/i1040gi--2024.pdf#page=76
    #   - IRS 2024 Form 8959 (lines 1, 5-7, 18):
    #     https://www.irs.gov/pub/irs-prior/f8959--2024.pdf#page=1
    # Arithmetic (2024 Single, $14,600 std ded, no investment income):
    #   - $199,000 wages: TI $184,400 -> $184,400 * 24% - $6,957.50 = $37,298.50, Form 8959 $0.
    #   - $202,000 wages: TI $187,400 -> $38,018.50 + $18 (0.9% * $2,000) = $38,036.50.
    below = evaluate_return(
        year=2024,
        filing_status="Single",
        w2_income=199_000,
        backend=backend,
    )
    assert below.federal_total_tax == pytest.approx(37_298.5, abs=0.5)
    assert FEDERAL_MEDICARE_WAGES_ID in _assumption_ids(below)

    above = evaluate_return(
        year=2024,
        filing_status="Single",
        w2_income=202_000,
        backend=backend,
    )
    assert above.federal_total_tax == pytest.approx(38_036.5, abs=0.5)
    assert FEDERAL_MEDICARE_WAGES_ID in _assumption_ids(above)


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_year_boundary_2023_vs_2024() -> None:
    """The Form 8959 box 5 assumption applies to 2024-2025, not 2023 or earlier."""
    r2023 = evaluate_return(
        year=2023,
        filing_status="Single",
        w2_income=199_000,
        backend="ots",
    )
    assert FEDERAL_MEDICARE_WAGES_ID not in _assumption_ids(r2023)

    r2024 = evaluate_return(
        year=2024,
        filing_status="Single",
        w2_income=199_000,
        backend="ots",
    )
    assert FEDERAL_MEDICARE_WAGES_ID in _assumption_ids(r2024)


@pytest.mark.parametrize("backend", ["graph", "ots"])
@pytest.mark.parametrize("year", [2024, 2025])
def test_batch_distinguishes_zero_and_positive_wages(
    backend: str,
    year: int,
) -> None:
    """Batch evaluation records the assumption only on rows with positive wages."""
    df = evaluate_returns(
        year=year,
        filing_status="Single",
        w2_income=[0, 1, 199_000],
        taxable_interest=1_000,
        mode="zip",
        backend=backend,
    )
    rows = df.to_dicts()
    assert len(rows) == 3
    assert FEDERAL_MEDICARE_WAGES_ID not in _batch_assumption_ids(
        rows[0]["assumptions"]
    )
    assert FEDERAL_MEDICARE_WAGES_ID in _batch_assumption_ids(rows[1]["assumptions"])
    assert FEDERAL_MEDICARE_WAGES_ID in _batch_assumption_ids(rows[2]["assumptions"])


@pytest.mark.parametrize("state", [None, "CA", "WA"])
def test_applies_to_federal_only_and_state_returns(state: str | None) -> None:
    """Both federal-only and state returns record the assumption iff w2_income > 0."""
    zero = evaluate_return(
        year=2025,
        state=state,
        filing_status="Single",
        w2_income=0,
        self_employment_income=50_000,
        eitc_eligible=False,
    )
    assert FEDERAL_MEDICARE_WAGES_ID not in _assumption_ids(zero)

    positive = evaluate_return(
        year=2025,
        state=state,
        filing_status="Single",
        w2_income=50_000,
    )
    assert FEDERAL_MEDICARE_WAGES_ID in _assumption_ids(positive)
