"""Tests for the omitted num_ctc_dependents qualifying-child assumption."""

import json

import pytest

from tenforty.state_facts import CTC_QUALIFYING_CHILDREN_ID
from tests.fixtures.ots_reference import evaluate_return, evaluate_returns


def _assumption_ids(result) -> list[str]:
    return [assumption.id for assumption in result.assumptions]


def _batch_assumption_ids(row_assumptions: list[str]) -> list[str]:
    return [json.loads(entry)["id"] for entry in row_assumptions]


@pytest.mark.parametrize("backend", ["graph", "ots"])
@pytest.mark.parametrize(
    ("year", "expected_two_children", "expected_two_other"),
    [
        # Evidence kind: Independent derivation (retrieved 2026-12-21).
        # Sources:
        #   - IRS 2024 Form 1040 Instructions (Tax Table & Standard Deduction):
        #     https://www.irs.gov/pub/irs-prior/i1040gi--2024.pdf
        #   - IRS 2024 Schedule 8812 Instructions (lines 4-14, $2,000 CTC / $500 ODC):
        #     https://www.irs.gov/pub/irs-prior/i1040s8--2024.pdf
        #   - IRS 2025 Form 1040 Instructions (Tax Table & Standard Deduction):
        #     https://www.irs.gov/pub/irs-pdf/i1040gi.pdf
        #   - IRS 2025 Schedule 8812 Instructions (lines 4-14, $2,200 CTC / $500 ODC):
        #     https://www.irs.gov/pub/irs-pdf/i1040s8.pdf
        # Arithmetic (MFJ, $100,000 wages, 2 dependents, standard deduction):
        #   - 2024: std ded $29,200 -> TI $70,800 -> Tax Table ($70,800-$70,850) $8,035;
        #     2 CTC children: $8,035 - $4,000 = $4,035; 2 ODC: $8,035 - $1,000 = $7,035.
        #   - 2025: std ded $31,500 -> TI $68,500 -> Tax Table ($68,500-$68,550) $7,746;
        #     2 CTC children: $7,746 - $4,400 = $3,346; 2 ODC: $7,746 - $1,000 = $6,746.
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


@pytest.mark.requires_ots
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
    # Evidence kind: Independent derivation (retrieved 2026-12-21).
    # Source: NC DOR 2025 Form D-400 Instructions (standard deduction $12,750,
    # line 10b child deduction $2,500 for Single AGI <= $30,000, flat rate 4.25%,
    # rounded to nearest dollar):
    #   https://www.ncdor.gov/taxes-forms/individual-income-tax/north-carolina-standard-deduction-or-north-carolina-itemized-deductions
    #   https://www.ncdor.gov/taxes-forms/individual-income-tax/tax-rate-schedules
    # Arithmetic (2025 NC Single, $30,000 wages, 1 dependent):
    #   - 1 qualifying child: TI = $30,000 - $12,750 - $2,500 = $14,750;
    #     tax = round($14,750 * 0.0425) = round($626.875) = $627.
    #   - 0 qualifying children: TI = $30,000 - $12,750 = $17,250;
    #     tax = round($17,250 * 0.0425) = round($733.125) = $733.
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
@pytest.mark.requires_ots_reference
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


@pytest.mark.parametrize("backend", ["graph", "ots"])
@pytest.mark.parametrize("dep_count", [1, 1.0, "1", True])
@pytest.mark.requires_ots_reference
def test_coerced_dependent_counts_record_assumption_in_scalar_and_batch(
    backend: str,
    dep_count: object,
) -> None:
    """Coerced num_dependents values (float, str, bool) record the assumption consistently."""
    # Evidence kind: Independent derivation (retrieved 2026-12-21).
    # Sources: IRS 2025 Form 1040 Instructions & Schedule 8812 Instructions:
    #   https://www.irs.gov/pub/irs-pdf/i1040gi.pdf
    #   https://www.irs.gov/pub/irs-pdf/i1040s8.pdf
    # Arithmetic (2025 Single, $80,000 wages, 1 qualifying child, std ded $15,750):
    #   TI = $64,250 -> Tax Table ($64,250-$64,300) $9,055; -$2,200 CTC = $6,855.
    scalar = evaluate_return(
        year=2025,
        w2_income=80_000,
        num_dependents=dep_count,
        backend=backend,
    )
    assert scalar.federal_total_tax == 6855.0
    assert CTC_QUALIFYING_CHILDREN_ID in _assumption_ids(scalar)

    batch = evaluate_returns(
        year=2025,
        w2_income=80_000,
        num_dependents=dep_count,
        backend=backend,
    )
    row = batch.to_dicts()[0]
    assert row["federal_total_tax"] == 6855.0
    assert CTC_QUALIFYING_CHILDREN_ID in _batch_assumption_ids(row["assumptions"])


@pytest.mark.parametrize("backend", ["graph", "ots"])
@pytest.mark.requires_ots_reference
def test_numpy_integer_dependent_counts_record_assumption_in_batch(
    backend: str,
) -> None:
    """NumPy integer counts in evaluate_returns record the assumption when omitted."""
    np = pytest.importorskip("numpy")
    df = evaluate_returns(
        year=2025,
        filing_status="Married/Joint",
        w2_income=100_000,
        num_dependents=list(np.array([2, 2])),
        num_ctc_dependents=[None, 0],
        mode="zip",
        backend=backend,
    )
    rows = df.to_dicts()
    assert len(rows) == 2
    assert rows[0]["federal_total_tax"] == 3346.0
    assert CTC_QUALIFYING_CHILDREN_ID in _batch_assumption_ids(rows[0]["assumptions"])
    assert rows[1]["federal_total_tax"] == 6746.0
    assert CTC_QUALIFYING_CHILDREN_ID not in _batch_assumption_ids(
        rows[1]["assumptions"]
    )


@pytest.mark.parametrize("backend", ["graph", "ots"])
@pytest.mark.requires_ots_reference
def test_explicit_ctc_split_and_nan_validation(backend: str) -> None:
    """Explicit 0 stays silent, None records the assumption, and NaN is rejected."""
    from pydantic import ValidationError

    df = evaluate_returns(
        year=2025,
        w2_income=80_000,
        num_dependents=[1.0, 1.0],
        num_ctc_dependents=[None, 0],
        mode="zip",
        backend=backend,
    )
    rows = df.to_dicts()
    assert CTC_QUALIFYING_CHILDREN_ID in _batch_assumption_ids(rows[0]["assumptions"])
    assert CTC_QUALIFYING_CHILDREN_ID not in _batch_assumption_ids(
        rows[1]["assumptions"]
    )

    with pytest.raises(ValidationError):
        evaluate_return(
            year=2025,
            w2_income=80_000,
            num_dependents=1,
            num_ctc_dependents=float("nan"),
            backend=backend,
        )

    with pytest.raises(ValidationError):
        evaluate_returns(
            year=2025,
            w2_income=80_000,
            num_dependents=[1],
            num_ctc_dependents=[float("nan")],
            mode="zip",
            backend=backend,
        )
