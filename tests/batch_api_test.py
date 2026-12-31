"""Tests for the evaluate_returns() batch API."""

import polars as pl
import pytest

from tests.fixtures.ots_reference import evaluate_return, evaluate_returns

pytestmark = pytest.mark.requires_ots


class TestBatchBasics:
    """Basic batch processing tests."""

    @pytest.mark.requires_ots_reference
    def test_single_item_batch(self):
        """Single-item input should work and return one-row DataFrame."""
        result = evaluate_returns(
            year=2024,
            state="NY",
            filing_status="Single",
            w2_income=75000.0,
            backend="ots",
        )

        assert isinstance(result, pl.DataFrame)
        assert len(result) == 1
        assert result["w2_income"].item() == 75000.0
        assert result["federal_total_tax"].item() > 0

    @pytest.mark.requires_ots_reference
    def test_multiple_w2_incomes(self):
        """Multiple W2 incomes should produce correct number of rows."""
        incomes = [50000.0, 75000.0, 100000.0, 150000.0]
        result = evaluate_returns(
            year=2024,
            state="NY",
            filing_status="Single",
            w2_income=incomes,
            backend="ots",
        )

        assert len(result) == len(incomes)
        assert result["w2_income"].to_list() == incomes

    @pytest.mark.requires_ots_reference
    def test_multiple_states(self):
        """Multiple states in single batch call."""
        states = ["NY", "MA", "CA"]
        result = evaluate_returns(
            year=2024,
            state=states,
            filing_status="Single",
            w2_income=100000.0,
            backend="ots",
        )

        assert len(result) == len(states)
        assert result["state"].to_list() == states
        for row in result.iter_rows(named=True):
            assert row["state_total_tax"] > 0

    @pytest.mark.requires_ots_reference
    def test_multiple_years(self):
        """Multiple years in single batch call."""
        years = [2022, 2023, 2024]
        result = evaluate_returns(
            year=years,
            state="NY",
            filing_status="Single",
            w2_income=100000.0,
            backend="ots",
        )

        assert len(result) == len(years)
        assert result["year"].to_list() == years

    @pytest.mark.requires_ots_reference
    def test_cartesian_product(self):
        """Multiple parameters create cartesian product."""
        years = [2023, 2024]
        states = ["NY", "MA"]
        incomes = [50000.0, 100000.0]

        result = evaluate_returns(
            year=years,
            state=states,
            w2_income=incomes,
            backend="ots",
        )

        expected_rows = len(years) * len(states) * len(incomes)
        assert len(result) == expected_rows


class TestDataFrameStructure:
    """Tests for DataFrame output structure and types."""

    @pytest.mark.requires_ots_reference
    def test_output_columns_present(self):
        """All expected columns should be present in output."""
        result = evaluate_returns(
            year=2024,
            state="NY",
            w2_income=100000.0,
            backend="ots",
        )

        expected_input_cols = [
            "year",
            "state",
            "filing_status",
            "w2_income",
            "num_dependents",
        ]
        expected_output_cols = [
            "federal_total_tax",
            "federal_taxable_income",
            "federal_adjusted_gross_income",
            "state_total_tax",
            "total_tax",
        ]

        for col in expected_input_cols + expected_output_cols:
            assert col in result.columns, f"Missing column: {col}"

    @pytest.mark.requires_ots_reference
    def test_numeric_columns_are_numeric(self):
        """Tax-related columns should have numeric types."""
        result = evaluate_returns(
            year=2024,
            state="NY",
            w2_income=100000.0,
            backend="ots",
        )

        numeric_cols = [
            "w2_income",
            "federal_total_tax",
            "state_total_tax",
            "total_tax",
            "federal_taxable_income",
        ]

        for col in numeric_cols:
            assert result[col].dtype.is_numeric(), (
                f"Column {col} should be numeric, got {result[col].dtype}"
            )

    @pytest.mark.requires_ots_reference
    def test_state_column_is_string(self):
        """State column should be string type."""
        result = evaluate_returns(
            year=2024,
            state="NY",
            w2_income=100000.0,
            backend="ots",
        )

        assert result["state"].dtype in (pl.Utf8, pl.String)

    @pytest.mark.requires_ots_reference
    def test_no_null_values_in_tax_columns(self):
        """Core tax columns should not have null values."""
        result = evaluate_returns(
            year=2024,
            state="NY",
            w2_income=[50000.0, 100000.0],
            backend="ots",
        )

        assert result["federal_total_tax"].null_count() == 0
        assert result["total_tax"].null_count() == 0


class TestConsistency:
    """Tests that batch API matches single-return API."""

    @pytest.mark.parametrize(
        "params",
        [
            {
                "year": 2024,
                "state": "NY",
                "filing_status": "Single",
                "w2_income": 75000.0,
            },
            {
                "year": 2024,
                "state": "MA",
                "filing_status": "Single",
                "w2_income": 100000.0,
            },
            {
                "year": 2023,
                "state": "CA",
                "filing_status": "Married/Joint",
                "w2_income": 150000.0,
            },
            {
                "year": 2024,
                "state": None,
                "filing_status": "Single",
                "w2_income": 50000.0,
            },
        ],
        ids=["NY-75k", "MA-100k", "CA-150k", "Federal-only-50k"],
    )
    def test_batch_matches_single(self, params):
        """Batch result should match single evaluate_return() call."""
        single_result = evaluate_return(**params, backend="ots")
        batch_result = evaluate_returns(**params, backend="ots")

        assert len(batch_result) == 1
        row = batch_result.row(0, named=True)

        assert row["federal_total_tax"] == single_result.federal_total_tax
        assert row["federal_taxable_income"] == single_result.federal_taxable_income
        assert (
            row["federal_adjusted_gross_income"]
            == single_result.federal_adjusted_gross_income
        )
        assert row["total_tax"] == single_result.total_tax

        if params["state"] is not None:
            assert row["state_total_tax"] == single_result.state_total_tax

    @pytest.mark.requires_ots_reference
    def test_batch_order_preserved(self):
        """Results should be in same order as input combinations."""
        incomes = [100000.0, 50000.0, 75000.0]
        result = evaluate_returns(
            year=2024,
            state="NY",
            w2_income=incomes,
            backend="ots",
        )

        assert result["w2_income"].to_list() == incomes


class TestEdgeCases:
    """Edge case handling tests."""

    @pytest.mark.requires_ots_reference
    def test_zero_income(self):
        """Zero income should produce zero or near-zero tax."""
        result = evaluate_returns(
            year=2024,
            state="NY",
            w2_income=0.0,
            backend="ots",
        )

        assert len(result) == 1
        assert result["federal_total_tax"].item() == 0

    @pytest.mark.requires_ots_reference
    def test_federal_only_no_state(self):
        """Federal-only calculation (state=None) should work."""
        result = evaluate_returns(
            year=2024,
            state=None,
            w2_income=100000.0,
            backend="ots",
        )

        assert len(result) == 1
        assert result["federal_total_tax"].item() > 0
        assert result["state_total_tax"].item() == 0

    @pytest.mark.requires_ots_reference
    def test_mixed_state_and_none(self):
        """Mix of state and None should work."""
        result = evaluate_returns(
            year=2024,
            state=["NY", None, "MA"],
            w2_income=100000.0,
            backend="ots",
        )

        assert len(result) == 3
        assert (
            result.filter(pl.col("state") == "NY").select("state_total_tax").item() > 0
        )
        assert (
            result.filter(pl.col("state").is_null()).select("state_total_tax").item()
            == 0
        )
        assert (
            result.filter(pl.col("state") == "MA").select("state_total_tax").item() > 0
        )

    @pytest.mark.requires_ots_reference
    def test_all_filing_statuses(self):
        """All filing statuses should work in batch mode."""
        statuses = ["Single", "Married/Joint", "Head_of_House", "Married/Sep"]
        result = evaluate_returns(
            year=2024,
            state="NY",
            filing_status=statuses,
            w2_income=100000.0,
            backend="ots",
        )

        assert len(result) == len(statuses)
        for row in result.iter_rows(named=True):
            assert row["federal_total_tax"] > 0


class TestExplicitCrossMode:
    """Tests with explicit mode='cross' parameter."""

    @pytest.mark.requires_ots_reference
    def test_explicit_cross_matches_default(self):
        """mode='cross' should produce same results as default (no mode)."""
        default_result = evaluate_returns(
            year=2024,
            state="NY",
            w2_income=[50000.0, 100000.0],
            backend="ots",
        )
        explicit_result = evaluate_returns(
            year=2024,
            state="NY",
            w2_income=[50000.0, 100000.0],
            mode="cross",
            backend="ots",
        )

        assert default_result.shape == explicit_result.shape
        assert (
            default_result["federal_total_tax"].to_list()
            == explicit_result["federal_total_tax"].to_list()
        )

    @pytest.mark.requires_ots_reference
    def test_explicit_cross_cartesian_product(self):
        """mode='cross' should produce Cartesian product."""
        result = evaluate_returns(
            year=[2023, 2024],
            state="NY",
            w2_income=[50000.0, 100000.0],
            mode="cross",
            backend="ots",
        )

        assert len(result) == 4
