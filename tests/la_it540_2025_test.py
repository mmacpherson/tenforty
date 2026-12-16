"""Louisiana 2025 IT-540 line 11, independently derived.

docs/validation/derivations/la-2025.md: 2025 IT-540 page 2 lines 7-11 and
instructions, Louisiana Department of Revenue. Exact half-dollar ties are not
asserted: the form states no tie rule.
"""

import pytest

from tenforty import evaluate_return

pytestmark = pytest.mark.requires_graph


@pytest.mark.parametrize(
    ("status", "wages", "interest", "dividends", "gains", "taxable", "tax"),
    [
        ("Single", 20_000, 0, 0, 0, 7_500, 225),
        ("Single", 50_000, 2_000, 3_000, 5_000, 47_500, 1_425),
        ("Married/Sep", 40_000, 0, 0, 0, 27_500, 825),
        ("Married/Joint", 80_000, 2_000, 3_000, 5_000, 65_000, 1_950),
        ("Head_of_House", 60_000, 0, 0, 0, 35_000, 1_050),
        ("Widow(er)", 70_000, 0, 0, 0, 45_000, 1_350),
        ("Single", 12_600, 0, 0, 0, 100, 3),
        ("Married/Joint", 25_100, 0, 0, 0, 100, 3),
        ("Single", 12_523, 0, 0, 0, 23, 1),
        ("Single", 12_514, 0, 0, 0, 14, 0),
        ("Single", 12_499, 0, 0, 0, 0, 0),
        ("Single", 12_500, 0, 0, 0, 0, 0),
        ("Single", 12_549, 0, 0, 0, 49, 1),
        ("Single", 12_551, 0, 0, 0, 51, 2),
        ("Single", 12_649, 0, 0, 0, 149, 4),
        ("Single", 12_651, 0, 0, 0, 151, 5),
    ],
)
def test_la_2025_it540(status, wages, interest, dividends, gains, taxable, tax):
    """IT-540 applies the status deduction and rounds the 3% tax."""
    result = evaluate_return(
        year=2025,
        state="LA",
        filing_status=status,
        backend="graph",
        allow_unvalidated=True,
        w2_income=wages,
        taxable_interest=interest,
        ordinary_dividends=dividends,
        long_term_capital_gains=gains,
    )
    assert result.state_taxable_income == taxable
    assert result.state_total_tax == tax
