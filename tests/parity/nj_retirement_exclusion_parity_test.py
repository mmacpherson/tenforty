"""OTS and graph diverge on New Jersey's retirement exclusions (NJ-1040 line 28b).

The graph computes lines 28a to 28c (Worksheet D). OTS reads lines 28a and
28b as prepared amounts, and tenforty's OTS map passes none: a gap in our
mapping layer, not an OTS defect, so there is no upstream report and no
xfail. The divergence is recorded here, with the assumption OTS reports.

Expected values: docs/validation/derivations/nj-retirement-exclusion-2024-2025.md,
scenario A (graph). The OTS figure is not pinned; the test asserts only that
OTS taxes the excluded income and says so.
"""

import pytest

from tests.fixtures.ots_reference import evaluate_return

pytestmark = [pytest.mark.requires_graph, pytest.mark.requires_ots]

AUDIT_CASE = {
    "state": "NJ",
    "filing_status": "Single",
    "filer_65_or_older": True,
    "taxable_interest": 30_000,
    "ordinary_dividends": 20_000,
    "qualified_dividends": 20_000,
    "long_term_capital_gains": 10_000,
}


@pytest.mark.parametrize("year", (2024, 2025))
def test_ots_does_not_apply_line_28b_and_reports_it(year):
    """Graph: line 29 and tax 0 (scenario A). OTS: tax on line 27, reported."""
    graph = evaluate_return(year=year, backend="graph", **AUDIT_CASE)
    ots = evaluate_return(year=year, backend="ots", **AUDIT_CASE)
    assert graph.state_adjusted_gross_income == 0
    assert graph.state_total_tax == 0
    assert ots.state_total_tax > 0
    assert "nj.nj_1040.line_28b.not_computed" in {
        record.id for record in ots.assumptions
    }
    assert "nj.nj_1040.line_28b.not_computed" not in {
        record.id for record in graph.assumptions
    }
