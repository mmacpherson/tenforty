"""Louisiana Form IT-540 line 10 against every cell of the 2024 tax table.

Expected amounts come only from the Louisiana Department of Revenue's table,
parsed by script into tests/fixtures/la_tax_table (the CSV header records the
source URL, SHA-256, pages and retrieval date). A cell is read at the first and
last whole dollar of its row. The column is steered by the explicit total
exemption dollars: $4,500 (Single, MFS) or $9,000 (MFJ, QSS, HoH) for the
first printed column, plus $1,000 for each further column.
"""

import csv
from pathlib import Path

import pytest

pytest.importorskip("tenforty.graphlib")

from tenforty import evaluate_returns

pytestmark = pytest.mark.requires_graph

TABLE = Path(__file__).parent / "fixtures" / "la_tax_table" / "la_tax_table_2024.csv"
STATUSES = {
    "single": ("Single", "Married/Sep"),
    "married_joint": ("Married/Joint", "Widow(er)"),
    "head_of_household": ("Head_of_House",),
}
FIRST_COLUMN = {
    "single": (1, 4_500),
    "married_joint": (2, 9_000),
    "head_of_household": (1, 9_000),
}


def _rows():
    lines = TABLE.read_text(encoding="utf-8").splitlines()
    return list(csv.DictReader(line for line in lines if not line.startswith("#")))


@pytest.mark.parametrize(
    "printed,filing_status",
    [(printed, status) for printed, all_ in STATUSES.items() for status in all_],
)
def test_every_printed_cell(printed, filing_status):
    """Each row prices every amount from its first through its last dollar."""
    first, base = FIRST_COLUMN[printed]
    cases = [
        (income, base + 1_000 * (int(row["exemptions"]) - first), int(row["tax"]))
        for row in _rows()
        if row["status"] == printed
        for income in (int(row["at_least"]), int(row["less_than"]) - 1)
    ]
    assert len(cases) > 1_000
    result = evaluate_returns(
        year=[2024] * len(cases),
        state=["LA"] * len(cases),
        filing_status=[filing_status] * len(cases),
        w2_income=[float(income) for income, _, _ in cases],
        dependent_exemptions=[float(total) for _, total, _ in cases],
        backend="graph",
        mode="zip",
        allow_unvalidated=True,
    )
    observed = result["state_total_tax"].to_list()
    wrong = [
        (case, got) for case, got in zip(cases, observed, strict=True) if got != case[2]
    ]
    assert not wrong, (len(wrong), wrong[:10])
