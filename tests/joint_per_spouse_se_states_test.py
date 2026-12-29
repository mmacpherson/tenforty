"""PA-40 line 4 and MA Form 1 line 11 on a joint return split by spouse.

The fixture rows are independent derivations from the PA-40 and MA Form 1
instructions; see tests/fixtures/joint-per-spouse-se-states/evidence.md.
"""

import csv
import hashlib
from pathlib import Path

import pytest

from tenforty import evaluate_return
from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput

pytestmark = pytest.mark.requires_graph

FIXTURE = (
    Path(__file__).parent / "fixtures" / "joint-per-spouse-se-states" / "cases.csv"
)
# The LF-normalised digest; evidence.md gives the delivered (CRLF) one too.
FIXTURE_SHA256 = "faa14288e20abb417a94dc38478ec9db1f65c042a22bccfff37a313cdd908884"
ROWS = list(csv.DictReader(FIXTURE.open(newline="")))
PA_ROWS = [row for row in ROWS if row["section"] == "PA"]
MA_ROWS = [row for row in ROWS if row["section"] == "MA"]

# Every figure compared is a whole-dollar form entry, and the graph evaluates
# exactly, so the only gap is binary64: far under a cent at these magnitudes.
TOLERANCE = 1e-8


def _graph(state: str, row: dict, **extra) -> tuple[object, dict]:
    inputs = dict(
        year=int(row["year"]),
        filing_status="Married/Joint",
        state=state,
        eitc_eligible=False,
        filer_self_employment_income=float(row["filer_profit"]),
        spouse_self_employment_income=float(row["spouse_profit"]),
        **extra,
    )
    evaluator, _ = GraphBackend()._create_evaluator(TaxReturnInput(**inputs))
    return evaluator, inputs


def test_fixture_is_the_delivered_evidence():
    """The LF-normalised fixture bytes are the evidence's cases.csv."""
    data = FIXTURE.read_bytes().replace(b"\r\n", b"\n")
    assert hashlib.sha256(data).hexdigest() == FIXTURE_SHA256
    assert len(PA_ROWS) == 22
    assert len(MA_ROWS) == 32


@pytest.mark.parametrize("row", PA_ROWS, ids=[row["id"] for row in PA_ROWS])
def test_pa_line_4_line_9_and_tax(row):
    """PA-40 instructions p.15 rules 1-3, line 9 (p.20) and line 12 (p.21).

    The two SETTLED_ROUNDING_POINT_NOTED rows (p10) give 100,001 by rounding
    each spouse's PA Schedule C to whole dollars before adding; the graph
    follows that per-schedule reading, the evidence's primary value, not the
    round-on-total alternative (100,000).
    """
    evaluator, inputs = _graph("PA", row)
    line_4 = float(row["pa40_line4"])
    assert evaluator.eval("pa_40_L4Net_business_income_line") == pytest.approx(
        line_4, abs=TOLERANCE
    )
    assert (row["pa40_line4_loss_oval"] == "yes") is (line_4 < 0)
    assert evaluator.eval("pa_40_L9_total_pa_taxable_income") == pytest.approx(
        float(row["pa40_line9_total_pa_taxable_income"]), abs=TOLERANCE
    )
    assert evaluator.eval("pa_40_L11_adjusted_pa_taxable_income") == pytest.approx(
        float(row["pa40_line11"]), abs=TOLERANCE
    )
    assert evaluator.eval("pa_40_L12_pa_tax_liability") == pytest.approx(
        float(row["pa40_line12_tax"]), abs=TOLERANCE
    )
    result = evaluate_return(**inputs)
    assert result.state_taxable_income == pytest.approx(
        float(row["pa40_line11"]), abs=TOLERANCE
    )
    # state_total_tax is after Tax Forgiveness (Schedule SP), which the
    # evidence does not compute, so it is bounded by line 12, not equal to it.
    assert result.state_total_tax <= float(row["pa40_line12_tax"]) + TOLERANCE


@pytest.mark.parametrize("row", MA_ROWS, ids=[row["id"] for row in MA_ROWS])
def test_ma_lines_11a_11b_and_total(row):
    """MA Form 1 instructions, line 11: each spouse's own, $2,000 each.

    The six ALTERNATIVES_PERMITTED rows (m03, m10, m12) allow rounding the
    components before adding, or a federal Schedule SE rounded to whole
    dollars. The graph adds each spouse's withholding and unrounded Schedule
    SE line 12 to the penny and rounds the line once, the evidence's primary
    method, so it is held to the primary values.
    """
    filer_wages = float(row["filer_wages"])
    spouse_wages = float(row["spouse_wages"])
    evaluator, _ = _graph(
        "MA",
        row,
        w2_income=filer_wages + spouse_wages,
        filer_social_security_wages=filer_wages,
        spouse_social_security_wages=spouse_wages,
    )
    for node, column in (
        ("ma_1_L11a_contribution_deduction_filer", "ma_line11a"),
        ("ma_1_L11b_contribution_deduction_spouse", "ma_line11b"),
        ("ma_1_L11_contribution_deduction", "ma_line11_total"),
    ):
        assert evaluator.eval(node) == pytest.approx(float(row[column]), abs=TOLERANCE)
