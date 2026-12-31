"""OTS New York: the Single and Married/Sep worksheets 10 and 11 (tenforty-s48h.94).

OTS NY IT-201 2021-2025 selects worksheet 10 on line 38 <= $5,000,000 where
IT-201-I says more than $5,000,000, after worksheet 9 has already taken every
line 38 up to $5,000,000. A Single or Married/Sep return with line 38 over
$5,000,000 and line 33 at most $25,000,000 reaches "AGI Case not handled" and
`exit(1)`, which ends the Python process with no traceback. Above $25,000,000 of
line 33, worksheet 11 multiplies by 0.0109 where IT-201-I prints 10.9%.
Upstream report 9.

tenforty refuses those returns before OTS runs its NY program. Every case runs
in a child interpreter, because an in-process test cannot survive or record a
process exit.

The line 39 figures are IT-201-I arithmetic recorded, with a blind check, in
docs/validation/derivations/ny-it201-worksheets-2021-2025.md.
"""

import json
import subprocess
import sys
from pathlib import Path

import pytest

# A child process runs only the cases it is given: a test whose child runs a
# 2024 or 2025 case needs the tests' OTS reference; the 2021 ones do not.
pytestmark = pytest.mark.requires_ots

REPO_ROOT = Path(__file__).resolve().parents[1]

YEARS = range(2021, 2026)
STATUSES = ("Single", "Married/Sep")
# Line 34 is the $8,000 standard deduction for both statuses and line 36 is 0,
# so line 38 is over $5,000,000 exactly when line 33 (federal AGI here) is over
# $5,008,000.
LAST_COMPUTED_AGI = 5_008_000
FIRST_REFUSED_AGI = LAST_COMPUTED_AGI + 1

_CHILD = """\
import json, sys, warnings
warnings.simplefilter("ignore")
import tenforty.core as core
from tenforty.models import UnsupportedInputError
from tests.fixtures.ots_reference import evaluate_return

request = json.loads(sys.stdin.read())
if request["lift_refusal"]:
    core._require_ots_ny_tax_worksheets = lambda *args, **kwargs: None
results = []
for case in request["cases"]:
    try:
        result = evaluate_return(state="NY", backend="ots", **case)
    except UnsupportedInputError as error:
        results.append({"refused": str(error)})
    else:
        results.append(
            {
                "taxable_income": result.state_taxable_income,
                "tax": result.state_total_tax,
            }
        )
    print(json.dumps(results[-1]), flush=True)
print("SURVIVED", flush=True)
"""


def _run_child(cases, *, lift_refusal=False):
    completed = subprocess.run(
        [sys.executable, "-c", _CHILD],
        cwd=REPO_ROOT,
        input=json.dumps({"cases": cases, "lift_refusal": lift_refusal}),
        capture_output=True,
        text=True,
        timeout=600,
    )
    lines = completed.stdout.splitlines()
    survived = completed.returncode == 0 and lines[-1:] == ["SURVIVED"]
    results = [json.loads(line) for line in lines if line.startswith("{")]
    return completed.returncode, survived, results


def _case(year, status, **income):
    return {"year": year, "filing_status": status, **income}


@pytest.mark.requires_ots_reference
def test_refused_returns_raise_and_the_process_survives():
    """Refused just above the boundary, computed at it, with wages or mixed income."""
    cases, expect_refused = [], []
    for year in YEARS:
        for status in STATUSES:
            cases.append(_case(year, status, w2_income=LAST_COMPUTED_AGI))
            expect_refused.append(False)
            cases.append(_case(year, status, w2_income=FIRST_REFUSED_AGI))
            expect_refused.append(True)
            cases.append(_case(year, status, w2_income=30_000_000))
            expect_refused.append(True)
    cases += [
        _case(2023, "Single", w2_income=4_000_000, long_term_capital_gains=1_008_000),
        _case(2023, "Single", w2_income=4_000_000, long_term_capital_gains=1_008_001),
        _case(2024, "Single", w2_income=FIRST_REFUSED_AGI, itemized_deductions=2e6),
        _case(2024, "Single", w2_income=FIRST_REFUSED_AGI, num_dependents=3),
        # Outside the defect: other statuses, and years before worksheet 10.
        _case(2024, "Head_of_House", w2_income=6_000_000),
        _case(2024, "Married/Joint", w2_income=30_000_000),
        _case(2020, "Single", w2_income=6_000_000),
    ]
    expect_refused += [False, True, True, True, False, False, False]

    returncode, survived, results = _run_child(cases)

    assert survived, f"child exited {returncode} after {len(results)} cases"
    assert len(results) == len(cases)
    for case, refused, result in zip(cases, expect_refused, results, strict=True):
        assert ("refused" in result) is refused, (case, result)
        if not refused:
            assert result["tax"] > 0, (case, result)


@pytest.mark.requires_ots_reference
def test_the_refusal_names_the_problem_and_follows_graph_scope():
    """The message says what OTS would do and names graph only where it is in scope."""
    from tenforty.graph_scope import graph_state_in_scope
    from tenforty.models import OTSState

    cases = [
        _case(2021, "Single", w2_income=FIRST_REFUSED_AGI),
        _case(2024, "Married/Sep", w2_income=FIRST_REFUSED_AGI),
        _case(2025, "Single", w2_income=30_000_000),
    ]
    _, survived, results = _run_child(cases)
    assert survived
    messages = [result["refused"] for result in results]

    assert "federal AGI 5,008,001.00" in messages[0]
    assert "line 38) is over $5,000,000" in messages[0]
    assert "end the whole Python process" in messages[0]
    assert "a tenth of the tax" in messages[2]
    for case, message in zip(cases, messages, strict=True):
        assert "tenforty-s48h.94" in message
        names_graph = "backend='graph' computes it" in message
        assert names_graph is graph_state_in_scope(OTSState.NY, case["year"]), message
        if case["year"] < 2024:
            assert "No other backend computes this return" in message


# IT-201-I (2024 and 2025), Single. Rate schedule (p. 33): over $5,000,000 but
# not over $25,000,000, $449,929 plus 10.3% of the excess.
# Worksheet 10 (p. 36), $5,100,000 of wages: line 33 = 5,100,000; line 38 =
# 5,092,000; line 3 = 449,929 + 0.103 x 92,000 = 459,405; line 4 recapture base
# 32,571; line 5 incremental benefit 32,500; lines 6-8: excess over $5,000,000
# capped at $50,000, divided by $50,000 = 1.0000; line 9 = 32,500; line 10 =
# 459,405 + 32,571 + 32,500 = 524,476.
# Worksheet 11 (p. 37), $30,000,000 of wages: line 38 = 29,992,000 x 10.9% =
# 3,269,128.
WORKSHEET_WITNESSES = [
    pytest.param(_case(2024, "Single", w2_income=5_100_000), 524_476, id="ws10-2024"),
    pytest.param(
        _case(2025, "Married/Sep", w2_income=5_100_000), 524_476, id="ws10-2025"
    ),
    pytest.param(
        _case(2025, "Single", w2_income=30_000_000), 3_269_128, id="ws11-2025"
    ),
]


# 2021 IT-201-I (worksheets pp. 52-56, rate schedule p. 51). Each case is a
# wage-only return, so line 33 is the wages and line 38 is line 33 less the
# standard deduction ($8,000 single, $16,050 joint, $11,200 head of household).
# "Computed" cases sit just outside a refused interval and must match the form;
# each figure is IT-201-I arithmetic, rounded to the cent here because OTS
# keeps cents where line 39 is whole dollars (so the bound is $0.50).
#   Joint 2,205,352: worksheet 4, line 1 >= $2,205,350, so line 11 = 9.65% x
#     2,189,302 = 211,267.64. (OTS's multiplier rounds 50,002/50,000 to 1.0000.)
#   Joint 5,050,000: worksheet 5, line 1 >= $5,050,000: 10.3% x 5,033,950 =
#     518,496.85.
#   Joint 5,049,998 and 5,049,999: worksheet 5 below its stop. Line 9 is
#     49,998 / 50,000 = 0.99996 and 49,999 / 50,000 = 0.99998, both 1.0000 to
#     four places, so line 11 = line 4 + 63,086 + (line 3 - line 4 - 63,086)
#     = line 3: 10.3% x 5,033,948 = 518,496.64 and 10.3% x 5,033,949 =
#     518,496.75. (OTS's wrong line 6 cancels the same way; at 5,049,997 line
#     9 is 0.9999 and OTS departs, so that one is refused.)
#   HoH 1,627,650: line 38 = 1,616,450, worksheet 13, line 1 >= $319,300:
#     6.85% x 1,616,450 = 110,726.83.
#   Single 1,127,548: worksheet 9, 49,998 / 50,000 rounds to 1.0000: 9.65% x
#     1,119,548 = 108,036.38.
#   Single 1,127,499: worksheet 9, line 3 = 9.65% x 1,119,499 = 108,031.65;
#     line 4 = 72,166 + 9.65% x 41,949 = 76,214.08; line 5 = 31,817.57; line 6
#     = 1,646; line 7 = 30,171.57; line 9 = 49,949 / 50,000 = 0.9990; line 10
#     = 30,141.40; line 11 = 76,214.08 + 1,646 + 30,141.40 = 108,001.48.
COMPUTED_2021 = [
    (_case(2021, "Married/Joint", w2_income=2_205_352), 211_267.64),
    (_case(2021, "Widow(er)", w2_income=5_050_000), 518_496.85),
    (_case(2021, "Married/Joint", w2_income=5_049_998), 518_496.64),
    (_case(2021, "Widow(er)", w2_income=5_049_999), 518_496.75),
    (_case(2021, "Head_of_House", w2_income=1_627_650), 110_726.83),
    (_case(2021, "Single", w2_income=1_127_548), 108_036.38),
    (_case(2021, "Married/Sep", w2_income=1_127_499), 108_001.48),
]
REFUSED_2021 = [
    _case(2021, "Married/Joint", w2_income=2_205_353),
    _case(2021, "Widow(er)", w2_income=5_049_997),
    _case(2021, "Head_of_House", w2_income=1_627_651),
    _case(2021, "Head_of_House", w2_income=30_000_000),
    _case(2021, "Single", w2_income=1_127_500),
    _case(2021, "Married/Sep", w2_income=1_127_547),
]


def test_2021_worksheet_intervals_end_where_ots_and_the_form_part():
    """Just outside each 2021 interval OTS matches IT-201-I; just inside, it is refused."""
    cases = [case for case, _ in COMPUTED_2021] + REFUSED_2021
    _, survived, results = _run_child(cases)
    assert survived
    for (case, line_39), result in zip(COMPUTED_2021, results, strict=False):
        assert "refused" not in result, (case, result)
        assert result["tax"] == pytest.approx(line_39, abs=0.5), case
    for case, result in zip(REFUSED_2021, results[len(COMPUTED_2021) :], strict=True):
        assert "No other backend computes this return" in result["refused"], case


@pytest.mark.requires_ots_reference
def test_cents_widen_the_refusal_by_the_rounding_ots_applies():
    """OTS rounds each imported federal line; cents can carry line 33 over."""
    cases = [
        _case(2024, "Single", w2_income=5_007_999.5, taxable_interest=0.5),
        _case(2024, "Single", w2_income=5_007_998),
    ]
    _, survived, results = _run_child(cases)
    assert survived
    assert "refused" in results[0]
    assert "refused" not in results[1]


# 2021 IT-201-I: joint $4,000,000 of wages, worksheet 4 with line 1 >= $2,205,350:
# 9.65% x 3,983,950 = 384,451.18. Head of household $2,000,000: worksheet 14
# with line 1 >= $1,666,450: 9.65% x 1,988,800 = 191,919.20.
WORKSHEET_WITNESSES += [
    pytest.param(
        _case(2021, "Married/Joint", w2_income=4_000_000), 384_451.18, id="ws4-2021"
    ),
    pytest.param(
        _case(2021, "Head_of_House", w2_income=2_000_000), 191_919.20, id="ws14-2021"
    ),
]


@pytest.mark.xfail(
    strict=True,
    reason=(
        "Upstream OTS NY_IT201 2021-2025: worksheet 10 is guarded by line 38 <= "
        "$5,000,000 and exits; worksheet 11 uses 0.0109; 2021 worksheets 4, 5 "
        "and 14-16 depart from IT-201-I. Report 9. When a case passes, retire "
        "its _NY_WORKSHEET_DEFECTS entry for the fixed years."
    ),
)
@pytest.mark.parametrize(("case", "line_39"), WORKSHEET_WITNESSES)
def test_ots_computes_worksheets_10_and_11_with_the_refusal_lifted(case, line_39):
    """Without the refusal, OTS gives the IT-201-I line 39 and the process survives."""
    returncode, survived, results = _run_child([case], lift_refusal=True)
    assert survived, f"OTS NY ended the process with status {returncode}"
    assert results[0]["tax"] == pytest.approx(line_39, abs=0.5)
