"""Schedule 8812 after Schedule R, and Massachusetts No Tax Status, from evidence.

Every row of ``fixtures/8812-schedule-r/cases.csv`` is an independent
derivation (see the evidence.md beside it); no expected value here comes from
tenforty. Part A rows are federal returns of 65-or-older filers with qualifying
children; Part B rows are Massachusetts Form 1 returns with pension, IRA,
unemployment and Social Security income.
"""

from __future__ import annotations

import csv
import hashlib
from pathlib import Path

import pytest

import tenforty
from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput

FIXTURE = Path(__file__).parent / "fixtures" / "8812-schedule-r" / "cases.csv"
LF_SHA256 = "0da0a8302259ed00fd78e7f372598667f8a44570b729e0011f03d1df32d940c1"
# Lines are exact (Schedule R lines 17 and 20 and what follows keep fractions
# of a cent); the tolerance only absorbs binary floating point.
TOLERANCE = 1e-6

ROWS = list(csv.DictReader(FIXTURE.open(newline="", encoding="utf-8")))
PART_A = [row for row in ROWS if row["part"] == "A"]
PART_B = [row for row in ROWS if row["part"] == "B"]

STATUS = {"S": "Single", "MFJ": "Married/Joint", "HOH": "Head_of_House"}

# Evidence column -> graph node. Several form lines are pure copies of another
# line, which the compiled graph folds into their source; those columns map to
# the source node (Form 1040 line 17 is Schedule 2 line 3, line 19 is Schedule
# 8812 line 14, line 20 is Schedule 3 line 8, line 23 is Schedule 2 line 21,
# line 28 is Schedule 8812 line 27; Schedule R line 12 is line 10, line 14 is
# Form 1040 line 11 and its worksheet line 1 is Form 1040 line 18; Schedule 3
# line 6d is Schedule R line 22; Credit Limit Worksheet A line 1 is Form 1040
# line 18, and with no other dependents (line 4 = 0) its lines 3 and 5 are
# Schedule 8812 line 13). The graph numbers Schedule 8812's lines from 11 on
# one below the form: its L11 is form line 12, L12 form line 13, L15 form line
# 16a, L18b form line 19 and L19 form line 20.
PART_A_NODES = {
    "F_1z": "us_1040_L1z_total_wages",
    "F_5b": "us_1040_L5b_pensions_taxable",
    "F_6a": "us_1040_L6a_social_security_gross",
    "F_6b": "us_1040_L6b_social_security_taxable",
    "F_11": "us_1040_L11_agi",
    "F_12": "us_1040_L12Final_deduction_amount",
    "S1A_37": "us_schedule_1a_L37_senior_deduction",
    "F_14": "us_1040_L14_total_deductions",
    "F_15": "us_1040_L15_taxable_income",
    "F_16": "us_1040_L16_tax",
    "F_17": "us_schedule_2_L3_part1_total",
    "F_18": "us_1040_L18_total_tax_before_credits",
    "SR_10": "us_schedule_r_L10_initial_amount",
    "SR_12": "us_schedule_r_L10_initial_amount",
    "SR_13a": "us_schedule_r_L13a_nontaxable_social_security",
    "SR_13b": "us_schedule_r_L13b_nontaxable_pensions",
    "SR_13c": "us_schedule_r_L13c_nontaxable_total",
    "SR_14": "us_1040_L11_agi",
    "SR_15": "us_schedule_r_L15_agi_threshold",
    "SR_16": "us_schedule_r_L16_agi_excess",
    "SR_17": "us_schedule_r_L17_half_agi_excess",
    "SR_18": "us_schedule_r_L18_reductions",
    "SR_19": "us_schedule_r_L19_reduced_amount",
    "SR_20": "us_schedule_r_L20_tentative_credit",
    "SR_CLW1": "us_1040_L18_total_tax_before_credits",
    "SR_CLW2": "us_schedule_r_CLW_L2",
    "SR_CLW3": "us_schedule_r_L21_credit_limit",
    "SR_21": "us_schedule_r_L21_credit_limit",
    "SR_22": "us_schedule_r_L22_elderly_disabled_credit",
    "S3_6d": "us_schedule_r_L22_elderly_disabled_credit",
    "S3_8": "us_schedule_3_L8_total_nonrefundable",
    "C_4": "us_form_8812_L1_num_qualifying_children",
    "C_5": "us_form_8812_L2_ctc_amount",
    "C_8": "us_form_8812_L5_total_credit_before_limit",
    "C_11": "us_form_8812_L10_credit_reduction",
    "C_12": "us_form_8812_L11_credit_after_phaseout",
    "CLWA_1": "us_1040_L18_total_tax_before_credits",
    "CLWA_2": "us_form_8812_CLWA_L2",
    "CLWA_3": "us_form_8812_L12_tax_liability",
    "CLWA_5": "us_form_8812_L12_tax_liability",
    "C_13": "us_form_8812_L12_tax_liability",
    "C_14": "us_form_8812_L14_ctc_odc",
    "C_16a": "us_form_8812_L15_excess_ctc",
    "C_16b": "us_form_8812_L16b_max_actc",
    "C_17": "us_form_8812_L17_actc_limit",
    "C_19": "us_form_8812_L18b_earned_income_excess",
    "C_20": "us_form_8812_L19_actc_earned_income_amount",
    "C_27": "us_form_8812_L27_additional_ctc",
    "F_19": "us_form_8812_L14_ctc_odc",
    "F_20": "us_schedule_3_L8_total_nonrefundable",
    "F_21": "us_1040_L21_total_credits",
    "F_22": "us_1040_L22_tax_after_credits",
    "F_23": "us_schedule_2_L21_total_other_taxes",
    "F_24": "us_1040_L24_total_tax",
    "F_28": "us_form_8812_L27_additional_ctc",
}
# Columns with no graph line: Schedule 8812 line 15 is a checkbox (2024) or
# reserved (2025); Credit Limit Worksheet A line 4 (the other-dependent part)
# has no line because no other dependent is an input here; line 18a (earned
# income) is folded into line 19's computation.
UNMAPPED_A = {"C_15", "CLWA_4", "C_18a"}

# Schedule 2 line 2 (excess advance premium tax credit repayment) is a graph
# input; with no AMT (line 1z 0) it makes line 3, and so Form 1040 line 17,
# exactly the evidence's given amount.
SCHEDULE_2_INPUT = "us_schedule_2_L2_excess_aptc"

PART_B_NODES = {
    "MA_3": "ma_1_L3_wages",
    "MA_4": "ma_1_L4_pensions",
    "MA_SchX_2": "ma_1_SchX_L2",
    "MA_SchX_7": "ma_1_L9_other_income",
    "MA_9": "ma_1_L9_other_income",
    "MA_10": "ma_1_L10_ma_total_income",
    "MA_11a": "ma_1_L11_contribution_deduction",
    "MA_16": "ma_1_L16_total",
    "MA_17": "ma_1_L17_ma_income_after_deductions",
    "MA_2a": "ma_1_L2a_personal_exemption",
    "MA_2c": "ma_1_L2c_age_65_exemption",
    "MA_18": "ma_1_L18_total_exemptions",
    "MA_19": "ma_1_L19_ma_taxable_income",
    "MA_21": "ma_1_L21_combined_income",
    "MA_22": "ma_1_L22_ma_base_tax",
    "ma_agi_for_nts": "ma_1_L27_ws7",
    "nts_threshold": "ma_1_NTS_Threshold",
    "LIC_3": "ma_1_L29_ws3",
    "LIC_4": "ma_1_L29_ws4",
    "MA_29": "ma_1_L29_limited_income_credit",
    "MA_32": "ma_1_TaxAfterLimitedIncomeCredit",
}


def test_fixture_bytes_are_the_evidence_with_lf_line_endings():
    """The fixture is the derivation's CSV, only CRLF -> LF (evidence.md)."""
    data = FIXTURE.read_bytes()
    assert b"\r" not in data
    assert hashlib.sha256(data).hexdigest() == LF_SHA256
    assert len(PART_A) == 137 and len(PART_B) == 60


def _amount(text: str) -> float:
    return float(text)


def _part_a_input(row: dict[str, str]) -> dict:
    box = row["SR_box"]
    pension = _amount(row["taxable_pension"])
    children = int(row["children"])
    return dict(
        year=int(row["year"]),
        filing_status=STATUS[row["status"]],
        filer_65_or_older=True,
        spouse_65_or_older=box == "3",
        w2_income=_amount(row["wages"]),
        pensions=pension,
        taxable_pensions=pension,
        social_security_benefits=_amount(row["social_security_benefits"]),
        num_dependents=children,
        num_ctc_dependents=children,
        eitc_eligible=False,
    )


def _compare(row, evaluator, nodes) -> list[str]:
    mismatches = []
    for column, node in nodes.items():
        text = row[column]
        if text in ("", "yes", "no"):
            continue
        observed = evaluator.eval(node)
        if abs(observed - float(text)) > TOLERANCE:
            mismatches.append(f"{column} ({node}): {observed} != {text}")
    return mismatches


@pytest.mark.requires_graph
@pytest.mark.parametrize("row", PART_A, ids=[row["id"] for row in PART_A])
def test_part_a_federal_lines_match_the_derivation(row):
    """Schedule R, Schedule 3, Schedule 8812 and Form 1040, line by line."""
    assert set(PART_A_NODES) | UNMAPPED_A >= {
        column
        for column in row
        if column.startswith(("F_", "SR_", "S3_", "C_", "CLWA_", "S1A_"))
        and column != "SR_box"
    }
    evaluator, _ = GraphBackend()._create_evaluator(
        TaxReturnInput(**_part_a_input(row))
    )
    given = _amount(row["sch2_line3_given"])
    if given:
        evaluator.set(SCHEDULE_2_INPUT, given)
    assert _compare(row, evaluator, PART_A_NODES) == []
    if row["CLWA_4"]:
        assert float(row["CLWA_4"]) == 0
    if not given:
        result = tenforty.evaluate_return(backend="graph", **_part_a_input(row))
        assert result.federal_total_tax == pytest.approx(
            float(row["F_24"]), abs=TOLERANCE
        )
        assert result.federal_child_tax_credit == pytest.approx(
            float(row["C_14"]), abs=TOLERANCE
        )


def _part_b_input(row: dict[str, str]) -> dict:
    pension = _amount(row["taxable_pension"])
    ira = _amount(row["ira_ma_taxable"])
    return dict(
        year=int(row["year"]),
        state="MA",
        filing_status=STATUS[row["status"]],
        filer_65_or_older=row["age65_count"] == "1",
        w2_income=_amount(row["wages"]),
        pensions=pension,
        taxable_pensions=pension,
        ira_distributions=ira,
        taxable_ira_distributions=ira,
        unemployment_compensation=_amount(row["unemployment"]),
        social_security_benefits=_amount(row["social_security"]),
        eitc_eligible=False,
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("row", PART_B, ids=[row["id"] for row in PART_B])
def test_part_b_massachusetts_lines_match_the_derivation(row):
    """Form 1 lines 3-32, Schedule X line 2 and the No Tax Status decision."""
    evaluator, _ = GraphBackend()._create_evaluator(
        TaxReturnInput(**_part_b_input(row))
    )
    mismatches = _compare(row, evaluator, PART_B_NODES)
    # Line 8a has no separate graph line: unemployment is the only "other
    # Schedule 1" income on these returns.
    if abs(evaluator.eval("ma_1_L5to8_other") - float(row["MA_8a"])) > TOLERANCE:
        mismatches.append(f"MA_8a: {evaluator.eval('ma_1_L5to8_other')}")
    # Line 11a before whole dollars: the derivation takes W-2 boxes 4 and 6
    # (6.2% and 1.45% of wages) each to the cent; the graph keeps the exact
    # products, so the two differ by at most a cent (half a cent per box). The
    # whole-dollar line 11a (MA_11a above) is compared exactly.
    if abs(evaluator.eval("ma_1_L11_fica") - float(row["MA_11a_fica"])) > 0.01:
        mismatches.append(f"MA_11a_fica: {evaluator.eval('ma_1_L11_fica')}")
    status = evaluator.eval("ma_1_L27_no_tax_status")
    if status != (1 if row["no_tax_status"] == "yes" else 0):
        mismatches.append(f"no_tax_status: {status}")
    # Line 28 is 0 under No Tax Status; the graph carries the computed tax on
    # L28 and applies No Tax Status in the tax after the credit.
    if row["no_tax_status"] == "no":
        observed = evaluator.eval("ma_1_L28_ma_total_tax")
        if abs(observed - float(row["MA_28"])) > TOLERANCE:
            mismatches.append(f"MA_28: {observed}")
    assert mismatches == []
    result = tenforty.evaluate_return(backend="graph", **_part_b_input(row))
    assert result.state_total_tax == pytest.approx(float(row["MA_32"]), abs=TOLERANCE)
