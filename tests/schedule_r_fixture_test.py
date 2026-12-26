"""Schedule R, the credit for the elderly (age route), 2024-2025.

Every expected value comes from tests/fixtures/schedule-r/, copied unchanged
from an independent derivation made from IRS publications only (no tenforty
code or output); its evidence.md names the sources and evidence kinds.

Lines checked per row: Schedule R lines 10, 12, 13a, 13b, 13c and 14-22, the
Credit Limit Worksheet (lines 1-3), and Form 1040 lines 6b, 11, 15, 16, 18, 21
and 22. Tolerance: half a cent (abs=0.005); the derivation keeps every line's
cents (lines 17 and 20 can end in a half cent or less) and nothing on Schedule
R requires whole dollars.

Excluded: the 2 E_disability rows (boxes 2 and 6, the under-65 disability
route, which tenforty does not compute: no input says a filer retired on
permanent and total disability). Three C rows give Schedule 2 line 3 or
Schedule 3 line 1 amounts that no public input carries; the test sets those
graph input lines directly.
"""

from __future__ import annotations

import csv
from pathlib import Path

import pytest

import tenforty
from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput

FIXTURES = Path(__file__).parent / "fixtures" / "schedule-r"
TOLERANCE = 0.005
STATUS = {
    "S": "Single",
    "MFJ1": "Married/Joint",
    "MFJ2": "Married/Joint",
    "MFJ": "Married/Joint",
    "MFSA": "Married/Sep",
    "HOH": "Head_of_House",
    "QSS": "Widow(er)",
}
CREDIT = "us_schedule_r_L22_elderly_disabled_credit"
LINE_NODES = {
    "SR_L10": "us_schedule_r_L10_initial_amount",
    "SR_L12": "us_schedule_r_L10_initial_amount",
    "SR_L13a": "us_schedule_r_L13a_nontaxable_social_security",
    "SR_L13b": "us_schedule_r_L13b_nontaxable_pensions",
    "SR_L13c": "us_schedule_r_L13c_nontaxable_total",
    "SR_L14": "us_1040_L11_agi",
    "SR_L15": "us_schedule_r_L15_agi_threshold",
    "SR_L16": "us_schedule_r_L16_agi_excess",
    "SR_L17": "us_schedule_r_L17_half_agi_excess",
    "SR_L18": "us_schedule_r_L18_reductions",
    "SR_L19": "us_schedule_r_L19_reduced_amount",
    "SR_L20": "us_schedule_r_L20_tentative_credit",
    "CLW_L1": "us_1040_L18_total_tax_before_credits",
    "CLW_L2": "us_schedule_r_CLW_L2",
    "CLW_L3": "us_schedule_r_L21_credit_limit",
    "SR_L21": "us_schedule_r_L21_credit_limit",
    "SR_L22": CREDIT,
    "credit": CREDIT,
    "S3_L6d": CREDIT,
    "F_L6b": "us_1040_L6b_social_security_taxable",
    "F_L11": "us_1040_L11_agi",
    "F_L15": "us_1040_L15_taxable_income",
    "F_L16": "us_1040_L16_tax",
    "F_L18": "us_1040_L18_total_tax_before_credits",
    "F_L21": "us_1040_L21_total_credits",
    "F_L22": "us_1040_L22_tax_after_credits",
}
EXCESS_APTC = "us_schedule_2_L2_excess_aptc"
FOREIGN_TAX_CREDIT = "us_schedule_3_L1_foreign_tax_credit"
LINE_13B = "us_schedule_r_L13b_nontaxable_pensions"


def _benefits_and_wages(status: str, agi: float, nontaxable: float):
    """Social Security and wages giving this AGI and nontaxable benefits.

    Social Security Benefits Worksheet (Form 1040 instructions): with
    provisional income (wages plus half the benefits) at or below the base
    amount, line 6b is 0 and every benefit dollar is nontaxable. Above it and
    up to the second threshold, line 6b is the smaller of half the benefits
    and half the excess; when half the excess is the larger, benefits of
    twice the nontaxable amount make half of them taxable and half not.
    """
    base, second = (25_000, 34_000) if status == "Single" else (32_000, 44_000)
    if agi + nontaxable / 2 <= base:
        return nontaxable, agi
    benefits = 2 * nontaxable
    wages = agi - nontaxable
    provisional = wages + benefits / 2
    assert provisional <= second and (provisional - base) / 2 >= benefits / 2
    return benefits, wages


def _read(name: str) -> list[dict[str, str]]:
    with (FIXTURES / name).open(newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle))


def _amount(text: str) -> float:
    return float(text) if text else 0.0


CASES = _read("cases.csv")
PUBLISHED = _read("published_examples.csv")
COMPUTED = [row for row in CASES if row["group"] != "E_disability"]
RAW_LINES = [
    row
    for row in COMPUTED
    if _amount(row["sch2_l3"]) > 0 or _amount(row["sch3_1_2_6l"]) > 0
]
PUBLIC = [row for row in COMPUTED if row not in RAW_LINES]


def _kwargs(row: dict[str, str]) -> dict:
    kwargs = dict(
        year=int(row["year"]),
        filing_status=STATUS[row["fs"]],
        social_security_benefits=_amount(row["ss_box5"]),
        filer_65_or_older=row["tp65"] == "yes",
        spouse_65_or_older=row["sp65"] == "yes",
    )
    if taxable := _amount(row["ira_taxable"]):
        kwargs.update(ira_distributions=taxable, taxable_ira_distributions=taxable)
    if taxable := _amount(row["pension_taxable"]):
        kwargs.update(pensions=taxable, taxable_pensions=taxable)
    if row["fs"] == "MFSA":
        kwargs["lived_with_spouse"] = False
    return kwargs


def _evaluator(row: dict[str, str]):
    evaluator, _ = GraphBackend()._create_evaluator(TaxReturnInput(**_kwargs(row)))
    if amount := _amount(row["sch2_l3"]):
        evaluator.set(EXCESS_APTC, amount)
    if amount := _amount(row["sch3_1_2_6l"]):
        evaluator.set(FOREIGN_TAX_CREDIT, amount)
    return evaluator


def _ids(rows: list[dict[str, str]]) -> list[str]:
    return [row["id"] for row in rows]


def test_fixture_is_the_derivation_as_given():
    """342 rows in the derivation's groups; 2 disability rows are excluded."""
    assert len(CASES) == 342
    assert len({row["id"] for row in CASES}) == len(CASES)
    assert len(COMPUTED) == 340
    assert {row["box"] for row in COMPUTED} == {"1", "3", "7", "8"}
    assert {row["box"] for row in CASES if row not in COMPUTED} == {"2", "6"}
    assert len(RAW_LINES) == 3
    assert all(
        not row["nontax_13b"] or _amount(row["nontax_13b"]) == 0 for row in CASES
    )
    assert len(PUBLISHED) == 56


@pytest.mark.requires_graph
@pytest.mark.parametrize("row", COMPUTED, ids=_ids(COMPUTED))
def test_graph_matches_every_line(row):
    """Every Schedule R, Credit Limit Worksheet and Form 1040 line of each row."""
    evaluator = _evaluator(row)
    expected = {
        line: float(row[line]) for line in LINE_NODES if row.get(line, "") != ""
    }
    observed = {line: evaluator.eval(LINE_NODES[line]) for line in expected}
    assert observed == pytest.approx(expected, abs=TOLERANCE), row["id"]
    assert evaluator.eval(CREDIT) == pytest.approx(
        _amount(row["credit"]), abs=TOLERANCE
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("row", PUBLIC, ids=_ids(PUBLIC))
def test_public_total_tax_takes_the_credit(row):
    """evaluate_return's total tax is Form 1040 line 22 (no other taxes here)."""
    result = tenforty.evaluate_return(**_kwargs(row), backend="graph")
    assert result.federal_adjusted_gross_income == pytest.approx(
        float(row["F_L11"]), abs=TOLERANCE
    )
    assert result.federal_total_tax == pytest.approx(float(row["F_L22"]), abs=TOLERANCE)


SIBLINGS = [row for row in CASES if row["group"] == "A_sibling_possible"]


@pytest.mark.requires_graph
def test_the_24_retirement_income_siblings_compute_a_zero_credit():
    """Compute a zero credit on the 24 retirement-income siblings.

    The returns the retirement-income derivation could not rule out by Table 1
    have tax 0, so the Credit Limit Worksheet stops: credit 0.
    """
    assert len(SIBLINGS) == 24
    for row in SIBLINGS:
        evaluator = _evaluator(row)
        assert evaluator.eval(CREDIT) == 0, row["id"]
        assert evaluator.eval("us_schedule_r_L20_tentative_credit") > 0, row["id"]


def _published_examples() -> dict[str, dict[str, float]]:
    examples: dict[str, dict[str, float]] = {}
    for row in PUBLISHED:
        examples.setdefault(row["example"], {})[row["line"]] = float(row["published"])
    return examples


PUBLISHED_EXAMPLES = _published_examples()
# Status and boxes whose lines 10 and 15 equal the example's: box 2 (Jesse)
# has box 1's amounts, box 5 (Riley and Parker) box 3's, box 7 is box 7.
_EXAMPLE_RETURNS = {
    "i1040sr-2024-Ex1-Jesse": ("Single", True, False),
    "i1040sr-2025-Ex1-Jesse": ("Single", True, False),
    "p524-2023-Ex1-Jesse": ("Single", True, False),
    "i1040sr-2024-Ex2-Riley-Parker": ("Married/Joint", True, True),
    "i1040sr-2025-Ex2-Riley-Parker": ("Married/Joint", True, True),
    "p524-2023-Ex2-Riley-Parker": ("Married/Joint", True, True),
    "p524-2023-5step-example": ("Married/Joint", True, False),
}
# The 2025 Example 1 prints lines 20 and 22 as $8 for 7.50; whole-dollar
# rounding admits half a dollar. Every other published line is whole dollars.
# Pub. 524's five-step example prints line 19 as "-0-" (zero or less: stop),
# where the other examples print the negative amount; it is checked as <= 0.
_ROUNDED = {("i1040sr-2025-Ex1-Jesse", "SR_L20"), ("i1040sr-2025-Ex1-Jesse", "SR_L22")}
# Each example's published AGI (no CSV row carries line 14), as the
# independent derivation records them (aqx-schedule-r derive.py, PUBLISHED):
# i1040sr 2024 pp.5-6 and 2025 p.5 Examples 1-2; Pub. 524 (2023) p.7-8.
_PUBLISHED_AGI = {
    "i1040sr-2024-Ex1-Jesse": 15_100,
    "i1040sr-2024-Ex2-Riley-Parker": 29_350,
    "i1040sr-2025-Ex1-Jesse": 16_000,
    "i1040sr-2025-Ex2-Riley-Parker": 40_000,
    "p524-2023-5step-example": 14_630,
    "p524-2023-Ex1-Jesse": 14_300,
    "p524-2023-Ex2-Riley-Parker": 27_850,
}


@pytest.mark.requires_graph
@pytest.mark.parametrize("example", sorted(PUBLISHED_EXAMPLES))
def test_schedule_r_arithmetic_reproduces_the_published_examples(example):
    """Synthetic age-route arithmetic checked at published checkpoints.

    The examples take the disability route (boxes 2 and 5) or are 2023 returns,
    neither of which tenforty computes. Each is a synthetic return with the
    same line 10 and line 15 (the age box with the same amounts), the
    example's published AGI, its line 13c as nontaxable Social Security
    (line 13a; line 13b has no input), and its Credit Limit Worksheet line 1
    as Schedule 2 tax (every modelled return here has regular tax 0). Of the
    56 published rows, the six line 11 rows are not computed (line 12 equals
    line 10 in every example, which the test asserts), line 13c and line 21
    are supplied and so only checkpoints, and the five-step example's line 19
    stop is checked by sign. The 2023 examples run on the 2024 graph:
    Schedule R's amounts did not change.
    """
    lines = PUBLISHED_EXAMPLES[example]
    status, filer_65, spouse_65 = _EXAMPLE_RETURNS[example]
    year = int(example.split("-")[1])
    graph_year = max(year, 2024)
    assert lines["SR_L12"] == lines.get("SR_L10", lines["SR_L12"])
    agi = _PUBLISHED_AGI[example]
    benefits, wages = _benefits_and_wages(status, agi, lines["SR_L13c"])
    evaluator, _ = GraphBackend()._create_evaluator(
        TaxReturnInput(
            year=graph_year,
            filing_status=status,
            filer_65_or_older=filer_65,
            spouse_65_or_older=spouse_65,
            w2_income=wages,
            social_security_benefits=benefits,
        )
    )
    assert evaluator.eval("us_1040_L11_agi") == pytest.approx(agi, abs=TOLERANCE)
    assert evaluator.eval(LINE_13B) == 0
    assert evaluator.eval("us_1040_L16_tax") == 0
    if "SR_L21" in lines:
        evaluator.set(EXCESS_APTC, lines["SR_L21"])
    for line, published in lines.items():
        if line in ("SR_L11",):
            continue
        observed = evaluator.eval(LINE_NODES[line])
        if line == "SR_L19" and published == 0:
            assert observed <= 0, (example, line)
            continue
        tolerance = 0.5 if (example, line) in _ROUNDED else TOLERANCE
        assert observed == pytest.approx(published, abs=tolerance), (example, line)
