"""Massachusetts Form 1: line 27 worksheet, mixed income and line 2 exemptions.

Expected values are an independent blind derivation by two open-weight models
from the official Form 1, instructions, Schedules B and D and M.G.L. c.62,
archived with sources, hashes and disagreements in
docs/validation/derivations/ma-2024-2025-worksheets.md (evidence kind:
independent derivation, 2026-12-16). Only figures both models agree on are
used. The figures are the same in 2024 and 2025.
"""

import pytest

from tenforty import evaluate_return
from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput

pytestmark = pytest.mark.requires_graph

NODES = {
    "L2b": "ma_1_L2b_dependent_exemptions",
    "L2g": "ma_1_L18_total_exemptions",
    "L10": "ma_1_L10_ma_total_income",
    "L20": "ma_1_L20_interest_dividend_income",
    "B35": "ma_1_SchB_L35",
    "D19": "ma_1_SchD_L19",
    "D21": "ma_1_L24_long_term_gains",
    "L23": "ma_1_L23a_tax",
    "L24": "ma_1_L24_tax",
    "WS7": "ma_1_L27_ws7",
    "L27": "ma_1_L27_no_tax_status",
    "L28": "ma_1_L28_ma_total_tax",
}

SCENARIOS = {
    "S1": (
        {"filing_status": "Single", "w2_income": 7_500, "ordinary_dividends": 100},
        {"L2b": 0, "L2g": 4_400, "L10": 7_500, "L20": 100, "B35": 100, "D19": 0}
        | {"D21": 0, "L23": 0, "L24": 0, "WS7": 7_600, "L27": 1, "L28": 0},
    ),
    "S2": (
        {
            "filing_status": "Single",
            "w2_income": 6_000,
            "taxable_interest": 1_500,
            "short_term_capital_gains": 400,
        },
        {"L2b": 0, "L2g": 4_400, "L10": 6_000, "L20": 1_500, "B35": 1_900, "D19": 0}
        | {"D21": 0, "L23": 34, "L24": 0, "WS7": 7_900, "L27": 1, "L28": 0},
    ),
    "S3": (
        {
            "filing_status": "Single",
            "w2_income": 7_000,
            "long_term_capital_gains": 1_500,
        },
        {"L2b": 0, "L2g": 4_400, "L10": 7_000, "L20": 0, "B35": 0, "D19": 1_500}
        | {"D21": 1_500, "L23": 0, "L24": 75, "WS7": 8_500, "L27": 0},
    ),
    "S4": (
        {
            "filing_status": "Married/Joint",
            "num_dependents": 2,
            "w2_income": 18_000,
            "taxable_interest": 500,
        },
        {"L2b": 2_000, "L2g": 10_800, "L10": 18_000, "L20": 500, "B35": 500}
        | {"D19": 0, "D21": 0, "L23": 0, "L24": 0, "WS7": 18_500, "L27": 0},
    ),
    "S6": (
        {
            "filing_status": "Married/Joint",
            "num_dependents": 3,
            "filer_65_or_older": True,
            "spouse_65_or_older": True,
            "w2_income": 60_000,
        },
        {"L2b": 3_000},
    ),
    "S8": (
        {
            "filing_status": "Single",
            "w2_income": 5_000,
            "taxable_interest": 2_500,
            "short_term_capital_gains": -3_000,
            "long_term_capital_gains": 1_000,
        },
        {"L2b": 0, "L2g": 4_400, "L10": 5_000, "L20": 500, "B35": 500, "D19": 0}
        | {"D21": 0, "L23": 0, "L24": 0, "WS7": 5_500, "L27": 1, "L28": 0},
    ),
    "S9": (
        {
            "filing_status": "Single",
            "w2_income": 3_000,
            "taxable_interest": 6_000,
            "long_term_capital_gains": 2_000,
        },
        {"L2b": 0, "L2g": 4_400, "L10": 3_000, "B35": 6_000, "D19": 2_000}
        | {"D21": 2_000, "L23": 0, "L24": 100, "WS7": 11_000, "L27": 0},
    ),
    "S10": (
        {
            "filing_status": "Head_of_House",
            "num_dependents": 2,
            "w2_income": 20_000,
            "ordinary_dividends": 300,
            "short_term_capital_gains": 250,
        },
        {"L2b": 2_000, "L2g": 8_800, "L10": 20_000, "L20": 300, "B35": 550}
        | {"D19": 0, "D21": 0, "L23": 21, "L24": 0, "WS7": 20_550, "L27": 0},
    ),
}


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("scenario", sorted(SCENARIOS))
def test_lines_match_the_independent_derivation(year, scenario):
    """Every agreed line of the scenario, on the graph runtime."""
    inputs, expected = SCENARIOS[scenario]
    tax_input = TaxReturnInput(year=year, state="MA", **inputs)
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    actual = {line: runtime.eval(NODES[line]) for line in expected}
    assert actual == expected


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("scenario", ["S1", "S2", "S8"])
def test_no_tax_status_reaches_the_public_result(year, scenario):
    """A qualifying mixed-income return owes no Massachusetts tax (line 28)."""
    inputs, expected = SCENARIOS[scenario]
    result = evaluate_return(
        year=year, state="MA", backend="graph", allow_unvalidated=True, **inputs
    )
    assert result.state_total_tax == 0
    assert result.state_adjusted_gross_income == expected["WS7"]
