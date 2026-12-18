"""Massachusetts Form 1 line 29, the Limited Income Credit, 2024 and 2025.

Evidence kind: independent derivation. Two open-weight models worked blind
from the official 2024 and 2025 Form 1 and instructions (the 2024 copy with a
readable tax table, SHA-256 b276bb18...) and agreed on every figure (874 of
874): cold-derive run cold-ma-ma-lic-20261216T214932Z,
DeepSeek-V4.1-Flash-1017 and GLM-5.3-Flash. Each figure was also checked by
hand against the line 29 worksheet (2024 instructions printed pp.13-14, 2025
pp.14-15). See docs/validation/derivations/ma-2024-2025-worksheets.md. The
figures are the same in both years.

Worksheet: line 1 is line 7 of the line 27 AGI worksheet; line 2 the No Tax
Status threshold; line 3 = line 1 - line 2; line 4 = line 28 less lines 25
and 26; line 5 = 10% of line 3; the credit is line 4 - line 5, or 0. Single,
head of household and joint only, up to $14,000 / $25,200 / $28,700 of line 7
(the last two plus $1,750 per dependent), inclusive.
"""

import pytest

from tenforty import evaluate_return
from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput

pytestmark = pytest.mark.requires_graph

STATUS = {
    "S": "Single",
    "H": "Head_of_House",
    "J": "Married/Joint",
    "M": "Married/Sep",
}

# id: (status, dependents, wages, interest, short-term gain) ->
# (worksheet line 7, line 28, worksheet line 3, worksheet line 5, line 29,
#  line 28 less line 29)
CASES = {
    "L1": (("S", 0, 8_001, 0, 0), (8_001, 149, 1, 0, 149, 0)),
    "L2": (("S", 0, 11_000, 0, 0), (11_000, 289, 3_000, 300, 0, 289)),
    "L3": (("S", 0, 14_000, 0, 0), (14_000, 426, 6_000, 600, 0, 426)),
    "L4": (("S", 0, 14_001, 0, 0), (14_001, 426, 6_001, 600, 0, 426)),
    "L5": (("H", 0, 14_401, 0, 0), (14_401, 324, 1, 0, 324, 0)),
    "L6": (("H", 0, 19_800, 0, 0), (19_800, 574, 5_400, 540, 34, 540)),
    "L7": (("H", 0, 25_200, 0, 0), (25_200, 824, 10_800, 1_080, 0, 824)),
    "L8": (("H", 0, 25_201, 0, 0), (25_201, 824, 10_801, 1_080, 0, 824)),
    "L9": (("H", 2, 16_401, 0, 0), (16_401, 316, 1, 0, 316, 0)),
    "L10": (("H", 2, 22_550, 0, 0), (22_550, 601, 6_150, 615, 0, 601)),
    "L11": (("H", 2, 28_700, 0, 0), (28_700, 894, 12_300, 1_230, 0, 894)),
    "L12": (("H", 2, 28_701, 0, 0), (28_701, 896, 12_301, 1_230, 0, 896)),
    "L13": (("J", 0, 16_401, 0, 0), (16_401, 316, 1, 0, 316, 0)),
    "L14": (("J", 0, 22_550, 0, 0), (22_550, 601, 6_150, 615, 0, 601)),
    "L15": (("J", 0, 28_700, 0, 0), (28_700, 894, 12_300, 1_230, 0, 894)),
    "L16": (("J", 0, 28_701, 0, 0), (28_701, 896, 12_301, 1_230, 0, 896)),
    "L17": (("J", 2, 18_401, 0, 0), (18_401, 309, 1, 0, 309, 0)),
    "L18": (("J", 2, 25_300, 0, 0), (25_300, 629, 6_900, 690, 0, 629)),
    "L19": (("J", 2, 32_200, 0, 0), (32_200, 969, 13_800, 1_380, 0, 969)),
    "L20": (("J", 2, 32_201, 0, 0), (32_201, 971, 13_801, 1_380, 0, 971)),
    "L21": (("S", 0, 9_000, 1_000, 0), (10_000, 246, 2_000, 200, 46, 200)),
    "L22": (("H", 2, 20_000, 0, 3_000), (23_000, 739, 6_600, 660, 79, 660)),
}


def _inputs(year, status, dependents, wages, interest, gain):
    return dict(
        year=year,
        state="MA",
        filing_status=STATUS[status],
        num_dependents=dependents,
        w2_income=wages,
        taxable_interest=interest,
        short_term_capital_gains=gain,
    )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("case", sorted(CASES, key=lambda case: int(case[1:])))
def test_worksheet_matches_the_independent_derivation(year, case):
    """Every agreed worksheet line, and the public total after the credit."""
    facts, expected = CASES[case]
    inputs = _inputs(year, *facts)
    runtime, _ = GraphBackend()._create_evaluator(TaxReturnInput(**inputs))
    actual = tuple(
        runtime.eval(node)
        for node in (
            "ma_1_L27_ws7",
            "ma_1_L28_ma_total_tax",
            "ma_1_L29_ws3",
            "ma_1_L29_ws5",
            "ma_1_L29_limited_income_credit",
            "ma_1_TaxAfterLimitedIncomeCredit",
        )
    )
    assert runtime.eval("ma_1_L27_no_tax_status") == 0
    assert actual == expected
    result = evaluate_return(**inputs, backend="graph")
    assert result.state_total_tax == expected[5]


@pytest.mark.parametrize("year", [2024, 2025])
def test_married_filing_separately_gets_no_credit(year):
    """L23 of the derivation: MFS, wages 10,000; line 28 241, no credit."""
    inputs = _inputs(year, "M", 0, 10_000, 0, 0)
    runtime, _ = GraphBackend()._create_evaluator(TaxReturnInput(**inputs))
    assert runtime.eval("ma_1_L28_ma_total_tax") == 241
    assert runtime.eval("ma_1_L29_limited_income_credit") == 0
    assert evaluate_return(**inputs, backend="graph").state_total_tax == 241


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("gain", "line_7", "credit", "owed"),
    [(8_000, 14_000, 136, 600), (8_001, 14_001, 0, 736)],
)
def test_upper_limit_binds_when_the_worksheet_would_still_credit(
    year, gain, line_7, credit, owed
):
    """Rule-derived (not from the blind run): the limit is a separate test.

    Single, wages 6,000 and a short-term gain: line 11 459, line 21
    6,000 - 459 - 4,400 = 1,141, table row (1,100, 1,150] = $56; line 23
    8.5% of 8,000 = $680 (8,001: 680.085 -> $680); line 28 $736. At line 7
    $14,000 the worksheet gives 736 - 10% x 6,000 = $136. At $14,001 the
    return is over the Single limit, so no credit, though the worksheet
    arithmetic alone would give $136.
    """
    inputs = _inputs(year, "S", 0, 6_000, 0, gain)
    runtime, _ = GraphBackend()._create_evaluator(TaxReturnInput(**inputs))
    assert runtime.eval("ma_1_L27_ws7") == line_7
    assert runtime.eval("ma_1_L28_ma_total_tax") == 736
    assert runtime.eval("ma_1_L29_limited_income_credit") == credit
    assert evaluate_return(**inputs, backend="graph").state_total_tax == owed
