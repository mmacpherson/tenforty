"""Collectibles (28%) and unrecaptured section 1250 (25%) gain, against independent derivations.

Every expected value comes from tests/fixtures/special-rate-gains/cases.csv,
copied unchanged (line endings aside) from an independent derivation made
from IRS forms and instructions only; tests/fixtures/special-rate-gains/
evidence.md names the sources, the evidence kinds and the rows.

Graph, 2024-2025: every row (208), at the result fields (taxable income,
regular tax, AMT, net investment income tax, Additional Medicare Tax, total
tax) and at every Schedule D Tax Worksheet, Qualified Dividends and Capital
Gain Tax Worksheet, Schedule D and Form 6251 line the graph exposes. The 36
positive-AMT rows take their Form 6251 line 2i incentive stock option spread
through the public ``incentive_stock_option_gains`` input.

OTS: 2018-2023 on the public route and 2024-2025 through the tests' reference
entry. OTS refuses every row with a special-rate amount; the refusal is
checked, the control rows are compared, and each OTS defect is witnessed by a
strict expected failure that bypasses the refusal (docs/upstream-ots-reports.md
report 30).

Tolerance: the derivation keeps cents. Tax Table rows and the thresholds are
whole dollars and every other step is an exact product of cents and a
published rate, except that the net investment income tax and Additional
Medicare Tax were rounded half up to cents where the product had a third
decimal (README "Rounding"). So every figure is compared within half a cent
(abs=0.005, plus 1e-9 for binary floating point), the most that rounding can
move a value; nothing in the tolerance comes from an observed mismatch.
"""

from __future__ import annotations

import csv
from pathlib import Path

import pytest

import tenforty
from tenforty.models import TaxReturnInput, UnsupportedInputError
from tests.fixtures import ots_reference

CASES_PATH = Path(__file__).parent / "fixtures" / "special-rate-gains" / "cases.csv"
TOLERANCE = 0.005 + 1e-9

STATUS = {
    "Single": "Single",
    "Married filing jointly": "Married/Joint",
    "Married filing separately": "Married/Sep",
    "Head of household": "Head_of_House",
}


def _cases() -> list[dict[str, str]]:
    with CASES_PATH.open(newline="", encoding="utf-8") as handle:
        return list(csv.DictReader(handle))


CASES = _cases()


def _amount(row: dict[str, str], column: str) -> float:
    return float(row[column] or 0)


def _kwargs(row: dict[str, str]) -> dict:
    return dict(
        year=int(row["year"]),
        filing_status=STATUS[row["filing_status"]],
        w2_income=_amount(row, "wages"),
        qualified_dividends=_amount(row, "qualified_dividends"),
        ordinary_dividends=_amount(row, "ordinary_dividends"),
        long_term_capital_gains=_amount(row, "lt_gain_total"),
        collectibles_gain=_amount(row, "collectibles_gain"),
        unrecaptured_section_1250_gain=_amount(row, "unrecaptured_1250_gain"),
        incentive_stock_option_gains=_amount(row, "iso_preference_f6251_2i"),
    )


def _ids(rows: list[dict[str, str]]) -> list[str]:
    return [row["case_id"] for row in rows]


def _special(row: dict[str, str]) -> bool:
    return (
        _amount(row, "collectibles_gain") + _amount(row, "unrecaptured_1250_gain") > 0
    )


def _results(result: tenforty.InterpretedTaxReturn) -> dict[str, float]:
    return {
        "taxable_income": result.federal_taxable_income,
        "regular_tax": result.federal_income_tax - result.federal_amt,
        "amt": result.federal_amt,
        "niit": result.federal_niit,
        "addl_medicare": result.federal_additional_medicare_tax,
        "total_tax": result.federal_total_tax,
    }


def _expected_results(row: dict[str, str]) -> dict[str, float]:
    return {
        "taxable_income": _amount(row, "f1040_taxable_income"),
        "regular_tax": _amount(row, "regular_tax"),
        "amt": _amount(row, "amt"),
        "niit": _amount(row, "niit"),
        "addl_medicare": _amount(row, "addl_medicare"),
        "total_tax": _amount(row, "total_tax"),
    }


def test_fixture_is_the_derivation_as_given():
    """496 rows: 48 per year for 2018-2023 and 104 per year for 2024-2025."""
    counts = dict.fromkeys(range(2018, 2026), 0)
    for row in CASES:
        counts[int(row["year"])] += 1
    assert counts == {
        **dict.fromkeys(range(2018, 2024), 48),
        **dict.fromkeys((2024, 2025), 104),
    }
    assert len({row["case_id"] for row in CASES}) == len(CASES)
    assert sum(float(row["amt"]) > 0 for row in CASES) == 34
    assert sum(row["group"].startswith("g_amt") for row in CASES) == 36


GRAPH_ROWS = [row for row in CASES if int(row["year"]) >= 2024]
OTS_PUBLIC_ROWS = [row for row in CASES if int(row["year"]) < 2024]


# --- Graph ---------------------------------------------------------------


@pytest.mark.requires_graph
@pytest.mark.parametrize("row", GRAPH_ROWS, ids=_ids(GRAPH_ROWS))
def test_graph_matches_the_derivation(row):
    """The graph reproduces each 2024-2025 return's taxes."""
    result = tenforty.evaluate_return(**_kwargs(row), backend="graph")
    assert _results(result) == pytest.approx(_expected_results(row), abs=TOLERANCE), (
        row["case_id"]
    )


def _evaluator(row: dict[str, str]):
    from tenforty.backends.graph import GraphBackend

    evaluator, _graph = GraphBackend()._create_evaluator(TaxReturnInput(**_kwargs(row)))
    return evaluator


# Schedule D Tax Worksheet lines (2019-2025 numbering) the graph exposes as
# their own nodes. Line 1 is Form 1040 line 15, lines 2 and 6 are line 3a
# (no Form 4952 input, so lines 3, 4, 5 and 8 are zero and have no node),
# and line 46 is the tax on line 1, the QDCG worksheet's line 24 node.
_SDTW_NODES = {
    1: "us_1040_L15_taxable_income",
    2: "us_1040_L3a_qualified_dividends",
    6: "us_1040_L3a_qualified_dividends",
    46: "us_1040_qcgws_24",
    **{line: f"us_1040_sdtw_{line}" for line in (7, *range(9, 46), 47)},
}
# A skipped line is blank in the derivation and zero in the graph, except
# the line 26 threshold, which the graph keeps as a constant.
_SDTW_CONSTANT_WHEN_SKIPPED = {26}
_SDTW_ZERO_INPUT_LINES = (3, 4, 5, 8)

# Qualified Dividends and Capital Gain Tax Worksheet (2020-2025 numbering)
# lines with a node of the same meaning.
_QDCGTW_NODES = {
    1: "us_1040_L15_taxable_income",
    2: "us_1040_L3a_qualified_dividends",
    **{
        line: f"us_1040_qcgws_{line}"
        for line in (3, 4, 5, 6, 9, 10, 12, 13, 16, 17, 18, 20, 21, 22, 23, 24, 25)
    },
}

# Form 6251 lines with a node; line 10 is Form 1040 line 16. Part III for a
# Schedule D Tax Worksheet return is P3sd_15-40; line 12 is line 6, lines 13,
# 20 and 27 are worksheet lines 13, 14 and 21, line 14 is Schedule D line 19
# and line 26 is line 21.
_F6251_NODES = {
    4: "us_form_6251_L4_amti",
    5: "us_form_6251_L5_amt_exemption",
    6: "us_form_6251_L6_amt_taxable",
    7: "us_form_6251_L7_tentative_min_tax_before_cg",
    9: "us_form_6251_L9_tentative_min_tax",
    10: "us_1040_L16_tax",
    11: "us_form_6251_L11_amt",
}
_F6251_PART_III_NODES = {
    12: "us_form_6251_L6_amt_taxable",
    13: "us_1040_sdtw_13",
    14: "us_schedule_d_L19_unrecaptured_section_1250_gain",
    20: "us_1040_sdtw_14",
    26: "us_form_6251_P3sd_21",
    27: "us_1040_sdtw_21",
    **{
        line: f"us_form_6251_P3sd_{line}"
        for line in (15, 16, 17, 18, 19, 21, 22, 23, 24, 25, 28, *range(29, 41))
    },
}

_SCHEDULE_D_NODES = {
    "schd_line15": "us_schedule_d_L15_net_long_term",
    "schd_line16": "us_schedule_d_L16_net_capital_gain_loss",
    "schd_line18": "us_schedule_d_L18_collectibles_28_rate_gain",
    "schd_line19": "us_schedule_d_L19_unrecaptured_section_1250_gain",
}


def _line_pairs(row: dict[str, str]) -> tuple[dict[str, float], dict[str, float]]:
    evaluator = _evaluator(row)
    observed: dict[str, float] = {}
    expected: dict[str, float] = {}

    def compare(label: str, node: str, value: float) -> None:
        observed[label] = evaluator.eval(node)
        expected[label] = value

    for column, node in _SCHEDULE_D_NODES.items():
        compare(column, node, _amount(row, column))
    if row["worksheet_used"] == "Schedule D Tax Worksheet":
        assert evaluator.eval("us_1040_UsesScheduleDTaxWorksheet") == 1
        for line in _SDTW_ZERO_INPUT_LINES:
            assert _amount(row, f"sdtw_{line}") == 0
        for line, node in _SDTW_NODES.items():
            raw = row[f"sdtw_{line}"]
            if raw == "" and line in _SDTW_CONSTANT_WHEN_SKIPPED:
                continue
            compare(f"sdtw_{line}", node, float(raw or 0))
        for line, node in _F6251_PART_III_NODES.items():
            if row[f"f6251_{line}"] != "":
                compare(f"f6251_{line}", node, _amount(row, f"f6251_{line}"))
    else:
        assert evaluator.eval("us_1040_UsesScheduleDTaxWorksheet") == 0
        for line, node in _QDCGTW_NODES.items():
            compare(f"qdcgtw_{line}", node, _amount(row, f"qdcgtw_{line}"))
        compare(
            "f6251_40",
            "us_form_6251_L7_tentative_min_tax_before_cg",
            _amount(row, "f6251_40"),
        )
    for line, node in _F6251_NODES.items():
        compare(f"f6251_{line}", node, _amount(row, f"f6251_{line}"))
    compare(
        "tentative_minimum_tax",
        "us_form_6251_L9_tentative_min_tax",
        _amount(row, "f6251_9"),
    )
    compare("regular_tax", "us_1040_L16_tax", _amount(row, "regular_tax"))
    return observed, expected


@pytest.mark.requires_graph
@pytest.mark.parametrize("row", GRAPH_ROWS, ids=_ids(GRAPH_ROWS))
def test_graph_worksheet_lines_match_the_derivation(row):
    """Every worksheet, Schedule D and Form 6251 line the graph exposes, to the cent."""
    observed, expected = _line_pairs(row)
    assert observed == pytest.approx(expected, abs=TOLERANCE), row["case_id"]


STRADDLES = [row for row in GRAPH_ROWS if row["group"].startswith("g_amt_straddle")]


@pytest.mark.requires_graph
def test_graph_straddles_the_amt_threshold():
    """Each just-zero / just-positive pair: line 7 - line 10 crosses zero by cents."""
    assert len(STRADDLES) == 4
    for row in STRADDLES:
        result = tenforty.evaluate_return(**_kwargs(row), backend="graph")
        evaluator = _evaluator(row)
        margin = evaluator.eval(
            "us_form_6251_L7_tentative_min_tax_before_cg"
        ) - evaluator.eval("us_1040_L16_tax")
        assert margin == pytest.approx(
            float(row["f6251_line7_minus_line10"]), abs=TOLERANCE
        ), row["case_id"]
        if row["level"].startswith("just_zero"):
            assert margin < 0
            assert result.federal_amt == 0
        else:
            assert margin > 0
            assert result.federal_amt == pytest.approx(float(row["amt"]), abs=TOLERANCE)
            assert result.federal_amt > 0


@pytest.mark.requires_graph
def test_graph_batch_matches_the_derivation():
    """evaluate_returns zips the rows and gives each its figures and inputs."""
    names = list(_kwargs(GRAPH_ROWS[0]))
    frame = tenforty.evaluate_returns(
        **{name: [_kwargs(row)[name] for row in GRAPH_ROWS] for name in names},
        mode="zip",
        backend="graph",
    )
    assert frame["collectibles_gain"].to_list() == [
        _amount(row, "collectibles_gain") for row in GRAPH_ROWS
    ]
    assert frame["unrecaptured_section_1250_gain"].to_list() == [
        _amount(row, "unrecaptured_1250_gain") for row in GRAPH_ROWS
    ]
    assert frame["federal_total_tax"].to_list() == pytest.approx(
        [_amount(row, "total_tax") for row in GRAPH_ROWS], abs=TOLERANCE
    )
    assert frame["federal_amt"].to_list() == pytest.approx(
        [_amount(row, "amt") for row in GRAPH_ROWS], abs=TOLERANCE
    )


def _row(case_id: str) -> dict[str, str]:
    return next(row for row in CASES if row["case_id"] == case_id)


@pytest.mark.requires_graph
def test_reference_return_and_what_it_was_before():
    """2025 Single, wages 700,000, collectibles gain 100,000 (README reference)."""
    row = _row("2025-single-a_collectibles-high")
    result = tenforty.evaluate_return(**_kwargs(row), backend="graph")
    assert _results(result) == pytest.approx(
        {
            "taxable_income": 784_250.0,
            "regular_tax": 238_192.75,
            "amt": 0.0,
            "niit": 3_800.0,
            "addl_medicare": 4_500.0,
            "total_tax": 246_492.75,
        },
        abs=TOLERANCE,
    )
    as_ordinary_gain = tenforty.evaluate_return(
        **(_kwargs(row) | {"collectibles_gain": 0.0}), backend="graph"
    )
    # The 100,000 above the 24% bracket top is taxed at 28%, not 20%.
    assert result.federal_total_tax - as_ordinary_gain.federal_total_tax == (
        pytest.approx(8_000.0, abs=TOLERANCE)
    )


@pytest.mark.requires_graph
def test_marginal_rate_on_collectibles_above_the_24_percent_bracket_top():
    """An extra dollar of collectibles gain above the 24% top costs 28% plus 3.8% NIIT.

    collectibles_gain is a part of long_term_capital_gains, so its own
    derivative moves a dollar of long-term gain into the 28% group; an extra
    dollar of collectibles gain raises both. The rows 2025 Single (c) mid and
    (c) high (100,000 long-term gain, 30,000 of it collectibles) tax the last
    collectibles dollar at 28%: Schedule D Tax Worksheet line 42 is 2,700 and
    30,000. Mid's MAGI 265,750 exceeds the 200,000 NIIT threshold by less than
    its 100,000 net investment income (Form 8960 line 16 = 65,750); high's
    excess is larger, so line 16 is the investment income. Either way an extra
    dollar of gain adds 3.8% NIIT. Neither row owes AMT. (Group (a) rows, all
    collectibles, sit where worksheet line 12 is the smaller of two equal
    lines, and a collectibles dollar beyond the long-term total is not a valid
    input, so the one-sided derivative there is not this question.)
    """
    # The 0/15/20% rate the same dollar would get as other long-term gain:
    # 15% at mid (taxable income below the 533,400 15% top), 20% at high.
    for case_id, ordinary_gain_rate in (
        ("2025-single-c_mixed-mid", 0.15),
        ("2025-single-c_mixed-high", 0.20),
    ):
        row = _row(case_id)
        assert _amount(row, "sdtw_42") > 0 and _amount(row, "amt") == 0
        kwargs = _kwargs(row)
        kwargs.pop("incentive_stock_option_gains")
        extra_gain = tenforty.marginal_rate(
            **kwargs, wrt="long_term_capital_gains"
        ) + tenforty.marginal_rate(**kwargs, wrt="collectibles_gain")
        assert extra_gain == pytest.approx(0.28 + 0.038, abs=1e-9), case_id
        reclassified = tenforty.marginal_rate(
            **kwargs, wrt="collectibles_gain", output="us_1040_L16_tax"
        )
        assert reclassified == pytest.approx(0.28 - ordinary_gain_rate, abs=1e-9)


# --- OTS -------------------------------------------------------------------

# OTS refuses both inputs in every year (core._OTS_REFUSED_SPECIAL_GAIN_YEARS):
# each year's worksheet or Form 6251 is wrong for them, and in 2020-2021,
# where the worksheet itself is right, running it leaves a flag set that
# miscomputes every later OTS return in the process. The control rows run.
# Before 2024 OTS computes neither the net investment income tax nor the
# Additional Medicare Tax (recorded as an assumption), so those years compare
# taxable income, regular tax and AMT.
_OTS_PRE_2024_FIELDS = ("taxable_income", "regular_tax", "amt")

OTS_COMPUTED = [row for row in OTS_PUBLIC_ROWS if not _special(row)]
OTS_REFUSED = [row for row in OTS_PUBLIC_ROWS if _special(row)]
OTS_REFERENCE_COMPUTED = [row for row in GRAPH_ROWS if not _special(row)]
OTS_REFERENCE_REFUSED = [row for row in GRAPH_ROWS if _special(row)]


def _ots_fields(row: dict[str, str], values: dict[str, float]) -> dict[str, float]:
    if int(row["year"]) >= 2024:
        return values
    return {name: values[name] for name in _OTS_PRE_2024_FIELDS}


def _ots_check(result: tenforty.InterpretedTaxReturn, row: dict[str, str]) -> None:
    assert _ots_fields(row, _results(result)) == pytest.approx(
        _ots_fields(row, _expected_results(row)), abs=TOLERANCE
    ), row["case_id"]


@pytest.mark.requires_ots
@pytest.mark.parametrize("row", OTS_COMPUTED, ids=_ids(OTS_COMPUTED))
def test_ots_public_route_matches_the_derivation(row):
    """OTS reproduces each 2018-2023 control row."""
    _ots_check(tenforty.evaluate_return(**_kwargs(row), backend="ots"), row)


def _refusal_pattern(row: dict[str, str]) -> str:
    if int(row["year"]) < 2020 and _amount(row, "iso_preference_f6251_2i"):
        # OTS 2018-2019 also refuses the incentive stock option spread.
        return "OTS (cannot compute|does not use)"
    name = (
        "collectibles_gain"
        if _amount(row, "collectibles_gain") > 0
        else "unrecaptured_section_1250_gain"
    )
    return rf"OTS cannot compute {name}=.* {row['year']}"


@pytest.mark.requires_ots
@pytest.mark.parametrize("row", OTS_REFUSED, ids=_ids(OTS_REFUSED))
def test_ots_public_route_refuses_special_rate_gains(row):
    """A special-rate amount is refused on OTS, naming the input, year and engine."""
    with pytest.raises(UnsupportedInputError, match=_refusal_pattern(row)):
        tenforty.evaluate_return(**_kwargs(row), backend="ots")


def _known_defect(
    row: dict[str, str],
    observed: dict[str, float],
    defect: dict[str, float],
) -> None:
    """Pass on the derivation, raise AssertionError on the known defect, else fail.

    ``defect`` maps each affected field to OTS's known delta from the
    derivation. A field outside it must match the derivation, and an affected
    field must sit on the derivation or on the known delta: any third value,
    and any mismatch outside the defect, fails outright rather than counting
    as the expected failure.
    """
    expected = _ots_fields(row, _expected_results(row))
    observed = _ots_fields(row, observed)
    for name, value in expected.items():
        if name not in defect and observed[name] != pytest.approx(value, abs=TOLERANCE):
            pytest.fail(f"{row['case_id']}: {name} {observed[name]} != {value}")
    affected = {name: observed[name] for name in defect}
    if affected == pytest.approx({n: expected[n] for n in defect}, abs=TOLERANCE):
        return
    if affected == pytest.approx(
        {n: expected[n] + delta for n, delta in defect.items()}, abs=TOLERANCE
    ):
        raise AssertionError(f"{row['case_id']}: known OTS defect {defect}")
    pytest.fail(
        f"{row['case_id']}: {affected} is neither the derivation nor the known defect"
    )


# Control rows OTS 2024 misprices, with OTS's exact delta from the derivation.
_OTS_REFERENCE_KNOWN = {
    # 800 of taxable income between 191,150 and 191,950 taxed at 32%, not 24%
    # (docs/upstream-ots-reports.md report 1).
    "2024-hoh-f_control-high": {"regular_tax": 64.0, "total_tax": 64.0},
    # The joint 37% bracket starts at 731,201, not 731,200: one dollar at 35%
    # (docs/upstream-ots-reports.md report 31).
    "2024-mfj-f_control-high": {"regular_tax": -0.02, "total_tax": -0.02},
}


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    "row", OTS_REFERENCE_COMPUTED, ids=_ids(OTS_REFERENCE_COMPUTED)
)
def test_ots_reference_matches_the_derivation(row):
    """OTS 2024-2025, through the reference entry, reproduces each control row.

    On the two rows with a known OTS defect, the fields the defect moves are
    checked by test_ots_reference_known_control_defect instead.
    """
    result = _results(ots_reference.evaluate_return(**_kwargs(row), backend="ots"))
    expected = _expected_results(row)
    for name in _OTS_REFERENCE_KNOWN.get(row["case_id"], {}):
        del result[name], expected[name]
    assert result == pytest.approx(expected, abs=TOLERANCE), row["case_id"]


@pytest.mark.requires_ots
@pytest.mark.parametrize("case_id", sorted(_OTS_REFERENCE_KNOWN))
@pytest.mark.xfail(
    strict=True,
    raises=AssertionError,
    reason="OTS 2024 bracket table (upstream reports 1 and 31); on an XPASS drop "
    "the row from _OTS_REFERENCE_KNOWN",
)
def test_ots_reference_known_control_defect(case_id):
    """OTS prices these controls by its known delta (it should not)."""
    row = _row(case_id)
    observed = _results(ots_reference.evaluate_return(**_kwargs(row), backend="ots"))
    _known_defect(row, observed, _OTS_REFERENCE_KNOWN[case_id])


@pytest.mark.requires_ots
@pytest.mark.parametrize("row", OTS_REFERENCE_REFUSED, ids=_ids(OTS_REFERENCE_REFUSED))
def test_ots_reference_refuses_special_rate_gains(row):
    """The reference entry refuses as the public route does."""
    with pytest.raises(UnsupportedInputError, match=_refusal_pattern(row)):
        ots_reference.evaluate_return(**_kwargs(row), backend="ots")


# Upstream defects, witnessed with the refusal lifted. Each runs OTS in a
# fresh interpreter, because a Schedule D Tax Worksheet run leaves OTS state
# that would miscompute later OTS returns in this test process. Strict: an
# OTS release that fixes the defect fails the witness, which then says to
# retire it and its refusal (docs/upstream-ots-reports.md report 30).
_WITNESS = """
import json, sys, warnings
warnings.simplefilter("ignore")
sys.path.insert(0, {root!r})
import tenforty
from tenforty import core
from tests.fixtures import ots_reference
from tests.special_rate_gains_fixture_test import _kwargs, _results, _row
core._OTS_REFUSED_SPECIAL_GAIN_YEARS.clear()
out = []
for case_id in {case_ids!r}:
    row = _row(case_id)
    evaluate = (
        ots_reference.evaluate_return if int(row["year"]) >= 2024
        else tenforty.evaluate_return
    )
    out.append(_results(evaluate(**_kwargs(row), backend="ots")))
print(json.dumps(out))
"""


def _fresh_ots(*case_ids: str) -> list[dict[str, float]]:
    import json
    import subprocess
    import sys

    root = str(Path(__file__).resolve().parent.parent)
    completed = subprocess.run(
        [sys.executable, "-c", _WITNESS.format(root=root, case_ids=case_ids)],
        capture_output=True,
        text=True,
        check=True,
        cwd=root,
    )
    return json.loads(completed.stdout.strip().splitlines()[-1])


# Each witness: the row, and OTS's exact delta from the derivation on each
# field the defect moves (observed in a fresh process with the refusal lifted).
_OTS_DEFECT_WITNESSES = [
    pytest.param(
        "2018-single-a_collectibles-mid",
        {"regular_tax": 300.0},
        id="2018-pre-2018-worksheet-layout",
    ),
    pytest.param(
        "2019-single-a_collectibles-high",
        {"regular_tax": -23_486.0},
        id="2019-worksheet-from-wages",
    ),
    pytest.param(
        "2022-single-a_collectibles-high",
        {"regular_tax": -28_000.0},
        id="2022-lines-33-43-guard-inverted",
    ),
    pytest.param(
        "2023-single-a_collectibles-high",
        {"regular_tax": -28_000.0},
        id="2023-lines-33-43-guard-inverted",
    ),
    pytest.param(
        "2024-single-a_collectibles-high",
        {"regular_tax": -28_000.0, "total_tax": -28_000.0},
        id="2024-lines-33-43-guard-inverted",
    ),
    pytest.param(
        "2025-single-a_collectibles-high",
        {"regular_tax": -28_000.0, "total_tax": -28_000.0},
        id="2025-lines-33-43-guard-inverted",
    ),
    pytest.param(
        "2020-single-g_amt_b_unrecap1250-iso=250000",
        {"amt": -12_500.0},
        id="2020-form-6251-lines-35-37-never-computed",
    ),
    pytest.param(
        "2021-single-g_amt_b_unrecap1250-iso=250000",
        {"amt": -12_500.0},
        id="2021-form-6251-lines-35-37-never-computed",
    ),
    pytest.param(
        "2025-single-g_amt_b_unrecap1250-iso=250000",
        {"amt": -12_500.0, "total_tax": -12_500.0},
        id="2025-form-6251-lines-35-37-never-computed",
    ),
]


@pytest.mark.requires_ots
@pytest.mark.parametrize(("case_id", "defect"), _OTS_DEFECT_WITNESSES)
@pytest.mark.xfail(
    strict=True,
    raises=AssertionError,
    reason="OTS upstream defect, docs/upstream-ots-reports.md report 30; on an "
    "XPASS retire this witness and its core._OTS_REFUSED_SPECIAL_GAIN_YEARS entry",
)
def test_ots_special_rate_gain_defect(case_id, defect):
    """OTS, with the refusal lifted, is off by exactly its known defect (it should match)."""
    row = _row(case_id)
    _known_defect(row, _fresh_ots(case_id)[0], defect)


# AMT a control row inherits after the low collectibles row runs first in the
# same process, by year.
_LEAKED_CONTROL_AMT = {2020: 1_164.0, 2021: 1_083.0}


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", sorted(_LEAKED_CONTROL_AMT))
@pytest.mark.xfail(
    strict=True,
    raises=AssertionError,
    reason="OTS never clears Do_SDTW between returns in one process (a state "
    "reset, which the vendoring policy does not let us patch); on an XPASS "
    "retire the year's collectibles refusal",
)
def test_ots_worksheet_state_does_not_leak_into_the_next_return(year):
    """A control return after a collectibles return gets its own AMT (it does not yet).

    In a fresh process OTS computes both rows right on their own (2020-2021
    is where the worksheet is right and only this leak forces the refusal).
    Any setup that goes wrong, or any third AMT, fails outright.
    """
    collectibles = _row(f"{year}-single-a_collectibles-low")
    control = _row(f"{year}-single-f_control-low")
    (alone,) = _fresh_ots(control["case_id"])
    if alone["amt"] != pytest.approx(_amount(control, "amt"), abs=TOLERANCE):
        pytest.fail(f"control alone: AMT {alone['amt']}")
    first, after = _fresh_ots(collectibles["case_id"], control["case_id"])
    for name, value in _ots_fields(
        collectibles, _expected_results(collectibles)
    ).items():
        if first[name] != pytest.approx(value, abs=TOLERANCE):
            pytest.fail(f"collectibles row: {name} {first[name]} != {value}")
    if after["amt"] == pytest.approx(_amount(control, "amt"), abs=TOLERANCE):
        return
    if after["amt"] == pytest.approx(_LEAKED_CONTROL_AMT[year], abs=TOLERANCE):
        raise AssertionError(f"control after collectibles: AMT {after['amt']}")
    pytest.fail(f"control after collectibles: AMT {after['amt']}, a third value")
