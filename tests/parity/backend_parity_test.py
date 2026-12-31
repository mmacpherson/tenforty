"""Property-based parity testing between OTS and Graph backends."""

import math
from dataclasses import replace
from pathlib import Path

import pytest
from hypothesis import assume, example, given, settings
from hypothesis import strategies as st

from tests.fixtures import ots_reference
from tests.fixtures.ots_reference import evaluate_return
from tests.fixtures.required_facts import credit_neutral_facts
from tests.parity.state_parity_policy import (
    NY_HOUSEHOLD_CREDIT_TABLE_1,
    NY_HOUSEHOLD_CREDIT_TABLE_3,
    RAW_FORM_SIGNATURES,
    SIGNATURES,
    ny_table_3_printed_credit,
    unexcused_parity_violations,
)

EXACT_TOLERANCE = 1.0
ACCEPTABLE_TOLERANCE = 10.0
STATE_TOLERANCE = 20.0

KNOWN_ISSUES = {
    # OTS ots_2024.cpp:11028 has HOH threshold $191,150; IRS correct value is
    # $191,950. Max impact $64 for HOH filers with taxable income > $191,950.
    "hoh_bracket": 64.0,
}


def graph_available():
    """Check if graph backend is available."""
    try:
        from tenforty.backends import GraphBackend

        return GraphBackend().is_available()
    except ImportError:
        return False


skip_if_graph_unavailable = pytest.mark.skipif(
    not graph_available(),
    reason="Graph backend required for this test",
)


@pytest.fixture(scope="module", autouse=True)
def _graph_years_warm():
    """Evaluate one graph return per year before any example is timed.

    A year's first graph evaluation parses its resolved graph and fills the
    lowering caches: about 40 ms on an idle host, over a second on a loaded one
    (tenforty-cqwa). Charged to one Hypothesis example, that one-off cost trips
    the 200 ms deadline even though each later example takes about 3 ms.
    """
    if not graph_available():
        return
    from tenforty.backends import GraphBackend

    for year in GraphBackend.supported_years:
        evaluate_return(year=year, w2_income=50_000, backend="graph")


def assert_state_parity(state, year, filing_status, w2_income):
    """Fail on any state divergence no known-defect signature or tolerance explains."""
    case = {"state": state, "year": year, "status": filing_status, "w2": w2_income}
    violations = unexcused_parity_violations(case)
    assert not violations, "\n".join(violations)


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(
        ["Single", "Married/Joint", "Head_of_House", "Married/Sep", "Widow(er)"]
    ),
)
@settings(max_examples=200)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_basic_w2_parity(w2_income, filing_status):
    """Compare basic W2 income scenarios across all filing statuses.

    Known issues:
    - HOH filers may see up to $64 difference due to OTS bug at
      ots_2024.cpp:11028 (threshold $191,150 vs IRS-correct $191,950).
    """
    ots = evaluate_return(
        year=2024, w2_income=w2_income, filing_status=filing_status, backend="ots"
    )
    graph = evaluate_return(
        year=2024,
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
    )

    diff = abs(ots.federal_total_tax - graph.federal_total_tax)

    if filing_status == "Head_of_House" and diff <= KNOWN_ISSUES["hoh_bracket"] + 1:
        return

    assert diff <= ACCEPTABLE_TOLERANCE, (
        f"Tax diff ${diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 200_000),
    cap_gains=st.integers(0, 100_000),
    gains_type=st.sampled_from(["short_term", "long_term"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_capital_gains_parity(w2_income, cap_gains, gains_type):
    """Compare capital gains scenarios - AGI should match after fix."""
    kwargs = {
        "year": 2024,
        "w2_income": w2_income,
        "filing_status": "Single",
        f"{gains_type}_capital_gains": cap_gains,
    }

    ots = evaluate_return(**kwargs, backend="ots")
    graph = evaluate_return(**kwargs, backend="graph", allow_unvalidated=True)

    agi_diff = abs(
        ots.federal_adjusted_gross_income - graph.federal_adjusted_gross_income
    )
    assert agi_diff <= EXACT_TOLERANCE, (
        f"AGI diff ${agi_diff:.2f} for w2=${w2_income}, {gains_type}=${cap_gains}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 150_000),
    taxable_interest=st.integers(0, 20_000),
    ordinary_dividends=st.integers(0, 20_000),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_multi_income_parity(w2_income, taxable_interest, ordinary_dividends):
    """Compare scenarios with multiple income types."""
    ots = evaluate_return(
        year=2024,
        w2_income=w2_income,
        taxable_interest=taxable_interest,
        ordinary_dividends=ordinary_dividends,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        w2_income=w2_income,
        taxable_interest=taxable_interest,
        ordinary_dividends=ordinary_dividends,
        backend="graph",
    )

    agi_diff = abs(
        ots.federal_adjusted_gross_income - graph.federal_adjusted_gross_income
    )
    assert agi_diff <= EXACT_TOLERANCE, (
        f"AGI diff ${agi_diff:.2f} for w2=${w2_income}, "
        f"interest=${taxable_interest}, dividends=${ordinary_dividends}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(50_000, 200_000),
    short_term=st.integers(0, 50_000),
    long_term=st.integers(0, 50_000),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_combined_capital_gains_parity(w2_income, short_term, long_term):
    """Compare scenarios with both short and long term capital gains."""
    ots = evaluate_return(
        year=2024,
        w2_income=w2_income,
        short_term_capital_gains=short_term,
        long_term_capital_gains=long_term,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        w2_income=w2_income,
        short_term_capital_gains=short_term,
        long_term_capital_gains=long_term,
        backend="graph",
    )

    expected_agi = w2_income + short_term + long_term
    ots_agi = ots.federal_adjusted_gross_income
    graph_agi = graph.federal_adjusted_gross_income

    ots_agi_diff = abs(ots_agi - expected_agi)
    graph_agi_diff = abs(graph_agi - expected_agi)

    assert graph_agi_diff <= EXACT_TOLERANCE, (
        f"Graph AGI ${graph_agi:.0f} != expected ${expected_agi} "
        f"(w2={w2_income}, st={short_term}, lt={long_term})"
    )

    assert ots_agi_diff <= EXACT_TOLERANCE, (
        f"OTS AGI ${ots_agi:.0f} != expected ${expected_agi} "
        f"(w2={w2_income}, st={short_term}, lt={long_term})"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(100_000, 500_000),
    qualified_dividends=st.integers(0, 50_000),
    long_term_cap_gains=st.integers(0, 50_000),
    filing_status=st.sampled_from(
        ["Single", "Married/Joint", "Head_of_House", "Married/Sep", "Widow(er)"]
    ),
)
@settings(max_examples=200)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_amt_preferential_rates_parity(
    w2_income, qualified_dividends, long_term_cap_gains, filing_status
):
    """AMT should use preferential rates for qualified dividends and LTCG.

    Without Part III of Form 6251, the graph backend applies flat 26%/28%
    AMT rates to all income including preferential income. This test verifies
    the fix applies 0%/15%/20% capital gains rates within AMT.
    """
    ordinary_dividends = qualified_dividends

    ots = evaluate_return(
        year=2024,
        w2_income=w2_income,
        qualified_dividends=qualified_dividends,
        ordinary_dividends=ordinary_dividends,
        long_term_capital_gains=long_term_cap_gains,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        w2_income=w2_income,
        qualified_dividends=qualified_dividends,
        ordinary_dividends=ordinary_dividends,
        long_term_capital_gains=long_term_cap_gains,
        filing_status=filing_status,
        backend="graph",
    )

    diff = abs(ots.federal_total_tax - graph.federal_total_tax)

    tolerance = ACCEPTABLE_TOLERANCE
    if filing_status == "Head_of_House":
        tolerance += KNOWN_ISSUES["hoh_bracket"] + 1

    assert diff <= tolerance, (
        f"AMT pref-rate tax diff ${diff:.2f} for {filing_status} "
        f"w2=${w2_income}, qdiv=${qualified_dividends}, ltcg=${long_term_cap_gains}"
    )


@pytest.mark.requires_ots
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_amt_regression_mfj_466k():
    """Pinned regression: MFJ ~$466K AGI should have $0 AMT (not $10,095)."""
    ots = evaluate_return(
        year=2024,
        w2_income=400_000,
        qualified_dividends=30_000,
        ordinary_dividends=30_000,
        long_term_capital_gains=36_000,
        filing_status="Married/Joint",
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        w2_income=400_000,
        qualified_dividends=30_000,
        ordinary_dividends=30_000,
        long_term_capital_gains=36_000,
        filing_status="Married/Joint",
        backend="graph",
    )

    diff = abs(ots.federal_total_tax - graph.federal_total_tax)

    assert diff <= ACCEPTABLE_TOLERANCE, (
        f"Regression: MFJ $466K tax diff ${diff:.2f} "
        f"(OTS=${ots.federal_total_tax:.0f}, Graph=${graph.federal_total_tax:.0f})"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(150_000, 400_000),
    self_employment_income=st.integers(20_000, 100_000),
    ordinary_dividends=st.integers(10_000, 50_000),
    filing_status=st.sampled_from(
        ["Single", "Married/Joint", "Head_of_House", "Married/Sep", "Widow(er)"]
    ),
)
@settings(max_examples=200)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_subordinate_tax_parity(
    w2_income, self_employment_income, ordinary_dividends, filing_status
):
    """Compare SE tax and total tax fields between OTS and Graph backends.

    Uses high-income scenarios where subordinate taxes fire.
    Note: federal_additional_medicare_tax and federal_niit are excluded because
    the graph backend Form 8959/8960 specs have known threshold-handling
    differences from OTS for combined W2+SE income scenarios.
    """
    ots = evaluate_return(
        year=2024,
        w2_income=w2_income,
        self_employment_income=self_employment_income,
        qbi_is_sstb=False,
        ordinary_dividends=ordinary_dividends,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        w2_income=w2_income,
        self_employment_income=self_employment_income,
        qbi_is_sstb=False,
        ordinary_dividends=ordinary_dividends,
        filing_status=filing_status,
        backend="graph",
    )

    tolerance = STATE_TOLERANCE
    if filing_status == "Head_of_House":
        tolerance += KNOWN_ISSUES["hoh_bracket"] + 1

    se_diff = abs(ots.federal_se_tax - graph.federal_se_tax)
    assert se_diff <= tolerance, (
        f"SE tax diff ${se_diff:.2f} for {filing_status} "
        f"w2=${w2_income}, se=${self_employment_income} "
        f"(OTS=${ots.federal_se_tax:.2f}, Graph=${graph.federal_se_tax:.2f})"
    )

    # Verify decomposition invariant holds for both backends independently
    for label, r in [("OTS", ots), ("Graph", graph)]:
        components = (
            r.federal_income_tax
            + r.federal_se_tax
            + r.federal_niit
            + r.federal_additional_medicare_tax
        )
        assert abs(components - r.federal_total_tax) < 1.0, (
            f"{label} decomposition failed: components={components:.2f} != "
            f"total={r.federal_total_tax:.2f}"
        )


@pytest.mark.requires_ots
@given(
    year=st.sampled_from([2024, 2025]),
    w2_income=st.integers(0, 500_000),
    num_dependents=st.integers(0, 5),
    filing_status=st.sampled_from(
        ["Single", "Married/Joint", "Head_of_House", "Married/Sep", "Widow(er)"]
    ),
)
# Two-backend oracle: bounded, it does not scale with the deep profile.
@settings(max_examples=200, deadline=None)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_child_tax_credit_parity(year, w2_income, num_dependents, filing_status):
    """Schedule 8812 on both backends: the credit limit, phase-out and amount.

    The credit is compared as each backend's own drop in line 24 from the same
    return without children, so a tax-computation difference that both returns
    share cancels and cannot hide a phase-out error. Schedule 8812 works in whole
    dollars (line 9 rounds up to the next $1,000; lines 2, 4 and 10 are multiples
    of whole dollars), and line 12 caps it at the same backend's line 18, so the
    two credits agree to the cent.

    Line 24 itself is also compared. Its allowance is the optional whole-dollar
    rounding of lines 16 and 23 ($0.50 each), plus the 2024 OTS head-of-household
    bracket error (KNOWN_ISSUES) only where that error applies: taxable income
    above OTS's $191,150 threshold.
    """
    common = dict(year=year, w2_income=w2_income, filing_status=filing_status)
    ots = evaluate_return(**common, num_dependents=num_dependents, backend="ots")
    graph = evaluate_return(
        **common, num_dependents=num_dependents, backend="graph", allow_unvalidated=True
    )
    ots_base = evaluate_return(**common, backend="ots")
    graph_base = evaluate_return(**common, backend="graph", allow_unvalidated=True)

    ots_credit = ots_base.federal_total_tax - ots.federal_total_tax
    graph_credit = graph_base.federal_total_tax - graph.federal_total_tax
    assert ots_credit == pytest.approx(graph_credit, abs=0.005), (
        f"Credit diff for {year} {filing_status} w2=${w2_income} "
        f"children={num_dependents} (OTS=${ots_credit:.2f}, "
        f"Graph=${graph_credit:.2f})"
    )

    tolerance = EXACT_TOLERANCE
    hoh_bracket_error_applies = (
        filing_status == "Head_of_House"
        and year == 2024
        and graph.federal_taxable_income > 191_150
    )
    if hoh_bracket_error_applies:
        tolerance += KNOWN_ISSUES["hoh_bracket"]

    diff = abs(ots.federal_total_tax - graph.federal_total_tax)
    assert diff <= tolerance, (
        f"Tax diff ${diff:.2f} for {year} {filing_status} w2=${w2_income} "
        f"children={num_dependents} (OTS=${ots.federal_total_tax:.2f}, "
        f"Graph=${graph.federal_total_tax:.2f})"
    )


# Read from taxsolve_US_1040_2025.c (OTS 23.06), reported in
# docs/upstream-ots-reports.md items 11-13, strict xfails in tests/obbba_2025_test.py.
# Each returns the amount OTS deducts where the law deducts `lawful`, so the parity
# test can bound exactly the returns the defect reaches and compare the rest.
_STD_2025 = {
    "Single": 15_750.0,
    "Married/Joint": 31_500.0,
    "Married/Sep": 15_750.0,
    "Head_of_House": 23_625.0,
    "Widow(er)": 31_500.0,
}
_AGE_BOX_2025 = {
    "Single": 2_000.0,
    "Married/Joint": 1_600.0,
    "Married/Sep": 1_600.0,
    "Head_of_House": 2_000.0,
    "Widow(er)": 1_600.0,
}


def _lawful_salt_cap_2025(filing_status, magi):
    """Schedule A line 5e limit, 2025 Instructions for Schedule A PDF p.7."""
    threshold = 250_000.0 if filing_status == "Married/Sep" else 500_000.0
    limit = max(10_000.0, 40_000.0 - 0.30 * max(0.0, magi - threshold))
    return limit / 2 if filing_status == "Married/Sep" else limit


def _ots_salt_cap_2025(filing_status, magi):
    """OTS enters the worksheet only above $500,000 of line 11b, MFS included."""
    if filing_status == "Married/Sep" and magi <= 500_000.0:
        return 20_000.0
    return _lawful_salt_cap_2025(filing_status, magi)


def _car_loan_2025(filing_status, magi, interest, *, step, rounding, mfs_allowed):
    if filing_status == "Married/Sep" and not mfs_allowed:
        return 0.0
    threshold = 200_000.0 if filing_status == "Married/Joint" else 100_000.0
    thousands = rounding(max(0.0, magi - threshold) / 1_000.0)
    return max(0.0, min(interest, 10_000.0) - step * thousands)


def _ots_deduction_shortfall_2025(common, std):
    """Lawful minus OTS deduction (lines 12e + 13b) from the three OTS defects."""
    status, magi = common["filing_status"], common["w2_income"]
    salt = common["state_and_local_taxes"]
    forced = common["standard_or_itemized"] == "Itemized"

    def line_12e(cap):
        schedule_a = min(salt, cap)
        return schedule_a if forced else max(std, schedule_a)

    lawful = line_12e(_lawful_salt_cap_2025(status, magi)) + _car_loan_2025(
        status,
        magi,
        common["vehicle_loan_interest"],
        step=200.0,
        rounding=math.ceil,
        mfs_allowed=True,
    )
    ots = line_12e(_ots_salt_cap_2025(status, magi)) + _car_loan_2025(
        status,
        magi,
        common["vehicle_loan_interest"],
        step=300.0,
        rounding=math.floor,
        mfs_allowed=False,
    )
    return lawful - ots


def _tax_effect_bound_2025(graph_taxable, ots_taxable):
    """Largest tax gap two taxable incomes can show, per dollar of their difference.

    Below $100,000 line 16 comes from the Tax Table, which prices a whole row at once:
    rows are $10 wide or less under $25, $25 wide from $25 to $3,000 and $50 wide from
    $3,000 to $100,000 (2025 Form 1040 Instructions, Tax Table, printed p.68). Two
    taxable incomes a gap s apart can sit in rows whose priced points are up to s plus
    one row width apart, taxed at most 22% (every status, below $100,000, Tax
    Computation Worksheet). From $100,000 up tax is a formula: at most 37% of s.
    Returns (rate, extra_taxable_income) so the bound is rate * (s + extra).
    """
    higher, lower = max(graph_taxable, ots_taxable), min(graph_taxable, ots_taxable)
    if lower >= 100_000.0:
        return 0.37, 0.0
    row_width = 50.0 if higher >= 3_000.0 else 25.0 if higher >= 25.0 else 10.0
    if higher < 100_000.0:
        return 0.22, row_width
    return 0.37, 50.0


def _graph_elderly_credit(common: dict) -> float:
    """Return the graph's Schedule R credit, which OTS does not compute.

    OTS takes Schedule 3 line 6d only as an input and tenforty sends none, so
    OTS's total tax is the graph's plus this credit wherever it is positive
    (a 65-or-older filer whose small tax the credit offsets). The adjustment
    holds only where no other credit competes for the tax: these returns have
    no dependents, education, care or foreign-tax inputs. The credit is 0
    without an age box and never exceeds Form 1040 line 18.
    """
    from tenforty.backends.graph import SCHEDULE_R_CREDIT_NODE, GraphBackend
    from tenforty.models import TaxReturnInput

    competing = {"num_dependents", "num_ctc_dependents", "dependent_care_expenses"}
    assert not competing & {key for key, value in common.items() if value}
    evaluator, _ = GraphBackend()._create_evaluator(TaxReturnInput(**common))
    credit = evaluator.eval(SCHEDULE_R_CREDIT_NODE)
    if not (common.get("filer_65_or_older") or common.get("spouse_65_or_older")):
        assert credit == 0
    tax = evaluator.eval("us_1040_L18_total_tax_before_credits")
    assert 0 <= credit <= max(0.0, tax) + EXACT_TOLERANCE
    return credit


@pytest.mark.requires_ots
@given(
    year=st.sampled_from([2024, 2025]),
    w2_income=st.integers(0, 700_000),
    filing_status=st.sampled_from(
        ["Single", "Married/Joint", "Head_of_House", "Married/Sep", "Widow(er)"]
    ),
    state_and_local_taxes=st.integers(0, 80_000),
    itemize=st.booleans(),
    filer_65_or_older=st.booleans(),
    spouse_65_or_older=st.booleans(),
    filer_blind=st.booleans(),
    spouse_blind=st.booleans(),
    qualified_tips=st.integers(0, 30_000),
    qualified_overtime=st.integers(0, 30_000),
    vehicle_loan_interest=st.integers(0, 15_000),
)
# Witnesses: S-3 (MFS SALT the defect changes); MFS $300,000 with $6,000 of taxes,
# which both caps admit in full (review witness); C-1 (line 28/29); MFS car loan.
@example(
    year=2025,
    w2_income=300_000,
    filing_status="Married/Sep",
    state_and_local_taxes=25_000,
    itemize=True,
    filer_65_or_older=False,
    spouse_65_or_older=False,
    filer_blind=False,
    spouse_blind=False,
    qualified_tips=0,
    qualified_overtime=0,
    vehicle_loan_interest=0,
)
@example(
    year=2025,
    w2_income=300_000,
    filing_status="Married/Sep",
    state_and_local_taxes=6_000,
    itemize=True,
    filer_65_or_older=False,
    spouse_65_or_older=False,
    filer_blind=False,
    spouse_blind=False,
    qualified_tips=0,
    qualified_overtime=0,
    vehicle_loan_interest=0,
)
@example(
    year=2025,
    w2_income=112_300,
    filing_status="Single",
    state_and_local_taxes=0,
    itemize=False,
    filer_65_or_older=False,
    spouse_65_or_older=False,
    filer_blind=False,
    spouse_blind=False,
    qualified_tips=0,
    qualified_overtime=0,
    vehicle_loan_interest=4_500,
)
@example(
    year=2025,
    w2_income=100_000,
    filing_status="Married/Sep",
    state_and_local_taxes=0,
    itemize=False,
    filer_65_or_older=False,
    spouse_65_or_older=False,
    filer_blind=False,
    spouse_blind=False,
    qualified_tips=0,
    qualified_overtime=0,
    vehicle_loan_interest=5_000,
)
# Tax Table row steps: the MFS car-loan $1 crosses a row edge (TI 10,900 vs 10,899,
# OTS $1,093 vs graph $1,088; TI 475 vs 474, OTS $49 vs graph $46).
@example(
    year=2025,
    w2_income=26_650,
    filing_status="Married/Sep",
    state_and_local_taxes=0,
    itemize=False,
    filer_65_or_older=False,
    spouse_65_or_older=False,
    filer_blind=False,
    spouse_blind=False,
    qualified_tips=0,
    qualified_overtime=0,
    vehicle_loan_interest=1,
)
@example(
    year=2025,
    w2_income=475,
    filing_status="Married/Sep",
    state_and_local_taxes=0,
    itemize=True,
    filer_65_or_older=False,
    spouse_65_or_older=False,
    filer_blind=False,
    spouse_blind=False,
    qualified_tips=0,
    qualified_overtime=0,
    vehicle_loan_interest=1,
)
# Two-backend oracle: bounded, it does not scale with the deep profile.
@settings(max_examples=200, deadline=None)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_obbba_inputs_parity(
    year,
    w2_income,
    filing_status,
    state_and_local_taxes,
    itemize,
    filer_65_or_older,
    spouse_65_or_older,
    filer_blind,
    spouse_blind,
    qualified_tips,
    qualified_overtime,
    vehicle_loan_interest,
):
    """SALT, the age-65 and blind boxes and 2025 Schedule 1-A agree across backends.

    Where an OTS 2025 defect changes the deduction OTS takes (MFS SALT between
    $250,000 and $500,000; car loan line 28/29; MFS car loan), the return is still
    compared: OTS's taxable income must be the graph's less the shortfall the defect's
    mechanism predicts, from the published rules, and its total tax may differ by at
    most the rate on that shortfall, widened by one Tax Table row below $100,000. Everything else must agree: whole-dollar
    inputs give the same taxable income, and line 24 allows the optional whole-dollar
    rounding plus the 2024 OTS head-of-household bracket error where it applies.
    No ISO input is drawn, so the OTS senior AMT add-back defect cannot bind here.
    """
    married = filing_status in ("Married/Joint", "Married/Sep")
    spouse = spouse_65_or_older and married
    spouse_is_blind = spouse_blind and married
    tips = min(qualified_tips, w2_income) if year == 2025 else 0
    overtime = min(qualified_overtime, w2_income - tips) if year == 2025 else 0
    common = dict(
        year=year,
        w2_income=w2_income,
        filing_status=filing_status,
        state_and_local_taxes=state_and_local_taxes,
        standard_or_itemized="Itemized" if itemize else "Auto",
        filer_65_or_older=filer_65_or_older,
        spouse_65_or_older=spouse,
        filer_blind=filer_blind,
        spouse_blind=spouse_is_blind,
        qualified_tips=tips,
        qualified_overtime=overtime,
        vehicle_loan_interest=vehicle_loan_interest if year == 2025 else 0,
    )
    if filing_status == "Married/Sep":
        common["lived_with_spouse"] = False
    ots = evaluate_return(**common, backend="ots")
    graph = evaluate_return(**common, backend="graph", allow_unvalidated=True)
    elderly_credit = _graph_elderly_credit(common)

    shortfall = 0.0
    if year == 2025:
        std = _STD_2025[filing_status] + _AGE_BOX_2025[filing_status] * (
            filer_65_or_older + spouse + filer_blind + spouse_is_blind
        )
        shortfall = _ots_deduction_shortfall_2025(common, std)

    if graph.federal_taxable_income > 0:
        expected_ots_taxable = max(0.0, graph.federal_taxable_income + shortfall)
        assert ots.federal_taxable_income == pytest.approx(
            expected_ots_taxable, abs=EXACT_TOLERANCE
        ), f"Taxable income for {common} (OTS shortfall {shortfall})"
    else:
        assert ots.federal_taxable_income <= max(0.0, shortfall) + EXACT_TOLERANCE

    tolerance = EXACT_TOLERANCE
    if (
        filing_status == "Head_of_House"
        and year == 2024
        and graph.federal_taxable_income > 191_150
    ):
        tolerance += KNOWN_ISSUES["hoh_bracket"]
    ots_taxable = max(0.0, graph.federal_taxable_income + shortfall)
    rate, row_slack = _tax_effect_bound_2025(graph.federal_taxable_income, ots_taxable)
    tax_effect = math.copysign(rate * (abs(shortfall) + row_slack), shortfall)
    if shortfall == 0:
        tax_effect = 0.0
    low = min(0.0, tax_effect) - tolerance
    high = max(0.0, tax_effect) + tolerance
    diff = ots.federal_total_tax - graph.federal_total_tax - elderly_credit
    assert low <= diff <= high, (
        f"Tax diff ${diff:.2f} for {common} (OTS=${ots.federal_total_tax:.2f}, "
        f"Graph=${graph.federal_total_tax:.2f}, shortfall {shortfall}, "
        f"credit for the elderly {elderly_credit:.2f})"
    )


@pytest.mark.requires_graph
def test_federal_only_can_use_graph():
    """Verify federal-only returns can use graph backend."""
    from tenforty.backends import GraphBackend, get_backend

    be = get_backend("graph", 2024)
    assert isinstance(be, GraphBackend)


# === Expanded Federal 2024 Parity Tests ===


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(50_000, 200_000),
    qualified_dividends=st.integers(0, 30_000),
    ordinary_dividends=st.integers(0, 30_000),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_qualified_dividends_parity(w2_income, qualified_dividends, ordinary_dividends):
    """Test qualified dividends handling (preferential rates)."""
    ordinary_dividends = max(ordinary_dividends, qualified_dividends)

    ots = evaluate_return(
        year=2024,
        w2_income=w2_income,
        qualified_dividends=qualified_dividends,
        ordinary_dividends=ordinary_dividends,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        w2_income=w2_income,
        qualified_dividends=qualified_dividends,
        ordinary_dividends=ordinary_dividends,
        backend="graph",
    )

    agi_diff = abs(
        ots.federal_adjusted_gross_income - graph.federal_adjusted_gross_income
    )
    assert agi_diff <= EXACT_TOLERANCE, (
        f"AGI diff ${agi_diff:.2f} for w2=${w2_income}, "
        f"qualified=${qualified_dividends}, ordinary=${ordinary_dividends}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(50_000, 150_000),
    schedule_1_income=st.integers(0, 50_000),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_schedule_1_income_parity(w2_income, schedule_1_income):
    """Test Schedule 1 additional income."""
    ots = evaluate_return(
        year=2024,
        w2_income=w2_income,
        schedule_1_income=schedule_1_income,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        w2_income=w2_income,
        schedule_1_income=schedule_1_income,
        backend="graph",
    )

    expected_agi = w2_income + schedule_1_income
    ots_agi_diff = abs(ots.federal_adjusted_gross_income - expected_agi)
    graph_agi_diff = abs(graph.federal_adjusted_gross_income - expected_agi)

    assert ots_agi_diff <= EXACT_TOLERANCE, (
        f"OTS AGI diff ${ots_agi_diff:.2f} for w2=${w2_income}, s1=${schedule_1_income}"
    )
    assert graph_agi_diff <= EXACT_TOLERANCE, (
        f"Graph AGI diff ${graph_agi_diff:.2f} for w2=${w2_income}, s1=${schedule_1_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(80_000, 300_000),
    itemized_deductions=st.integers(15_000, 50_000),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_itemized_deductions_parity(w2_income, itemized_deductions):
    """Test itemized vs standard deduction choice."""
    ots = evaluate_return(
        year=2024,
        w2_income=w2_income,
        itemized_deductions=itemized_deductions,
        filing_status="Single",
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        w2_income=w2_income,
        itemized_deductions=itemized_deductions,
        filing_status="Single",
        backend="graph",
    )

    taxable_diff = abs(ots.federal_taxable_income - graph.federal_taxable_income)
    assert taxable_diff <= EXACT_TOLERANCE, (
        f"Taxable income diff ${taxable_diff:.2f} for w2=${w2_income}, "
        f"itemized=${itemized_deductions}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(80_000, 300_000),
    itemized_deductions=st.integers(5_000, 28_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=200)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_mfj_deduction_selection_parity(w2_income, itemized_deductions, filing_status):
    """Test deduction selection when itemized is below standard deduction.

    MFJ standard deduction (~$29,200) often exceeds low itemized amounts.
    Catches bug where Graph picked itemized whenever positive, even when
    standard deduction was larger.
    """
    ots = evaluate_return(
        year=2024,
        w2_income=w2_income,
        itemized_deductions=itemized_deductions,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        w2_income=w2_income,
        itemized_deductions=itemized_deductions,
        filing_status=filing_status,
        backend="graph",
    )

    taxable_diff = abs(ots.federal_taxable_income - graph.federal_taxable_income)
    assert taxable_diff <= EXACT_TOLERANCE, (
        f"Taxable income diff ${taxable_diff:.2f} for {filing_status} "
        f"w2=${w2_income}, itemized=${itemized_deductions}"
    )


@skip_if_graph_unavailable
@given(self_employment_income=st.integers(10_000, 100_000))
@settings(max_examples=50)
def test_graph_se_income_produces_qbi_deduction(self_employment_income):
    """Verify Graph backend computes a non-zero QBI deduction from SE income.

    Catches bug where self_employment_income didn't flow to Form 8995,
    resulting in QBI deduction = $0. The QBI deduction (20% of QBI) should
    reduce taxable income below (AGI - standard deduction).
    """
    result = evaluate_return(
        year=2024,
        w2_income=100_000,
        self_employment_income=self_employment_income,
        backend="graph",
    )

    standard_deduction = 14_600
    taxable_without_qbi = result.federal_adjusted_gross_income - standard_deduction
    qbi_deduction = taxable_without_qbi - result.federal_taxable_income

    assert qbi_deduction > 0, (
        f"QBI deduction should be positive with SE income ${self_employment_income}: "
        f"AGI={result.federal_adjusted_gross_income:.0f}, "
        f"taxable={result.federal_taxable_income:.0f}, "
        f"implied QBI deduction={qbi_deduction:.0f}"
    )


# Cross-backend evaluation is an expensive oracle, so keep this sweep bounded.
@pytest.mark.requires_ots
@given(
    year=st.sampled_from([2024, 2025]),
    filing_status=st.sampled_from(
        ["Single", "Married/Joint", "Married/Sep", "Widow(er)"]
    ),
    self_employment_income=st.integers(10_000, 500_000),
    taxable_interest=st.integers(0, 200_000),
    long_term_capital_gains=st.integers(0, 100_000),
    qbi_w2_wages=st.integers(0, 200_000),
    qbi_ubia=st.integers(0, 2_000_000),
    qbi_is_sstb=st.booleans(),
)
@settings(max_examples=100, deadline=None)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_qbi_form_8995a_parity(
    year,
    filing_status,
    self_employment_income,
    taxable_interest,
    long_term_capital_gains,
    qbi_w2_wages,
    qbi_ubia,
    qbi_is_sstb,
):
    """The independent Python and graph §199A implementations remain aligned."""
    kwargs = {
        "year": year,
        "filing_status": filing_status,
        "self_employment_income": self_employment_income,
        "taxable_interest": taxable_interest,
        "long_term_capital_gains": long_term_capital_gains,
        "qbi_w2_wages": qbi_w2_wages,
        "qbi_ubia": qbi_ubia,
        "qbi_is_sstb": qbi_is_sstb,
    }

    ots = evaluate_return(**kwargs, backend="ots")
    graph = evaluate_return(**kwargs, backend="graph", allow_unvalidated=True)

    assert ots.federal_qbi_deduction == pytest.approx(
        graph.federal_qbi_deduction, abs=0.02
    )


@pytest.mark.requires_ots
@given(w2_income=st.integers(50_000, 200_000))
@settings(max_examples=50)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_all_federal_outputs_parity(w2_income):
    """Compare all federal output fields between backends."""
    ots = evaluate_return(year=2024, w2_income=w2_income, backend="ots")
    graph = evaluate_return(year=2024, w2_income=w2_income, backend="graph")

    assert (
        abs(ots.federal_adjusted_gross_income - graph.federal_adjusted_gross_income)
        <= 1
    ), (
        f"AGI mismatch: OTS={ots.federal_adjusted_gross_income}, Graph={graph.federal_adjusted_gross_income}"
    )

    assert abs(ots.federal_taxable_income - graph.federal_taxable_income) <= 1, (
        f"Taxable mismatch: OTS={ots.federal_taxable_income}, Graph={graph.federal_taxable_income}"
    )

    assert abs(ots.federal_total_tax - graph.federal_total_tax) <= 10, (
        f"Total tax mismatch: OTS={ots.federal_total_tax}, Graph={graph.federal_total_tax}"
    )

    if ots.federal_adjusted_gross_income > 0:
        ots_rate = ots.federal_total_tax / ots.federal_adjusted_gross_income
        graph_rate = graph.federal_total_tax / graph.federal_adjusted_gross_income
        assert abs(ots_rate - graph_rate) < 0.01, (
            f"Effective rate mismatch: OTS={ots_rate:.4f}, Graph={graph_rate:.4f}"
        )


# === State Parity Tests (2024) ===


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=200)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_ca_state_agi_parity(w2_income, filing_status):
    """CA AGI matches exactly — rounding differences don't affect AGI."""
    ots = evaluate_return(
        year=2024,
        state="CA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        state="CA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"CA AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=200)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_ca_state_tax_parity(w2_income, filing_status):
    """CA 2024 tax agrees up to the Tax Table tolerance and the stepped exemption phase-out."""
    assert_state_parity("CA", 2024, filing_status, w2_income)


CA_2024_RATE_SCHEDULE_W2_RANGE = {
    "Single": (5_540 + 100_001, 244_857),
    "Married/Sep": (5_540 + 100_001, 244_857),
    "Married/Joint": (11_080 + 100_001, 489_719),
    "Widow(er)": (11_080 + 100_001, 489_719),
    "Head_of_House": (11_080 + 100_001, 367_291),
}


@st.composite
def ca_2024_rate_schedule_return(draw):
    """Draw a CA 2024 return taxed by the rate schedule with full exemption credits."""
    filing_status = draw(st.sampled_from(sorted(CA_2024_RATE_SCHEDULE_W2_RANGE)))
    low, high = CA_2024_RATE_SCHEDULE_W2_RANGE[filing_status]
    return filing_status, draw(st.integers(low, high))


@pytest.mark.requires_ots
@given(case=ca_2024_rate_schedule_return())
@settings(max_examples=200)  # two-backend oracle; bounded like the other parity tests
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_ca_state_tax_parity_rate_schedule_region(case):
    """CA 2024 tax agrees to OTS's whole-dollar rounding above the Tax Table and below the exemption phase-out."""
    filing_status, w2_income = case
    ots = evaluate_return(
        year=2024,
        state="CA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        state="CA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= EXACT_TOLERANCE, (
        f"CA tax diff ${tax_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=200)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_ny_state_agi_parity(w2_income, filing_status):
    """NY AGI matches exactly — household credit and supplemental tax don't affect AGI."""
    ots = evaluate_return(
        year=2024,
        state="NY",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        state="NY",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"NY AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=200)
@pytest.mark.requires_graph
@example(w2_income=5_000, filing_status="Single")
@example(w2_income=6_000, filing_status="Single")
@example(w2_income=7_000, filing_status="Single")
@example(w2_income=20_000, filing_status="Single")
@example(w2_income=25_000, filing_status="Single")
@example(w2_income=28_000, filing_status="Single")
@example(w2_income=32_001, filing_status="Married/Joint")
@pytest.mark.requires_ots_reference
def test_ny_state_tax_parity(w2_income, filing_status):
    """NY 2024 tax agrees within the existing table/recapture policy.

    The examples land on every Single household credit row ceiling, where
    NY-OTS-HOUSEHOLD-CREDIT-BOUNDARY applies, and on the first Married/Joint
    wage the property admits.
    """
    # tenforty-r91.5: OTS does not receive the joint household exemption count.
    # Independent graph cases cover the excluded rounded-AGI credit domain.
    assume(filing_status != "Married/Joint" or w2_income >= 32_000.5)
    assert_state_parity("NY", 2024, filing_status, w2_income)


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=200)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_ma_state_agi_parity(w2_income, filing_status):
    """MA AGI matches exactly — personal exemption doesn't affect AGI."""
    ots = evaluate_return(
        year=2024,
        state="MA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        state="MA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"MA AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=200)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_ma_state_tax_parity(w2_income, filing_status):
    """MA 2024 tax agrees up to the Tax Table tolerance and No Tax Status."""
    assert_state_parity("MA", 2024, filing_status, w2_income)


# === State Parity Tests (2024 — extended) ===


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_nc_state_agi_parity_2024(w2_income, filing_status):
    """NC 2024 AGI matches exactly — child deduction doesn't affect AGI."""
    ots = evaluate_return(
        year=2024,
        state="NC",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        state="NC",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"NC AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_nc_state_tax_parity_2024(w2_income, filing_status):
    """NC 2024 tax agrees except where OTS lets taxable income go negative."""
    assert_state_parity("NC", 2024, filing_status, w2_income)


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_nj_state_agi_parity_2024(w2_income, filing_status):
    """NJ 2024 AGI matches exactly — personal exemption doesn't affect AGI."""
    ots = evaluate_return(
        year=2024,
        state="NJ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        state="NJ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"NJ AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_nj_state_tax_parity_2024(w2_income, filing_status):
    """NJ 2024 tax agrees up to the Tax Table, the regular exemption and the no-tax threshold."""
    assert_state_parity("NJ", 2024, filing_status, w2_income)


PA_NO_FORGIVENESS_ABOVE = 15_250
"""Eligibility Income Table 2's last column (married, no dependents; Table 1's
is lower). Below it graph PA reports tax after Schedule SP Tax Forgiveness,
while OTS reports PA-40 line 12 and takes line 21 as an input, so the two
backends agree only where no forgiveness is possible."""


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(PA_NO_FORGIVENESS_ABOVE + 1, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_pa_state_parity_2024(w2_income, filing_status):
    """PA 2024 uses a flat 3.07% tax with no deductions — exact parity expected."""
    ots = evaluate_return(
        year=2024,
        state="PA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        state="PA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"PA AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= EXACT_TOLERANCE, (
        f"PA tax diff ${tax_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_va_state_agi_parity_2024(w2_income, filing_status):
    """VA 2024 AGI matches exactly — exemptions don't affect AGI."""
    ots = evaluate_return(
        year=2024,
        state="VA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        state="VA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        state_facts=credit_neutral_facts("VA", filing_status),
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"VA AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_va_state_tax_parity_2024(w2_income, filing_status):
    """VA 2024 tax agrees up to personal exemptions and OTS's unfloored taxable income."""
    assert_state_parity("VA", 2024, filing_status, w2_income)


@pytest.mark.requires_ots
@given(w2_income=st.integers(0, 500_000))
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_oh_state_parity_2024(w2_income):
    """OH 2024: compare AGI everywhere and tax outside the OTS count defect."""
    ots = evaluate_return(year=2024, state="OH", w2_income=w2_income, backend="ots")
    graph = evaluate_return(
        year=2024,
        state="OH",
        w2_income=w2_income,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"OH AGI diff ${agi_diff:.2f} for w2=${w2_income}"
    )

    # r91.11: OTS maps no exemption count. Its taxable wage domain is excluded;
    # the independent graph returns and strict OTS source witnesses cover it.
    if w2_income > 26_050:
        return

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= STATE_TOLERANCE, (
        f"OH tax diff ${tax_diff:.2f} for w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_mi_state_parity_2024(w2_income, filing_status):
    """MI 2024: graph differs from OTS by the line 9a exemptions, and only those.

    OTS applies none (tenforty-r91.10), so it is refused; this check lifts the
    refusal. MI-1040 line 9a gives $5,600 to the filer and a joint-return
    spouse, line 17 is 4.25% in whole dollars (book pages 5 and 10).
    """
    with pytest.MonkeyPatch.context() as patch:
        patch.setattr(
            ots_reference,
            "REFERENCE_OTS",
            replace(ots_reference.REFERENCE_OTS, refused_returns={}),
        )
        ots = evaluate_return(
            year=2024,
            state="MI",
            w2_income=w2_income,
            filing_status=filing_status,
            backend="ots",
        )
    graph = evaluate_return(
        year=2024,
        state="MI",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"MI AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )

    persons = 2 if filing_status == "Married/Joint" else 1
    taxable = max(0, ots.state_adjusted_gross_income - persons * 5_600)
    tax_diff = abs(graph.state_total_tax - 0.0425 * taxable)
    assert tax_diff <= 0.5 + EXACT_TOLERANCE, (
        f"MI tax diff ${tax_diff:.2f} for {filing_status} w2=${w2_income}"
    )


# === State Parity Tests (2023) ===

_skip_no_2023_graphs = pytest.mark.skip(
    reason="Graph backend has no 2023 state form specs yet"
)


@_skip_no_2023_graphs
@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
def test_nc_state_agi_parity_2023(w2_income, filing_status):
    """NC 2023 AGI matches exactly — child deduction doesn't affect AGI."""
    ots = evaluate_return(
        year=2023,
        state="NC",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2023,
        state="NC",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"NC AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@_skip_no_2023_graphs
@pytest.mark.xfail(
    reason="OTS auto-applies income-dependent child deduction for MFJ; graph leaves child deduction as zero input",
    strict=True,
)
@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
def test_nc_state_tax_parity_2023(w2_income, filing_status):
    """NC 2023 total tax differs because OTS auto-applies child deduction for MFJ."""
    ots = evaluate_return(
        year=2023,
        state="NC",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2023,
        state="NC",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= EXACT_TOLERANCE, (
        f"NC tax diff ${tax_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@_skip_no_2023_graphs
@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
def test_nj_state_agi_parity_2023(w2_income, filing_status):
    """NJ 2023 AGI matches exactly — personal exemption doesn't affect AGI."""
    ots = evaluate_return(
        year=2023,
        state="NJ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2023,
        state="NJ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"NJ AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@_skip_no_2023_graphs
@pytest.mark.xfail(
    reason="OTS auto-applies $1,000 NJ personal exemption; graph leaves as zero input",
    strict=True,
)
@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
def test_nj_state_tax_parity_2023(w2_income, filing_status):
    """NJ 2023 total tax differs because OTS auto-applies personal exemption."""
    ots = evaluate_return(
        year=2023,
        state="NJ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2023,
        state="NJ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= EXACT_TOLERANCE, (
        f"NJ tax diff ${tax_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@_skip_no_2023_graphs
@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
def test_pa_state_parity_2023(w2_income, filing_status):
    """PA 2023 uses a flat 3.07% tax with no deductions — exact parity expected."""
    ots = evaluate_return(
        year=2023,
        state="PA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2023,
        state="PA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"PA AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= EXACT_TOLERANCE, (
        f"PA tax diff ${tax_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@_skip_no_2023_graphs
@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
def test_va_state_agi_parity_2023(w2_income, filing_status):
    """VA 2023 AGI matches exactly — exemptions don't affect AGI."""
    ots = evaluate_return(
        year=2023,
        state="VA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2023,
        state="VA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"VA AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@_skip_no_2023_graphs
@pytest.mark.xfail(
    reason="OTS auto-applies $930 personal exemption + $8,000/$16,000 standard deduction; graph leaves as zero",
    strict=True,
)
@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
def test_va_state_tax_parity_2023(w2_income, filing_status):
    """VA 2023 total tax differs because OTS auto-applies personal exemption + standard deduction."""
    ots = evaluate_return(
        year=2023,
        state="VA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2023,
        state="VA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= EXACT_TOLERANCE, (
        f"VA tax diff ${tax_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@_skip_no_2023_graphs
@pytest.mark.requires_ots
@given(w2_income=st.integers(0, 500_000))
@settings(max_examples=100)
def test_oh_state_parity_2023(w2_income):
    """OH 2023 income tax is filing-status-independent; parity within $20 rounding."""
    ots = evaluate_return(year=2023, state="OH", w2_income=w2_income, backend="ots")
    graph = evaluate_return(
        year=2023,
        state="OH",
        w2_income=w2_income,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"OH AGI diff ${agi_diff:.2f} for w2=${w2_income}"
    )

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= STATE_TOLERANCE, (
        f"OH tax diff ${tax_diff:.2f} for w2=${w2_income}"
    )


# === State Parity Tests (2025) ===


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(PA_NO_FORGIVENESS_ABOVE + 1, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_pa_state_parity(w2_income, filing_status):
    """Compare PA state tax between OTS and Graph for 2025.

    PA uses a flat 3.07% tax on taxable income with no standard deduction
    or personal exemptions, so OTS and graph produce identical results.
    """
    ots = evaluate_return(
        year=2025,
        state="PA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2025,
        state="PA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"PA AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= EXACT_TOLERANCE, (
        f"PA tax diff ${tax_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_mi_state_parity(w2_income, filing_status):
    """MI 2025: graph differs from OTS by the line 9a exemptions, and only those.

    OTS applies none (tenforty-r91.10), so it is refused; this check lifts the
    refusal. MI-1040 line 9a gives $5,800 to the filer and a joint-return
    spouse, line 17 is 4.25% in whole dollars (book pages 5 and 10).
    """
    with pytest.MonkeyPatch.context() as patch:
        patch.setattr(
            ots_reference,
            "REFERENCE_OTS",
            replace(ots_reference.REFERENCE_OTS, refused_returns={}),
        )
        ots = evaluate_return(
            year=2025,
            state="MI",
            w2_income=w2_income,
            filing_status=filing_status,
            backend="ots",
        )
    graph = evaluate_return(
        year=2025,
        state="MI",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"MI AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )

    persons = 2 if filing_status == "Married/Joint" else 1
    taxable = max(0, ots.state_adjusted_gross_income - persons * 5_800)
    tax_diff = abs(graph.state_total_tax - 0.0425 * taxable)
    assert tax_diff <= 0.5 + EXACT_TOLERANCE, (
        f"MI tax diff ${tax_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(w2_income=st.integers(0, 500_000))
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_oh_state_parity(w2_income):
    """OH 2025: compare AGI everywhere and tax outside the OTS count defect."""
    ots = evaluate_return(year=2025, state="OH", w2_income=w2_income, backend="ots")
    graph = evaluate_return(
        year=2025,
        state="OH",
        w2_income=w2_income,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"OH AGI diff ${agi_diff:.2f} for w2=${w2_income}"
    )

    # r91.11: the same missing-count exclusion as the 2024 property above.
    if w2_income > 26_050:
        return

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= STATE_TOLERANCE, (
        f"OH tax diff ${tax_diff:.2f} for w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_nc_state_agi_parity(w2_income, filing_status):
    """NC AGI matches exactly — child deduction doesn't affect AGI."""
    ots = evaluate_return(
        year=2025,
        state="NC",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2025,
        state="NC",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"NC AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_nc_state_tax_parity(w2_income, filing_status):
    """NC 2025 tax agrees except where OTS lets taxable income go negative."""
    assert_state_parity("NC", 2025, filing_status, w2_income)


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_nj_state_agi_parity(w2_income, filing_status):
    """NJ AGI matches exactly — personal exemption doesn't affect AGI."""
    ots = evaluate_return(
        year=2025,
        state="NJ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2025,
        state="NJ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"NJ AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_nj_state_tax_parity(w2_income, filing_status):
    """NJ 2025 tax agrees up to the Tax Table, the regular exemption and the no-tax threshold."""
    assert_state_parity("NJ", 2025, filing_status, w2_income)


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_va_state_agi_parity(w2_income, filing_status):
    """VA AGI matches exactly — exemptions don't affect AGI."""
    ots = evaluate_return(
        year=2025,
        state="VA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2025,
        state="VA",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        state_facts=credit_neutral_facts("VA", filing_status),
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"VA AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_va_state_tax_parity(w2_income, filing_status):
    """VA 2025 tax agrees up to personal exemptions and OTS's unfloored taxable income."""
    assert_state_parity("VA", 2025, filing_status, w2_income)


# === OR State Parity Tests (2024) ===


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_or_state_agi_parity_2024(w2_income, filing_status):
    """OR 2024 AGI matches exactly — exemption credits don't affect AGI."""
    ots = evaluate_return(
        year=2024,
        state="OR",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        state="OR",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"OR AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_or_state_tax_parity_2024(w2_income, filing_status):
    """OR 2024 tax agrees within the existing table and rounding tolerance."""
    assert_state_parity("OR", 2024, filing_status, w2_income)


# === OR State Parity Tests (2025) ===


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_or_state_agi_parity(w2_income, filing_status):
    """OR 2025 AGI matches exactly — exemption credits don't affect AGI."""
    ots = evaluate_return(
        year=2025,
        state="OR",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2025,
        state="OR",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"OR AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_or_state_tax_parity(w2_income, filing_status):
    """OR 2025 tax agrees within the existing table and rounding tolerance."""
    assert_state_parity("OR", 2025, filing_status, w2_income)


# === Known state-parity defects (tests/parity/state_parity_policy.py) ===


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    "defect",
    [
        pytest.param(
            defect,
            id=defect.finding_id,
            marks=pytest.mark.xfail(
                reason=(
                    f"{defect.finding_id} ({defect.tracking}): "
                    f"{defect.signature.__doc__.splitlines()[0]}"
                ),
                strict=True,
            ),
        )
        for defect in SIGNATURES
    ],
)
@pytest.mark.requires_graph
def test_known_parity_defect_still_present(defect):
    """Burn-in: the witness agrees with its signature withdrawn only once the defect is fixed."""
    assert not unexcused_parity_violations(defect.witness, exclude=defect.finding_id)


@pytest.mark.requires_ots
@pytest.mark.parametrize("defect", SIGNATURES, ids=lambda defect: defect.finding_id)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_parity_witness_is_explained_by_its_signatures(defect):
    """Each witness activates its own signature and is fully explained with it."""
    assert defect.signature(defect.witness)
    assert not unexcused_parity_violations(defect.witness)


def test_parity_findings_are_unique_tracked_and_ots_ones_staged_and_witnessed():
    """Name each finding once, track it, and stage and witness every OTS one.

    An OTS finding needs a staged upstream report naming it and a strict-xfail
    legal-value witness of its own in this file.
    """
    finding_ids = [defect.finding_id for defect in SIGNATURES + RAW_FORM_SIGNATURES]
    assert len(finding_ids) == len(set(finding_ids))
    reports = (
        Path(__file__).parents[2] / "docs" / "upstream-ots-reports.md"
    ).read_text(encoding="utf-8")
    this_file = Path(__file__).read_text(encoding="utf-8")
    for defect in SIGNATURES:
        if defect.side == "ots":
            number = defect.tracking.removeprefix("upstream report ")
            assert number.isdigit(), defect
            assert f"## {number}. " in reports, defect
            assert defect.finding_id in reports, defect
            assert f'reason="{defect.finding_id}' in this_file, defect
        else:
            assert defect.tracking.startswith("tenforty-"), defect
    for defect in RAW_FORM_SIGNATURES:
        number = defect.tracking.removeprefix("upstream report ")
        assert number.isdigit(), defect
        assert f"## {number}. " in reports, defect
        assert defect.finding_id in reports, defect
        assert f'reason="{defect.finding_id}' in this_file, defect


# CA Form 540 line 31: "If your taxable income on line 19 is $100,000 or less,
# use the tax table" (2023-2025 booklets, line 31 instructions). The last row,
# $99,951 to $100,000, Single: 2023 $5,951, 2024 $5,840, 2025 $5,736. Line 32
# exemption credit, AGI under the phase-out threshold: $144, $149, $153. Line 64
# = row - credit. Wages are $100,000 plus the Single standard deduction ($5,363,
# $5,540, $5,706).
CA_TABLE_CEILING_CASES = [
    (2023, 105_363, 5_951 - 144),
    (2024, 105_540, 5_840 - 149),
    (2025, 105_706, 5_736 - 153),
]


@pytest.mark.xfail(
    reason="CA-OTS-SCHEDULE-AT-100K (upstream report 24): OTS CA_540 takes the Tax "
    "Table only below $100,000 of taxable income, where the form says $100,000 or less",
    strict=True,
)
@pytest.mark.requires_ots
@pytest.mark.parametrize(("year", "wages", "total_tax"), CA_TABLE_CEILING_CASES)
def test_ots_ca_taxable_income_of_exactly_100000_uses_the_tax_table(
    year, wages, total_tax
):
    """Line 31 at exactly $100,000 is the last Tax Table row."""
    result = evaluate_return(
        year=year, state="CA", filing_status="Single", w2_income=wages, backend="ots"
    )
    assert result.state_taxable_income == 100_000
    assert result.state_total_tax == total_tax


# NJ filing threshold: no tax is due at or below $10,000 single (2024 NJ-1040
# instructions, p.3 and p.22). OTS taxes gross income of exactly $10,000;
# graph applies the threshold at and below it.


@pytest.mark.xfail(
    reason="NJ-OTS-THRESHOLD-BOUNDARY (upstream report 10): OTS zeroes NJ tax only when gross income "
    "is strictly below the filing threshold, so it taxes exactly $10,000",
    strict=True,
)
@pytest.mark.parametrize("year", [2024, 2025])
def test_ots_nj_owes_no_tax_at_the_filing_threshold(year):
    """NJ Single, $10,000 gross income: at the threshold no tax is due."""
    result = evaluate_return(
        year=year, state="NJ", filing_status="Single", w2_income=10_000, backend="ots"
    )
    assert result.state_total_tax == pytest.approx(0.0, abs=1.0)


@pytest.mark.xfail(
    reason="NJ-OTS-TABLE-ROW-EDGE (upstream report 22): OTS prices taxable income on a "
    "Tax Table row's lower edge as the row below",
    strict=True,
)
@pytest.mark.parametrize("year", [2024, 2025])
def test_ots_nj_prices_a_row_edge_in_its_own_row(year):
    """NJ Single, $50,000 wages: line 42 is $49,000.

    Published table row (NJ-1040 instructions 2024 and 2025, Tax Table): row
    "49,000 / 49,050", status 1 or 3, tax $1,216.
    """
    result = evaluate_return(
        year=year, state="NJ", filing_status="Single", w2_income=50_000, backend="ots"
    )
    assert result.state_total_tax == pytest.approx(1_216.0, abs=0.5)


@skip_if_graph_unavailable
@pytest.mark.parametrize("year", [2024, 2025])
def test_graph_nj_owes_no_tax_below_the_filing_threshold(year):
    """NJ Single, $9,999 gross income: below the threshold no tax is due."""
    result = evaluate_return(
        year=year,
        state="NJ",
        filing_status="Single",
        w2_income=9_999,
        backend="graph",
        allow_unvalidated=True,
    )
    assert result.state_total_tax == pytest.approx(0.0, abs=1.0)


# Direct legal-value witnesses for the other OTS findings and their graph
# counterparts: each asserts the figure the cited instruction gives.


@pytest.mark.xfail(
    reason="NC-OTS-NEGATIVE-TAX (upstream report 6): OTS multiplies negative NC "
    "taxable income by the flat rate instead of entering zero on line 15",
    strict=True,
)
@pytest.mark.parametrize("year", [2024, 2025])
def test_ots_nc_tax_is_zero_when_taxable_income_is_not_positive(year):
    """NC Single, no wages: D-400 line 15 "If zero or less, enter a zero"."""
    result = evaluate_return(
        year=year, state="NC", filing_status="Single", w2_income=0, backend="ots"
    )
    assert result.state_total_tax == pytest.approx(0.0, abs=1.0)


@pytest.mark.xfail(
    reason="VA-OTS-BELOW-THRESHOLD (upstream report 7): OTS leaves line 18 at "
    "the rate-schedule tax when VAGI is below the filing threshold",
    strict=True,
)
@pytest.mark.parametrize("year", [2024, 2025])
def test_ots_va_owes_no_tax_below_the_filing_threshold(year):
    """VA MFJ, $20,000 VAGI, below the $23,900 threshold: "Enter $0 as your tax"."""
    result = evaluate_return(
        year=year,
        state="VA",
        filing_status="Married/Joint",
        w2_income=20_000,
        backend="ots",
    )
    assert result.state_total_tax == pytest.approx(0.0, abs=1.0)


@skip_if_graph_unavailable
@pytest.mark.parametrize("year", [2024, 2025])
def test_graph_va_owes_no_tax_below_the_filing_threshold(year):
    """VA MFJ, $20,000 VAGI, below the $23,900 threshold: "Enter $0 as your tax"."""
    result = evaluate_return(
        year=year,
        state="VA",
        filing_status="Married/Joint",
        w2_income=20_000,
        backend="graph",
        allow_unvalidated=True,
        state_facts=credit_neutral_facts("VA", "Married/Joint"),
    )
    assert result.state_total_tax == pytest.approx(0.0, abs=1.0)


@pytest.mark.xfail(
    reason="NY-OTS-TABLE-ABOVE-65K (upstream report 8): OTS prices taxable "
    "income of $65,000 or more from the $50 tax table",
    strict=True,
)
def test_ots_ny_uses_the_rate_schedule_from_65000():
    """NY 2024 Single, $89,000 wages: line 38 is $81,000, so the rate schedule.

    IT-201-I p.33: $4,271 plus 6% of the excess over $80,650 = $4,292. No
    household credit at this income, so line 46 is $4,292.
    """
    result = evaluate_return(
        year=2024, state="NY", filing_status="Single", w2_income=89_000, backend="ots"
    )
    assert result.state_total_tax == pytest.approx(4_292.0, abs=0.5)


# NY household credit, IT-201-I p.12 tables 1 and 2: rows read "If your federal
# adjusted gross income ... is over: but not over", so federal AGI equal to a
# row's ceiling takes that row. The rows are the same in every IT-201-I from
# 2018 to 2025. Independent derivation, the arithmetic in
# docs/validation/derivations/ny-household-credit-boundaries.md.
NY_HOUSEHOLD_CREDIT_OTS_YEARS = range(2018, 2026)
NY_HOUSEHOLD_CREDIT_BOUNDARY = pytest.mark.xfail(
    reason="NY-OTS-HOUSEHOLD-CREDIT-BOUNDARY (upstream report 28): OTS tests federal "
    "AGI with < against each household credit row ceiling, so AGI on the ceiling "
    "gets the next row's credit",
    strict=True,
    raises=AssertionError,
)
NY_TABLE_1_CEILINGS = tuple(
    (int(ceiling), credit) for ceiling, credit in NY_HOUSEHOLD_CREDIT_TABLE_1
)
# Table 2, column 2 (you and your spouse, no dependents), at each row ceiling.
NY_TABLE_2_TWO_PERSON_CEILINGS = (
    (5_000, 105),
    (6_000, 90),
    (7_000, 80),
    (20_000, 75),
    (22_000, 70),
    (25_000, 60),
    (28_000, 45),
    (32_000, 25),
)


def _ots_ny_state(year, status, wages, household_size):
    """OTS IT-201 lines for a W-2-only return of the given household size.

    Goes through ``evaluate_form`` so OTS's ``Exemptions`` (its household
    count) can be set: the typed map does not pass it (tenforty-r91.5). Line
    36 is set to 0 explicitly: the 2018-2020 input default otherwise enters
    $2,000 of dependent exemptions. A wrong line 19 fails outright, so a strict
    xfail cannot absorb it.
    """
    from tests.fixtures.ots_reference import evaluate_form

    wage_line = "L1" if year < 2022 else "L1a"
    state = evaluate_form(
        year,
        "US_1040",
        "NY_IT201",
        {"Status": status, wage_line: wages},
        {"Exemptions": household_size, "L36": 0},
    )["state"]
    if state["L19"] != wages:
        pytest.fail(f"OTS line 19 is {state['L19']}, not the ${wages} of wages")
    return state


def _ots_ny_line_40(year, status, wages, household_size):
    """OTS IT-201 line 40; see ``_ots_ny_state``."""
    return _ots_ny_state(year, status, wages, household_size).get("L40", 0.0)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", NY_HOUSEHOLD_CREDIT_OTS_YEARS)
@pytest.mark.parametrize(
    ("status", "household_size", "wages", "credit"),
    [("Single", 1, *row) for row in NY_TABLE_1_CEILINGS]
    + [("Married/Joint", 2, *row) for row in NY_TABLE_2_TWO_PERSON_CEILINGS],
)
def test_ots_ny_household_credit_a_dollar_under_each_ceiling(
    year, status, household_size, wages, credit
):
    """A dollar under a row's ceiling OTS gives the row's credit.

    The control for the strict xfails below: it shows the line 40 probe
    works, so they fail on the ceiling alone.
    """
    assert _ots_ny_line_40(year, status, wages - 1, household_size) == credit


@NY_HOUSEHOLD_CREDIT_BOUNDARY
@pytest.mark.requires_ots
@pytest.mark.parametrize("year", NY_HOUSEHOLD_CREDIT_OTS_YEARS)
@pytest.mark.parametrize(("wages", "credit"), NY_TABLE_1_CEILINGS)
def test_ots_ny_single_household_credit_includes_the_row_ceiling(year, wages, credit):
    """Table 1, Single: federal AGI on a row's ceiling takes that row's credit."""
    assert _ots_ny_line_40(year, "Single", wages, 1) == credit


@NY_HOUSEHOLD_CREDIT_BOUNDARY
@pytest.mark.requires_ots
@pytest.mark.parametrize("year", NY_HOUSEHOLD_CREDIT_OTS_YEARS)
@pytest.mark.parametrize(("wages", "credit"), NY_TABLE_2_TWO_PERSON_CEILINGS)
def test_ots_ny_joint_household_credit_includes_the_row_ceiling(year, wages, credit):
    """Table 2, Married/Joint, household of two: the row ceiling takes that row."""
    assert _ots_ny_line_40(year, "Married/Joint", wages, 2) == credit


@NY_HOUSEHOLD_CREDIT_BOUNDARY
@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("wages", "total_tax"), [(20_000, 456), (25_000, 732), (28_000, 917)]
)
def test_ots_ny_single_line_46_at_household_credit_ceilings(year, wages, total_tax):
    """NY Single, wages on a table 1 ceiling: line 46 is the table row less the row's credit.

    Line 38 is wages less the $8,000 standard deduction (IT-201-I p.11). NYS
    tax table rows (Single): 12,000-12,050 $501; 17,000-17,050 $772;
    20,000-20,050 $937. Credits $45, $40, $20 (table 1): $456, $732, $917.
    """
    result = evaluate_return(
        year=year, state="NY", filing_status="Single", w2_income=wages, backend="ots"
    )
    assert result.state_total_tax == pytest.approx(total_tax, abs=0.5)


# NY household credit table 3 (married filing separately), IT-201-I p.12 (2024
# and 2025; the same cells in every IT-201-I from 2018) and p.13 notes 3 and 5:
# table 2 halved and rounded to whole dollars, plus $8, $5 or $3 for each
# person over seven. Published table rows, transcribed in
# docs/validation/derivations/ny-household-credit-table-3.md and held in
# NY_HOUSEHOLD_CREDIT_TABLE_3. Each probe is a federal AGI inside a row, clear
# of both ceilings. A separate household counts you and your spouse, so it
# starts at column 2.
(NY_TABLE_3_DEFECT,) = (
    defect
    for defect in RAW_FORM_SIGNATURES
    if defect.finding_id == "NY-OTS-HOUSEHOLD-CREDIT-TABLE-3"
)
NY_TABLE_3_PROBES = (4_000, 5_500, 6_500, 13_000, 21_000, 23_500, 26_500, 30_000)
NY_TABLE_3_HOUSEHOLDS = range(2, 10)


def _ny_table_3_case(year, wages, household_size):
    return {
        "form": "NY_IT201",
        "year": year,
        "status": "Married/Sep",
        "federal_agi": wages,
        "household": household_size,
    }


def _ny_table_3_ots_delta(year, wages, household_size):
    """Return the signature's OTS-minus-printed line 40 delta for one cell (0 if none)."""
    model = NY_TABLE_3_DEFECT.signature(_ny_table_3_case(year, wages, household_size))
    return model["L40"].minimum if model else 0.0


def _ny_table_3_cells(*, ots_differs):
    return [
        pytest.param(year, wages, household, id=f"{year}-{wages}-{household}")
        for year in NY_HOUSEHOLD_CREDIT_OTS_YEARS
        for wages in NY_TABLE_3_PROBES
        for household in NY_TABLE_3_HOUSEHOLDS
        if (_ny_table_3_ots_delta(year, wages, household) != 0.0) == ots_differs
    ]


NY_HOUSEHOLD_CREDIT_TABLE_3_XFAIL = pytest.mark.xfail(
    reason="NY-OTS-HOUSEHOLD-CREDIT-TABLE-3 (upstream report 29): OTS computes table 3 "
    "as column 1 plus $8, $5 or $3 a person, not the printed rounded amounts",
    strict=True,
    raises=AssertionError,
)


def test_ny_table_3_signature_is_raw_form_only():
    """The table 3 signature grants typed parity returns nothing.

    It lives in RAW_FORM_SIGNATURES, not SIGNATURES, and its model is empty
    for a typed parity case.
    """
    assert all(
        defect.finding_id != NY_TABLE_3_DEFECT.finding_id for defect in SIGNATURES
    )
    typed = {"state": "NY", "year": 2024, "status": "Married/Sep", "w2": 13_000}
    assert NY_TABLE_3_DEFECT.signature(typed) == {}
    assert NY_TABLE_3_DEFECT.signature(NY_TABLE_3_DEFECT.witness)
    assert NY_TABLE_3_DEFECT.tracking == "upstream report 29"


def test_ny_table_3_signature_leaves_row_ceilings_and_other_statuses_alone():
    """Ceilings are report 28's; other statuses and households of one are out."""
    for ceiling, _, _ in NY_HOUSEHOLD_CREDIT_TABLE_3:
        assert NY_TABLE_3_DEFECT.signature(_ny_table_3_case(2025, ceiling, 5)) == {}
    single = {**_ny_table_3_case(2025, 13_000, 5), "status": "Single"}
    assert NY_TABLE_3_DEFECT.signature(single) == {}
    assert NY_TABLE_3_DEFECT.signature(_ny_table_3_case(2025, 13_000, 1)) == {}
    assert NY_TABLE_3_DEFECT.signature(_ny_table_3_case(2017, 13_000, 5)) == {}


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    ("year", "wages", "household_size"), _ny_table_3_cells(ots_differs=False)
)
def test_ots_ny_separate_household_credit_on_unrounded_table_3_cells(
    year, wages, household_size
):
    """Table 3 cells where the signature models no defect: OTS gives the printed cell.

    The control for the strict xfails below: it shows the line 40 probe works,
    so they fail on the cell alone.
    """
    printed = ny_table_3_printed_credit(wages, household_size)
    assert _ots_ny_line_40(year, "Married/Sep", wages, household_size) == printed


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    ("year", "wages", "household_size"), _ny_table_3_cells(ots_differs=True)
)
def test_ots_ny_table_3_signature_is_exact(year, wages, household_size):
    """On every modeled cell, OTS's line 40 is the printed cell plus the signature."""
    printed = ny_table_3_printed_credit(wages, household_size)
    delta = _ny_table_3_ots_delta(year, wages, household_size)
    observed = _ots_ny_line_40(year, "Married/Sep", wages, household_size)
    assert observed == printed + delta


@NY_HOUSEHOLD_CREDIT_TABLE_3_XFAIL
@pytest.mark.requires_ots
@pytest.mark.parametrize(
    ("year", "wages", "household_size"), _ny_table_3_cells(ots_differs=True)
)
def test_ots_ny_separate_household_credit_is_the_printed_table_3_amount(
    year, wages, household_size
):
    """Table 3, Married/Sep: line 40 is the printed whole-dollar amount.

    Any amount other than the printed cell or the signature's recorded OTS
    amount fails outright rather than counting as this defect.
    """
    printed = ny_table_3_printed_credit(wages, household_size)
    recorded = printed + _ny_table_3_ots_delta(year, wages, household_size)
    observed = _ots_ny_line_40(year, "Married/Sep", wages, household_size)
    if observed not in (printed, recorded):
        pytest.fail(
            f"OTS line 40 is {observed}: neither the printed {printed} nor the "
            f"recorded OTS amount {recorded}"
        )
    assert observed == printed


# Each tuple: wages, household, line 46. Line 38 is wages less the $8,000
# standard deduction (IT-201-I p.11); NYS tax table rows (Single or married
# filing separately): 5,000-5,050 $201; 18,500-18,550 $854; 22,000-22,050
# $1,047; 13,000-13,050 $554. Table 3 credits $60, $35, $25 + 2 x $3 = $31 and
# $45. The derivation document has the arithmetic. Line 39 exceeds both
# credits in every case, so OTS's line 46 is the printed line 46 less the
# signature's line 40 delta.
NY_TABLE_3_LINE_46 = [(13_000, 5, 141), (26_500, 7, 819), (30_000, 9, 1_016)]


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2024, 2025])
def test_ots_ny_separate_line_46_on_an_unrounded_table_3_cell(year):
    """Wages $21,000, household of four: $554 less table 3's $45 is $509."""
    line_46 = _ots_ny_state(year, "Married/Sep", 21_000, 4)["L46"]
    assert line_46 == pytest.approx(509, abs=0.5)


@NY_HOUSEHOLD_CREDIT_TABLE_3_XFAIL
@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(("wages", "household_size", "total_tax"), NY_TABLE_3_LINE_46)
def test_ots_ny_separate_line_46_uses_the_printed_table_3_amount(
    year, wages, household_size, total_tax
):
    """Married/Sep, spouse with no AGI: line 46 is line 39 less the printed credit."""
    recorded = total_tax - _ny_table_3_ots_delta(year, wages, household_size)
    line_46 = _ots_ny_state(year, "Married/Sep", wages, household_size)["L46"]
    if not (
        line_46 == pytest.approx(total_tax, abs=0.5)
        or line_46 == pytest.approx(recorded, abs=0.5)
    ):
        pytest.fail(
            f"OTS line 46 is {line_46}: neither the printed {total_tax} nor the "
            f"recorded OTS amount {recorded}"
        )
    assert line_46 == pytest.approx(total_tax, abs=0.5)


# OTS mapping defects (ours). Each asserts the form's figure on the OTS backend,
# computed by hand from the cited instructions, and xfails until src/tenforty
# passes OTS what it needs. When one flips, return the excluded filing status
# to the state's parity strategy above and keep the test as a regression.


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_ma_married_joint_gets_joint_exemption():
    """MA 2024 MFJ, $20,000 wages: Form 1 line 2a allows $8,800.

    Line 19 is line 10 less line 11 (7.65% of wages, $1,530; tenforty-b72.6)
    and the $8,800 joint exemption: $9,670.

    Regression for MAP-MA-STATUS (tenforty-r91.2): without filing_status in the
    MA_1 input map OTS read its template default and computed every return as Single.
    """
    result = evaluate_return(
        year=2024,
        state="MA",
        filing_status="Married/Joint",
        w2_income=20_000,
        backend="ots",
    )
    assert result.state_taxable_income == pytest.approx(9_670.0, abs=1.0)


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_nj_married_joint_gets_two_exemptions():
    """NJ 2024 MFJ, $50,000 wages: two $1,000 regular exemptions leave $48,000.

    Regression for MAP-NJ-STATUS (tenforty-r91.3): without filing_status in the
    NJ_1040 input map OTS read its template default and computed every return as Single.
    """
    result = evaluate_return(
        year=2024,
        state="NJ",
        filing_status="Married/Joint",
        w2_income=50_000,
        backend="ots",
    )
    assert result.state_taxable_income == pytest.approx(48_000.0, abs=1.0)


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_va_single_gets_single_deduction():
    """VA 2024 Single, $50,000 wages: $8,500 deduction and one $930 exemption leave $40,570.

    Regression for MAP-VA-STATUS (tenforty-r91.4): without filing_status in the
    VA_760 input map OTS read its template default and computed every return as
    Married/Joint.
    """
    result = evaluate_return(
        year=2024,
        state="VA",
        filing_status="Single",
        w2_income=50_000,
        backend="ots",
    )
    assert result.state_taxable_income == pytest.approx(40_570.0, abs=1.0)


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_ma_married_separate_reports_state_agi():
    """MA 2024 Married/Sep, $60,000 wages: state AGI is the $60,000 of wages.

    With wages only, Form 1 line 10 (total 5.0% income) is the wages and the
    No Tax Status AGI worksheet adds nothing to it. Regression for
    tenforty-r91.8: the output map read AGI from that worksheet, which OTS
    fills only for Single, Head_of_House and Married/Joint, so once filing
    status reached MA_1 a Married/Sep return reported 0.0.
    """
    result = evaluate_return(
        year=2024,
        state="MA",
        filing_status="Married/Sep",
        w2_income=60_000,
        backend="ots",
    )
    assert result.state_adjusted_gross_income == pytest.approx(60_000.0, abs=1.0)


@pytest.mark.xfail(
    reason="MAP-NY-EXEMPTIONS (tenforty-r91.5): the NY_IT201 input map never sets OTS's Exemptions, "
    "which its household credit formula reads as household size",
    strict=True,
)
def test_ots_ny_married_joint_household_credit_counts_both_spouses():
    """NY 2024 MFJ, $30,000 wages: Table 2 two-exemption column gives a $25 credit.

    Taxable income is $13,950; the tax table prices its $13,950-$14,000 row at
    4% of $13,975 = $559, so line 46 is $559 - $25 = $534.
    """
    result = evaluate_return(
        year=2024,
        state="NY",
        filing_status="Married/Joint",
        w2_income=30_000,
        backend="ots",
    )
    assert result.state_total_tax == pytest.approx(534.0, abs=1.0)


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_or_married_joint_gets_two_exemption_credits():
    """OR 2024 MFJ, $13,000 wages: two $249 credits exceed the tax, so none is due.

    No federal tax to subtract; taxable income is $13,000 - $5,495 = $7,505,
    whose published [7,500,7,600) column-J tax is $359, below $498.
    Conditional source derivation: docs/validation/derivations/or-2024-2025.md,
    spouse-credit witnesses (2024 OR-40 instructions p.26; credit p.18).
    """
    result = evaluate_return(
        year=2024,
        state="OR",
        filing_status="Married/Joint",
        w2_income=13_000,
        backend="ots",
    )
    assert result.state_total_tax == pytest.approx(0.0, abs=1.0)


# === AZ State Parity Tests (2024) ===


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_az_state_agi_parity_2024(w2_income, filing_status):
    """AZ 2024 AGI matches exactly — exemptions don't affect AGI."""
    ots = evaluate_return(
        year=2024,
        state="AZ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        state="AZ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"AZ AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_az_state_tax_parity_2024(w2_income, filing_status):
    """AZ 2024 total tax matches — flat 2.5% rate, no exemption divergence."""
    ots = evaluate_return(
        year=2024,
        state="AZ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2024,
        state="AZ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= EXACT_TOLERANCE, (
        f"AZ tax diff ${tax_diff:.2f} for {filing_status} w2=${w2_income}"
    )


# === AZ State Parity Tests (2025) ===


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_az_state_agi_parity(w2_income, filing_status):
    """AZ 2025 AGI matches exactly — exemptions don't affect AGI."""
    ots = evaluate_return(
        year=2025,
        state="AZ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2025,
        state="AZ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    agi_diff = abs(ots.state_adjusted_gross_income - graph.state_adjusted_gross_income)
    assert agi_diff <= EXACT_TOLERANCE, (
        f"AZ AGI diff ${agi_diff:.2f} for {filing_status} w2=${w2_income}"
    )


@pytest.mark.requires_ots
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_az_state_tax_parity(w2_income, filing_status):
    """AZ 2025 total tax matches — flat 2.5% rate, no exemption divergence."""
    ots = evaluate_return(
        year=2025,
        state="AZ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="ots",
    )
    graph = evaluate_return(
        year=2025,
        state="AZ",
        w2_income=w2_income,
        filing_status=filing_status,
        backend="graph",
        allow_unvalidated=True,
    )

    tax_diff = abs(ots.state_total_tax - graph.state_total_tax)
    assert tax_diff <= EXACT_TOLERANCE, (
        f"AZ tax diff ${tax_diff:.2f} for {filing_status} w2=${w2_income}"
    )


# === CA State (Graph Strictness) ===


@skip_if_graph_unavailable
def test_ca_graph_requires_all_imports():
    """Graph backend should load the full CA import closure."""
    result = evaluate_return(
        year=2024,
        state="CA",
        w2_income=100_000,
        backend="graph",
        allow_unvalidated=True,
    )
    assert result.state_total_tax > 0


# === 2025 Sanity Tests (Graph Only) ===


def _evaluate_2025_graph(w2_income, filing_status="Single", state=None):
    """Evaluate 2025 through its supported public graph API."""
    result = evaluate_return(
        year=2025,
        w2_income=w2_income,
        filing_status=filing_status,
        state=state,
        backend="graph",
        allow_unvalidated=True,
    )
    return {
        "federal_adjusted_gross_income": result.federal_adjusted_gross_income,
        "federal_total_tax": result.federal_total_tax,
        "state_adjusted_gross_income": result.state_adjusted_gross_income
        if state == "CA"
        else 0.0,
        "state_total_tax": result.state_total_tax if state == "CA" else 0.0,
    }


@skip_if_graph_unavailable
@given(
    w2_income=st.integers(0, 500_000),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
)
@settings(max_examples=100)
def test_2025_federal_sanity(w2_income, filing_status):
    """Sanity check 2025 federal calculations."""
    result = _evaluate_2025_graph(w2_income, filing_status)
    assert result["federal_total_tax"] >= 0, "Tax should be non-negative"
    assert abs(result["federal_adjusted_gross_income"] - w2_income) < 1, (
        f"AGI should equal W2 for simple case: {result['federal_adjusted_gross_income']} != {w2_income}"
    )
    assert result["federal_total_tax"] <= w2_income, "Tax should be less than income"


@skip_if_graph_unavailable
def test_2025_vs_2024_brackets():
    """Compare 2024 vs 2025 to verify bracket inflation."""
    for income in [50_000, 100_000, 200_000, 500_000]:
        r24 = evaluate_return(year=2024, w2_income=income, backend="graph")
        r25 = _evaluate_2025_graph(income)
        assert r25["federal_total_tax"] <= r24.federal_total_tax + 100, (
            f"2025 tax should be <= 2024 tax at income ${income}: "
            f"2024=${r24.federal_total_tax:.0f}, 2025=${r25['federal_total_tax']:.0f}"
        )


@skip_if_graph_unavailable
def test_ca_2025_sanity():
    """Sanity check CA 2025 (graph only, no OTS)."""
    result = _evaluate_2025_graph(100_000, state="CA")
    assert result["state_total_tax"] >= 0


@pytest.mark.requires_ots
@given(
    year=st.sampled_from([2024, 2025]),
    filing_status=st.sampled_from(["Single", "Married/Joint"]),
    w2_income=st.integers(60_000, 400_000),
    iso=st.sampled_from([0, 150_000, 400_000]),
    salt=st.integers(0, 30_000),
    regular_tax=st.integers(0, 80_000),
    amt_share=st.sampled_from([0.0, 0.4, 1.0]),
)
@settings(max_examples=200, deadline=None)
@pytest.mark.requires_graph
@pytest.mark.requires_ots_reference
def test_federal_itemized_parity(
    year, filing_status, w2_income, iso, salt, regular_tax, amt_share
):
    """Both engines honour federal_itemized's AMT amount (F12 resolved).

    Bounded at 200 examples: a cross-backend value comparison, not an invariant.
    OTS cannot carry amt above regular_tax, so the draw keeps amt within it.
    """
    from tenforty import FederalItemized

    amounts = FederalItemized(
        regular_tax=regular_tax, amt=round(regular_tax * amt_share)
    )
    call = {
        "year": year,
        "filing_status": filing_status,
        "w2_income": w2_income,
        "incentive_stock_option_gains": iso,
        "state_and_local_taxes": salt,
        "federal_itemized": amounts,
    }
    ots = evaluate_return(**call, backend="ots")
    graph = evaluate_return(**call, backend="graph", allow_unvalidated=True)
    for field in ("federal_taxable_income", "federal_amt", "federal_total_tax"):
        diff = abs(getattr(ots, field) - getattr(graph, field))
        assert diff <= EXACT_TOLERANCE, f"{field} differs by ${diff:.2f} for {call}"
