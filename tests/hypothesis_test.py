# ruff: noqa: D100, D103
import pytest
from hypothesis import assume, example, given, settings
from hypothesis import strategies as st

from tenforty.backends.graph import GraphBackend
from tenforty.core import ots_drops_input, ots_reads_input
from tenforty.models import (
    OTSFilingStatus,
    OTSState,
    UnsupportedInputError,
)
from tenforty.ots_state_gaps import ots_state_input_gap
from tests.fixtures import ots_reference

from .fixtures.helpers import is_state_supported

SUPPORTED_YEARS = list(ots_reference.REFERENCE_OTS.years)
SUPPORTED_STATES = [e.value for e in OTSState]


# Verify that federal tax increases monotonically as w2 income increases.
# :For all years, for all filing statuses.
# 2024 tax brackets for Single filer:
#   10%: $0 - $11,600
#   12%: $11,601 - $47,150
#   22%: $47,151 - $100,525
#   24%: $100,526 - $191,950
#   32%: $191,951 - $243,725
#   35%: $243,726 - $609,350
#   37%: $609,351+
@example(w2_income=11600, w2_increment=1, year=2024, filing_status="Single")
@example(w2_income=47150, w2_increment=1, year=2024, filing_status="Single")
@example(w2_income=100525, w2_increment=1, year=2024, filing_status="Single")
@example(w2_income=191950, w2_increment=1, year=2024, filing_status="Single")
@example(w2_income=0, w2_increment=0, year=2024, filing_status="Single")
@settings(deadline=None)  # inherit profile example count (ci=500, deep=10k)
@given(
    w2_income=st.integers(min_value=0, max_value=1_000_000),  # base w2_income
    w2_increment=st.integers(min_value=0, max_value=500_000),  # w2_income increment
    #
    year=st.sampled_from(SUPPORTED_YEARS),
    filing_status=st.sampled_from([e.value for e in OTSFilingStatus]),
)
@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_w2_monotonicity(
    w2_income,
    w2_increment,
    year,
    filing_status,
):
    result1 = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        w2_income=w2_income,
        backend="ots",
    )

    result2 = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        w2_income=w2_income + w2_increment,
        backend="ots",
    )
    assert result1.total_tax <= result2.total_tax


# Verify that federal tax increases monotonically as any income sources
# increase.
# :For all years, for all filing statuses.
# NOTE: Qualified dividends are excluded from this test because they receive
#       preferential capital gains tax rates (0%/15%/20%), which can result in
#       lower total tax than the same amount as ordinary income. This is correct
#       per IRS rules, not a bug.
@example(
    year=2024,
    filing_status="Single",
    w2_income=50000.0,
    w2_increment=1000.0,
    taxable_interest=0.0,
    interest_increment=0.0,
    ordinary_dividends=0.0,
    ordinary_dividends_increment=0.0,
    short_term_capital_gains=0.0,
    short_term_increment=0.0,
    long_term_capital_gains=0.0,
    long_term_increment=0.0,
    schedule_1_income=0.0,
    schedule_1_increment=0.0,
    incentive_stock_option_gains=0.0,
    iso_gains_increment=0.0,
)
@settings(deadline=None)  # inherit profile example count (ci=500, deep=10k)
@given(
    year=st.sampled_from(SUPPORTED_YEARS),
    filing_status=st.sampled_from([e.value for e in OTSFilingStatus]),
    w2_income=st.floats(
        min_value=0.0, max_value=1_000_000.0, allow_nan=False, allow_infinity=False
    ),
    w2_increment=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    taxable_interest=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    interest_increment=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    ordinary_dividends=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    ordinary_dividends_increment=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    short_term_capital_gains=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    short_term_increment=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    long_term_capital_gains=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    long_term_increment=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    schedule_1_income=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    schedule_1_increment=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    incentive_stock_option_gains=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
    iso_gains_increment=st.floats(
        min_value=0.0, max_value=500_000.0, allow_nan=False, allow_infinity=False
    ),
)
@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_federal_tax_monotonicity(
    year,
    filing_status,
    w2_income,
    w2_increment,
    taxable_interest,
    interest_increment,
    ordinary_dividends,
    ordinary_dividends_increment,
    short_term_capital_gains,
    short_term_increment,
    long_term_capital_gains,
    long_term_increment,
    schedule_1_income,
    schedule_1_increment,
    incentive_stock_option_gains,
    iso_gains_increment,
):
    if not ots_reads_input("incentive_stock_option_gains", year, OTSState.NONE):
        incentive_stock_option_gains = iso_gains_increment = 0.0
    base_result = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        w2_income=w2_income,
        taxable_interest=taxable_interest,
        ordinary_dividends=ordinary_dividends,
        short_term_capital_gains=short_term_capital_gains,
        long_term_capital_gains=long_term_capital_gains,
        schedule_1_income=schedule_1_income,
        incentive_stock_option_gains=incentive_stock_option_gains,
        backend="ots",
    )

    incremented_result = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        w2_income=w2_income + w2_increment,
        taxable_interest=taxable_interest + interest_increment,
        ordinary_dividends=ordinary_dividends + ordinary_dividends_increment,
        short_term_capital_gains=short_term_capital_gains + short_term_increment,
        long_term_capital_gains=long_term_capital_gains + long_term_increment,
        schedule_1_income=schedule_1_income + schedule_1_increment,
        incentive_stock_option_gains=incentive_stock_option_gains + iso_gains_increment,
        backend="ots",
    )

    assert base_result.total_tax <= incremented_result.total_tax


# Some basic fed + state tire kicking.
# Show each known legacy warning once per location across generated cases.
@pytest.mark.filterwarnings(
    "default:itemized_deductions is deprecated:tenforty.models.LegacyItemizedDeductionsWarning"
)
@pytest.mark.filterwarnings("default:state_adjustment is deprecated:DeprecationWarning")
@example(
    year=2024,
    state="CA",
    filing_status="Single",
    num_dependents=0,
    w2_income=75000.0,
    taxable_interest=0.0,
    qualified_dividends=0.0,
    ordinary_dividends=0.0,
    short_term_capital_gains=0.0,
    long_term_capital_gains=0.0,
    schedule_1_income=0.0,
    itemized_deductions=0.0,
    state_adjustment=0.0,
    incentive_stock_option_gains=0.0,
)
@example(
    year=2024,
    state=None,
    filing_status="Married/Joint",
    num_dependents=2,
    w2_income=150000.0,
    taxable_interest=1000.0,
    qualified_dividends=5000.0,
    ordinary_dividends=5000.0,
    short_term_capital_gains=0.0,
    long_term_capital_gains=10000.0,
    schedule_1_income=0.0,
    itemized_deductions=25000.0,
    state_adjustment=0.0,
    incentive_stock_option_gains=0.0,
)
@settings(deadline=None)  # inherit profile example count (ci=500, deep=10k)
@given(
    year=st.sampled_from(SUPPORTED_YEARS),
    state=st.sampled_from(SUPPORTED_STATES),
    filing_status=st.sampled_from([e.value for e in OTSFilingStatus]),
    num_dependents=st.integers(min_value=0, max_value=10),
    w2_income=st.floats(
        min_value=0, max_value=1e6, allow_nan=False, allow_infinity=False
    ),
    taxable_interest=st.floats(
        min_value=0, max_value=2e5, allow_nan=False, allow_infinity=False
    ),
    qualified_dividends=st.floats(
        min_value=0, max_value=2e5, allow_nan=False, allow_infinity=False
    ),
    ordinary_dividends=st.floats(
        min_value=0, max_value=2e5, allow_nan=False, allow_infinity=False
    ),
    short_term_capital_gains=st.floats(
        min_value=0, max_value=1e6, allow_nan=False, allow_infinity=False
    ),
    long_term_capital_gains=st.floats(
        min_value=0, max_value=1e6, allow_nan=False, allow_infinity=False
    ),
    schedule_1_income=st.floats(
        min_value=0, max_value=1e5, allow_nan=False, allow_infinity=False
    ),
    itemized_deductions=st.floats(
        min_value=0, max_value=1e5, allow_nan=False, allow_infinity=False
    ),
    state_adjustment=st.floats(
        min_value=-5000, max_value=5000, allow_nan=False, allow_infinity=False
    ),
    incentive_stock_option_gains=st.floats(
        min_value=0, max_value=1e6, allow_nan=False, allow_infinity=False
    ),
)
@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_evaluate_return_properties(
    year,
    state,
    filing_status,
    num_dependents,
    w2_income,
    taxable_interest,
    qualified_dividends,
    ordinary_dividends,
    short_term_capital_gains,
    long_term_capital_gains,
    schedule_1_income,
    itemized_deductions,
    state_adjustment,
    incentive_stock_option_gains,
):
    assume(is_state_supported(year, state, filing_status))
    if not ots_reads_input("incentive_stock_option_gains", year, OTSState.NONE):
        incentive_stock_option_gains = 0.0
    if ots_drops_input("state_adjustment", year, OTSState(state)):
        state_adjustment = 0.0
    gaps = {
        name
        for name in (
            "num_dependents",
            "taxable_interest",
            "qualified_dividends",
            "ordinary_dividends",
            "short_term_capital_gains",
            "long_term_capital_gains",
            "itemized_deductions",
        )
        if ots_state_input_gap(name, year, state)
    }
    num_dependents = 0 if "num_dependents" in gaps else num_dependents
    taxable_interest = 0.0 if "taxable_interest" in gaps else taxable_interest
    if gaps & {"qualified_dividends", "ordinary_dividends"}:
        qualified_dividends = ordinary_dividends = 0.0
    if "short_term_capital_gains" in gaps:
        short_term_capital_gains = 0.0
    if "long_term_capital_gains" in gaps:
        long_term_capital_gains = 0.0
    itemized_deductions = 0.0 if "itemized_deductions" in gaps else itemized_deductions
    try:
        result = ots_reference.evaluate_return(
            year=year,
            state=state,
            filing_status=filing_status,
            num_dependents=num_dependents,
            w2_income=w2_income,
            taxable_interest=taxable_interest,
            qualified_dividends=qualified_dividends,
            ordinary_dividends=ordinary_dividends,
            short_term_capital_gains=short_term_capital_gains,
            long_term_capital_gains=long_term_capital_gains,
            schedule_1_income=schedule_1_income,
            itemized_deductions=itemized_deductions,
            state_adjustment=state_adjustment,
            incentive_stock_option_gains=incentive_stock_option_gains,
            backend="ots",
        )
    except UnsupportedInputError as refusal:
        # Value-dependent domain limits (MA 2024-2025) cannot be zeroed up front.
        assume("outside what OTS computes" not in str(refusal))
        raise

    assert (
        abs((result.federal_total_tax + result.state_total_tax) - result.total_tax)
        < 1e-6
    ), "Total tax should be the sum of federal and state taxes"

    # OTS auto-applies personal exemptions/standard deductions for some states
    # (e.g., VA $930 exemption + $8,000 deduction), which can produce negative
    # state taxable income and state tax when income is zero.
    ots_state_negative_allowed = {
        "total_tax",
        "state_total_tax",
        "state_taxable_income",
    }
    for key, val in result.model_dump(exclude={"assumptions"}).items():
        if key in ots_state_negative_allowed or val is None:
            continue
        assert val >= 0, f"{key} should be non-negative"

    assert result.federal_taxable_income <= result.federal_adjusted_gross_income, (
        "Federal taxable income should not exceed federal adjusted gross income"
    )
    assert result.state_taxable_income <= result.state_adjusted_gross_income, (
        "State taxable income should not exceed state adjusted gross income"
    )

    # The child tax credit is limited by Form 1040 line 18, which includes AMT
    # (line 17), so with children the credit can offset AMT and total tax can
    # fall below it. Without children no nonrefundable credit is modeled.
    if num_dependents == 0:
        assert result.federal_amt <= result.federal_total_tax, (
            f"AMT ({result.federal_amt}) should not be more than total federal tax ({result.federal_total_tax})."
        )

    decomposition = (
        result.federal_income_tax
        + result.federal_se_tax
        + result.federal_niit
        + result.federal_additional_medicare_tax
    )
    assert abs(decomposition - result.federal_total_tax) < 1.0, (
        f"Decomposition invariant failed: "
        f"income_tax={result.federal_income_tax:.2f} + se={result.federal_se_tax:.2f} + "
        f"niit={result.federal_niit:.2f} + admed={result.federal_additional_medicare_tax:.2f} = "
        f"{decomposition:.2f} != total={result.federal_total_tax:.2f}"
    )

    # TODO: Investigate - this assertion is commented out because the tax total
    # can exceed taxable income when there are capital gains taxes computed
    # separately.
    # if result.federal_amt == 0:
    #     assert (
    #         result.federal_total_tax <= result.federal_taxable_income
    #     ), "Federal total tax should not exceed taxable income"


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_az_widow_standard_deduction():
    """Regression: AZ Widow(er) used out-of-bounds array for standard deduction.

    AZ Form 140 has no Widow(er) box; qualifying widow(er) files as
    Head of Household and gets the HoH standard deduction. The HoH return
    names no dependent: OTS AZ refuses num_dependents (tenforty-s48h.51), and
    the comparison is of the standard deduction, which dependents do not move.
    """
    result = ots_reference.evaluate_return(
        year=2024,
        state="AZ",
        filing_status="Widow(er)",
        w2_income=50000.0,
        backend="ots",
    )
    hoh_result = ots_reference.evaluate_return(
        year=2024,
        state="AZ",
        filing_status="Head_of_House",
        w2_income=50000.0,
        backend="ots",
    )
    assert result.state_taxable_income == hoh_result.state_taxable_income
    assert result.state_total_tax == hoh_result.state_total_tax
    assert result.state_taxable_income > 0


@example(year=2024, state="CA", filing_status="Single", qualified_dividends=50000.0)
@example(
    year=2024, state=None, filing_status="Married/Joint", qualified_dividends=100000.0
)
@settings(deadline=None)  # inherit profile example count (ci=500, deep=10k)
@given(
    year=st.sampled_from(SUPPORTED_YEARS),
    state=st.sampled_from(SUPPORTED_STATES),
    filing_status=st.sampled_from([e.value for e in OTSFilingStatus]),
    qualified_dividends=st.floats(
        min_value=10000, max_value=500000, allow_nan=False, allow_infinity=False
    ),
)
@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_qualified_dividends_properly_taxed(
    year,
    state,
    filing_status,
    qualified_dividends,
):
    """Test that qualified dividends are properly included in ordinary dividends."""
    assume(is_state_supported(year, state, filing_status))
    assume(not ots_state_input_gap("ordinary_dividends", year, state))
    # Test with only qualified dividends
    try:
        result = ots_reference.evaluate_return(
            year=year,
            state=state,
            filing_status=filing_status,
            w2_income=0,
            qualified_dividends=qualified_dividends,
            backend="ots",
        )
    except UnsupportedInputError as refusal:
        # MA 2024-2025 refuses dividends outside what OTS MA_1 computes
        assume("outside what OTS computes" not in str(refusal))
        raise

    # Compare with ordinary dividends explicitly set
    result_with_ordinary = ots_reference.evaluate_return(
        year=year,
        state=state,
        filing_status=filing_status,
        w2_income=0,
        qualified_dividends=qualified_dividends,
        ordinary_dividends=qualified_dividends,  # Explicitly set ordinary = qualified
        backend="ots",
    )

    # Main test: Results should be identical when ordinary = qualified is explicit
    assert (
        abs(result.federal_total_tax - result_with_ordinary.federal_total_tax) < 1e-6
    ), "Setting ordinary_dividends explicitly should not change the tax result"

    # For very high income, we should definitely see some tax
    if qualified_dividends > 200000:
        assert result.federal_total_tax > 0, (
            f"Qualified dividends of {qualified_dividends} should generate tax"
        )


@example(year=2024, filing_status="Single", amount=50000.0)
@example(year=2024, filing_status="Married/Joint", amount=100000.0)
@settings(deadline=None)  # inherit profile example count (ci=500, deep=10k)
@given(
    year=st.sampled_from(SUPPORTED_YEARS),
    filing_status=st.sampled_from([e.value for e in OTSFilingStatus]),
    amount=st.floats(
        min_value=50000, max_value=500000, allow_nan=False, allow_infinity=False
    ),
)
@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_qualified_dividends_preferential_rates(year, filing_status, amount):
    """Verify qualified dividends are taxed at preferential rates vs ordinary income."""
    qualified_result = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        qualified_dividends=amount,
        backend="ots",
    )
    ordinary_result = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        taxable_interest=amount,
        backend="ots",
    )
    assert qualified_result.total_tax <= ordinary_result.total_tax, (
        f"Qualified dividends ({qualified_result.total_tax}) should be taxed at "
        f"preferential rates compared to ordinary income ({ordinary_result.total_tax})"
    )


# ---------------------------------------------------------------------------
# Generalized structural invariants (tenforty-dct).
#
# These are federal-only so each property pins federal *shape* without state
# noise, and they catch STRUCTURE bugs — discontinuities, wrong-direction
# responses, filing-status mis-ordering — that the taxcalc value differential
# passes over. They complement the differential (which pins numbers); they do
# not replace it.
#
# Each runs on BOTH backends: the graph backend is the one under active
# validation (shape bugs there are the target), and OTS is the mature C++
# reference. A property that holds structurally must hold on either engine.
# ---------------------------------------------------------------------------

try:
    _graph_backend = GraphBackend()
    _graph_available = _graph_backend.is_available()
    _graph_years = set(_graph_backend.supported_years) if _graph_available else set()
except Exception:
    _graph_available = False
    _graph_years = set()

BACKENDS = ["ots"] + (["graph"] if _graph_available else [])

# These properties run on both backends over the years both can serve, so OTS
# and graph are exercised apples-to-apples. The graph backend currently supports
# a subset of OTS's year range (2024-2025); the existing per-year tests already
# cover OTS's older years, so nothing is lost by pinning the shared window here.
INVARIANT_YEARS = sorted(_graph_years & set(SUPPORTED_YEARS)) or SUPPORTED_YEARS

FEDERAL_STATUSES = [e.value for e in OTSFilingStatus]

# Ordinary and investment income sources that must each drive total tax
# monotonically upward on their own. Qualified dividends are excluded (their
# preferential-rate behavior has its own test); ISO gains are excluded (an
# AMT-only preference, not an ordinary-tax driver).
MONOTONE_INCOME_FIELDS = [
    "w2_income",
    "taxable_interest",
    "ordinary_dividends",
    "short_term_capital_gains",
    "long_term_capital_gains",
    "schedule_1_income",
]


# Continuity: above the IRS tax-table region (taxable income >= $100k, where tax
# is a continuous piecewise-linear formula), a $1 rise in ANY income source can
# change total tax by at most the top marginal stack — 37% ordinary + 3.8% NIIT +
# 0.9% additional Medicare ~ 0.417 — plus whole-dollar rounding slack. A larger
# step is a discontinuity: the signature of a bracket/worksheet wiring bug that
# monotonicity alone cannot see. Testing each source (not just w2) reaches the
# capital-gains worksheet and the NIIT/Medicare thresholds, where a discontinuity
# is likelier to hide than in the plain wage brackets. The $150k floor keeps
# taxable income clear of the tax-table region for every status/year (max
# standard deduction is ~$30k); the 0.417 ceiling holds for every source,
# including SE income (above the wage base it carries only the 2.9% Medicare
# portion — measured max |Δ per $1| is 0.41).
@pytest.mark.parametrize("backend", BACKENDS)
@example(
    year=2024, filing_status="Single", income_field="w2_income", base_income=200000.0
)
@example(
    year=2024,
    filing_status="Married/Joint",
    income_field="long_term_capital_gains",
    base_income=250000.0,
)
# Inherits the example count from the active hypothesis profile (ci=500,
# deep=10k) — an invariant test, so it scales with the deep sweep.
@settings(deadline=None)
@given(
    year=st.sampled_from(INVARIANT_YEARS),
    filing_status=st.sampled_from(FEDERAL_STATUSES),
    income_field=st.sampled_from(MONOTONE_INCOME_FIELDS),
    base_income=st.floats(
        min_value=150_000, max_value=2_000_000, allow_nan=False, allow_infinity=False
    ),
)
@pytest.mark.requires_ots_reference
def test_federal_tax_continuity(
    backend, year, filing_status, income_field, base_income
):
    r1 = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        backend=backend,
        **{income_field: base_income},
        allow_unvalidated=True,
    )
    r2 = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        backend=backend,
        **{income_field: base_income + 1.0},
        allow_unvalidated=True,
    )
    delta = r2.total_tax - r1.total_tax
    assert abs(delta) <= 0.417 + 2.0, (
        f"Discontinuity [{backend}]: total_tax moved {delta:.2f} for a $1 rise in "
        f"{income_field} at base {base_income:.0f} ({filing_status}, {year})"
    )


# Generalized monotonicity: every ordinary/investment income source, taken on
# its own, must drive total tax non-decreasing. Restricted to the high-income
# region (base >= $50k) because credits that phase in then out — EIC above all —
# make monotonicity regional, not global, at low income; the existing low-income
# w2 test covers that end.
@pytest.mark.parametrize("backend", BACKENDS)
@example(
    year=2024,
    filing_status="Single",
    income_field="w2_income",
    base=100000.0,
    increment=1000.0,
)
@settings(deadline=None)  # inherit profile example count (ci=500, deep=10k)
@given(
    year=st.sampled_from(INVARIANT_YEARS),
    filing_status=st.sampled_from(FEDERAL_STATUSES),
    income_field=st.sampled_from(MONOTONE_INCOME_FIELDS),
    base=st.floats(
        min_value=50_000, max_value=1_000_000, allow_nan=False, allow_infinity=False
    ),
    increment=st.floats(
        min_value=0, max_value=500_000, allow_nan=False, allow_infinity=False
    ),
)
@pytest.mark.requires_ots_reference
def test_federal_tax_monotone_in_each_income(
    backend, year, filing_status, income_field, base, increment
):
    r1 = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        backend=backend,
        **{income_field: base},
        allow_unvalidated=True,
    )
    r2 = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        backend=backend,
        **{income_field: base + increment},
        allow_unvalidated=True,
    )
    assert r1.total_tax <= r2.total_tax + 1e-6, (
        f"Non-monotone in {income_field} [{backend}]: total_tax fell from "
        f"{r1.total_tax:.2f} to {r2.total_tax:.2f} adding {increment:.2f} at "
        f"base {base:.2f} ({filing_status}, {year})"
    )


# Deduction monotonicity: more itemized deductions never raise total tax. AMT can
# floor the benefit — total tax is max(regular, tentative minimum) — but the max
# of a non-increasing regular tax and the AMT line is still non-increasing.
@pytest.mark.filterwarnings(
    "default:itemized_deductions is deprecated:tenforty.models.LegacyItemizedDeductionsWarning"
)
@pytest.mark.parametrize("backend", BACKENDS)
@example(
    year=2024,
    filing_status="Single",
    income=200000.0,
    deduction=10000.0,
    increment=20000.0,
)
@settings(deadline=None)  # inherit profile example count (ci=500, deep=10k)
@given(
    year=st.sampled_from(INVARIANT_YEARS),
    filing_status=st.sampled_from(FEDERAL_STATUSES),
    income=st.floats(
        min_value=50_000, max_value=1_000_000, allow_nan=False, allow_infinity=False
    ),
    deduction=st.floats(
        min_value=0, max_value=200_000, allow_nan=False, allow_infinity=False
    ),
    increment=st.floats(
        min_value=0, max_value=200_000, allow_nan=False, allow_infinity=False
    ),
)
@pytest.mark.requires_ots_reference
def test_federal_tax_monotone_nonincreasing_in_deductions(
    backend, year, filing_status, income, deduction, increment
):
    r1 = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        w2_income=income,
        itemized_deductions=deduction,
        backend=backend,
    )
    r2 = ots_reference.evaluate_return(
        year=year,
        filing_status=filing_status,
        w2_income=income,
        itemized_deductions=deduction + increment,
        backend=backend,
    )
    assert r2.total_tax <= r1.total_tax + 1e-6, (
        f"Deductions raised tax [{backend}]: total_tax rose from {r1.total_tax:.2f} "
        f"to {r2.total_tax:.2f} adding {increment:.2f} to deductions at "
        f"deduction {deduction:.2f}, income {income:.2f} ({filing_status}, {year})"
    )


# Cross-status ordering: bracket widths and standard deductions order
# MFJ >= HoH >= Single, so at the same income total tax orders
# Single >= HoH >= MFJ. Holds for any income source (the ordering comes from the
# brackets and deductions, including the status-dependent capital-gains
# breakpoints), so it is tested per source. Extends the existing MFJ <= Single
# check with the HoH rung between them.
@pytest.mark.parametrize("backend", BACKENDS)
@example(year=2024, income_field="w2_income", income=80000.0)
@example(year=2024, income_field="long_term_capital_gains", income=120000.0)
@settings(deadline=None)  # inherit profile example count (ci=500, deep=10k)
@given(
    year=st.sampled_from(INVARIANT_YEARS),
    income_field=st.sampled_from(MONOTONE_INCOME_FIELDS),
    income=st.floats(
        min_value=30_000, max_value=1_000_000, allow_nan=False, allow_infinity=False
    ),
)
@pytest.mark.requires_ots_reference
def test_cross_status_tax_ordering(backend, year, income_field, income):
    def tax(filing_status):
        return ots_reference.evaluate_return(
            year=year,
            filing_status=filing_status,
            backend=backend,
            **{income_field: income},
            allow_unvalidated=True,
        ).total_tax

    single = tax("Single")
    hoh = tax("Head_of_House")
    mfj = tax("Married/Joint")
    assert mfj <= hoh + 1e-6, (
        f"MFJ tax ({mfj:.2f}) exceeds HoH tax ({hoh:.2f}) at {income_field}="
        f"{income:.2f} [{backend}, {year}]"
    )
    assert hoh <= single + 1e-6, (
        f"HoH tax ({hoh:.2f}) exceeds Single tax ({single:.2f}) at {income_field}="
        f"{income:.2f} [{backend}, {year}]"
    )
