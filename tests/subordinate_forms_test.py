"""Tests for subordinate form integration: SE tax, NIIT, Additional Medicare Tax.

These tests verify that evaluate_return() correctly computes taxes from
subordinate forms (Schedule SE, Form 8959, Form 8960) when natural inputs
are provided. The key behavior is that one-to-many input mappings feed
user inputs to both primary and subordinate form nodes.
"""

import pytest
from hypothesis import given, settings
from hypothesis import strategies as st

from tests.fixtures.ots_reference import evaluate_return


def graph_available():  # noqa: D103
    try:
        from tenforty.backends import GraphBackend

        return GraphBackend().is_available()
    except ImportError:
        return False


skip_if_graph_unavailable = pytest.mark.skipif(
    not graph_available(),
    reason="Graph backend required",
)


# === SE Tax Tests ===


@skip_if_graph_unavailable
def test_se_tax_fires():
    """Self-employment income should produce SE tax."""
    r = evaluate_return(
        year=2024,
        self_employment_income=100_000,
        filing_status="Single",
        backend="graph",
    )
    assert r.federal_se_tax > 0, f"Expected SE tax > 0, got {r.federal_se_tax}"
    # SE tax is ~15.3% of (income * 92.35%), capped by SS wage base
    # $100K * 0.9235 = $92,350
    # SS portion: $92,350 * 0.124 = $11,451.40
    # Medicare: $92,350 * 0.029 = $2,678.15
    # Total: ~$14,129.55
    assert 13_000 < r.federal_se_tax < 16_000, (
        f"SE tax ${r.federal_se_tax:.0f} outside expected range for $100K SE income"
    )


@skip_if_graph_unavailable
def test_se_tax_included_in_total():
    """Total tax with SE income should exceed total tax without."""
    r_no_se = evaluate_return(
        year=2024,
        w2_income=50_000,
        filing_status="Single",
        backend="graph",
    )
    r_with_se = evaluate_return(
        year=2024,
        w2_income=50_000,
        self_employment_income=100_000,
        filing_status="Single",
        backend="graph",
    )
    assert r_with_se.federal_total_tax > r_no_se.federal_total_tax, (
        f"Total tax with SE (${r_with_se.federal_total_tax:.0f}) should exceed "
        f"without (${r_no_se.federal_total_tax:.0f})"
    )


@skip_if_graph_unavailable
@given(
    se_income=st.integers(min_value=1000, max_value=200_000),
    se_increment=st.integers(min_value=1, max_value=50_000),
)
@settings(max_examples=100)
def test_se_tax_monotonicity(se_income, se_increment):
    """More SE income should produce at least as much SE tax."""
    r1 = evaluate_return(
        year=2024,
        self_employment_income=se_income,
        qbi_is_sstb=False,
        filing_status="Single",
        backend="graph",
    )
    r2 = evaluate_return(
        year=2024,
        self_employment_income=se_income + se_increment,
        qbi_is_sstb=False,
        filing_status="Single",
        backend="graph",
    )
    assert r1.federal_se_tax <= r2.federal_se_tax, (
        f"SE tax should be monotonic: "
        f"${r1.federal_se_tax:.0f} at ${se_income} > "
        f"${r2.federal_se_tax:.0f} at ${se_income + se_increment}"
    )


@skip_if_graph_unavailable
def test_se_tax_both_years():
    """SE tax should work for both 2024 and 2025."""
    for year in (2024, 2025):
        r = evaluate_return(
            year=year,
            self_employment_income=80_000,
            filing_status="Single",
            backend="graph",
        )
        assert r.federal_se_tax > 0, f"SE tax should fire for {year}"


@skip_if_graph_unavailable
def test_se_tax_mfj_w2_above_ss_base():
    """MFJ with W-2 above SS wage base should still compute full SE tax.

    Regression: w2_income was being fed to Schedule SE L5 (W-2 SS wages),
    but w2_income is a household aggregate. For MFJ with combined W-2
    exceeding the SS wage base ($168,600), this zeroed out the remaining
    base and killed the SS portion of SE tax entirely.
    """
    r = evaluate_return(
        year=2024,
        w2_income=181_408,
        self_employment_income=53_272,
        filing_status="Married/Joint",
        backend="graph",
    )
    assert r.federal_se_tax > 5_000, (
        f"SE tax ${r.federal_se_tax:.0f} should include SS portion (> $5K) "
        f"for MFJ with $181K W-2 + $53K SE income"
    )


@skip_if_graph_unavailable
def test_se_tax_single_w2_and_se():
    """Single filer with W-2 and SE income should compute full SE tax."""
    r = evaluate_return(
        year=2024,
        w2_income=50_000,
        self_employment_income=100_000,
        filing_status="Single",
        backend="graph",
    )
    # $100K * 0.9235 = $92,350
    # SS: $92,350 * 0.124 = $11,451
    # Medicare: $92,350 * 0.029 = $2,678
    # Total: ~$14,130
    assert r.federal_se_tax > 13_000, (
        f"SE tax ${r.federal_se_tax:.0f} should include both SS and Medicare "
        f"portions (> $13K) for Single with $50K W-2 + $100K SE income"
    )


# === Schedule SE line 8a: the filer's own W-2 social security wages ===
#
# Line 8a carries the filer's social security wages; line 9 is what remains of the
# $168,600 (2024) wage base after them; line 10 charges 12.4% on the LESSER of that
# remainder and net SE earnings. Omitting line 8a charges the 12.4% OASDI rate on
# self-employment earnings the wage base has already absorbed.
#
# For Single there is one person, so w2_income unambiguously IS that person's wages.
# For Married/Joint, w2_income is a household aggregate and Schedule SE is a per-person
# form, so line 8a stays at zero -- see test_se_tax_mfj_w2_above_ss_base above.

SE_60K_NET = 60_000 * 0.9235  # Schedule SE line 6: net earnings = 55,410


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_se_tax_single_no_w2_taxes_all_se_earnings():
    """With no wages the whole wage base is free, so all net SE earnings bear the 12.4%."""
    r = evaluate_return(
        year=2024, filing_status="Single", self_employment_income=60_000, backend="ots"
    )
    # line 9 = 168,600 - 0 = 168,600 > 55,410, so line 10 = 55,410 * 0.124 = 6,870.84
    # line 11 = 55,410 * 0.029 = 1,606.89
    expected = SE_60K_NET * 0.124 + SE_60K_NET * 0.029
    assert r.federal_se_tax == pytest.approx(expected, abs=0.01)


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_se_tax_single_w2_partially_consumes_ss_wage_base():
    """Wages below the base leave a remainder; only that remainder bears the 12.4%."""
    r = evaluate_return(
        year=2024,
        filing_status="Single",
        w2_income=150_000,
        self_employment_income=60_000,
        qbi_is_sstb=False,
        backend="ots",
    )
    # line 9 = 168,600 - 150,000 = 18,600, which is less than net earnings of 55,410,
    # so line 10 = 18,600 * 0.124 = 2,306.40 (not 55,410 * 0.124 = 6,870.84)
    expected = 18_600 * 0.124 + SE_60K_NET * 0.029
    assert r.federal_se_tax == pytest.approx(expected, abs=0.01)


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_se_tax_single_w2_fully_consumes_ss_wage_base():
    """Wages at the base leave nothing; only the 2.9% Medicare portion remains."""
    r = evaluate_return(
        year=2024,
        filing_status="Single",
        w2_income=168_600,
        self_employment_income=60_000,
        qbi_is_sstb=False,
        backend="ots",
    )
    # line 9 = 168,600 - 168,600 = 0, so line 10 = 0.00 and only line 11 survives.
    expected = SE_60K_NET * 0.029
    assert r.federal_se_tax == pytest.approx(expected, abs=0.01)


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_se_tax_single_is_monotone_nonincreasing_in_w2():
    """More of the filer's own wages can only shrink the OASDI slice, never grow it."""
    taxes = [
        evaluate_return(
            year=2024,
            filing_status="Single",
            w2_income=w2,
            self_employment_income=60_000,
            qbi_is_sstb=False,
            backend="ots",
        ).federal_se_tax
        for w2 in (0, 50_000, 120_000, 150_000, 168_600, 200_000)
    ]
    assert taxes == sorted(taxes, reverse=True)
    assert taxes[0] > taxes[-1], "SE tax must fall once wages start filling the base"


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_se_tax_mfj_w2_aggregate_does_not_fill_one_spouses_wage_base():
    """MFJ w2_income is a HOUSEHOLD aggregate and must not fill one spouse's line 8a.

    Schedule SE is filed per person. Until the input model can attribute wages to a
    spouse, Married/Joint leaves line 8a at zero. This guards the fix for the single-earner
    statuses from being generalized into the regression that test_se_tax_mfj_w2_above_ss_base
    documents.
    """
    r = evaluate_return(
        year=2024,
        filing_status="Married/Joint",
        w2_income=181_408,
        self_employment_income=53_272,
        backend="ots",
    )
    net = 53_272 * 0.9235
    expected = net * 0.124 + net * 0.029  # full OASDI: the base is untouched
    assert r.federal_se_tax == pytest.approx(expected, abs=0.01)


@skip_if_graph_unavailable
def test_se_tax_graph_batch_matches_single():
    """Batch and single evaluation must agree on SE tax.

    evaluate_batch() now normalizes each materialized row through TaxReturnInput
    before mapping to graph nodes, so the computed schedule_se_ss_wages field
    (Schedule SE line 8a) is derived per row on the Python side — cross mode
    expands to zip in Python before the Rust call, so the filing status is known
    for each row. Fixed by tenforty-tve (F9).
    """
    from tests.fixtures.ots_reference import evaluate_returns

    kwargs = dict(
        year=2024,
        filing_status="Single",
        w2_income=168_600,
        self_employment_income=60_000,
        qbi_is_sstb=False,
    )
    single = evaluate_return(
        backend="graph", **kwargs, allow_unvalidated=True
    ).federal_se_tax
    batch = evaluate_returns(
        backend="graph", **{k: [v] for k, v in kwargs.items()}, allow_unvalidated=True
    )
    assert batch["federal_se_tax"][0] == pytest.approx(single, abs=0.01)


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_se_tax_single_w2_consumes_wage_base_in_2025_too():
    """The 2025 config carries the same line 8a mapping."""
    high = evaluate_return(
        year=2025,
        filing_status="Single",
        w2_income=200_000,
        self_employment_income=60_000,
        qbi_is_sstb=False,
        backend="ots",
    ).federal_se_tax
    none = evaluate_return(
        year=2025, filing_status="Single", self_employment_income=60_000, backend="ots"
    ).federal_se_tax
    assert high < none, "2025 wages above the base must still zero the OASDI portion"
    assert high == pytest.approx(SE_60K_NET * 0.029, abs=0.01)


# === NIIT Tests ===


@skip_if_graph_unavailable
def test_niit_fires_high_income():
    """NIIT should fire for high-income filer with investment income."""
    r = evaluate_return(
        year=2024,
        w2_income=200_000,
        ordinary_dividends=100_000,
        filing_status="Single",
        backend="graph",
    )
    assert r.federal_niit > 0, f"Expected NIIT > 0, got {r.federal_niit}"
    # NIIT threshold for Single: $200K
    # AGI: $300K, NII: $100K
    # Excess over threshold: $100K
    # Smaller of NII ($100K) vs excess ($100K) = $100K
    # NIIT: $100K * 0.038 = $3,800
    assert abs(r.federal_niit - 3_800) < 10, (
        f"Expected NIIT ~$3,800, got ${r.federal_niit:.2f}"
    )


@skip_if_graph_unavailable
def test_niit_zero_below_threshold():
    """NIIT should be zero when AGI is below threshold."""
    r = evaluate_return(
        year=2024,
        w2_income=100_000,
        ordinary_dividends=50_000,
        filing_status="Single",
        backend="graph",
    )
    # AGI: $150K, threshold $200K → no NIIT
    assert r.federal_niit == 0.0, (
        f"Expected NIIT $0 below threshold, got ${r.federal_niit:.2f}"
    )


@skip_if_graph_unavailable
def test_niit_includes_multiple_investment_types():
    """NIIT should include interest, dividends, and capital gains."""
    r = evaluate_return(
        year=2024,
        w2_income=200_000,
        taxable_interest=20_000,
        ordinary_dividends=30_000,
        long_term_capital_gains=50_000,
        filing_status="Single",
        backend="graph",
    )
    assert r.federal_niit > 0, "NIIT should fire with mixed investment income"


@skip_if_graph_unavailable
def test_niit_rental_income():
    """NIIT should include rental income."""
    r = evaluate_return(
        year=2025,
        w2_income=200_000,
        rental_income=100_000,
        filing_status="Single",
        backend="graph",
    )
    assert r.federal_niit > 0, "NIIT should fire with rental income"


@skip_if_graph_unavailable
def test_niit_both_years():
    """NIIT should work for both 2024 and 2025."""
    for year in (2024, 2025):
        r = evaluate_return(
            year=year,
            w2_income=250_000,
            ordinary_dividends=50_000,
            filing_status="Single",
            backend="graph",
        )
        assert r.federal_niit > 0, f"NIIT should fire for {year}"


# === Additional Medicare Tax Tests ===


@skip_if_graph_unavailable
def test_additional_medicare_fires():
    """Additional Medicare Tax should fire for high-wage earner."""
    r = evaluate_return(
        year=2024,
        w2_income=250_000,
        filing_status="Single",
        backend="graph",
    )
    assert r.federal_additional_medicare_tax > 0, (
        f"Expected Additional Medicare Tax > 0, got {r.federal_additional_medicare_tax}"
    )
    # Threshold for Single: $200K
    # Excess: $50K * 0.009 = $450
    assert abs(r.federal_additional_medicare_tax - 450) < 10, (
        f"Expected ~$450, got ${r.federal_additional_medicare_tax:.2f}"
    )


@skip_if_graph_unavailable
def test_additional_medicare_zero_below_threshold():
    """Additional Medicare Tax should be zero below threshold."""
    r = evaluate_return(
        year=2024,
        w2_income=150_000,
        filing_status="Single",
        backend="graph",
    )
    assert r.federal_additional_medicare_tax == 0.0, (
        f"Expected $0 below threshold, got ${r.federal_additional_medicare_tax:.2f}"
    )


@skip_if_graph_unavailable
def test_additional_medicare_mfj_threshold():
    """MFJ has a higher Additional Medicare Tax threshold ($250K)."""
    r_below = evaluate_return(
        year=2024,
        w2_income=240_000,
        filing_status="Married/Joint",
        backend="graph",
    )
    r_above = evaluate_return(
        year=2024,
        w2_income=260_000,
        filing_status="Married/Joint",
        backend="graph",
    )
    assert r_below.federal_additional_medicare_tax == 0.0
    assert r_above.federal_additional_medicare_tax > 0


@skip_if_graph_unavailable
def test_additional_medicare_both_years():
    """Additional Medicare Tax should work for both 2024 and 2025."""
    for year in (2024, 2025):
        r = evaluate_return(
            year=year,
            w2_income=300_000,
            filing_status="Single",
            backend="graph",
        )
        assert r.federal_additional_medicare_tax > 0, (
            f"Additional Medicare Tax should fire for {year}"
        )


# === Integration Tests ===


@skip_if_graph_unavailable
def test_all_subordinate_taxes_fire():
    """A high-income return should show all three subordinate taxes."""
    r = evaluate_return(
        year=2024,
        w2_income=250_000,
        self_employment_income=100_000,
        qbi_is_sstb=False,
        ordinary_dividends=50_000,
        taxable_interest=20_000,
        filing_status="Single",
        backend="graph",
    )
    assert r.federal_se_tax > 0, "SE tax should fire"
    assert r.federal_niit > 0, "NIIT should fire"
    assert r.federal_additional_medicare_tax > 0, "Additional Medicare Tax should fire"

    # Total tax should include all of them
    assert r.federal_total_tax > (
        r.federal_se_tax + r.federal_niit + r.federal_additional_medicare_tax
    ), "Total tax should exceed sum of subordinate taxes (includes income tax too)"


@skip_if_graph_unavailable
def test_new_fields_default_zero():
    """New output fields should default to zero for simple returns."""
    r = evaluate_return(
        year=2024,
        w2_income=50_000,
        filing_status="Single",
        backend="graph",
    )
    assert r.federal_se_tax == 0.0
    assert r.federal_niit == 0.0
    assert r.federal_additional_medicare_tax == 0.0
    assert r.federal_income_tax > 0, (
        "federal_income_tax should be positive for a $50K W2 return"
    )
    assert r.federal_income_tax == r.federal_total_tax, (
        "With no subordinate taxes, federal_income_tax should equal federal_total_tax"
    )


# === OTS Backend Tests ===


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_se_tax_fires():
    """OTS: Self-employment income should produce SE tax."""
    r = evaluate_return(
        year=2024,
        self_employment_income=100_000,
        filing_status="Single",
        backend="ots",
    )
    assert r.federal_se_tax > 0, f"Expected SE tax > 0, got {r.federal_se_tax}"
    assert 13_000 < r.federal_se_tax < 16_000, (
        f"SE tax ${r.federal_se_tax:.0f} outside expected range for $100K SE income"
    )


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_additional_medicare_fires():
    """OTS: Additional Medicare Tax should fire for high-wage earner."""
    r = evaluate_return(
        year=2024,
        w2_income=250_000,
        filing_status="Single",
        backend="ots",
    )
    assert r.federal_additional_medicare_tax > 0, (
        f"Expected Additional Medicare Tax > 0, got {r.federal_additional_medicare_tax}"
    )
    # Threshold for Single: $200K; Excess: $50K * 0.009 = $450
    assert abs(r.federal_additional_medicare_tax - 450) < 10, (
        f"Expected ~$450, got ${r.federal_additional_medicare_tax:.2f}"
    )


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_niit_fires_high_income():
    """OTS: NIIT should fire for high-income filer with investment income."""
    r = evaluate_return(
        year=2024,
        w2_income=200_000,
        ordinary_dividends=100_000,
        filing_status="Single",
        backend="ots",
    )
    assert r.federal_niit > 0, f"Expected NIIT > 0, got {r.federal_niit}"
    # NIIT: min($100K NII, $100K excess over $200K threshold) * 0.038 = $3,800
    assert abs(r.federal_niit - 3_800) < 10, (
        f"Expected NIIT ~$3,800, got ${r.federal_niit:.2f}"
    )


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_all_subordinate_taxes_fire():
    """OTS: A high-income return should show all three subordinate taxes."""
    r = evaluate_return(
        year=2024,
        w2_income=250_000,
        self_employment_income=100_000,
        qbi_is_sstb=False,
        ordinary_dividends=50_000,
        taxable_interest=20_000,
        filing_status="Single",
        backend="ots",
    )
    assert r.federal_se_tax > 0, "SE tax should fire"
    assert r.federal_niit > 0, "NIIT should fire"
    assert r.federal_additional_medicare_tax > 0, "Additional Medicare Tax should fire"
    assert r.federal_total_tax > (
        r.federal_se_tax + r.federal_niit + r.federal_additional_medicare_tax
    ), "Total tax should exceed sum of subordinate taxes (includes income tax too)"


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_ots_subordinate_both_years():
    """OTS: Subordinate taxes should work for both 2024 and 2025."""
    for year in (2024, 2025):
        r = evaluate_return(
            year=year,
            w2_income=300_000,
            self_employment_income=80_000,
            qbi_is_sstb=False,
            ordinary_dividends=50_000,
            filing_status="Single",
            backend="ots",
        )
        assert r.federal_se_tax > 0, f"SE tax should fire for {year}"
        assert r.federal_additional_medicare_tax > 0, (
            f"Additional Medicare Tax should fire for {year}"
        )
        assert r.federal_niit > 0, f"NIIT should fire for {year}"


# === Decomposition Invariant Tests ===


@skip_if_graph_unavailable
def test_decomposition_invariant_graph():
    """Graph: federal_income_tax + subordinate taxes == federal_total_tax."""
    r = evaluate_return(
        year=2024,
        w2_income=250_000,
        self_employment_income=100_000,
        qbi_is_sstb=False,
        ordinary_dividends=50_000,
        taxable_interest=20_000,
        filing_status="Single",
        backend="graph",
    )
    components = (
        r.federal_income_tax
        + r.federal_se_tax
        + r.federal_niit
        + r.federal_additional_medicare_tax
    )
    assert abs(components - r.federal_total_tax) < 1.0, (
        f"Decomposition failed: "
        f"income_tax={r.federal_income_tax:.2f} + se={r.federal_se_tax:.2f} + "
        f"niit={r.federal_niit:.2f} + admed={r.federal_additional_medicare_tax:.2f} = "
        f"{components:.2f} != total={r.federal_total_tax:.2f}"
    )


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_decomposition_invariant_ots():
    """OTS: federal_income_tax + subordinate taxes == federal_total_tax."""
    r = evaluate_return(
        year=2024,
        w2_income=250_000,
        self_employment_income=100_000,
        qbi_is_sstb=False,
        ordinary_dividends=50_000,
        taxable_interest=20_000,
        filing_status="Single",
        backend="ots",
    )
    components = (
        r.federal_income_tax
        + r.federal_se_tax
        + r.federal_niit
        + r.federal_additional_medicare_tax
    )
    assert abs(components - r.federal_total_tax) < 1.0, (
        f"Decomposition failed: "
        f"income_tax={r.federal_income_tax:.2f} + se={r.federal_se_tax:.2f} + "
        f"niit={r.federal_niit:.2f} + admed={r.federal_additional_medicare_tax:.2f} = "
        f"{components:.2f} != total={r.federal_total_tax:.2f}"
    )


# === Form 8959 SE Income Tests ===


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_form_8959_se_income_ots():
    """OTS: Form 8959 should account for SE income exceeding threshold."""
    r = evaluate_return(
        year=2024,
        w2_income=200_000,
        self_employment_income=100_000,
        filing_status="Married/Joint",
        backend="ots",
    )
    # MFJ threshold $250K. W2 $200K + SE net earnings ($100K * 0.9235 = $92,350)
    # Combined Medicare wages = $292,350 > $250K threshold
    # Additional Medicare Tax should be > 0
    assert r.federal_additional_medicare_tax > 0, (
        f"Additional Medicare Tax should fire for MFJ with W2 $200K + SE $100K, "
        f"got ${r.federal_additional_medicare_tax:.2f}"
    )


@skip_if_graph_unavailable
def test_form_8959_se_income_graph():
    """Graph: Form 8959 should account for SE income exceeding threshold."""
    r = evaluate_return(
        year=2024,
        w2_income=200_000,
        self_employment_income=100_000,
        filing_status="Married/Joint",
        backend="graph",
    )
    assert r.federal_additional_medicare_tax > 0, (
        f"Additional Medicare Tax should fire for MFJ with W2 $200K + SE $100K, "
        f"got ${r.federal_additional_medicare_tax:.2f}"
    )
