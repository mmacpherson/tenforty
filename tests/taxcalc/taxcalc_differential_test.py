"""Hypothesis-driven differential testing against PSL Tax-Calculator.

Property: for any generated federal return, every tenforty component quantity
matches taxcalc within the shared tolerance policy, except disagreements
attributable by signature to a known, tracked defect (taxcalc_policy.py) —
so known bugs are excused by name and any novel disagreement fails the run.

Structural choices:

- **Batched taxcalc calls.** taxcalc has ~13s of fixed per-invocation overhead
  (policy deepcopy and parameter expansion) but is vectorized over records, so
  each hypothesis example is a *list* of cases evaluated in one taxcalc call.
  Shrinking collapses a failing list to the single minimal failing case.
- **target()-guided search.** Each quantity's worst UNEXCUSED disagreement
  beyond its allowed tolerance is fed to hypothesis as an optimization target,
  so generation climbs toward novel divergence instead of harmless rounding or
  already-tracked defects.
- **@example anchors.** The audit's known counterexamples are pinned so every
  run exercises them deterministically regardless of search luck.
- **MFJ attribution bounds.** taxcalc requires per-spouse wages; tenforty's
  w2_income is a household aggregate. MFJ cases run taxcalc under both
  attributions, apply each reference's own signatures and tolerance, and
  assert tenforty falls within their combined bounds. Bounds can
  false-pass attribution-sensitive quantities — a known limit of the method,
  not a guarantee.

Requires the taxcalc dependency group: uv sync --group taxcalc
Slow: gated behind TENFORTY_TAXCALC=1.
"""

import os

import pytest

if not os.environ.get("TENFORTY_TAXCALC"):
    pytest.skip(
        "taxcalc differential suite is slow; set TENFORTY_TAXCALC=1 to run",
        allow_module_level=True,
    )

taxcalc = pytest.importorskip("taxcalc")
pd = pytest.importorskip("pandas")

from hypothesis import HealthCheck, example, given, settings, target  # noqa: E402
from hypothesis import strategies as st  # noqa: E402

from .taxcalc_policy import (  # noqa: E402
    STANDARD_DEDUCTION,
    basic_standard_deduction,
    comparison_bounds,
    election_violations,
    evaluate_components,
    taxcalc_obbba_fields,
    taxcalc_retirement_fields,
    taxcalc_schedule_a_fields,
    zero_taxable_income_drift,
)

MARS = {
    "Single": 1,
    "Married/Joint": 2,
    "Married/Sep": 3,
    "Head_of_House": 4,
    "Widow(er)": 5,
}

QUANTITIES = (
    "agi",
    "taxable_income",
    "se_tax",
    "niit",
    "addl_medicare",
    "amt",
    "income_tax",
    "total_tax",
)


def _normalize_case(case):
    case = dict(case)
    case["qual_div"] = round(case.pop("qual_frac") * case["ord_div"], 2)
    # TaxCalc has a spouse only on a joint return (MARS 2), so a spouse's
    # blind box is drawn there only.
    if case["status"] != "Married/Joint":
        case.pop("spouse_blind", None)
    # A claimable filer (TaxCalc's DSI) is drawn without self-employment
    # income, so the policy's worksheet reads earned income as wages, and
    # never as a qualifying surviving spouse, for whom the worksheet has no
    # basic amount and tenforty refuses the flag.
    if case["se"] or case["status"] == "Widow(er)":
        case.pop("claimable", None)
    return case


def _case_strategy():
    dollars = st.one_of(
        st.sampled_from(
            (0, 125_000, 168_600, 176_100, 200_000, 250_000, 750_000, 1_200_000)
        ),
        st.integers(min_value=0, max_value=1_200_000),
    ).map(float)
    small_dollars = st.one_of(st.just(0), st.integers(0, 60_000)).map(float)
    return st.fixed_dictionaries(
        {
            "year": st.sampled_from((2024, 2025)),
            "status": st.sampled_from(sorted(MARS)),
            "w2": dollars,
            "se": dollars,
            "stcg": st.one_of(st.just(0), st.integers(-250_000, 250_000)).map(float),
            "ltcg": st.one_of(st.just(0), st.integers(-250_000, 250_000)).map(float),
            "interest": small_dollars,
            "ord_div": small_dollars,
            "qual_frac": st.sampled_from((0.0, 0.5, 1.0)),
            "itemized": small_dollars,
            "std_or_item": st.sampled_from(("Auto", "Standard", "Itemized")),
            "iso": st.one_of(
                st.just(0.0),
                st.sampled_from((50_000.0, 200_000.0)),
                st.integers(0, 300_000).map(float),
            ),
            "blind": st.booleans(),
            "spouse_blind": st.booleans(),
            "claimable": st.booleans(),
        }
    ).map(_normalize_case)


def _retirement_case(draw_case):
    case = dict(draw_case)
    for gross, taxable, fraction in (
        ("ira", "ira_taxable", "ira_frac"),
        ("pension", "pension_taxable", "pension_frac"),
    ):
        share = case.pop(fraction)
        if case[gross] > 0:
            case[taxable] = round(share * case[gross], 2)
        else:
            case.pop(gross)
    if case["status"] != "Married/Joint":
        case.pop("spouse65", None)
    return case


def _retirement_case_strategy():
    """Retirement income where the worksheet and Schedule R move: modest incomes."""
    modest = st.one_of(st.just(0), st.integers(0, 90_000)).map(float)
    return (
        st.fixed_dictionaries(
            {
                "year": st.sampled_from((2024, 2025)),
                "status": st.sampled_from(sorted(MARS)),
                "w2": modest,
                "se": st.one_of(st.just(0), st.integers(0, 40_000)).map(float),
                "stcg": st.just(0.0),
                "ltcg": st.one_of(st.just(0), st.integers(0, 30_000)).map(float),
                "interest": st.one_of(st.just(0), st.integers(0, 10_000)).map(float),
                "ord_div": st.just(0.0),
                "qual_frac": st.just(0.0),
                "itemized": st.just(0.0),
                "std_or_item": st.just("Auto"),
                "iso": st.just(0.0),
                "ss": st.one_of(st.just(0), st.integers(0, 60_000)).map(float),
                "ira": modest,
                "ira_frac": st.sampled_from((0.0, 0.5, 1.0)),
                "pension": modest,
                "pension_frac": st.sampled_from((0.0, 0.5, 1.0)),
                "unemp": st.one_of(st.just(0), st.integers(0, 20_000)).map(float),
                "exempt_int": st.one_of(st.just(0), st.integers(0, 10_000)).map(float),
                "age65": st.booleans(),
                "spouse65": st.booleans(),
            }
        )
        .map(_normalize_case)
        .map(_retirement_case)
    )


_QBI_WAGES = st.one_of(
    st.sampled_from((10_000.0, 20_000.0, 40_000.0)),
    st.integers(min_value=1, max_value=200_000).map(float),
)
_QBI_UBIA = st.one_of(
    st.sampled_from((100_000.0, 400_000.0, 800_000.0)),
    st.integers(min_value=1, max_value=2_000_000).map(float),
)
_QBI_BUSINESS_INPUTS = st.one_of(
    _QBI_WAGES.map(
        lambda wages: {
            "qbi_w2_wages": wages,
            "qbi_ubia": 0.0,
            "qbi_is_sstb": False,
        }
    ),
    _QBI_UBIA.map(
        lambda ubia: {
            "qbi_w2_wages": 0.0,
            "qbi_ubia": ubia,
            "qbi_is_sstb": False,
        }
    ),
    st.just(
        {
            "qbi_w2_wages": 0.0,
            "qbi_ubia": 0.0,
            "qbi_is_sstb": True,
        }
    ),
    st.builds(
        lambda wages, ubia, is_sstb: {
            "qbi_w2_wages": wages,
            "qbi_ubia": ubia,
            "qbi_is_sstb": is_sstb,
        },
        _QBI_WAGES,
        _QBI_UBIA,
        st.booleans(),
    ),
)


def _add_qbi_business_inputs(case, business_inputs):
    case = {
        **case,
        "se": case["se"] or 100_000.0,
        **business_inputs,
    }
    # Self-employment income makes earned income depend on SE tax, which the
    # policy's dependents' worksheet does not model.
    case.pop("claimable", None)
    return case


@st.composite
def _special_rate_gain_case_strategy(draw):
    case = draw(_case_strategy())
    long_term = float(
        draw(st.one_of(st.sampled_from((20_000, 100_000)), st.integers(1, 250_000)))
    )
    kind = draw(st.sampled_from(("collectibles", "unrec1250", "both")))
    share = draw(st.sampled_from((0.25, 0.5, 1.0)))
    special = float(max(1, round(long_term * share)))
    collectibles = {
        "collectibles": special,
        "unrec1250": 0.0,
        "both": float(round(special / 2)),
    }[kind]
    return {
        **case,
        "stcg": abs(case["stcg"]),
        "ltcg": long_term,
        "collectibles": collectibles,
        "unrec1250": special - collectibles,
    }


def _qbi_case_strategy():
    return st.builds(
        _add_qbi_business_inputs,
        _case_strategy(),
        _QBI_BUSINESS_INPUTS,
    )


def _anchor(**kw):
    base = {
        "year": 2024,
        "status": "Single",
        "w2": 0.0,
        "se": 0.0,
        "stcg": 0.0,
        "ltcg": 0.0,
        "interest": 0.0,
        "ord_div": 0.0,
        "qual_div": 0.0,
        "itemized": 0.0,
        "iso": 0.0,
        "std_or_item": "Auto",
    }
    base.update(kw)
    return base


ANCHOR_NIIT_STCG = _anchor(w2=300_000.0, stcg=50_000.0)
ANCHOR_SE_WAGE_BASE = _anchor(w2=168_600.0, se=60_000.0)
ANCHOR_8959_NO_WAGES = _anchor(se=300_000.0)
ANCHOR_QBI_NET_BASE = _anchor(w2=50_000.0, se=80_000.0)
ANCHOR_QBI_CAPITAL_GAIN_LIMIT = _anchor(se=100_000.0, ltcg=60_000.0)
ANCHOR_AMT_ISO = _anchor(w2=150_000.0, iso=200_000.0)
ANCHOR_AMT_FLOOR = _anchor(
    status="Head_of_House",
    iso=200_000.0,
)
ANCHOR_AMT_ZERO_TI_QUALIFIED_DIVIDENDS = _anchor(
    status="Head_of_House",
    ord_div=17_322.0,
    qual_div=17_322.0,
    iso=200_000.0,
)
# tenforty-0qx1: QDCG worksheet line 5 (98,798.225) reads Tax Table row 98,750-98,800
# (2025 Form 1040 Instructions p.68, HoH 14,906) while taxable income is above $100,000.
ANCHOR_QDCG_LINE_5_TABLE_ROW = _anchor(
    year=2025,
    status="Head_of_House",
    w2=13_468.0,
    se=125_000.0,
    ord_div=32_040.0,
    qual_div=16_020.0,
    itemized=8_784.0,
    std_or_item="Standard",
)
# Same worksheet, long-term gain in place of dividends (Schedule D Tax Worksheet path).
ANCHOR_SCHEDULE_D_LINE_TABLE_ROW = _anchor(
    year=2025,
    status="Head_of_House",
    w2=13_468.0,
    se=125_000.0,
    ltcg=16_020.0,
    itemized=8_784.0,
    std_or_item="Standard",
)
# tenforty-k3ns witnesses (2025, Form 1040 line 15 zero, ISO): K1 is F36 (OTS
# Schedule A with a negative AGI); K2 and K3 are F27 composed with TaxCalc's
# F28 itemizing election. Values: ots-amt-zero-taxable-income-2025.md.
ANCHOR_K3NS_NEGATIVE_AGI = _anchor(
    year=2025,
    status="Head_of_House",
    se=84.0,
    ltcg=-8_289.0,
    iso=200_000.0,
    std_or_item="Itemized",
    qbi_ubia=1_292.0,
)
ANCHOR_K3NS_DIVIDENDS = _anchor(
    year=2025,
    status="Married/Joint",
    w2=2_731.0,
    se=1_606.0,
    interest=2_146.0,
    ord_div=24_007.0,
    qual_div=24_007.0,
    iso=200_000.0,
    itemized=2_025.0,
    qbi_ubia=48_835.0,
)
ANCHOR_K3NS_DIVIDENDS_AND_LOSSES = _anchor(
    year=2025,
    status="Widow(er)",
    se=14_104.0,
    interest=204.0,
    ord_div=7_919.0,
    qual_div=7_919.0,
    stcg=-23_224.0,
    ltcg=-8_939.0,
    iso=200_000.0,
    std_or_item="Standard",
    qbi_w2_wages=2.0,
)
# F27 with long-term gains rather than dividends (#446 gate witness): AGI below
# the MFJ standard deduction, so OTS's line 15 is zero and Part III loses the
# gain's preferential rate (OTS excess = 26% of 24,983).
ANCHOR_K3NS_LONG_TERM_GAIN = _anchor(
    year=2025,
    status="Married/Joint",
    se=583.0,
    ltcg=24_983.0,
    iso=174_540.0,
    std_or_item="Standard",
)
ANCHOR_CAPITAL_LOSS = _anchor(
    w2=300_000.0,
    interest=100_000.0,
    stcg=-50_000.0,
    ltcg=10_000.0,
)
# tenforty-q3r / tenforty-ifa0: forced Standard with a larger Schedule A and an
# ISO spread, where 'Standard' used to itemize.
ANCHOR_FORCED_STANDARD_LTCG = _anchor(
    status="Head_of_House",
    ltcg=38_628.0,
    iso=7_206.0,
    itemized=38_628.0,
)
ANCHOR_FORCED_STANDARD_DIVIDENDS = _anchor(
    status="Head_of_House",
    interest=574.0,
    ord_div=47_644.0,
    qual_div=47_644.0,
    stcg=-28_006.0,
    iso=6_558.0,
    itemized=60_000.0,
)


def taxcalc_batch(cases, wage_attribution="primary"):
    """Evaluate a batch of cases in one vectorized taxcalc call per year."""
    out = [None] * len(cases)
    for year in sorted({c["year"] for c in cases}):
        idx = [i for i, c in enumerate(cases) if c["year"] == year]
        recs = []
        for i in idx:
            c = cases[i]
            mars = MARS[c["status"]]
            wages_on_spouse = wage_attribution == "spouse" and mars == 2
            split = "se_p" in c
            recs.append(
                {
                    "RECID": i + 1,
                    "MARS": mars,
                    "XTOT": 2 if mars == 2 else 1,
                    **taxcalc_obbba_fields(c, mars),
                    **taxcalc_retirement_fields(c),
                    "e00200": c["w2"],
                    "e00200p": c["w2_p"]
                    if split
                    else (0.0 if wages_on_spouse else c["w2"]),
                    "e00200s": c["w2_s"]
                    if split
                    else (c["w2"] if wages_on_spouse else 0.0),
                    "e00900": c["se"],
                    "e00900p": c["se_p"] if split else c["se"],
                    "e00900s": c["se_s"] if split else 0.0,
                    "PT_binc_w2_wages": c.get("qbi_w2_wages", 0.0),
                    "PT_ubia_property": c.get("qbi_ubia", 0.0),
                    "PT_SSTB_income": int(c.get("qbi_is_sstb", False)),
                    "e00300": c["interest"],
                    "e00600": max(c["ord_div"], c["qual_div"]),
                    "e00650": c["qual_div"],
                    "p22250": c["stcg"],
                    "p23250": c["ltcg"],
                    # Schedule D lines 19 and 18: parts of p23250, taxed by
                    # TaxCalc's Schedule D Tax Worksheet.
                    "e24515": c.get("unrec1250", 0.0),
                    "e24518": c.get("collectibles", 0.0),
                    "e19200": taxcalc_schedule_a_fields(c)["e19200"],
                    # AMT preference income (ISO exercise spread). Without this
                    # taxcalc is handed no preference at all and reports zero
                    # AMT, so every AMT case would compare tenforty with the
                    # preference against taxcalc without it.
                    "cmbtp": c.get("iso", 0.0),
                }
            )
        df = pd.DataFrame(recs)
        records = taxcalc.Records(data=df, start_year=year, gfactors=None, weights=None)
        calc = taxcalc.Calculator(policy=taxcalc.Policy(), records=records)
        calc.advance_to_year(year)
        calc.calc_all()
        arr = calc.array
        for row, i in enumerate(idx):
            iitax = float(arr("iitax")[row])
            refund = float(arr("refund")[row])
            setax = float(arr("setax")[row])
            amc = float(arr("ptax_amc")[row])
            niit = float(arr("niit")[row])
            pre_refund_iitax = iitax + refund
            out[i] = {
                "agi": float(arr("c00100")[row]),
                "taxable_income": float(arr("c04800")[row]),
                "se_tax": setax,
                "niit": niit,
                "addl_medicare": amc,
                "amt": float(arr("c09600")[row]),
                "amti": float(arr("c62100")[row]),
                # Tax-Calculator nets refundable credits out of iitax, while
                # tenforty's federal tax outputs stop at Form 1040 line 24.
                # Add its line-32 analogue back before preserving the existing
                # NIIT and employment-tax bucketing.
                "income_tax": pre_refund_iitax - niit,
                "total_tax": pre_refund_iitax + setax + amc,
                "iitax": iitax,
                "refund": refund,
                "qbi_deduction": float(arr("qbided")[row]),
                "standard_deduction": float(arr("standard")[row]),
                "itemized_deduction": float(arr("c04470")[row]),
            }
    return out


def tenforty_components(case, backend):
    """Evaluate one case on a tenforty backend, returning compared quantities."""
    return evaluate_components(case, backend)


def _ots_refuses(case) -> bool:
    """OTS has no dependents' worksheet and refuses a case it limits."""
    basic = STANDARD_DEDUCTION[(case["year"], case["status"])]
    return bool(case.get("claimable")) and basic_standard_deduction(case) < basic


def _assert_components_match_taxcalc(backend, cases):
    if backend == "ots":
        cases = [case for case in cases if not _ots_refuses(case)]
        if not cases:
            return
    expected = taxcalc_batch(cases)
    mfj_present = any(c["status"] == "Married/Joint" and "se_p" not in c for c in cases)
    expected_alt = taxcalc_batch(cases, "spouse") if mfj_present else expected

    failures = []
    worst_excess = dict.fromkeys(QUANTITIES, 0.0)
    for case, exp, exp_alt in zip(cases, expected, expected_alt, strict=True):
        ours = tenforty_components(case, backend)
        failures.extend(election_violations(case, backend, ours))
        failures.extend(zero_taxable_income_drift(backend, case, exp, ours, exp_alt))
        bounds = comparison_bounds(backend, case, exp, exp_alt)
        for quantity in QUANTITIES:
            bound = bounds[quantity]
            residual = max(
                bound.minimum - ours[quantity],
                ours[quantity] - bound.maximum,
                0.0,
            )
            worst_excess[quantity] = max(worst_excess[quantity], residual)
            if residual > 0.0:
                failures.append(
                    f"{case}: {quantity} got={ours[quantity]:,.2f} "
                    f"adjusted reference bounds=[{bound.minimum:,.2f}, "
                    f"{bound.maximum:,.2f}] (residual {residual:,.2f})"
                )
    # target() accepts one observation per label per example, so feed it the
    # batch maximum beyond tolerance: harmless OTS rounding has a zero gradient.
    for quantity, excess in worst_excess.items():
        target(excess, label=quantity)
    assert not failures, "\n".join(failures[:5])


@settings(
    max_examples=50,
    deadline=None,
    suppress_health_check=[HealthCheck.too_slow, HealthCheck.data_too_large],
)
@given(cases=st.lists(_case_strategy(), min_size=1, max_size=40))
@example(cases=[ANCHOR_NIIT_STCG])
@example(cases=[ANCHOR_SE_WAGE_BASE])
@example(cases=[ANCHOR_8959_NO_WAGES])
@example(cases=[ANCHOR_QBI_NET_BASE])
@example(cases=[ANCHOR_QBI_CAPITAL_GAIN_LIMIT])
@example(cases=[ANCHOR_AMT_ISO])
@example(cases=[ANCHOR_AMT_FLOOR])
@example(cases=[ANCHOR_AMT_ZERO_TI_QUALIFIED_DIVIDENDS])
@example(cases=[ANCHOR_CAPITAL_LOSS])
@example(cases=[ANCHOR_QDCG_LINE_5_TABLE_ROW])
@example(cases=[ANCHOR_SCHEDULE_D_LINE_TABLE_ROW])
@example(cases=[{**ANCHOR_FORCED_STANDARD_LTCG, "std_or_item": "Standard"}])
@example(cases=[{**ANCHOR_FORCED_STANDARD_DIVIDENDS, "std_or_item": "Standard"}])
@example(cases=[ANCHOR_K3NS_LONG_TERM_GAIN])
@example(
    cases=[
        _anchor(
            year=2024,
            status="Married/Joint",
            w2=176_100.0,
            se=200_000.0,
            ltcg=16_919.0,
            iso=200_000.0,
            itemized=214.0,
        )
    ]
)
@pytest.mark.parametrize("backend", ["ots", "graph"])
def test_components_match_taxcalc(backend, cases):
    """Every quantity falls within its modeled TaxCalc range and tolerance."""
    _assert_components_match_taxcalc(backend, cases)


# TaxCalc is an expensive oracle, so special-rate cases are batched and bounded.
# Graph only: OTS refuses both inputs in every year.
@settings(
    max_examples=20,
    deadline=None,
    suppress_health_check=[HealthCheck.too_slow, HealthCheck.data_too_large],
)
@given(cases=st.lists(_special_rate_gain_case_strategy(), min_size=1, max_size=30))
def test_special_rate_gains_match_taxcalc(cases):
    """Collectibles and unrecaptured section 1250 gain agree with TaxCalc's worksheet."""
    _assert_components_match_taxcalc("graph", cases)


# TaxCalc is an expensive oracle, so randomized retirement cases are batched
# and bounded. Graph only: OTS computes no Schedule R, and its Social Security
# worksheet is checked against the retirement income fixture
# (tests/retirement_income_fixture_test.py).
@settings(
    max_examples=30,
    deadline=None,
    suppress_health_check=[HealthCheck.too_slow, HealthCheck.data_too_large],
)
@given(cases=st.lists(_retirement_case_strategy(), min_size=1, max_size=40))
@example(
    cases=[
        _anchor(status="Single", w2=20_000.0, ss=15_000.0, age65=True),
        _anchor(status="Married/Sep", w2=30_000.0, ss=12_000.0, age65=True),
        _anchor(
            status="Married/Joint",
            pension=30_000.0,
            pension_taxable=30_000.0,
            ss=36_000.0,
            exempt_int=4_000.0,
            age65=True,
            spouse65=True,
        ),
        _anchor(status="Single", ira=8_000.0, ira_taxable=8_000.0, age65=True),
        _anchor(status="Head_of_House", w2=30_000.0, unemp=9_000.0, ss=20_000.0),
    ]
)
def test_retirement_income_matches_taxcalc(cases):
    """Social Security, IRA, pension and unemployment returns agree with TaxCalc."""
    _assert_components_match_taxcalc("graph", cases)


# TaxCalc is an expensive oracle, so randomized QBI cases are batched and bounded.
@settings(
    max_examples=20,
    deadline=None,
    suppress_health_check=[HealthCheck.too_slow, HealthCheck.data_too_large],
)
@given(cases=st.lists(_qbi_case_strategy(), min_size=1, max_size=30))
@example(
    cases=[
        _anchor(
            year=2024,
            status="Married/Joint",
            w2=212.0,
            se=1033.0,
            ord_div=55_925.0,
            qual_div=27_962.5,
            iso=1184.0,
            std_or_item="Itemized",
            itemized=32_968.0,
            blind=False,
            spouse_blind=False,
            qbi_w2_wages=10_000.0,
            qbi_ubia=0.0,
            qbi_is_sstb=False,
        )
    ]
)
def test_qbi_business_inputs_match_taxcalc(cases):
    """Generated graph wages, UBIA, and SSTB inputs agree with TaxCalc."""
    _assert_components_match_taxcalc("graph", cases)


# OTS executes three native forms per record, so use fewer, denser oracle batches.
@settings(
    max_examples=8,
    deadline=None,
    suppress_health_check=[HealthCheck.too_slow, HealthCheck.data_too_large],
)
@given(cases=st.lists(_qbi_case_strategy(), min_size=5, max_size=30))
@example(
    cases=[
        ANCHOR_K3NS_NEGATIVE_AGI,
        ANCHOR_K3NS_DIVIDENDS,
        ANCHOR_K3NS_DIVIDENDS_AND_LOSSES,
    ]
)
def test_ots_qbi_business_inputs_match_taxcalc(cases):
    """Generated OTS wages, UBIA, and SSTB inputs agree with TaxCalc."""
    _assert_components_match_taxcalc("ots", cases)


def _split_case(year, se_p, se_s, w2_p, w2_s):
    """Build a joint return whose wages and business income are each spouse's own."""
    return {
        **_anchor(status="Married/Joint", year=year),
        "w2": w2_p + w2_s,
        "se": se_p + se_s,
        "se_p": se_p,
        "se_s": se_s,
        "w2_p": w2_p,
        "w2_s": w2_s,
    }


_SPLIT_DOLLARS = st.one_of(
    st.sampled_from((0, 60_000, 150_000, 176_100, 190_688)),
    st.integers(min_value=0, max_value=200_000),
).map(float)


# TaxCalc is an expensive oracle, so the split cases are batched and bounded.
# Each spouse's wages are all Social Security wages (TaxCalc's e00200p/s), and
# taxable income stays under the Form 8995 limit so both businesses are listed.
@settings(
    max_examples=30,
    deadline=None,
    suppress_health_check=[HealthCheck.too_slow, HealthCheck.data_too_large],
)
@given(
    cases=st.lists(
        st.builds(
            _split_case,
            st.sampled_from((2024, 2025)),
            _SPLIT_DOLLARS,
            _SPLIT_DOLLARS,
            _SPLIT_DOLLARS,
            _SPLIT_DOLLARS,
        ).filter(lambda c: c["w2"] + c["se"] < 330_000),
        min_size=1,
        max_size=30,
    )
)
@example(cases=[_split_case(2025, 150_000.0, 0.0, 0.0, 150_000.0)])
@example(cases=[_split_case(2025, 150_000.0, 0.0, 150_000.0, 0.0)])
@example(cases=[_split_case(2025, 150_000.0, 150_000.0, 0.0, 0.0)])
def test_split_joint_self_employment_matches_taxcalc(cases):
    """Each spouse's Schedule SE agrees with TaxCalc's per-spouse SE tax."""
    _assert_components_match_taxcalc("graph", cases)
