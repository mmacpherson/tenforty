"""State exemption/filing-rule regressions, not backend-generated tax snapshots.

Zero-tax expectations transcribe the official filing rules. Positive-boundary
checks are structural (nonzero and scalar/batch agreement), not tax-law values.
Sources retrieved 2026-10-02:
NJ 2024/2025 NJ-1040 instructions, PDF p.5 and p.22:
https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/2024/1040i.pdf
https://www.nj.gov/treasury/taxation/pdf/current/1040i.pdf
VA 2024/2025 Form 760 instructions, PDF p.9 and p.41:
https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf
https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2025-760-instructions.pdf
VA federal HoH/QW use state Single:
https://www.tax.virginia.gov/filing-status
"""

import json

import pytest

from tenforty import evaluate_return, evaluate_returns
from tenforty.backends.graph import GraphBackend, _load_resolved_graph
from tenforty.graphlib import FilingStatus, Graph, Runtime
from tenforty.models import TaxReturnInput

from .fixtures.graph_json import literal
from .fixtures.required_facts import credit_neutral_facts

pytestmark = pytest.mark.requires_graph

NJ_THRESHOLDS = [
    ("Single", 10_000),
    ("Married/Joint", 20_000),
    ("Married/Sep", 10_000),
    ("Head_of_House", 20_000),
    ("Widow(er)", 20_000),
]
VA_THRESHOLDS = [
    ("Single", 11_950),
    ("Married/Joint", 23_900),
    ("Married/Sep", 11_950),
    ("Head_of_House", 11_950),
    ("Widow(er)", 11_950),
]
BASELINES = [
    ("NJ", "Single", 1_000),
    ("NJ", "Married/Joint", 2_000),
    ("NJ", "Married/Sep", 1_000),
    ("NJ", "Head_of_House", 1_000),
    ("NJ", "Widow(er)", 1_000),
    ("VA", "Single", 930),
    ("VA", "Married/Joint", 1_860),
    ("VA", "Married/Sep", 930),
    ("VA", "Head_of_House", 930),
    ("VA", "Widow(er)", 930),
    ("LA", "Single", 4_500),
    ("LA", "Married/Joint", 9_000),
    ("LA", "Married/Sep", 4_500),
    ("LA", "Head_of_House", 9_000),
    ("LA", "Widow(er)", 9_000),
]


def _fact_values(facts):
    return {} if facts is None else facts.supplied()


def _scalar_and_zip(**inputs):
    facts = credit_neutral_facts(inputs["state"], inputs.get("filing_status", "Single"))
    scalar = evaluate_return(
        backend="graph", **inputs, allow_unvalidated=True, state_facts=facts
    )
    batch = evaluate_returns(
        backend="graph",
        mode="zip",
        **{name: [value] for name, value in inputs.items()},
        allow_unvalidated=True,
        state_facts=facts,
    )
    for name in (
        "state_adjusted_gross_income",
        "state_taxable_income",
        "state_total_tax",
        "federal_total_tax",
    ):
        assert batch[name][0] == pytest.approx(getattr(scalar, name), abs=1e-8)
    return scalar


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("status,threshold", NJ_THRESHOLDS)
@pytest.mark.parametrize("offset", [-1, 0, 1])
def test_nj_gross_income_threshold_is_inclusive(year, status, threshold, offset):
    """NJ owes no income tax at or below the status gross-income threshold."""
    result = _scalar_and_zip(
        year=year, state="NJ", filing_status=status, w2_income=threshold + offset
    )
    if offset <= 0:
        assert result.state_total_tax == 0
    else:
        assert result.state_total_tax > 0


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("status,threshold", VA_THRESHOLDS)
@pytest.mark.parametrize("offset", [-1, 0, 1])
def test_va_vagi_threshold_is_strict(year, status, threshold, offset):
    """VA exempts VAGI strictly below, not at, its status threshold.

    The threshold zeroes line 16. At the $11,950 Filing Status 1 threshold the
    Credit for Low-Income Individuals (Schedule ADJ, line 23) then takes the
    small tax to 0 as well, so the threshold is read on line 16 itself.
    """
    result = _scalar_and_zip(
        year=year, state="VA", filing_status=status, w2_income=threshold + offset
    )
    line_16 = _va_line(
        "va_760_L16_va_tax",
        year=year,
        filing_status=status,
        w2_income=threshold + offset,
    )
    if offset < 0:
        assert result.state_total_tax == 0
        assert line_16 == 0
    else:
        assert line_16 == VA_THRESHOLD_LINE_16[status, year]
        assert result.state_total_tax == (
            line_16 if status in ("Married/Joint", "Married/Sep") else 0
        )


# Form 760 line 16 at and $1 over the threshold, worked by hand from the rate
# schedule (instructions p. 35): Filing Status 1 and 3, 11,950 less the
# standard deduction ($8,500 / $8,750) and $930 is 2,520 / 2,270 at 2% = 50 /
# 45 (2,521 / 2,271 round to the same). Joint, 23,900 less $17,000 / $17,500
# and $1,860 is 5,040 / 4,540: $120 + 5% x 40 = 122 and $60 + 3% x 1,540 =
# 106. Filing Status 1 is at or under the poverty guideline ($15,060 /
# $15,650), so the $300 Credit for Low-Income Individuals takes the tax to 0
# (blind derivation va-760-credits-facts-2024-2025, cases G1 and G10 show the
# same rule); joint is over its $20,440 / $21,150 guideline, and separate
# returns get no credit.
VA_THRESHOLD_LINE_16 = {
    (status, year): {2024: 50, 2025: 45}[year]
    for status in ("Single", "Married/Sep", "Head_of_House", "Widow(er)")
    for year in (2024, 2025)
} | {("Married/Joint", 2024): 122, ("Married/Joint", 2025): 106}


def _va_line(node, **inputs):
    tax_input = TaxReturnInput(state="VA", **inputs)
    tax_input._state_facts = _fact_values(
        credit_neutral_facts("VA", inputs["filing_status"])
    )
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    return runtime.eval(node)


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "state,threshold,offset", [("NJ", 10_000, 1), ("VA", 11_950, 0)]
)
def test_threshold_uses_income_not_taxable_income(year, state, threshold, offset):
    """Interest crosses the filing threshold before deductions and exemptions."""
    result = _scalar_and_zip(
        year=year,
        state=state,
        filing_status="Single",
        w2_income=threshold - 100,
        taxable_interest=100 + offset,
    )
    assert result.state_adjusted_gross_income == threshold + offset
    assert result.state_taxable_income < threshold
    if state == "NJ":
        assert result.state_total_tax > 0
    else:
        # The low-income credit then takes state_total_tax to 0; see above.
        line_16 = _va_line(
            "va_760_L16_va_tax",
            year=year,
            filing_status="Single",
            w2_income=threshold - 100,
            taxable_interest=100 + offset,
        )
        assert line_16 == VA_THRESHOLD_LINE_16["Single", year]
        assert result.state_total_tax == 0


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state,threshold", [("NJ", 10_000), ("VA", 11_950)])
def test_cross_batch_threshold_matches_scalar(year, state, threshold):
    """Status and income axes retain the scalar threshold convention."""
    wages = [threshold - 1, threshold, threshold + 1]
    statuses = ["Single", "Married/Joint"]
    batch = evaluate_returns(
        backend="graph",
        year=[year],
        state=[state],
        filing_status=statuses,
        w2_income=wages,
        allow_unvalidated=True,
        state_facts=credit_neutral_facts(state, "Married/Joint"),
    )
    for index, (wage, status) in enumerate(
        (wage, status) for status in statuses for wage in wages
    ):
        scalar = evaluate_return(
            backend="graph",
            year=year,
            state=state,
            filing_status=status,
            w2_income=wage,
            allow_unvalidated=True,
            state_facts=credit_neutral_facts(state, status),
        )
        assert batch["state_total_tax"][index] == scalar.state_total_tax


@pytest.mark.parametrize(
    "year,state,status,baseline",
    [
        (year, *case)
        for year in (2024, 2025)
        for case in BASELINES
        if case[0] != "LA" or year == 2024
    ],
)
@pytest.mark.parametrize("total_offset", [-1, 0, 1_000])
def test_mandatory_baseline_and_explicit_total_are_not_double_counted(
    year, state, status, baseline, total_offset
):
    """An explicit total substitutes for the baseline, rather than adding to it."""
    default = _scalar_and_zip(
        year=year, state=state, filing_status=status, w2_income=100_000
    )
    explicit = _scalar_and_zip(
        year=year,
        state=state,
        filing_status=status,
        w2_income=100_000,
        dependent_exemptions=baseline + total_offset,
    )
    if total_offset <= 0:
        assert explicit.state_taxable_income == default.state_taxable_income
        assert explicit.state_total_tax == default.state_total_tax
    else:
        assert (
            default.state_taxable_income - explicit.state_taxable_income == total_offset
        )
        assert explicit.state_total_tax < default.state_total_tax


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("status", ["Head_of_House", "Widow(er)"])
def test_va_federal_hoh_and_qw_use_state_single_rules(year, status):
    """Federal HoH/QW must use VA Single's deduction, exemption and schedule.

    Source: https://www.tax.virginia.gov/filing-status (Residents, Filing Status 1).
    The boundary tests also pin Single's $11,950 filing threshold for both.
    """
    single = evaluate_return(
        year=year,
        state="VA",
        filing_status="Single",
        w2_income=50_000,
        backend="graph",
        allow_unvalidated=True,
    )
    mapped = _scalar_and_zip(
        year=year, state="VA", filing_status=status, w2_income=50_000
    )
    assert mapped.state_taxable_income == single.state_taxable_income
    assert mapped.state_total_tax == single.state_total_tax


@pytest.mark.parametrize(
    "year,state,status,baseline",
    [
        (year, *case)
        for year in (2024, 2025)
        for case in BASELINES
        if case[0] != "LA" or year == 2024
    ],
)
def test_raw_graph_derives_the_status_baseline(year, state, status, baseline):
    """The baseline belongs in the spec, not only the natural-input adapter."""
    tax_input = TaxReturnInput(
        year=year, state=state, filing_status=status, w2_income=100_000
    )
    tax_input._state_facts = _fact_values(credit_neutral_facts(state, status))
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    prefix = {"NJ": "nj_1040", "VA": "va_760", "LA": "la_it540"}[state]
    assert runtime.eval(f"{prefix}_MandatoryExemptions") == baseline


@pytest.mark.parametrize("year", [2024, 2025])
def test_va_threshold_zeroes_lines_16_and_18_without_a_negative_adjustment(year):
    """Below the joint threshold lines 16 and 18 are $0, and line 17 never goes below.

    Form 760 line 9 note: under $23,900 on Filing Status 2 "your tax is $0.00".
    Form 760 has no other-tax line among lines 16-18, so the former graph-only
    other-taxes input is gone; this asserts the threshold on the real lines.
    """
    tax_input = TaxReturnInput(
        year=year, state="VA", filing_status="Married/Joint", w2_income=23_899
    )
    tax_input._state_facts = {"spouse_virginia_adjusted_gross_income": 10_000}
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    assert runtime.eval("va_760_L16_va_tax") == 0
    assert runtime.eval("va_760_L17_spouse_tax_adjustment") == 0
    assert runtime.eval("va_760_L18_net_tax") == 0


@pytest.mark.parametrize("year", [2024, 2025])
def test_va_threshold_uses_vagi_after_state_adjustments(year):
    """State additions/subtractions, not federal AGI alone, choose the branch."""
    tax_input = TaxReturnInput(year=year, state="VA", w2_income=11_949)
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    assert runtime.eval("va_760_L16_va_tax") == 0
    runtime.set("va_760_L2_additions", 1)
    assert runtime.eval("va_760_L16_va_tax") > 0
    runtime.set("va_760_L7_subtractions", 1)
    assert runtime.eval("va_760_L16_va_tax") == 0


@pytest.mark.parametrize(
    "year,prefix,baseline,output",
    [
        (2024, "nj_1040", 1_000, "L39_nj_taxable_income"),
        (2025, "nj_1040", 1_000, "L39_nj_taxable_income"),
        (2024, "va_760", 930, "L15_va_taxable_income"),
        (2025, "va_760", 930, "L15_va_taxable_income"),
        (2024, "la_it540", 4_500, "L10_taxable"),
    ],
)
def test_removing_mandatory_baseline_reintroduces_the_default_gap(
    year, prefix, baseline, output
):
    """An in-memory negative control must fail the baseline equivalence witness."""
    original = _load_resolved_graph(year)
    data = json.loads(original.to_json())
    mandatory = next(
        node
        for node in data["nodes"].values()
        if node.get("name") == f"{prefix}_MandatoryExemptions"
    )
    mandatory["op"] = literal(0.0)
    mutant = Graph.from_json(json.dumps(data))
    amounts = []
    for graph in (original, mutant):
        runtime = Runtime(graph, FilingStatus.single())
        runtime.set("us_1040_L1a_wages", 100_000)
        if prefix == "nj_1040":
            runtime.set("nj_1040_L15_wages", 100_000)
        amounts.append(runtime.eval(f"{prefix}_{output}"))
    assert amounts[1] - amounts[0] == baseline
