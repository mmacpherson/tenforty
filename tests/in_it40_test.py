"""Indiana IT-40 structure: Schedule 3 base exemption and the line 8/9 order.

Value expectations live in the IN silver scenarios
(docs/validation/state-fixtures/IN-2024-2025.md). These checks are structural.
Sources retrieved 2026-10-07: Form IT-40 2024, https://forms.in.gov/Download.aspx?id=16344
(line 8 state AGI tax, line 9 county tax); Schedule 3 2024/2025,
https://forms.in.gov/Download.aspx?id=16354 and
https://forms.in.gov/Download.aspx?id=16936 (line 1: $2,000 MFJ, otherwise $1,000).
"""

import json
from fractions import Fraction

import pytest

from tenforty import evaluate_return, evaluate_returns, marginal_rate
from tenforty.backends.graph import GraphBackend, _load_resolved_graph
from tenforty.graphlib import FilingStatus, Graph, Runtime
from tenforty.models import TaxReturnInput, UnsupportedInputError
from tenforty.state_facts import IN, available

from .fixtures.graph_json import literal
from .fixtures.in_ct40_county_rates import COUNTY_RATES

pytestmark = pytest.mark.requires_graph

# Every IN graph return requires county_code. Tests whose subject is not county
# tax pass 0 (the filer lived outside Indiana on January 1: no county tax), which
# keeps state_total_tax at IT-40 line 8, the figure their expectations derive.
STATE_TAX_ONLY = IN(county_code=0)
HOUSING_RECORD = "in.schedule_2.lines_1_2.housing_deductions_not_claimed"
US_INTEREST_RECORD = "in.schedule_2.line_4.us_obligation_interest_taxed"


def _ids(result):
    return [record.id for record in result.assumptions]


YEARS = (2024, 2025)
SCHEDULE_3_LINE_1 = [
    ("Single", 1_000),
    ("Married/Joint", 2_000),
    ("Married/Sep", 1_000),
    ("Head_of_House", 1_000),
    ("Widow(er)", 1_000),
]


def _scalar_and_zip(**inputs):
    scalar = evaluate_return(
        backend="graph",
        state="IN",
        **inputs,
        state_facts=STATE_TAX_ONLY,
        allow_unvalidated=True,
    )
    batch = evaluate_returns(
        backend="graph",
        mode="zip",
        state=["IN"],
        **{name: [value] for name, value in inputs.items()},
        state_facts=STATE_TAX_ONLY,
        allow_unvalidated=True,
    )
    for name in (
        "state_adjusted_gross_income",
        "state_taxable_income",
        "state_total_tax",
    ):
        assert batch[name][0] == pytest.approx(getattr(scalar, name), abs=1e-8)
    return scalar


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("status,base", SCHEDULE_3_LINE_1)
def test_raw_graph_derives_schedule_3_line_1(year, status, base):
    """The base belongs in the spec, not only the natural-input adapter."""
    tax_input = TaxReturnInput(
        year=year, state="IN", filing_status=status, w2_income=100_000
    )
    tax_input._state_facts = {"county_code": 0}
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    assert runtime.eval("in_it40_MandatoryExemptions") == base
    assert runtime.eval("in_it40_L7_in_agi") == 100_000 - base


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("status,base", SCHEDULE_3_LINE_1)
@pytest.mark.parametrize("total_offset", [-1, 0, 2_500])
def test_explicit_schedule_3_total_replaces_rather_than_adds_to_the_base(
    year, status, base, total_offset
):
    """dependent_exemptions is the line 7 total; max(base, total) is line 6."""
    default = _scalar_and_zip(year=year, filing_status=status, w2_income=100_000)
    explicit = _scalar_and_zip(
        year=year,
        filing_status=status,
        w2_income=100_000,
        dependent_exemptions=base + total_offset,
    )
    expected_gap = max(0, total_offset)
    assert default.state_taxable_income - explicit.state_taxable_income == expected_gap


@pytest.mark.parametrize("year", YEARS)
def test_line_9_is_county_tax_and_state_total_tax_adds_it(year):
    """Line 9 is CT-40 line 7 for county_code; state_total_tax is lines 8 + 9.

    Marion County (49) is .0202 on both years' chart (Schedule CT-40 back page,
    https://forms.in.gov/Download.aspx?id=16337 and id=16902): 49,000 x .0202
    = 989.80, 990.
    """
    tax_input = TaxReturnInput(year=year, state="IN", w2_income=50_000)
    tax_input._state_facts = {"county_code": 0}
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    state_tax = runtime.eval("in_it40_L8_in_state_tax")
    assert state_tax > 0
    assert runtime.eval("in_it40_L9_county_tax") == 0
    runtime.set("in_it40_County", 49)
    assert runtime.eval("in_it40_L8_in_state_tax") == state_tax
    assert runtime.eval("in_it40_L9_county_tax") == 990
    assert runtime.eval("in_it40_L10_in_total_tax") == state_tax + 990
    outside = evaluate_return(
        year=year,
        state="IN",
        w2_income=50_000,
        backend="graph",
        state_facts=IN(county_code=0),
    )
    assert outside.state_total_tax == state_tax
    with_county = evaluate_return(
        year=year,
        state="IN",
        w2_income=50_000,
        backend="graph",
        state_facts=IN(county_code=49),
    )
    assert with_county.state_total_tax == state_tax + 990


@pytest.mark.parametrize("year", YEARS)
def test_removing_the_base_reintroduces_the_original_gap(year):
    """An in-memory negative control must fail the base-exemption witness."""
    data = json.loads(_load_resolved_graph(year).to_json())
    base = next(
        node
        for node in data["nodes"].values()
        if node.get("name") == "in_it40_MandatoryExemptions"
    )
    base["op"] = literal(0.0)
    amounts = []
    for graph in (_load_resolved_graph(year), Graph.from_json(json.dumps(data))):
        runtime = Runtime(graph, FilingStatus.single())
        runtime.set("us_1040_L1a_wages", 100_000)
        # county_code is required; 0 (no county tax) does not touch line 7.
        runtime.set("in_it40_County", 0)
        amounts.append(runtime.eval("in_it40_L7_in_agi"))
    assert amounts[1] - amounts[0] == 1_000


def _family(year, **facts):
    return evaluate_return(
        year=year,
        state="IN",
        filing_status="Married/Joint",
        w2_income=90_000,
        num_dependents=2,
        state_facts=IN(county_code=0, **facts),
        backend="graph",
    )


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "additional,first_time,exemptions",
    [(0, 0, 4_000), (2, 0, 7_000), (2, 1, 8_500)],
)
def test_dependent_counts_compute_schedule_3(year, additional, first_time, exemptions):
    """$2,000 joint base, $1,000 a dependent, $1,500 a child, doubled when new."""
    result = _family(
        year,
        additional_exemption_children=additional,
        first_time_additional_exemption_children=first_time,
    )
    assert result.state_taxable_income == 90_000 - exemptions


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "facts,message",
    [
        ({}, "additional exemption"),
        ({"additional_exemption_children": 1}, "first time"),
        (
            {
                "additional_exemption_children": 3,
                "first_time_additional_exemption_children": 0,
            },
            "cannot exceed num_dependents",
        ),
        (
            {
                "additional_exemption_children": 1,
                "first_time_additional_exemption_children": 2,
            },
            "cannot exceed additional_exemption_children",
        ),
    ],
)
def test_dependents_require_bounded_child_counts(year, facts, message):
    """The two counts are required and bounded by num_dependents."""
    with pytest.raises(UnsupportedInputError, match=message):
        _family(year, **facts)


@pytest.mark.parametrize("year", YEARS)
def test_dependent_count_and_total_together_are_refused(year):
    """dependent_exemptions already includes the dependents it would count."""
    with pytest.raises(UnsupportedInputError, match="not both"):
        evaluate_return(
            year=year,
            state="IN",
            w2_income=90_000,
            num_dependents=1,
            dependent_exemptions=3_500,
            state_facts=IN(
                county_code=0,
                additional_exemption_children=1,
                first_time_additional_exemption_children=0,
            ),
            backend="graph",
        )


AGE_65_CASES = [
    pytest.param(2024, "Single", 39_999, True, False, 37_499, 1_144, id="A-2024"),
    pytest.param(2025, "Single", 39_999, True, False, 37_499, 1_125, id="A-2025"),
    pytest.param(2024, "Single", 40_000, True, False, 38_000, 1_159, id="B-2024"),
    pytest.param(2025, "Single", 40_000, True, False, 38_000, 1_140, id="B-2025"),
    pytest.param(2024, "Single", 90_000, True, False, 88_000, 2_684, id="C-2024"),
    pytest.param(2025, "Single", 90_000, True, False, 88_000, 2_640, id="C-2025"),
    pytest.param(2024, "Married/Joint", 30_000, True, True, 25_000, 763, id="D-2024"),
    pytest.param(2025, "Married/Joint", 30_000, True, True, 25_000, 750, id="D-2025"),
    pytest.param(
        2024, "Married/Joint", 100_000, True, False, 97_000, 2_959, id="E-2024"
    ),
    pytest.param(
        2025, "Married/Joint", 100_000, True, False, 97_000, 2_910, id="E-2025"
    ),
    pytest.param(2024, "Married/Sep", 19_999, True, False, 17_499, 534, id="F-2024"),
    pytest.param(2025, "Married/Sep", 19_999, True, False, 17_499, 525, id="F-2025"),
    pytest.param(2024, "Married/Sep", 20_000, True, False, 18_000, 549, id="G-2024"),
    pytest.param(2025, "Married/Sep", 20_000, True, False, 18_000, 540, id="G-2025"),
    pytest.param(2024, "Married/Sep", 50_000, True, True, 48_000, 1_464, id="H-2024"),
    pytest.param(2025, "Married/Sep", 50_000, True, True, 48_000, 1_440, id="H-2025"),
    pytest.param(
        2024, "Head_of_House", 39_000, True, False, 36_500, 1_113, id="I-2024"
    ),
    pytest.param(
        2025, "Head_of_House", 39_000, True, False, 36_500, 1_095, id="I-2025"
    ),
]


@pytest.mark.parametrize("year,status,wages,filer_65,spouse_65,agi,tax", AGE_65_CASES)
def test_age_65_exemptions(year, status, wages, filer_65, spouse_65, agi, tax):
    """docs/validation/derivations/in-2024-2025-age-65.md (independent derivation).

    Case H sets the spouse's box on a separate return, where Schedule 3 does not
    allow it: the box is ignored, as for every other non-joint return.
    """
    result = _scalar_and_zip(
        year=year,
        filing_status=status,
        w2_income=wages,
        filer_65_or_older=filer_65,
        spouse_65_or_older=spouse_65,
    )
    assert result.state_taxable_income == agi
    assert result.state_total_tax == tax


DERIVED_CASES = [
    # id, status, wages, county, facts, extra inputs, {year: (line 7, 8, 9)}
    (
        "C1",
        "Single",
        60_000,
        49,
        {},
        {},
        {2024: (59_000, 1_800, 1_192), 2025: (59_000, 1_770, 1_192)},
    ),
    (
        "C2",
        "Married/Joint",
        100_000,
        64,
        {},
        {},
        {2024: (98_000, 2_989, 490), 2025: (98_000, 2_940, 490)},
    ),
    (
        "C3",
        "Single",
        45_000,
        68,
        {"rent_paid": 4_800},
        {},
        {2024: (41_000, 1_251, 1_230), 2025: (41_000, 1_230, 1_230)},
    ),
    (
        "C4",
        "Married/Sep",
        50_000,
        29,
        {"rent_paid": 2_000},
        {},
        {2024: (47_500, 1_449, 523), 2025: (47_500, 1_425, 523)},
    ),
    (
        "C5",
        "Married/Joint",
        80_000,
        2,
        {"property_tax_paid": 3_100},
        {},
        {2024: (75_500, 2_303, 1_200), 2025: (75_500, 2_265, 1_200)},
    ),
    (
        "C6",
        "Married/Sep",
        40_000,
        45,
        {"property_tax_paid": 900},
        {},
        {2024: (38_100, 1_162, 572), 2025: (38_100, 1_143, 572)},
    ),
    (
        "C7",
        "Single",
        40_000,
        53,
        {"taxable_other_income": 0},
        {"schedule_1_income": 9_500},
        {2024: (39_000, 1_190, 794), 2025: (39_000, 1_170, 835)},
    ),
    (
        "C8",
        "Single",
        50_000,
        16,
        {"taxable_exempt_interest": 1_000},
        {"tax_exempt_interest": 3_000},
        {2024: (50_000, 1_525, 1_244), 2025: (50_000, 1_500, 1_225)},
    ),
    (
        "C9",
        "Head_of_House",
        55_000,
        21,
        {
            "rent_paid": 7_200,
            "additional_exemption_children": 1,
            "first_time_additional_exemption_children": 0,
        },
        {"num_dependents": 1},
        {2024: (48_500, 1_479, 1_277), 2025: (48_500, 1_455, 1_368)},
    ),
]


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "case,status,wages,county,facts,extra,figures",
    DERIVED_CASES,
    ids=[case[0] for case in DERIVED_CASES],
)
def test_derived_county_and_schedule_cases(
    year, case, status, wages, county, facts, extra, figures
):
    """docs/validation/derivations/in-it40-county-schedules-2024-2025.md.

    Independent derivation (two blind models and a hand derivation, all 378
    figures agreeing); the county rates are published CT-40 chart rows.
    """
    line_7, line_8, line_9 = figures[year]
    inputs = {
        "year": year,
        "state": "IN",
        "filing_status": status,
        "w2_income": wages,
        **extra,
    }
    state_facts = IN(county_code=county, **facts)
    scalar = evaluate_return(backend="graph", state_facts=state_facts, **inputs)
    batch = evaluate_returns(
        backend="graph",
        mode="zip",
        state_facts=state_facts,
        **{name: [value] for name, value in inputs.items()},
    )
    assert scalar.state_adjusted_gross_income == line_7
    assert scalar.state_taxable_income == line_7
    assert scalar.state_total_tax == line_8 + line_9
    assert batch["state_total_tax"][0] == line_8 + line_9
    no_county = evaluate_return(
        backend="graph", state_facts=IN(county_code=0, **facts), **inputs
    )
    assert no_county.state_total_tax == line_8


def _half_dollar_bases(rate, count):
    """Whole-dollar bases whose product with rate ends in exactly 50 cents."""
    if rate.denominator % 2:
        return []
    step = rate.denominator // 2
    return [step * (2 * k + 1) for k in range(count)]


@pytest.mark.parametrize("year", YEARS)
def test_county_tax_rounds_every_chart_rate_half_up_exactly(year):
    """CT-40 line 3 is line 7 x the chart rate, 50 cents up, with no binary drift.

    The rates are published table rows (tests/fixtures/in_ct40_county_rates.py).
    A plain binary product misrounds hundreds of these half-dollar ties
    (tenforty-s48h.77); the spec's millionths form must not. Each county is
    checked at its first five ties and at one ordinary base.
    """
    graph = _load_resolved_graph(year)
    for code, rate in COUNTY_RATES[year].items():
        for line_7 in [*_half_dollar_bases(rate, 5), 61_234]:
            runtime = Runtime(graph, FilingStatus.single())
            runtime.set("us_1040_L1a_wages", line_7 + 1_000)
            runtime.set("in_it40_County", code)
            exact = line_7 * rate
            expected = int(exact) + (1 if exact - int(exact) >= Fraction(1, 2) else 0)
            assert runtime.eval("in_it40_L9_county_tax") == expected, (code, line_7)


@pytest.mark.parametrize("year", YEARS)
def test_county_code_zero_means_no_county_tax_and_nothing_to_report(year):
    """Code 00: the filer lived outside Indiana on January 1."""
    result = evaluate_return(
        year=year,
        state="IN",
        w2_income=50_000,
        backend="graph",
        state_facts=IN(county_code=0, rent_paid=0),
    )
    assert result.state_total_tax == {2024: 1_495, 2025: 1_470}[year]
    assert _ids(result) == ["federal.form_8959.line_1.w2_box_1_used_as_box_5"]


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("code", [93, 94, 99])
def test_county_codes_off_the_residence_chart_are_refused(year, code):
    """94-99 are states for the county where you worked; 93 is not a code."""
    with pytest.raises(UnsupportedInputError, match="1 to 92"):
        evaluate_return(
            year=year,
            state="IN",
            w2_income=50_000,
            backend="graph",
            state_facts=IN(county_code=code),
        )


@pytest.mark.parametrize("year", YEARS)
def test_county_marginal_rate_includes_the_county_rate(year):
    """Rounding keeps its identity planning slope: state rate plus Marion's .0202."""
    rate = marginal_rate(
        year=year,
        state="IN",
        w2_income=60_000,
        output="state_total_tax",
        state_facts=IN(county_code=49),
    )
    assert rate == pytest.approx({2024: 0.0305, 2025: 0.03}[year] + 0.0202)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "facts,reported",
    [
        ({}, True),
        ({"rent_paid": 0}, False),
        ({"property_tax_paid": 0}, False),
        ({"rent_paid": 1_200}, False),
    ],
)
def test_housing_deductions_reported_until_either_amount_is_given(
    year, facts, reported
):
    """Either fact, 0 included, settles Schedule 2 lines 1 and 2."""
    result = evaluate_return(
        year=year,
        state="IN",
        w2_income=50_000,
        backend="graph",
        state_facts=IN(county_code=49, **facts),
    )
    assert (HOUSING_RECORD in _ids(result)) is reported


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "facts,line_4",
    [
        ({"rent_paid": 2_999}, 2_999),
        ({"rent_paid": 3_001}, 3_000),
        ({"property_tax_paid": 2_501}, 2_500),
        ({"rent_paid": 3_500, "property_tax_paid": 1_000}, 4_000),
    ],
)
def test_housing_deduction_caps(year, facts, line_4):
    """Schedule 2 lines 1 and 2: lesser of the amount and $3,000 / $2,500."""
    result = evaluate_return(
        year=year,
        state="IN",
        w2_income=50_000,
        backend="graph",
        state_facts=IN(county_code=0, **facts),
    )
    assert result.state_adjusted_gross_income == 49_000 - line_4


@pytest.mark.parametrize("year", YEARS)
def test_us_obligation_interest_reported_with_interest(year):
    """Schedule 2 line 4 is taken as 0, reported only when there is interest."""
    facts = IN(county_code=49, rent_paid=0)
    plain = evaluate_return(
        year=year, state="IN", w2_income=50_000, backend="graph", state_facts=facts
    )
    interest = evaluate_return(
        year=year,
        state="IN",
        w2_income=50_000,
        taxable_interest=800,
        backend="graph",
        state_facts=facts,
    )
    assert US_INTEREST_RECORD not in _ids(plain)
    assert US_INTEREST_RECORD in _ids(interest)


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize(
    "inputs,facts,message",
    [
        ({"schedule_1_income": 2_000}, {}, "taxable_other_income"),
        ({"schedule_1_income": -2_000}, {}, "taxable_other_income"),
        ({"tax_exempt_interest": 2_000}, {}, "taxable_exempt_interest"),
        (
            {"schedule_1_income": 2_000},
            {"taxable_other_income": 2_001},
            "cannot exceed",
        ),
        ({"schedule_1_income": -2_000}, {"taxable_other_income": 1}, "must be 0"),
        (
            {"tax_exempt_interest": 2_000},
            {"taxable_exempt_interest": 2_001},
            "cannot exceed",
        ),
    ],
)
def test_federal_aggregates_need_the_indiana_part(year, inputs, facts, message):
    """Schedule 1 income and tax-exempt interest are refused without the IN part."""
    with pytest.raises(UnsupportedInputError, match=message):
        evaluate_return(
            year=year,
            state="IN",
            w2_income=50_000,
            backend="graph",
            state_facts=IN(county_code=0, **facts),
            **inputs,
        )


@pytest.mark.parametrize("year", YEARS)
def test_schedule_1_income_splits_into_taxed_and_deducted(year):
    """The taxable_other_income part stays in line 7; the rest is deducted."""
    base = evaluate_return(
        year=year,
        state="IN",
        w2_income=50_000,
        backend="graph",
        state_facts=IN(county_code=0, rent_paid=0),
    )
    split = evaluate_return(
        year=year,
        state="IN",
        w2_income=50_000,
        schedule_1_income=5_000,
        backend="graph",
        state_facts=IN(county_code=0, rent_paid=0, taxable_other_income=1_200),
    )
    assert split.state_adjusted_gross_income - base.state_adjusted_gross_income == 1_200
    assert (
        split.federal_adjusted_gross_income - base.federal_adjusted_gross_income
        == 5_000
    )


def test_new_facts_are_available():
    """state_facts.available lists every IN fact for both years."""
    for year in YEARS:
        names = {descriptor.name for descriptor in available("IN", year)}
        assert {
            "county_code",
            "rent_paid",
            "property_tax_paid",
            "taxable_other_income",
            "taxable_exempt_interest",
        } <= names


COUNTY_REFUSAL_PHRASES = [
    "need county_code, which has no default",
    "state_facts.IN(county_code=<whole number>)",
    "IT-40 line 9, Schedule CT-40",
    "part of state_total_tax",
    "0.5% to 3% of Indiana AGI",
    "1 to 92",
    "lived on January 1",
    "https://forms.in.gov/Download.aspx?id=16337",
    "https://forms.in.gov/Download.aspx?id=16902",
    "Marion 49",
    "0 is valid: the filer lived outside Indiana on January 1",
    "is not supported",
]


@pytest.mark.parametrize("year", YEARS)
@pytest.mark.parametrize("status", [status for status, _ in SCHEDULE_3_LINE_1])
def test_missing_county_code_is_refused_with_what_to_pass(year, status):
    """The refusal says what to pass, why, where to find it, and that 0 is valid."""
    with pytest.raises(UnsupportedInputError) as refused:
        evaluate_return(
            year=year,
            state="IN",
            filing_status=status,
            w2_income=50_000,
            backend="graph",
        )
    message = str(refused.value)
    missing = [phrase for phrase in COUNTY_REFUSAL_PHRASES if phrase not in message]
    assert not missing, message
    with pytest.raises(UnsupportedInputError, match="county_code"):
        evaluate_returns(
            year=year,
            state=["IN"],
            filing_status=[status],
            w2_income=[50_000.0],
            backend="graph",
            mode="zip",
        )
    with pytest.raises(UnsupportedInputError, match="county_code"):
        marginal_rate(year=year, state="IN", filing_status=status, w2_income=50_000)


@pytest.mark.parametrize("year", YEARS)
def test_county_code_is_listed_as_required(year):
    """state_facts.available shows county_code as required, with its description."""
    descriptor = next(d for d in available("IN", year) if d.name == "county_code")
    assert "graph" in descriptor.required_by
    assert "1 to 92" in descriptor.description
    assert "0 is valid" in descriptor.description


@pytest.mark.parametrize("year", YEARS)
def test_no_county_record_exists_any_more(year):
    """county_code is required, so no county-tax assumption can be reported."""
    result = evaluate_return(
        year=year,
        state="IN",
        w2_income=50_000,
        backend="graph",
        state_facts=IN(county_code=49),
    )
    assert not any("county" in record for record in _ids(result))
