"""Indiana IT-40 structure: Schedule 3 base exemption and the line 8/9 order.

Value expectations live in the IN silver scenarios
(docs/validation/state-fixtures/IN-2024-2025.md). These checks are structural.
Sources retrieved 2026-10-07: Form IT-40 2024, https://forms.in.gov/Download.aspx?id=16344
(line 8 state AGI tax, line 9 county tax); Schedule 3 2024/2025,
https://forms.in.gov/Download.aspx?id=16354 and
https://forms.in.gov/Download.aspx?id=16936 (line 1: $2,000 MFJ, otherwise $1,000).
"""

import json

import pytest

from tenforty import evaluate_return, evaluate_returns
from tenforty.backends.graph import GraphBackend, _load_resolved_graph
from tenforty.graphlib import FilingStatus, Graph, Runtime
from tenforty.models import TaxReturnInput, UnsupportedInputError
from tenforty.state_facts import IN

from .fixtures.graph_json import literal

pytestmark = pytest.mark.requires_graph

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
        backend="graph", state="IN", **inputs, allow_unvalidated=True
    )
    batch = evaluate_returns(
        backend="graph",
        mode="zip",
        state=["IN"],
        **{name: [value] for name, value in inputs.items()},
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
def test_line_8_is_state_tax_and_line_9_is_county_tax(year):
    """County tax enters line 9 and the line 10 total, not state_total_tax."""
    tax_input = TaxReturnInput(year=year, state="IN", w2_income=50_000)
    runtime, _ = GraphBackend()._create_evaluator(tax_input)
    state_tax = runtime.eval("in_it40_L8_in_state_tax")
    assert state_tax > 0
    runtime.set("in_it40_L9_county_tax", 250.0)
    assert runtime.eval("in_it40_L8_in_state_tax") == state_tax
    assert runtime.eval("in_it40_L10_in_total_tax") == pytest.approx(state_tax + 250)
    result = evaluate_return(
        year=year, state="IN", w2_income=50_000, backend="graph", allow_unvalidated=True
    )
    assert result.state_total_tax == pytest.approx(state_tax)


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
        amounts.append(runtime.eval("in_it40_L7_in_agi"))
    assert amounts[1] - amounts[0] == 1_000


def _family(year, **facts):
    return evaluate_return(
        year=year,
        state="IN",
        filing_status="Married/Joint",
        w2_income=90_000,
        num_dependents=2,
        state_facts=IN(**facts),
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
