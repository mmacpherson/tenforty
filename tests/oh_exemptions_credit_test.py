"""Ohio values transcribed from the archived blind oh-2024-2025.md derivation.

No expected tax value here was calculated with either backend. The natural
single/dependent cases and raw spouse-split cases use the archive's whole
returns; the exemption-band checks use its published component amounts.

Raw joint returns state the joint-credit fact on its graph node,
oh_it1040_SpousesBothQualify, as the natural API does.
"""

import json
from functools import lru_cache

import pytest

from tenforty import evaluate_return, evaluate_returns
from tenforty.backends.graph import _load_resolved_graph
from tenforty.graphlib import FilingStatus, Graph, Runtime
from tenforty.state_facts import OH

from .fixtures.state_official_cases import OH_CASES

pytestmark = pytest.mark.requires_graph


@lru_cache
def _component_graph(year):
    data = json.loads(_load_resolved_graph(year).to_json())
    for node in data["nodes"].values():
        if node.get("name") == "us_1040_L11_agi":
            node["op"] = {"type": "input"}
            data["inputs"].append(node["id"])
    return Graph.from_json(json.dumps(data))


BOTH_QUALIFY = "oh_it1040_SpousesBothQualify"


def _runtime(year, status, agi, dependents=0, both_qualify=None):
    runtime = Runtime(_component_graph(year), FilingStatus.from_str(status))
    runtime.set("us_1040_L11_agi", agi)
    runtime.set("oh_it1040_Dependents", dependents)
    if both_qualify is not None:
        runtime.set(BOTH_QUALIFY, float(both_qualify))
    return runtime


@pytest.mark.parametrize(
    "case",
    [case for case in OH_CASES if case.filing_status != "Married/Joint"],
    ids=lambda case: case.case_id,
)
def test_archived_nonjoint_returns_without_defect_allowances(case):
    """Blind cases 1-4, 10-19 and 22; exact whole-dollar pairs, no signature."""
    result = evaluate_return(
        year=case.year,
        state="OH",
        filing_status=case.filing_status,
        backend="graph",
        **case.inputs,
        allow_unvalidated=True,
    )
    assert (result.state_taxable_income, result.state_total_tax) == case.outcomes[0]


@pytest.mark.parametrize("year,tax", [(2024, 1589), (2025, 1570)])
def test_archived_head_of_household_dependent_uses_total_dependents(year, tax):
    """Blind case 8: 75000 - 2*2150 = 70700; CTC subset is irrelevant."""
    result = evaluate_return(
        year=year,
        state="OH",
        filing_status="Head_of_House",
        w2_income=75_000,
        num_dependents=1,
        num_ctc_dependents=0,
        backend="graph",
        allow_unvalidated=True,
    )
    assert (result.state_taxable_income, result.state_total_tax) == (70_700, tax)


RAW_JOINT_CASES = [
    (2024, 60_000, 0, 55_700, 1058),
    (2025, 60_000, 0, 55_700, 1041),
    (2024, 150_000, 0, 146_200, 3810),
    (2025, 150_000, 0, 146_200, 3646),
    (2024, 400_000, 0, 396_200, 12123),
    (2025, 400_000, 0, 396_200, 11068),
    (2024, 100_000, 2, 92_400, 2076),
    (2025, 100_000, 2, 92_400, 2059),
    (2024, 79_300, 0, 75_000, 1536),
    (2025, 79_300, 0, 75_000, 1519),
    (2024, 79_301, 0, 75_001, 1622),
    (2025, 79_301, 0, 75_001, 1604),
]


@pytest.mark.parametrize("year,agi,dependents,taxable,tax", RAW_JOINT_CASES)
def test_archived_split_earner_returns_through_raw_controls(
    year, agi, dependents, taxable, tax
):
    """Blind cases 5-7, 9, 20-21; explicitly stipulated equal spouse wages."""
    runtime = _runtime(year, "married_joint", agi, dependents, both_qualify=True)
    assert runtime.eval("oh_it1040_L9_oh_taxable_nonbusiness_income") == taxable
    assert runtime.eval("oh_it1040_L25_total_tax_liability") == tax


@pytest.mark.parametrize("year,agi,dependents,taxable,tax", RAW_JOINT_CASES)
def test_archived_split_earner_returns_through_required_fact(
    year, agi, dependents, taxable, tax
):
    """The same blind cases 5-7, 9, 20-21 through the natural API."""
    result = evaluate_return(
        year=year,
        state="OH",
        filing_status="Married/Joint",
        w2_income=agi,
        num_dependents=dependents,
        num_ctc_dependents=dependents,
        state_facts=OH(spouses_both_have_qualifying_income=True),
        backend="graph",
        allow_unvalidated=True,
    )
    assert (result.state_taxable_income, result.state_total_tax) == (taxable, tax)
    assert [a.id for a in result.assumptions] == [
        *(["federal.form_2441.care_credit_excluded"] if dependents else []),
        "federal.form_8959.line_1.w2_box_1_used_as_box_5",
        "oh.local_income_tax",
    ]


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("agi", [749_999, 750_000, 750_001])
def test_fact_does_not_bypass_the_2025_magi_limit(year, agi):
    """Source-only oh-joint-filing-credit-2024-2025.md A5/B5: MAGI <750000.

    A comparison of the supplied facts tests eligibility without inventing a
    new expected whole-return tax amount. These wage-only inputs have no Ohio
    adjustments, so MAGI equals wages.
    """
    results = [
        evaluate_return(
            year=year,
            state="OH",
            filing_status="Married/Joint",
            w2_income=agi,
            state_facts=OH(spouses_both_have_qualifying_income=value),
            backend="graph",
            allow_unvalidated=True,
        )
        for value in [False, True]
    ]
    if year == 2025 and agi >= 750_000:
        assert results[1].state_total_tax == results[0].state_total_tax
    else:
        assert results[1].state_total_tax < results[0].state_total_tax


@pytest.mark.parametrize("mode", ["cross", "zip"])
@pytest.mark.parametrize("value", [False, True])
@pytest.mark.parametrize(
    "year,single,one_earner,two_earner",
    [(2024, 1235, 1176, 1058), (2025, 1217, 1157, 1041)],
)
def test_real_fact_lowering_in_mixed_status_batches(
    mode, value, year, single, one_earner, two_earner
):
    """Blind cases 2, 5 and 5b: only the MFJ row reads the supplied fact."""
    frame = evaluate_returns(
        year=year,
        state="OH",
        filing_status=["Single", "Married/Joint"],
        w2_income=60_000.0,
        state_facts=OH(spouses_both_have_qualifying_income=value),
        backend="graph",
        mode=mode,
        allow_unvalidated=True,
    )
    assert frame["state_total_tax"].to_list() == [
        single,
        two_earner if value else one_earner,
    ]
    assert [
        [json.loads(item)["id"] for item in row]
        for row in frame["assumptions"].to_list()
    ] == [
        ["federal.form_8959.line_1.w2_box_1_used_as_box_5", "oh.local_income_tax"],
        ["federal.form_8959.line_1.w2_box_1_used_as_box_5", "oh.local_income_tax"],
    ]


@pytest.mark.parametrize("year,one,two", [(2024, 1176, 1058), (2025, 1157, 1041)])
@pytest.mark.parametrize("both_qualify", [False, True])
def test_the_fact_decides_the_joint_credit(year, one, two, both_qualify):
    """Archive cases 5/5b: one earner gets no credit, two earners get it."""
    runtime = _runtime(year, "married_joint", 60_000, both_qualify=both_qualify)
    assert runtime.eval("oh_it1040_L25_total_tax_liability") == (
        two if both_qualify else one
    )


def test_the_fact_states_the_500_threshold_for_each_spouse():
    """Archive joint-credit rule: each spouse separately has at least $500.

    The graph no longer tests the two incomes against $500; the fact's meaning
    carries the threshold, including exactly $500.
    """
    description = OH.model_fields["spouses_both_have_qualifying_income"].description
    assert "each spouse separately has at least $500 of qualifying income" in (
        description
    )


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "status,base",
    [
        ("single", 1),
        ("married_joint", 2),
        ("married_separate", 1),
        ("head_of_household", 1),
        ("qualifying_widow", 1),
    ],
)
@pytest.mark.parametrize("dependents", [0, 2])
@pytest.mark.parametrize(
    "agi,amount",
    [
        (40_000, 2400),
        (40_001, 2150),
        (80_000, 2150),
        (80_001, 1900),
        (749_999, 1900),
        (750_000, 1900),
    ],
)
def test_published_exemption_bands_and_filing_status_counts(
    year, status, base, dependents, agi, amount
):
    """Archived p.17 exemption table, including the 2025 750000 zero allowance."""
    runtime = _runtime(year, status, agi, dependents)
    if year == 2025 and agi >= 750_000:
        amount = 0
    assert runtime.eval("oh_it1040_L8_personal_exemptions") == amount * (
        base + dependents
    )


@pytest.mark.parametrize("year,expected", [(2024, 650), (2025, 0)])
def test_published_joint_credit_cap_and_2025_magi_limit(year, expected):
    """Archived p.29: credit capped at 650; 2025 excludes MAGI >=750000."""
    runtime = _runtime(year, "married_joint", 1_000_000, both_qualify=True)
    assert runtime.eval("oh_it1040_L13_joint_filing_credit") == expected


@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "status", ["single", "married_separate", "head_of_household", "qualifying_widow"]
)
def test_joint_credit_is_only_for_joint_filing_status(year, status):
    """Archived p.29 eligibility: two qualifying incomes alone do not make MFJ."""
    runtime = _runtime(year, status, 60_000, both_qualify=True)
    assert runtime.eval("oh_it1040_L13_joint_filing_credit") == 0


@pytest.mark.parametrize("year,tax", [(2024, 1589), (2025, 1570)])
def test_natural_zip_preserves_total_dependent_exemptions(year, tax):
    """Archived cases 8 and 14 through the natural batch lowering path."""
    from tenforty import evaluate_returns

    result = evaluate_returns(
        year=year,
        state="OH",
        filing_status=["Single", "Head_of_House"],
        w2_income=[28_450, 75_000],
        num_dependents=[0, 1],
        num_ctc_dependents=[0, 0],
        backend="graph",
        mode="zip",
        allow_unvalidated=True,
    )
    assert result["state_taxable_income"].to_list() == [26_050, 70_700]
    assert result["state_total_tax"].to_list() == [0, tax]


@pytest.mark.parametrize("year,one,two", [(2024, 1176, 1058), (2025, 1157, 1041)])
def test_raw_zip_keeps_the_fact_per_row(year, one, two):
    """Archived cases 5/5b as separate raw scenarios, without a natural split."""
    _, _, outputs = _component_graph(year).eval_scenarios_zip(
        {
            "us_1040_L11_agi": [60_000, 60_000],
            BOTH_QUALIFY: [0, 1],
        },
        ["married_joint", "married_joint"],
        ["oh_it1040_L25_total_tax_liability"],
    )
    assert outputs["oh_it1040_L25_total_tax_liability"] == [one, two]
