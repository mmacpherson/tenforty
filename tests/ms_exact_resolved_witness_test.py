"""Official-line witnesses on the shipped graph through private exact QA.

Independent arithmetic and assumptions are frozen in
``docs/validation/derivations/ms-2025-se-and-status-witnesses.md``.  These
are prepared-input graph checks, not public natural-input activation tests.
"""

import json
import os
from fractions import Fraction
from pathlib import Path

import pytest

from .fixtures.fraction_oracle import encode_ratio
from .fixtures.fraction_oracle_protocol import invoke

requires_exact_oracle = pytest.mark.skipif(
    os.environ.get("TENFORTY_RUN_EXACT_ORACLE") != "1",
    reason="private exact JSONL endpoint is not enabled",
)
GRAPH_PATH = (
    Path(__file__).resolve().parents[1] / "src/tenforty/forms/us_tax_graph_2025.json"
)


def graph_and_ids():
    """Resolve public form-line names without fixing generated node IDs."""
    graph = json.loads(GRAPH_PATH.read_text())
    ids = {
        node["name"]: int(key) for key, node in graph["nodes"].items() if "name" in node
    }
    return graph, ids


def assignments(**values):
    """Encode manually prepared inputs, retaining supplied zero values."""
    return [
        {"name": name, "exact": encode_ratio(Fraction(value))}
        for name, value in values.items()
    ]


@requires_exact_oracle
def test_official_ms_lines_on_private_exact_resolved_graph(tmp_path):
    """Exercise the frozen SE lines and five status-specific wage ties."""
    graph, ids = graph_and_ids()
    agi = ids["ms_80105_L13_ms_agi"]
    taxable = ids["ms_80105_L16_ms_taxable_income"]
    tax = ids["ms_80105_L17_ms_computed_tax"]
    after_credits = ids["ms_80105_L21_tax_after_credits"]
    se = ids["ms_80105_L61_self_employment_tax_deduction"]
    outcomes = {
        "se": (
            "single",
            assignments(
                ms_80105_L39_business_income=400000,
                us_schedule_se_L2_business_profit=400000,
            ),
            [se, agi, taxable, tax, after_credits],
            [16275, 383725, 375425, 16079, 16079],
        ),
        "single": (
            "single",
            assignments(ms_80105_L38_wages=21175),
            [agi, taxable, tax, after_credits],
            [21175, 12875, 127, 127],
        ),
        "mfs": (
            "married_separate",
            assignments(ms_80105_L38_wages=21175),
            [agi, taxable, tax, after_credits],
            [21175, 12875, 127, 127],
        ),
        "mfj": (
            "married_joint",
            assignments(
                ms_80105_L38_wages=29475,
                ms_80105_TaxpayerAGI=29475,
                ms_80105_SpouseAGI=0,
            ),
            [agi, taxable, tax, after_credits],
            [29475, 12875, 127, 127],
        ),
        "hoh": (
            "head_of_household",
            assignments(
                ms_80105_L38_wages=25775,
                ms_80105_Dependents=1,
                ms_80105_HeadOfFamilyEligible=1,
            ),
            [agi, taxable, tax, after_credits],
            [25775, 12875, 127, 127],
        ),
        "qss": (
            "qualifying_widow",
            assignments(
                ms_80105_L38_wages=25775,
                ms_80105_Dependents=1,
                ms_80105_HeadOfFamilyEligible=1,
            ),
            [agi, taxable, tax, after_credits],
            [25775, 12875, 127, 127],
        ),
    }
    rows = [
        {"id": name, "filing_status": status, "sets": inputs, "outputs": outputs}
        for name, (status, inputs, outputs, _) in outcomes.items()
    ]
    response = invoke(
        [{"id": "ms-2025", "action": "eval_batch", "graph": graph, "rows": rows}],
        tmp_path,
    )["ms-2025"]
    assert response["ok"], response
    observed = {row["id"]: row for row in response["rows"]}
    assert observed.keys() == outcomes.keys()
    for name, (_, _, _, expected) in outcomes.items():
        row = observed[name]
        assert row["ok"], (name, row)
        assert row["values"] == [encode_ratio(Fraction(value)) for value in expected], (
            name,
            row,
        )


@pytest.mark.requires_graph
def test_ms_required_presence_and_require_checks_are_separate_from_exact_batch():
    """The raw f64 checker exercises invariants the private exact batch omits."""
    from tenforty.graphlib import FilingStatus, Graph, Runtime

    graph = Graph.from_json(GRAPH_PATH.read_text())
    qss = Runtime(graph, FilingStatus.qualifying_widow())
    with pytest.raises(ValueError) as missing:
        qss.eval("ms_80105_HeadOfFamilyEligible")
    assert missing.value.code == "required_fact"
    qss.set("ms_80105_HeadOfFamilyEligible", True)
    with pytest.raises(ValueError) as invalid:
        qss.check_invariants(["ms_head_of_family_dependent"])
    assert invalid.value.code == "invariant_failed"
    qss.set("ms_80105_Dependents", 1)
    qss.check_invariants(["ms_head_of_family_dependent"])

    joint = Runtime(graph, FilingStatus.married_joint())
    with pytest.raises(ValueError) as missing_spouse:
        joint.eval("ms_80105_SpouseAGI")
    assert missing_spouse.value.code == "required_fact"
    joint.set("ms_80105_L38_wages", 29475)
    joint.set("ms_80105_TaxpayerAGI", 29475)
    joint.set("ms_80105_SpouseAGI", 0)
    joint.check_invariants(["ms_agi_fact_consistency"])
    joint.set("ms_80105_SpouseAGI", 100)
    with pytest.raises(ValueError) as inconsistent:
        joint.check_invariants(["ms_agi_fact_consistency"])
    assert inconsistent.value.code == "invariant_failed"


@requires_exact_oracle
def test_private_exact_raw_fact_presence_and_domain_fail_closed(tmp_path):
    """Exact demand and setter enforce declared facts, separate from Require."""
    graph, ids = graph_and_ids()
    cases = {
        "qss-head-missing": (
            "qualifying_widow",
            [],
            "ms_80105_HeadOfFamilyEligible",
            "eval",
            "required_fact",
        ),
        "joint-spouse-missing": (
            "married_joint",
            [],
            "ms_80105_SpouseAGI",
            "eval",
            "required_fact",
        ),
        "negative-dependent": (
            "head_of_household",
            assignments(ms_80105_Dependents=-1),
            "ms_80105_Dependents",
            "set",
            "fact_value_domain",
        ),
    }
    rows = [
        {"id": name, "filing_status": status, "sets": sets, "outputs": [ids[node]]}
        for name, (status, sets, node, _, _) in cases.items()
    ]
    response = invoke(
        [{"id": "ms-facts", "action": "eval_batch", "graph": graph, "rows": rows}],
        tmp_path,
    )["ms-facts"]
    assert response["ok"], response
    observed = {row["id"]: row for row in response["rows"]}
    assert observed.keys() == cases.keys()
    for name, (_, _, node, stage, kind) in cases.items():
        failure = observed[name]
        assert not failure["ok"], (name, failure)
        assert (failure["stage"], failure["kind"], failure["name"]) == (
            stage,
            kind,
            node,
        )
