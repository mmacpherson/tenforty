"""Rust replay against independent 2026 Form 8889 derivations in evidence.md."""

import csv
import json
from pathlib import Path

import pytest

FIXTURES = Path(__file__).parent / "fixtures/hsa-households-2026"
GRAPH = Path(__file__).parents[1] / "tenforty-spec/development/us_tax_graph_2026.json"
EXCESS = {"G04", "G05", "G07", "G11", "G20", "G21", "G25"}
FIELDS = {
    "Family": "family_coverage",
    "Older": "age_55_or_older",
    "L2": "direct",
    "L9": "w2_box12_code_w",
}
PREFIX = "us_form_8889_"


def test_hsa_policy():
    """Pin the required facts, per-owner bindings and inactive variant inputs."""
    coverage = json.loads(GRAPH.with_suffix(".manifest.json").read_bytes())["coverage"]
    owners = {
        PREFIX + k + suffix: {"owner": owner, "field": field}
        for suffix, owner in [("A", "primary"), ("B", "spouse")]
        for k, field in FIELDS.items()
    }
    owners[PREFIX + "Both"] = {"owner": "both", "field": "two_hsas"}
    owners[PREFIX + "Share"] = {"owner": "both", "field": "primary_family_allocation"}
    for h in coverage["households"]:
        if h["filing_status"] in ("Head_of_House", "Married/Sep", "Widow(er)"):
            assert "hsa" not in h
            continue
        policy = h["hsa"]
        assert set(h["inactive_hsa_zero"]) == set(owners)
        assert h["saver_credit"]["inactive_hsa_zero"] == h["inactive_hsa_zero"]
        assert policy["inactive_saver_zero"] == h["inactive_saver_zero"]
        assert policy["amounts_whole_cents"] is policy["amounts_nonnegative"] is True
        assert policy["spouse_confirm_true"] == h["spouse_confirm_true"]
        assert set(policy["confirm_true"]) == (
            set(h["confirm_true"]) - {"NoAdjustments"}
        ) | {
            "PrimaryHasHSA",
            "AllOwnersEligibleEveryMonth",
            "FixedCoverageAllYear",
            "NoMedicareForOwners",
            "NoOtherAdjustments",
            "NoArcherMSA",
            "NoQualifiedFunding",
            "NoDistributions",
            "NoPartIII",
            "NoPriorExcess",
            "CodeWForCurrentYearOnly",
            "NoUnreportedSpouseCoverage",
            "FamilyAllocationConfirmed",
        }
        required = {
            k: v
            for k, v in owners.items()
            if h["filing_status"] == "Married/Joint" or v["owner"] == "primary"
        }
        assert policy["required_amounts"] == required
        assert set(policy["inactive_hsa_zero"]) == owners.keys() - required.keys()


def _inputs(row, coverage):
    values = dict.fromkeys(
        coverage["excluded_inputs_zero"]
        + coverage["households"][0]["inactive_saver_zero"]
        + coverage["households"][0]["inactive_social_security_zero"]
        + coverage["households"][0]["inactive_investment_zero"]
        + coverage["households"][0]["inactive_se_zero"]
        + coverage["households"][0]["inactive_refund_zero"]
        + coverage["households"][0]["inactive_care_zero"]
        + coverage["households"][0]["inactive_dependents_zero"],
        0,
    )
    for owner, box in [("A", "First"), ("B", "Second")]:
        wages = float(row["wages" + owner] or 0)
        values["wages_" + box] = values["wages_" + box + "Med"] = wages
        values[PREFIX + "Family" + owner] = int(row[owner + "_cov"] == "family")
        values[PREFIX + "Older" + owner] = int(row[owner + "_age55"] == "yes")
        for field in ("L2", "L9"):
            values[PREFIX + field + owner] = float(row[owner + "_" + field] or 0)
    values[PREFIX + "Both"] = int(bool(row["B_cov"]))
    split = row["B_cov"] and "family" in (row["A_cov"], row["B_cov"])
    values[PREFIX + "Share"] = float(row["A_L6"]) if split else 0
    return values


@pytest.mark.requires_graph
def test_hsa_households():
    """Check both owner deductions, Schedule 1 and the reasons for withholding tax results."""
    from tenforty.graphlib import FilingStatus
    from tests.development_runner import DevelopmentGraph

    with (FIXTURES / "cases.csv").open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    assert [r["id"] for r in rows] == [f"G{i:02}" for i in range(1, 28)]
    requests = json.loads((FIXTURES / "requests.json").read_bytes())
    graph = DevelopmentGraph.from_json(GRAPH.read_text(encoding="utf-8"))
    names = [
        n["name"]
        for n in json.loads(GRAPH.read_bytes())["nodes"].values()
        if "name" in n
    ]
    coverage = json.loads(GRAPH.with_suffix(".manifest.json").read_bytes())["coverage"]
    bindings = coverage["input_nodes"]
    assert set(bindings.values()) == set(graph.input_names())
    for row, record in zip(rows, requests, strict=True):
        key = row["id"]
        assert key == record["id"]
        assert record["inputs"] == _inputs(row, coverage), key
        assert record["inputs"].keys() == bindings.keys()
        runtime = graph.runtime(
            FilingStatus.single()
            if row["status"] == "single"
            else FilingStatus.married_joint(),
        )
        for k, value in record["inputs"].items():
            runtime.set(bindings[k], value)
        failed = [g for g in coverage["require_zero"] if runtime.eval(g) != 0]
        if key in EXCESS:
            assert failed == [PREFIX + "Excess"], key
            continue
        if key == "G16":
            assert failed == ["us_schedule_1_LowAGI_eic"]
            continue
        assert not failed, key
        lines = {
            "S1_L13": "us_schedule_1_L13",
            "S1_L26": "us_schedule_1_L26",
            "L10": "us_schedule_1_L26",
            "L23": "us_schedule_2_L21",
        }
        lines.update(
            {
                k: "us_1040_" + k
                for k in ("L11a", "L15", "L16", "L17", "L18", "L22", "L24a")
            }
        )
        lines.update({f"AMT_L{i}": f"us_form_6251_A{i}" for i in (4, 5, 6, 7, 10, 11)})
        for owner in ("A", "B"):
            if row[owner + "_cov"]:
                for i in (2, 3, 5, 6, 7, 8, 9, 11, 12, 13):
                    lines[f"{owner}_L{i}"] = f"{PREFIX}L{i}{owner}"
        for field, label in lines.items():
            (name,) = [n for n in names if n == label or n.startswith(label + "_")]
            assert runtime.eval(name) == pytest.approx(
                float(row[field]), abs=1e-8, rel=0
            ), (key, field)
        if key == "G01":
            runtime.set(bindings[PREFIX + "L2A"], 0)
            runtime.set(bindings[PREFIX + "L9A"], 4400.01)
            assert runtime.eval(PREFIX + "Excess") > 0
        if key == "G22":
            runtime.set(bindings[PREFIX + "Share"], 8750.01)
            assert runtime.eval(PREFIX + "Invalid") > 0


@pytest.mark.requires_graph
def test_whole_cent_subtraction_preserves_table_boundary():
    """Metamorphic check. Equal wage and contribution changes leave AGI unchanged."""
    from tenforty.graphlib import FilingStatus
    from tests.development_runner import DevelopmentGraph

    graph = DevelopmentGraph.from_json(GRAPH.read_text(encoding="utf-8"))
    runtime = graph.runtime(FilingStatus.single())
    for name in graph.input_names():
        runtime.set(name, 0)
    runtime.set("wages_First", 32750)
    baseline = runtime.eval("us_1040_L16_ordinary_tax")
    runtime.set("wages_First", 32768.02)
    runtime.set("us_form_8889_L2A_directA", 18.02)
    assert runtime.eval("us_1040_L11a_agi") == 32750
    assert runtime.eval("us_1040_L16_ordinary_tax") == baseline
    runtime.set("wages_First", 32768.019)
    assert runtime.eval("us_1040_L11a_agi") == pytest.approx(32749.999, abs=1e-8, rel=0)
