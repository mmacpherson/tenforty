"""Replay the Form 8880 household derivations in saver-households-2026/evidence.md."""

import csv
import json
from pathlib import Path

import pytest

FIXTURES = Path(__file__).parent / "fixtures/saver-households-2026"
GRAPH = Path(__file__).parents[1] / "tenforty-spec/development/us_tax_graph_2026.json"
BOXES = {
    "wages_First": "box1A",
    "wages_Second": "box1B",
    "wages_FirstMed": "box5A",
    "wages_SecondMed": "box5B",
}
SAVER = {
    "L1a": ("primary", "roth_ira", "rothA"),
    "L1b": ("spouse", "roth_ira", "rothB"),
    "L2a": ("primary", "w2_box12_code_d", "deferralA"),
    "L2b": ("spouse", "w2_box12_code_d", "deferralB"),
    "OnlyA": ("primary", "prior_distributions_owner_only", "onlyA"),
    "OnlyB": ("spouse", "prior_distributions_owner_only", "onlyB"),
    "Shared": ("both", "prior_distributions_joint_years", "shared"),
}


def test_saver_policy():
    """Pin the alternative policy and owner bindings for both filing statuses."""
    coverage = json.loads(GRAPH.with_suffix(".manifest.json").read_bytes())["coverage"]
    keys = {"us_form_8880_" + k for k in SAVER}
    for household in coverage["households"]:
        if household["filing_status"] in ("Head_of_House", "Married/Sep", "Widow(er)"):
            assert "saver_credit" not in household
            continue
        single = household["filing_status"] == "Single"
        assert set(household["inactive_saver_zero"]) == keys
        policy = household["saver_credit"]
        eligibility = ["AtLeast18", "NotStudent", "NotClaimed"]
        assert policy["confirm_true"] == [
            *(k for k in household["confirm_true"] if k != "NoCredits"),
            *eligibility,
            "NoOtherCredits",
            "NoLine8Adjustments",
            "QualifyingRothAndCodeDOnly",
            "CountedPriorDistributionsOnly",
        ]
        assert policy["spouse_confirm_true"] == (
            [] if single else [*household["spouse_confirm_true"], *eligibility]
        )
        assert policy["amounts_nonnegative"] is policy["amounts_whole_cents"] is True
        assert policy["required_amounts"] == {
            "us_form_8880_" + k: {"owner": owner, "field": field}
            for k, (owner, field, _) in SAVER.items()
            if not single or owner == "primary"
        }
        assert (
            set(policy["inactive_saver_zero"])
            == keys - policy["required_amounts"].keys()
        )


def _node(field):
    # The resolved graph uses the producer's name for an imported alias.
    aliases = {
        "F8": "us_1040_L11a",
        "L20": "us_schedule_3_L8",
        "L23": "us_schedule_2_L21",
    }
    if field in aliases:
        return aliases[field]
    if field.startswith("F"):
        return "us_form_8880_L" + field[1:]
    if field.startswith("S3"):
        return "us_schedule_3_" + field[2:]
    return "us_1040_" + field


@pytest.mark.requires_graph
def test_saver_households():
    """Check the Haskell inputs and every completed line against the independent CSV."""
    from tenforty.graphlib import FilingStatus
    from tests.development_runner import DevelopmentGraph

    with (FIXTURES / "cases.csv").open(encoding="utf-8") as stream:
        cases = list(csv.DictReader(stream))
    requests = json.loads((FIXTURES / "requests.json").read_bytes())
    assert [c["id"] for c in cases] == [f"H{i:02}" for i in range(1, 27)]
    graph = DevelopmentGraph.from_json(GRAPH.read_text(encoding="utf-8"))
    names = [
        n["name"]
        for n in json.loads(GRAPH.read_bytes())["nodes"].values()
        if "name" in n
    ]
    coverage = json.loads(GRAPH.with_suffix(".manifest.json").read_bytes())["coverage"]
    bindings = coverage["input_nodes"]
    assert set(bindings.values()) == set(graph.input_names())
    assert graph.output_names() == ["us_1040_L24a_total_tax"]
    fields = list(cases[0])[13:]
    nodes = {}
    for field in fields:
        if field != "stop":
            label = _node(field)
            (nodes[field],) = [
                n for n in names if n == label or n.startswith(label + "_")
            ]
    for row, request in zip(cases, requests, strict=True):
        key = row["id"]
        assert key == request["id"]
        assert row["status"] in {"single", "mfj"}
        single = row["status"] == "single"
        runtime = graph.runtime(
            FilingStatus.single() if single else FilingStatus.married_joint()
        )
        inputs = request["inputs"]
        assert inputs.keys() == bindings.keys()
        expected = {k: 0 for k in coverage["excluded_inputs_zero"]}
        expected.update(
            dict.fromkeys(
                coverage["households"][0]["inactive_dependents_zero"]
                + coverage["households"][0]["inactive_social_security_zero"]
                + coverage["households"][0]["inactive_investment_zero"]
                + coverage["households"][0]["inactive_se_zero"]
                + coverage["households"][0]["inactive_refund_zero"]
                + coverage["households"][0]["inactive_care_zero"],
                0,
            )
        )
        expected.update(
            dict.fromkeys(coverage["households"][0]["inactive_hsa_zero"], 0)
        )
        for k, field in BOXES.items():
            expected[k] = 0 if single and field.endswith("B") else float(row[field])
        for k, (owner, _, field) in SAVER.items():
            expected["us_form_8880_" + k] = (
                0 if single and owner != "primary" else float(row[field])
            )
        assert inputs == expected, key
        for k, amount in inputs.items():
            runtime.set(bindings[k], amount)

        stop = ""
        if runtime.eval(nodes["F7"]) == 0:
            stop = "line 7 zero"
        elif runtime.eval(nodes["F9"]) == 0:
            stop = "line 9 zero"
        assert stop == row["stop"], key
        for field, name in nodes.items():
            missing = (
                (single and field.startswith("F") and field.endswith("b"))
                or (stop == "line 7 zero" and field in {"F8", "F9"})
                or (stop and field in {"F10", "F11", "F12"})
            )
            if missing:
                assert row[field] == "", (key, field)
            else:
                assert runtime.eval(name) == pytest.approx(
                    float(row[field]), abs=1e-8, rel=0
                ), (key, field)

        if key == "H03":
            # Equal contributions and distributions in cents must preserve
            # the line 7 stop even if binary addition leaves a residue.
            for field, value in [("F1a", 0.10), ("F2a", 0.20)]:
                runtime.set(nodes[field], value)
            runtime.set(bindings["us_form_8880_OnlyA"], 0.30)
            assert runtime.eval(nodes["F7"]) == float(row["F7"])
