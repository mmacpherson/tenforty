"""Replay the two W-2 owners on the private Rust graph.

The independent calculations and limits are in joint-wages-2026/evidence.md.
"""

import csv
import json
from pathlib import Path

import pytest

GRAPH = Path(__file__).parents[1] / "tenforty-spec/development/us_tax_graph_2026.json"
FIXTURES = Path(__file__).parent / "fixtures" / "joint-wages-2026"
REFUSALS = {
    "J01": "Outside the joint zero-EIC range",
    "J21": "Outside the joint box 1 range",
    "J27": "Outside the joint Medicare wage range",
}
BOXES = {
    "wages_First": "box1a",
    "wages_Second": "box1b",
    "wages_FirstMed": "box5a",
    "wages_SecondMed": "box5b",
}
LINES = {
    "L1a": "wages_L1a_wages",
    "L11a": "us_1040_L11a_agi",
    "L12e": "wages_L12e_deduction",
    "L15": "us_1040_L15_taxable_income",
    "L16": "us_1040_L16_ordinary_tax",
    "L17": "us_1040_L17_additional_income_tax",
    "L24a": "us_1040_L24a_total_tax",
    "A2a": "wages_L12e_deduction",
    **{
        key: f"us_form_6251_{key}"
        for key in ("A1a", "A1b", "A4", "A5", "A6", "A7", "A9", "A10", "A11")
    },
    "M4": "us_form_8959_L4_total_medicare_wages",
    "M6": "us_form_8959_L6_excess_wages",
    "M7": "us_form_8959_L7_additional_medicare_wages",
}


@pytest.mark.requires_graph
def test_joint_wages_2026():
    """Check joint admission, box ownership and 20 independent lines per return."""
    from tenforty.graphlib import FilingStatus
    from tests.development_runner import DevelopmentGraph

    with (FIXTURES / "cases.csv").open(encoding="utf-8") as stream:
        cases = {row["id"]: row for row in csv.DictReader(stream)}
    data = json.loads((FIXTURES / "replay.json").read_text(encoding="utf-8"))
    graph = DevelopmentGraph.from_json(GRAPH.read_text(encoding="utf-8"))
    assert graph.output_names() == [LINES["L24a"]]
    requests = data["requests"]
    assert len(cases) == len(requests) == 27
    assert (
        {r["id"] for r in requests}
        == cases.keys()
        == {f"J{i:02}" for i in range(1, 28)}
    )
    names = graph.input_names()
    assert sum(name.startswith("va_760_") for name in names) == 22
    assert sum(name.startswith("in_it40_") for name in names) == 17
    assert sum(name.startswith("nj_1040_") for name in names) == 26
    assert sum(name.startswith("az_140_") for name in names) == 20
    assert sum(name.startswith("ga_500_") for name in names) == 18
    assert sum(name.startswith("ia_1040_") for name in names) == 12
    assert len(names) == 205
    for request in requests:
        key = request["id"]
        if key in REFUSALS:
            assert request == {"id": key, "refusal": REFUSALS[key]}
            continue
        assert "refusal" not in request
        case = cases[key]
        runtime = graph.runtime(FilingStatus.married_joint())
        inputs = request["inputs"]
        assert {k: inputs[k] for k in BOXES} == {
            k: float(case[v]) for k, v in BOXES.items()
        }
        assert len(inputs) == len(names)
        assigned = set()
        for label, amount in inputs.items():
            (name,) = [n for n in names if n == label or n.startswith(label + "_")]
            assert name not in assigned
            assigned.add(name)
            runtime.set(name, amount)
        assert assigned == set(names)
        for line, node in LINES.items():
            assert runtime.eval(node) == pytest.approx(
                float(case[line]), abs=1e-8, rel=0
            ), (key, line)
        if key == "J26":
            # Isolate the carry outside admission. J27 differs only in box 5b.
            outside = cases["J27"]
            runtime.set("wages_SecondMed", float(outside["box5b"]))
            for line in ("M4", "M6", "M7"):
                assert runtime.eval(LINES[line]) == pytest.approx(
                    float(outside[line]), abs=1e-8, rel=0
                )
            assert runtime.eval(LINES["L24a"]) - float(case["L24a"]) == pytest.approx(
                float(outside["M7"]), abs=1e-8, rel=0
            )
