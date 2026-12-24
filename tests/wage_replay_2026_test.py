"""Replay test-only Haskell preparation with the native Rust Runtime.

Tax evidence lives in wages-2026/cases.csv and evidence.md. The two
generated JSON files contain no expected tax figures.
"""

import csv
import json
from pathlib import Path

import pytest

FIXTURES = Path(__file__).parent / "fixtures" / "wages-2026"

# Single W-2 exclusions and cutoff evidence in wages-2026/admission.md.
CONTROLS = {
    "missing-box5": (None, "Missing W-2 box 5"),
    "missing-amt": (50_000, "Require confirmation: NoOtherAMTItems"),
    "missing-method": (50_000, "Require ordinary tax route"),
    "missing-household": (50_000, "Require confirmation: Under65"),
    "high-box5": (200_000.01, "Outside the verified Medicare wage range"),
    "negative-box5": (-0.01, "Outside the verified Medicare wage range"),
    "box5-limit": (200_000, None),
    "box5-zero": (0, None),
}
LINES = {
    "L1a": "wages_L1a_wages",
    "L1z": "wages_L1z_earned",
    "L9": "wages_L9_income",
    "L11a": "us_1040_L11a_agi",
    "L12e": "wages_L12e_deduction",
    "L15": "us_1040_L15_taxable_income",
    "L16": "us_1040_L16_ordinary_tax",
    "L24a": "us_1040_L24a_total_tax",
}


AMT_LINES = {
    "L15": LINES["L15"],
    "L16": LINES["L16"],
    "L24a": LINES["L24a"],
    "A1a": "us_1040_A1a",
    "A1b": "us_1040_A1b",
    "A2a": LINES["L12e"],
    "A4": "us_1040_A4",
    "A5": "us_1040_A5",
    "A6": "us_1040_A6",
    "A7": "us_1040_A7",
    "A9": "us_1040_A9",
    "A10": "us_1040_A10",
    "A11": "us_1040_A11",
}


def _accepted():
    with (FIXTURES / "cases.csv").open(encoding="utf-8") as stream:
        cases = {row["id"]: row for row in csv.DictReader(stream)}
    with (FIXTURES.parent / "form6251-2026" / "cases.csv").open(
        encoding="utf-8"
    ) as stream:
        amt = {row["id"]: row for row in csv.DictReader(stream)}
    requests = json.loads((FIXTURES / "requests.json").read_text(encoding="utf-8"))
    assert len(cases) == 21
    assert len(amt) == 23
    assert len(requests) == 52
    assert {r["id"] for r in requests} == cases.keys() | amt.keys() | CONTROLS.keys()
    accepted = []
    for request in requests:
        key = request["id"]
        if key in amt:
            case = amt[key]
        else:
            case = cases["W12"] if key in CONTROLS else cases[key]
        wages = float(case["wages"])
        assert request["box1"] == wages
        if key in CONTROLS:
            medicare, reason = CONTROLS[key]
        else:
            medicare, reason = min(wages, 200_000), None
            if wages < 19_540:
                reason = "Outside the verified zero-EIC range"
            elif wages > 200_000:
                reason = "Outside the verified box 1 range"
        assert request["box5"] == medicare
        if reason is not None:
            assert request["refusal"] == reason, key
            assert "inputs" not in request
        else:
            assert "refusal" not in request
            accepted.append(
                (key, request["inputs"], case, AMT_LINES if key in amt else LINES)
            )
    assert len(accepted) == 30
    return accepted


@pytest.mark.requires_graph
def test_wage_replay_2026():
    """Check 22 refusals and the wage and AMT fields on admitted requests."""
    from tenforty.graphlib import FilingStatus, Graph, Runtime

    graph = Graph.from_json((FIXTURES / "graph.json").read_text(encoding="utf-8"))
    assert graph.output_names() == [LINES["L24a"]]
    names = graph.input_names()
    assert len(names) == 9
    for key, inputs, case, lines in _accepted():
        runtime = Runtime(graph, FilingStatus.single())
        assert len(inputs) == len(names)
        assigned = set()
        for label, amount in inputs.items():
            (name,) = [n for n in names if n.startswith(label + "_")]
            assert name not in assigned
            assigned.add(name)
            runtime.set(name, amount)
        assert assigned == set(names)
        assert runtime.eval(AMT_LINES["A11"]) == 0
        assert runtime.eval("us_1040_L17_additional_income_tax") == 0
        for line, node in lines.items():
            assert runtime.eval(node) == pytest.approx(
                float(case[line]), abs=1e-8, rel=0
            ), (key, line)
