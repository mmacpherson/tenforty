"""Replay test-only Haskell preparation with the native Rust Runtime.

Tax evidence lives in wages-2026/cases.csv and evidence.md. The two
generated JSON files contain no expected tax figures.
"""

import csv
import json
from pathlib import Path

import pytest

GRAPH = Path(__file__).parents[1] / "tenforty-spec/development/us_tax_graph_2026.json"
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
    "A1a": "us_form_6251_A1a",
    "A1b": "us_form_6251_A1b",
    "A2a": LINES["L12e"],
    "A4": "us_form_6251_A4",
    "A5": "us_form_6251_A5",
    "A6": "us_form_6251_A6",
    "A7": "us_form_6251_A7",
    "A9": "us_form_6251_A9",
    "A10": "us_form_6251_A10",
    "A11": "us_form_6251_A11",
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
            assert request["inputs"]["wages_First"] == wages
            assert request["inputs"]["wages_FirstMed"] == medicare
            assert request["inputs"]["wages_Second"] == 0
            assert request["inputs"]["wages_SecondMed"] == 0
            accepted.append(
                (key, request["inputs"], case, AMT_LINES if key in amt else LINES)
            )
    assert len(accepted) == 30
    return accepted


def _set_inputs(runtime, names, inputs):
    assert len(inputs) == len(names)
    assigned = set()
    for label, amount in inputs.items():
        (name,) = [n for n in names if n == label or n.startswith(label + "_")]
        assert name not in assigned
        assigned.add(name)
        runtime.set(name, amount)
    assert assigned == set(names)


@pytest.mark.requires_graph
def test_wage_replay_2026():
    """Check 22 refusals and the wage and AMT fields on admitted requests."""
    from tenforty.graphlib import FilingStatus
    from tests.development_runner import DevelopmentGraph

    graph = DevelopmentGraph.from_json(GRAPH.read_text(encoding="utf-8"))
    assert graph.output_names() == [LINES["L24a"]]
    names = graph.input_names()
    assert sum(name.startswith("va_760_") for name in names) == 22
    assert sum(name.startswith("in_it40_") for name in names) == 17
    assert sum(name.startswith("nj_1040_") for name in names) == 26
    assert sum(name.startswith("az_140_") for name in names) == 20
    assert sum(name.startswith("ga_500_") for name in names) == 18
    assert sum(name.startswith("ia_1040_") for name in names) == 12
    assert {"refunds_Apart", "refunds_Agreement", "refunds_Homes"} <= set(names)
    assert len(names) == 208
    for key, inputs, case, lines in _accepted():
        runtime = graph.runtime(FilingStatus.single())
        _set_inputs(runtime, names, inputs)
        assert runtime.eval(AMT_LINES["A11"]) == 0
        assert runtime.eval("us_1040_L17_additional_income_tax") == 0
        for line, node in lines.items():
            assert runtime.eval(node) == pytest.approx(
                float(case[line]), abs=1e-8, rel=0
            ), (key, line)


@pytest.mark.requires_graph
def test_synthetic_amt_flows_back_to_total_tax():
    """S01 stipulates line 16 to make a dropped Schedule 2 edge observable."""
    from tenforty.graphlib import FilingStatus
    from tests.development_runner import DevelopmentGraph

    with (FIXTURES.parent / "form6251-2026/synthetic.csv").open(
        encoding="utf-8"
    ) as stream:
        (control,) = csv.DictReader(stream)
    assert control["id"] == "S01"
    raw = json.loads(GRAPH.read_bytes())
    (regular,) = [n for n in raw["nodes"].values() if n.get("name") == LINES["L16"]]
    regular["op"] = {"type": "literal", "value": {"n": control["L16"], "d": "1"}}
    graph = DevelopmentGraph.from_json(json.dumps(raw))
    runtime = graph.runtime(FilingStatus.single())
    (inputs,) = [inputs for key, inputs, _, _ in _accepted() if key == "W21"]
    _set_inputs(runtime, graph.input_names(), inputs)
    assert runtime.eval(LINES["L1a"]) == float(control["wages"])
    assert runtime.eval(LINES["L16"]) == float(control["L16"])
    amt = float(control["A11"])
    assert amt > 0
    for name in (
        AMT_LINES["A11"],
        "us_schedule_2_L3_additional_tax",
        "us_1040_L17_additional_income_tax",
    ):
        assert runtime.eval(name) == amt
    assert runtime.eval(LINES["L24a"]) == float(control["A9"])
