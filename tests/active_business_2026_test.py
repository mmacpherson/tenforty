"""Independent Schedule C, SE and provisional Form 8995 checks for 2026."""

import csv
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    _filing_status_to_runtime,
    load_development_year,
)
from tests.fixtures.combined_replay import check_combined_replay
from tests.fixtures.development_preparation import (
    SCALAR,
    ActiveBusinessFacts,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import NODES
from tests.fixtures.se_lines_2026 import MIXED_LINES

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/active-business-2026"
STATUS = dict(
    S="Single", J="Married/Joint", M="Married/Sep", Q="Widow(er)", H="Head_of_House"
)
# Under 100 binary64 ulps at $2^19. See evidence.md.
ABS = 1e-8


def _rows():
    with (ROOT / "cases.csv").open(encoding="utf-8") as stream:
        return list(csv.DictReader(stream))


def _id(row):
    if row["downstream_draft_dependent"].startswith("yes"):
        return "provisional-" + row["id"]
    if row["stop"]:
        return "8995A-control-" + row["id"]
    return row["id"]


@pytest.fixture(scope="module")
def loaded():
    """Share the development graph across all households."""
    return load_development_year(2026)


def _request(loaded, row):
    flags = dict.fromkeys(loaded.coverage["active_business"]["confirmations"], True)
    joint = row["status"] == "J"
    if not joint:
        flags["CoveredWagesEqualCappedBox1"] = True
    if row["status"] == "M":
        flags["SpouseNotItemizing"] = True
    primary = Decimal(row["A_W"])
    spouse = Decimal(row["B_W"]) if joint else None
    facts = ActiveBusinessFacts(flags, primary, spouse, spouse)
    args = dict(
        year=2026,
        filing_status=STATUS[row["status"]],
        eitc_eligible=False,
        w2_income=primary + (spouse or 0),
    )
    if joint:
        for who, letter in (("filer", "A"), ("spouse", "B")):
            args[who + "_self_employment_income"] = Decimal(row[letter])
            args[who + "_social_security_wages"] = Decimal(row[letter + "_cov"])
    else:
        args["self_employment_income"] = Decimal(row["A"])
    return facts, args


def _inputs(loaded, facts, args):
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    return _prepare(loaded, facts, bound.arguments)


def _se_nodes(letter, owner, form):
    lines = {
        key[4:]: name.replace("us_schedule_se_", form + "_")
        for key, name in MIXED_LINES.items()
        if key.startswith("SE_L")
    }
    lines.update({"2": owner, "3": owner, "4c": lines["4a"], "8d": lines["8a"]})
    return {"SE" + letter + "_" + k: v for k, v in lines.items()}


def _nodes():
    nodes = {}
    for group, prefix in (
        ("f1040_", "F1040_"),
        ("f6251_", "A_"),
        ("f8959_", "M_"),
        ("s1_", "S1_"),
        ("s2_", "S2_"),
    ):
        nodes.update(
            {
                prefix + k[len(group) :]: v
                for k, v in NODES.items()
                if k.startswith(group)
            }
        )
    nodes.update(_se_nodes("A", "us_schedule_1_FirstBusiness", "us_schedule_se"))
    nodes.update(_se_nodes("B", "us_schedule_1_SecondBusiness", "us_schedule_se_b"))
    for line in (
        "1i_filer",
        "1ii_spouse",
        "2_total",
        "4_positive",
        "5_component",
        "11_before",
        "13_taxable",
        "14_limit",
        "15_limited",
        "16_minimum",
        "17_deduction",
        "18_loss",
    ):
        nodes["PROV_8995_" + line.split("_")[0]] = "us_form_8995_L" + line
    nodes.update(
        QBI_A=nodes["PROV_8995_1i"],
        QBI_B=nodes["PROV_8995_1ii"],
        PROV_8995_10=nodes["PROV_8995_5"],
        F1040_24a="us_1040_L24a_total_tax",
        F1040_24b="us_1040_L24b_form_1062",
        F1040_24c="us_1040_L24c_combined",
    )
    return nodes


def _raw(loaded, prepared, nodes):
    from tenforty.graphlib import Runtime

    # For a stopped 8995-A row only upstream cells have evidence.
    runtime = Runtime(loaded.graph, _filing_status_to_runtime(prepared.filing_status))
    for name, value in prepared.node_inputs.items():
        runtime.set(name, value)
    return {k: runtime.eval(v) for k, v in nodes.items()}


@pytest.mark.parametrize("row", _rows(), ids=_id)
def test_active_lines(loaded, row):
    """Test actual form amounts and distinguish synthetic wages from admitted splits."""
    facts, args = _request(loaded, row)
    check_combined_replay(loaded, facts, **args)
    nodes = {k: v for k, v in _nodes().items() if row.get(k)}
    if row["stop"]:
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert (error.value.stage, error.value.field) == (
            "evaluate",
            "us_form_8995_Over",
        )
        actual = _raw(loaded, _inputs(loaded, facts, args), nodes)
    else:
        over = next(
            (
                k
                for k in ("A", "B")
                if row[k + "_cov"] and Decimal(row[k + "_cov"]) > Decimal(row[k + "_W"])
            ),
            None,
        )
        if over:
            field = ("filer" if over == "A" else "spouse") + "_social_security_wages"
            with pytest.raises(DevelopmentRefusalError) as error:
                result_2026(loaded, facts, **args)
            assert error.value.field == field
            prepared = _inputs(loaded, facts, args | {field: 0})
            key = "us_schedule_se_L8a" if over == "A" else "us_schedule_se_b_L8a"
            prepared = replace(
                prepared,
                node_inputs=prepared.node_inputs
                | {loaded.coverage["input_nodes"][key]: float(args[field])},
            )
        else:
            prepared = _inputs(loaded, facts, args)
            result = result_2026(loaded, facts, **args)
            for field, cell in (
                ("federal_qbi_deduction", "F1040_13b"),
                ("federal_se_tax", "S2_4"),
                ("federal_total_tax", "F1040_24a"),
            ):
                if not row[cell]:
                    assert cell == "S2_4" and not row["SEA_6"] and not row["SEB_6"]
                    continue
                assert getattr(result, field) == pytest.approx(
                    float(row[cell]), abs=ABS, rel=0
                )
        actual = _evaluate_prepared(loaded, prepared, additional_outputs=nodes)
    for k in nodes:
        assert actual[k] == pytest.approx(float(row[k]), abs=ABS, rel=0), k


def test_joint_zip_and_consent(loaded):
    """Exercise omission, explicit zero, joint aggregation and draft consent."""
    rows = [r for r in _rows() if r["id"].startswith("g5-J-B0-")]
    assert len(rows) == 9
    inputs = [_request(loaded, row) for row in rows]
    facts, args = inputs[0]
    frame = evaluate_returns_2026(
        loaded,
        facts,
        mode="zip",
        **{
            k: [float(a[k]) if isinstance(a[k], Decimal) else a[k] for _, a in inputs]
            for k in args
        },
    )
    assert frame["federal_total_tax"].to_list() == pytest.approx(
        [float(r["F1040_24a"]) for r in rows], abs=ABS, rel=0
    )
    for k in (
        "spouse_self_employment_income",
        "filer_self_employment_income",
        "filer_social_security_wages",
        "spouse_social_security_wages",
    ):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **(args | {k: None}))
        assert error.value.field == k
    for flag in facts.confirmations:
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(
                loaded,
                replace(facts, confirmations=dict(facts.confirmations) | {flag: False}),
                **args,
            )
        assert error.value.field == "confirmations." + flag
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, facts, **args, self_employment_income=1)
    assert error.value.field == "self_employment_income"


def test_nonjoint_covered_wages_need_confirmation(loaded):
    """Require permission to infer covered wages from box 1."""
    rows = _rows()
    assert len(rows) == 68
    facts, args = _request(loaded, next(r for r in rows if r["status"] == "S"))
    flags = dict(facts.confirmations)
    del flags["CoveredWagesEqualCappedBox1"]
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, replace(facts, confirmations=flags), **args)
    assert error.value.field == "confirmations.CoveredWagesEqualCappedBox1"
