"""Independent 2026 Schedule A evidence and overall-limit admission checks."""

import csv
from dataclasses import replace
from pathlib import Path

import pytest

from tenforty import FederalItemized
from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.combined_replay import check_combined_replay
from tests.fixtures.development_preparation import (
    SCALAR,
    ItemizedFacts,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import NODES, STATUS

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/itemized-2026"
ABS = 1e-8

NAMES = {
    **NODES,
    "f1040_12e": "us_schedule_a_Applied",
    "f1040_24a": "us_1040_L24a_total_tax",
    "f6251_2a": "us_schedule_a_AddBack",
    "f6251_2i": "us_form_6251_A2i",
    "f6251_4_before_mfs": "us_form_6251_Before",
    "s2_1z": "us_schedule_2_L1a_repayment",
    "sa_5a": "us_schedule_a_L5d_paid",
    "sa_5d": "us_schedule_a_L5d_paid",
    "sa_5e": "us_schedule_a_L5e_allowed",
    "sa_7": "us_schedule_a_L5e_allowed",
    "sa_18": "us_schedule_a_L18_itemized",
    "sw_2": NODES["f1040_11b"],
    "sw_4": NODES["f1040_11b"],
    **{f"sw_{n}": f"us_schedule_a_SW{n}" for n in (1, 5, 6, 7, 8, 9)},
    "sw_10": "us_schedule_a_L5e_allowed",
    "idw_1": "us_schedule_a_L18_itemized",
    "idw_2": NODES["f1040_11b"],
    "idw_4": "us_schedule_a_IDW4",
    "f6251_3": "us_schedule_a_Difference",
    "overall_screen_amount": "us_schedule_a_IDW4",
    "idw_5": "us_schedule_a_IDW5",
    "std_ded_amount": "us_schedule_a_Standard",
    "sd_amount": "us_schedule_a_Standard",
    "itemized_before_limit": "us_schedule_a_L18_itemized",
    "itemized_before_overall": "us_schedule_a_L18_itemized",
}


@pytest.fixture(scope="module")
def loaded():
    """Share the private development graph."""
    return load_development_year(2026)


def _rows(group):
    with (ROOT / group / "cases.csv").open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == {"choice": 67, "salt": 70, "limit": 82}[group]
    return rows


def _request(loaded, row):
    confirmations = dict.fromkeys(loaded.coverage["itemized"]["confirmations"], True)
    if row["status"] == "M":
        confirmations[
            "SpouseItemizes"
            if row.get("spouse_itemizes") == "yes"
            else "SpouseNotItemizing"
        ] = True
    spouse = 0 if row["status"] == "J" else None
    facts = ItemizedFacts(confirmations, float(row["W"]), spouse, spouse)
    return facts, dict(
        year=2026,
        filer_65_or_older=row.get("filer_senior") == "yes",
        filer_blind=row.get("filer_blind") == "yes",
        filing_status=STATUS[row["status"]],
        w2_income=float(row["W"]),
        **({"incentive_stock_option_gains": float(row["X"])} if row["X"] else {}),
        state_and_local_taxes=float(row["T"]),
        federal_itemized=FederalItemized(
            regular_tax=float(row["R"]), amt=float(row["A"])
        ),
        standard_or_itemized=row["election"].split()[0],
        eitc_eligible=False,
    )


def _expected(row):
    for key, cell in row.items():
        if not cell:
            continue
        if key.startswith("PROV_SchA_") and row["group"] == "A":
            key = key.removeprefix("PROV_")
        name = ("F1040_" + key[1:] if key.startswith("L") else key).lower()
        name = (
            name.replace("scha_", "sa_")
            .replace("saltw_", "sw_")
            .replace("sch2_", "s2_")
        )
        if name == "sa_18" and row.get("IDW_6_answer") == "yes":
            # The high-income standard election does not use Schedule A.
            continue
        if name in NAMES:
            yield name, float(cell)


def _blocked(row):
    return row.get("IDW_6_answer") == "yes" and row["election"] != "Standard"


def _id(row):
    if row.get("election_permissible") == "no":
        return "spouse-election-refusal-" + row["id"]
    return ("section68-refusal-" if _blocked(row) else "provisional-schedule-a-") + row[
        "id"
    ]


@pytest.mark.parametrize(
    "row", _rows("choice") + _rows("salt") + _rows("limit"), ids=_id
)
def test_itemized_lines(loaded, row):
    """Check admitted transfers or the exact guard before competing readings diverge."""
    facts, args = _request(loaded, row)
    check_combined_replay(loaded, facts, **args)
    if row.get("election_permissible") == "no":
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert (error.value.stage, error.value.field) == (
            "prepare",
            "standard_or_itemized",
        )
        return
    if _blocked(row):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert (error.value.stage, error.value.field) == (
            "evaluate",
            "us_schedule_a_Over",
        )
        return
    expected = dict(_expected(row))
    result = result_2026(loaded, facts, **args)
    assert result.federal_total_tax == pytest.approx(
        expected["f1040_24a"], abs=ABS, rel=0
    )
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    actual = _evaluate_prepared(
        loaded,
        prepared,
        additional_outputs={key: NAMES[key] for key in expected}
        | {"selected": "us_schedule_a_Selected", "elect": "us_schedule_a_Elect"},
    )
    assert actual["selected"] == int(
        (row.get("selection") or row.get("selected") or row["selected_deduction"])
        == "itemized"
    )
    if "SA_19_box" in row or "PROV_SchA_19_box" in row:
        assert actual["elect"] == int(
            row.get("SA_19_box") == "checked" or row.get("PROV_SchA_19_box") == "yes"
        )
    for key, value in expected.items():
        assert actual[key] == pytest.approx(value, abs=ABS, rel=0), key


def test_salt_zip(loaded):
    """Check whole-return totals and echo both prepared non-tax amounts."""
    rows = _rows("salt")
    requests = [_request(loaded, row) for row in rows]
    frame = evaluate_returns_2026(
        loaded,
        [f for f, _ in requests],
        mode="zip",
        **{k: [a[k] for _, a in requests] for k in requests[0][1]},
    )
    for column, cell in (
        ("federal_total_tax", "L24a"),
        ("federal_itemized_regular_tax", "R"),
        ("federal_itemized_amt", "A"),
    ):
        assert frame[column].to_list() == pytest.approx(
            [float(r[cell]) for r in rows], abs=ABS, rel=0
        )


@pytest.mark.parametrize(
    ("flags", "field"),
    [
        ({}, "SpouseNotItemizing"),
        ({"SpouseItemizes": False}, "SpouseItemizes"),
        ({"SpouseItemizes": True, "SpouseNotItemizing": True}, "SpouseNotItemizing"),
        (
            {"SpouseItemizes": True, "AcceptDraftScheduleA": False},
            "AcceptDraftScheduleA",
        ),
    ],
)
def test_separate_filer_confirmations(loaded, flags, field):
    """Require one affirmative spouse answer and explicit draft acceptance."""
    row = next(r for r in _rows("choice") if r["id"] == "A041")
    facts, args = _request(loaded, row)
    confirmations = dict.fromkeys(loaded.coverage["itemized"]["confirmations"], True)
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, replace(facts, confirmations=confirmations | flags), **args)
    assert (error.value.stage, error.value.field) == ("admit", "confirmations." + field)


def test_graph_checks_spouse_itemization_even_with_standard_requested(loaded):
    """Exercise the graph directly with a combination rejected in preparation."""
    row = next(r for r in _rows("limit") if r["id"] == "C-start-M-T100000-p")
    facts, args = _request(loaded, row)
    bound = SCALAR.bind(**(args | {"standard_or_itemized": "Standard"}))
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    _evaluate_prepared(loaded, prepared)
    spouse = loaded.coverage["input_nodes"]["us_schedule_a_SpouseItemizes"]
    inputs = prepared.node_inputs | {spouse: 1}
    with pytest.raises(DevelopmentRefusalError) as error:
        _evaluate_prepared(loaded, replace(prepared, node_inputs=inputs))
    assert (error.value.stage, error.value.field) == ("evaluate", "us_schedule_a_Over")
