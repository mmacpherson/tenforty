"""Independent 2026 Schedule A evidence and overall-limit admission checks."""

import csv
from dataclasses import replace
from pathlib import Path

import pytest

from tenforty import FederalItemized, LegacyItemizedDeductionsWarning, state_facts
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
from tests.fixtures.ordinary_lines_2026 import ITEMIZED as NAMES
from tests.fixtures.ordinary_lines_2026 import STATUS

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/itemized-2026"
ABS = 1e-8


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


@pytest.mark.parametrize(
    "row",
    [
        r
        for group in ("choice", "salt", "limit")
        for r in _rows(group)
        if float(r["R"]) == float(r["A"]) > 0
    ],
    ids=_id,
)
def test_legacy_aggregate(loaded, row):
    """Use equal-amount cases only. The warning follows input, the record follows selection."""
    facts, args = _request(loaded, row)
    args["itemized_deductions"] = args.pop("federal_itemized").regular_tax
    check_combined_replay(loaded, facts, **args)
    with pytest.warns(
        LegacyItemizedDeductionsWarning, match="itemized_deductions is deprecated"
    ) as warnings:
        if _blocked(row):
            with pytest.raises(DevelopmentRefusalError) as error:
                result_2026(loaded, facts, **args)
            assert (error.value.stage, error.value.field) == (
                "evaluate",
                "us_schedule_a_Over",
            )
            return
        result = result_2026(loaded, facts, **args)
    assert len(warnings) == 1
    expected = dict(_expected(row))
    assert result.federal_total_tax == pytest.approx(
        expected["f1040_24a"], abs=ABS, rel=0
    )
    assert result.federal_taxable_income == pytest.approx(
        expected["f1040_15"], abs=ABS, rel=0
    )
    assert result.federal_amt == pytest.approx(expected["f6251_11"], abs=ABS, rel=0)
    selected = row.get("selection") or row.get("selected") or row["selected_deduction"]
    if selected == "itemized":
        (record,) = result.assumptions
        assert (record.id, record.input_path, record.value) == (
            "federal.itemized_deductions.legacy_amt",
            "federal_itemized.amt",
            "allowed",
        )
        assert record == state_facts.legacy_itemized_assumption("graph")
    else:
        assert selected == "standard"
        assert result.assumptions == ()


@pytest.mark.parametrize("mode", ["zip", "cross"])
def test_legacy_batch(loaded, mode):
    """Preserve the aggregate input and warn once even when two rows itemize."""
    row = next(r for r in _rows("choice") if float(r["R"]) == float(r["A"]) > 0)
    facts, args = _request(loaded, row)
    amount = args.pop("federal_itemized").regular_tax
    args.update(
        mode=mode,
        standard_or_itemized=["Standard", "Itemized", "Itemized"],
        itemized_deductions=[amount, amount, amount] if mode == "zip" else amount,
    )
    with pytest.warns(LegacyItemizedDeductionsWarning) as warnings:
        frame = evaluate_returns_2026(loaded, facts, **args)
    assert len(warnings) == 1
    assert frame["itemized_deductions"].to_list() == [amount] * 3
    for col in ("federal_itemized_regular_tax", "federal_itemized_amt"):
        assert frame[col].null_count() == 3
    record = state_facts.legacy_itemized_assumption("graph").to_json()
    assert frame["assumptions"].to_list() == [[], [record], [record]]


def test_legacy_conflict(loaded):
    """Even disjoint rows cannot use both formats in a single request."""
    facts, args = _request(loaded, _rows("choice")[0])
    with (
        pytest.warns(LegacyItemizedDeductionsWarning),
        pytest.raises(DevelopmentRefusalError) as error,
    ):
        result_2026(loaded, facts, **args, itemized_deductions=1)
    assert error.value.field == "itemized_deductions"
    args["federal_itemized"] = [args["federal_itemized"], None]
    with pytest.raises(DevelopmentRefusalError) as error:
        evaluate_returns_2026(
            loaded, facts, **args, mode="zip", itemized_deductions=[0, 1]
        )
    assert error.value.field == "itemized_deductions"


@pytest.mark.parametrize("bad", [-1, 0.001, 5000000.01])
def test_legacy_amount_limits(loaded, bad):
    """Use the same whole-cent support envelope as the structured fields."""
    facts, args = _request(loaded, _rows("choice")[0])
    args.pop("federal_itemized")
    with (
        pytest.warns(LegacyItemizedDeductionsWarning),
        pytest.raises(DevelopmentRefusalError) as error,
    ):
        result_2026(loaded, facts, **args, itemized_deductions=bad)
    assert error.value.field == "itemized_deductions"


def test_legacy_zero_is_neutral(loaded, recwarn):
    """The default zero permits structured deductions without a warning or record."""
    facts, args = _request(
        loaded,
        next(
            r
            for r in _rows("choice")
            if r["R"] != r["A"] and r["selection"] == "itemized"
        ),
    )
    result = result_2026(loaded, facts, **args, itemized_deductions=0)
    frame = evaluate_returns_2026(loaded, facts, **args, itemized_deductions=0)
    assert result.assumptions == ()
    assert frame["assumptions"].to_list() == [[]]
    assert not any(w.category is LegacyItemizedDeductionsWarning for w in recwarn)


@pytest.mark.parametrize("status", list("SJMHQ"))
@pytest.mark.parametrize("empty", [None, FederalItemized(regular_tax=0, amt=0)])
def test_empty_auto_above_limit(loaded, status, empty):
    """Empty Auto retains its selector and yields the same outputs as Standard."""
    row = next(r for r in _rows("limit") if r["id"] == f"C-start-{status}-T100000-p")
    facts, args = _request(loaded, row)
    args.update(state_and_local_taxes=0, federal_itemized=empty)

    def prepare(election):
        bound = SCALAR.bind(**(args | {"standard_or_itemized": election}))
        bound.apply_defaults()
        return _prepare(loaded, facts, bound.arguments)

    auto = prepare("Auto")
    assert auto.node_inputs[loaded.coverage["input_nodes"]["us_schedule_a_Use"]] == 2
    assert _evaluate_prepared(loaded, auto) == _evaluate_prepared(
        loaded, prepare("Standard")
    )

    def guarded(household, **changes):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(
                loaded, household, **(args | {"standard_or_itemized": "Auto"} | changes)
            )
        assert (error.value.stage, error.value.field) == (
            "evaluate",
            "us_schedule_a_Over",
        )

    guarded(facts, standard_or_itemized="Itemized")
    guarded(facts, state_and_local_taxes=0.01)
    guarded(facts, federal_itemized=FederalItemized(regular_tax=0.01, amt=0))
    guarded(facts, federal_itemized=FederalItemized(regular_tax=0, amt=0.01))
    if status == "M":
        flags = dict(facts.confirmations)
        del flags["SpouseNotItemizing"]
        flags["SpouseItemizes"] = True
        guarded(replace(facts, confirmations=flags))
