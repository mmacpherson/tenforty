"""Replay independent 2026 ordinary-income evidence, including worksheet controls."""

import csv
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.combined_replay import check_combined_replay
from tests.fixtures.development_preparation import (
    SCALAR,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import NODES, ordinary_request

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/ordinary-2026"
# Under $2^21, forty binary64 operations at a full ulp each cost < $1e-8.
ABS = 1e-8


def _rows():
    for group, size in (("signed", 43), ("1a", 62), ("age-blind", 60), ("wages", 161)):
        with (ROOT / group / "cases.csv").open(encoding="utf-8") as stream:
            rows = list(csv.DictReader(stream))
        assert len(rows) == size
        for row in rows:
            prefix = "provisional-" if row.get("PROV_f1040_24a") else ""
            yield pytest.param(row, id=prefix + row["id"])


@pytest.fixture(scope="module")
def loaded():
    """Share the private graph across the four evidence sets."""
    return load_development_year(2026)


def _expected(row):
    return {
        (
            ("f1040_" + key[1:])
            if key.startswith("L")
            else key.lower().replace("sch1_", "s1_").replace("sch2_", "s2_")
        ): value
        for key, value in row.items()
    }


def _prepare_case(loaded, facts, args):
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    return _prepare(loaded, facts, bound.arguments)


def _control(loaded, facts, args, field, node):
    # Exercise the line arithmetic separately, without admitting a return.
    with pytest.raises(DevelopmentRefusalError) as refusal:
        result_2026(loaded, facts, **args)
    assert refusal.value.field == (
        "confirmations.SignedLine9Verified" if field == "schedule_1_income" else field
    )
    neutral = args | {field: 0}
    base = _prepare_case(loaded, facts, neutral)
    return replace(
        base,
        node_inputs=base.node_inputs
        | {loaded.coverage["input_nodes"][node]: float(args[field])},
    )


@pytest.mark.parametrize("row", list(_rows()))
def test_ordinary_lines(loaded, row):
    """Compare each numeric cell on the implemented lines, preserving skipped lines."""
    facts, args = ordinary_request(loaded, row)
    check_combined_replay(loaded, facts, **args)
    expected = _expected(row)
    provisional = bool(row.get("PROV_f1040_24a"))
    if provisional:
        assert not expected["f1040_24a"]
        with pytest.raises(DevelopmentRefusalError) as refusal:
            result_2026(loaded, facts, **args)
        guard = "us_form_6251_SeparateAdjustment"
        assert (refusal.value.stage, refusal.value.field) == ("evaluate", guard)
        prepared = _prepare_case(loaded, facts, args)
        prepared = replace(prepared, allow_nonzero=(*prepared.allow_nonzero, guard))
    elif args["schedule_1_income"] < 0:
        prepared = _control(
            loaded, facts, args, "schedule_1_income", "us_schedule_1_L8z"
        )
    elif args["filing_status"] == "Married/Sep" and args["qualified_tips"]:
        prepared = _control(loaded, facts, args, "qualified_tips", "us_schedule_1a_L4a")
    elif args["filing_status"] == "Married/Sep" and args["qualified_overtime"]:
        prepared = _control(
            loaded, facts, args, "qualified_overtime", "us_schedule_1a_L16a"
        )
    else:
        prepared = _prepare_case(loaded, facts, args)
        result = result_2026(loaded, facts, **args)
        assert result.federal_earned_income_credit == 0
        assert result.federal_total_tax == pytest.approx(
            float(expected["f1040_24a"]), abs=ABS, rel=0
        )
    lines = _evaluate_prepared(loaded, prepared, additional_outputs=NODES)
    lines["f1040_24a"] = lines.pop("L24a")
    for line, value in lines.items():
        cell = expected.get(line)
        if provisional and not cell:
            cell = expected.get("prov_" + line)
        if cell:
            assert value == pytest.approx(float(cell), abs=ABS, rel=0), line


def test_ordinary_batch_and_guards(loaded):
    """Exercise signed income in zip order and refuse missing attestations."""
    with (ROOT / "signed/cases.csv").open(encoding="utf-8") as stream:
        rows = [r for r in csv.DictReader(stream) if float(r["schedule_1_8z"]) >= 0]
    inputs = [ordinary_request(loaded, row) for row in rows]
    columns = {
        key: [
            float(a[key]) if isinstance(a[key], Decimal) else a[key] for _, a in inputs
        ]
        for key in inputs[0][1]
    }
    df = evaluate_returns_2026(
        loaded, [facts for facts, _ in inputs], mode="zip", **columns
    )
    assert df["federal_total_tax"].to_list() == pytest.approx(
        [float(r["f1040_24a"]) for r in rows], abs=ABS, rel=0
    )
    facts, args = inputs[0]
    assert evaluate_returns_2026(loaded, facts, **(args | {"w2_income": []})).is_empty()
    for name in facts.confirmations:
        for value in (False, None):
            flags = dict(facts.confirmations)
            if value is None:
                del flags[name]
            else:
                flags[name] = value
            with pytest.raises(DevelopmentRefusalError) as refusal:
                result_2026(loaded, replace(facts, confirmations=flags), **args)
            assert refusal.value.field == "confirmations." + name
    for key, value in (
        ("eitc_eligible", None),
        ("filer_blind", 1),
        ("num_dependents", 1),
        ("qualified_tips", 0.001),
        ("spouse_blind", True),
    ):
        with pytest.raises(DevelopmentRefusalError) as refusal:
            result_2026(loaded, facts, **(args | {key: value}))
        assert refusal.value.field == key


def test_separate_spouse_boxes_need_both_confirmations(loaded):
    """Refuse a spouse box when either separate-return condition is missing."""
    with (ROOT / "age-blind/cases.csv").open(encoding="utf-8") as stream:
        row = next(
            r
            for r in csv.DictReader(stream)
            if r["status"] == "M" and r["spouse_blind"] == "1"
        )
    facts, args = ordinary_request(loaded, row)
    for key in ("SpouseNotItemizing", "SpouseNoGrossIncomeNotFilingNotClaimable"):
        flags = dict(facts.confirmations)
        del flags[key]
        with pytest.raises(DevelopmentRefusalError) as refusal:
            result_2026(loaded, replace(facts, confirmations=flags), **args)
        assert refusal.value.field == "confirmations." + key


def test_ordinary_scope_boundaries(loaded):
    """Refuse unsupported amounts before executing any batch row."""
    with (ROOT / "wages/cases.csv").open(encoding="utf-8") as stream:
        facts, args = ordinary_request(loaded, next(csv.DictReader(stream)))
    for key, value, error in (
        ("w2_income", 5_000_000.001, "w2_income"),
        ("qualified_overtime", 1, "w2_income"),
        ("qualified_dividends", 1, "qualified_dividends"),
        ("rental_income", -1_250_000.01, "rental_income"),
        ("filer_65_or_older", 1, "filer_65_or_older"),
        ("tax_exempt_interest", -0.01, "tax_exempt_interest"),
    ):
        with pytest.raises(DevelopmentRefusalError) as refusal:
            evaluate_returns_2026(
                loaded, facts, mode="zip", **(args | {key: [args.get(key, 0), value]})
            )
        assert refusal.value.field == error
        assert refusal.value.row_index == 1


@pytest.mark.parametrize(
    "status,standard,threshold,base,lower,upper",
    [
        ("Q", 32200, 403550, 82048, 24, 32),
        ("Q", 32200, 512450, 116896, 32, 35),
        ("H", 24150, 105700, 16155, 22, 24),
        ("H", 24150, 201750, 39207, 24, 32),
        ("H", 24150, 256200, 56631, 32, 35),
        ("M", 16100, 256225, 58448, 32, 35),
    ],
)
@pytest.mark.parametrize("offset", [-1, 0, 1, 1000])
def test_schedule_boundaries(
    loaded, status, standard, threshold, base, lower, upper, offset
):
    """Published schedule rows for line 16, ordinary-2026/evidence.md."""
    wages = threshold + standard + offset
    facts, args = ordinary_request(loaded, dict(status=status, W=str(wages)))
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    lines = _evaluate_prepared(
        loaded,
        _prepare(loaded, facts, bound.arguments),
        additional_outputs={"taxable": NODES["f1040_15"], "regular": NODES["f1040_16"]},
    )
    assert lines["taxable"] == threshold + offset
    percent = lower if offset < 0 else upper
    assert lines["regular"] == (100 * base + offset * percent) / 100
