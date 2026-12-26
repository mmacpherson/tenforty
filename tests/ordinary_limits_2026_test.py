"""Independent boundary cases for the private ordinary 2026 path."""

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
ROOT = Path(__file__).parent / "fixtures/ordinary-limits-2026"
# Under eleven binary64 ulps at $2^22, the binade containing the largest wage.
ABS = 1e-8
SIZES = {"signed": 55, "niit": 84, "schr": 138, "amt": 75}


def _rows(group):
    with (ROOT / group / "cases.csv").open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == SIZES[group]
    return rows


def _cases():
    for group in SIZES:
        for row in _rows(group):
            if row.get("PROV_f6251_6"):
                label = "provisional-addback-"
            elif row.get("given_s2_1a_excess_aptc_repayment"):
                label = "repayment-control-"
            else:
                label = ""
            yield pytest.param(group, row, id=label + row["id"])


@pytest.fixture(scope="module")
def loaded():
    """Load the private year once."""
    return load_development_year(2026)


def _inputs(loaded, row):
    def amount(*keys):
        return next((row[k] for k in keys if row.get(k)), "0")

    other = Decimal(amount("in_s8z", "in_sch1_8z_noninvestment")) - Decimal(
        amount("in_s8s")
    )
    facts, args = ordinary_request(
        loaded,
        {
            **row,
            "W": amount("W", "in_W_box1_box5"),
            "rental_income": amount("in_rent", "in_passive_rental_net"),
            "schedule_1_8z": str(other),
            "taxable_interest": amount("in_int_tax", "in_taxable_interest"),
            "ordinary_dividends": amount("in_div_ord", "in_ordinary_dividends"),
            "tax_exempt_interest": amount("in_int_exempt", "in_tax_exempt_interest"),
            "tips": amount("in_tips", "qualified_tips"),
            "overtime": amount("in_ot", "qualified_overtime"),
            "car_interest": amount("in_car", "car_loan_interest"),
            "filer_blind": str(int(row.get("filer_blind") in ("yes", "Y"))),
        },
    )
    if other < 0:
        facts = replace(
            facts, confirmations={**facts.confirmations, "SignedLine9Verified": True}
        )
    args["incentive_stock_option_gains"] = Decimal(amount("iso_adjustment"))
    if row.get("mfs_lived_apart_all_2026"):
        args["lived_with_spouse"] = row["mfs_lived_apart_all_2026"] == "N"
    return facts, args


INVESTMENT = {
    "f8960_1": NODES["f1040_2b"],
    "f8960_2": NODES["f1040_3b"],
    "f8960_4a": NODES["s1_5"],
    "f8960_4c": NODES["s1_5"],
    "f8960_8": "us_form_8960_L8_net",
    "f8960_12": "us_form_8960_L12_investment",
    "f8960_13": NODES["f1040_11a"],
    "f8960_14": "us_form_8960_L14_threshold",
    "f8960_15": "us_form_8960_L15_excess",
    "f8960_16": "us_form_8960_L16_base",
    "f8960_17": "us_form_8960_L17_tax",
    "s2_6": "us_form_8960_L17_tax",
}
AGE = {
    "f1040_12d_box_count": NODES["f1040_12d_boxes"],
    "schr_10": "us_schedule_r_L10_initial",
    "schr_12": "us_schedule_r_L10_initial",
    "schr_14": NODES["f1040_11a"],
    "schr_15": "us_schedule_r_L15_threshold",
    "schr_16": "us_schedule_r_L16_excess",
    "schr_17": "us_schedule_r_L17_half",
    "schr_18": "us_schedule_r_L17_half",
    "schr_19": "us_schedule_r_L19_balance",
    "schr_20": "us_schedule_r_L20_credit",
    "schr_21": "us_schedule_r_L21_limit",
    "schr_22": "us_schedule_r_L22_allowed",
    "clw_1": NODES["f1040_18"],
    "clw_3": "us_schedule_r_L21_limit",
    "s3_6d": "us_schedule_r_L22_allowed",
    "s3_7": "us_schedule_r_L22_allowed",
    "s3_8": NODES["f1040_20"],
    "s2_1a": "us_schedule_2_L1a_repayment",
    "s2_1z": "us_schedule_2_L1a_repayment",
}
LINES = {
    **NODES,
    **INVESTMENT,
    **AGE,
    "f6251_2i": "us_form_6251_A2i",
    "f6251_4_pre_addback": NODES["f6251_4_before_mfs_addback"],
    "f1040_24a": "us_1040_L24a_total_tax",
}


def _expected(group, row):
    cells = {}
    for key, value in row.items():
        if not value:
            continue
        name = (
            key.removeprefix("PROV_")
            .lower()
            .replace("sch1a_", "s1a_")
            .replace("sch1_", "s1_")
            .replace("sch2_", "s2_")
            .replace("sb_", "schb_")
        )
        if group == "signed":
            if name == "f6251_4":
                name = "f6251_4_pre_addback"
            elif name == "f6251_4_after_addback":
                name = "f6251_4"
        if name in LINES:
            assert name not in cells, name
            cells[name] = float(value)
    return cells


def _prepare_row(loaded, facts, args):
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    return _prepare(loaded, facts, bound.arguments)


@pytest.mark.parametrize(("group", "row"), list(_cases()))
def test_ordinary_limits(loaded, group, row):
    """Drive draft MFS add-backs and given repayments only as worksheet controls."""
    facts, args = _inputs(loaded, row)
    check_combined_replay(loaded, facts, **args)
    expected = _expected(group, row)
    repayment = row.get("given_s2_1a_excess_aptc_repayment")
    if row.get("PROV_f6251_6"):
        field, node = (
            ("w2_income", "wages_First")
            if group == "signed"
            else ("incentive_stock_option_gains", "us_form_6251_A2i")
        )
        with pytest.raises(DevelopmentRefusalError) as refusal:
            result_2026(loaded, facts, **args)
        assert refusal.value.field == field
        prepared = _prepare_row(loaded, facts, args | {field: 0})
        amount = args[field]
    else:
        prepared = _prepare_row(loaded, facts, args)
        if repayment:
            node, amount = "us_schedule_2_L1a", repayment
        else:
            result = result_2026(loaded, facts, **args)
            assert result.federal_total_tax == pytest.approx(
                expected["f1040_24a"], abs=ABS, rel=0
            )
            assert result.federal_amt == pytest.approx(
                expected["f6251_11"], abs=ABS, rel=0
            )
            assert result.federal_niit == pytest.approx(
                expected.get("f8960_17", 0), abs=ABS, rel=0
            )
    if repayment or row.get("PROV_f6251_6"):
        prepared = replace(
            prepared,
            node_inputs={
                **prepared.node_inputs,
                loaded.coverage["input_nodes"][node]: float(amount),
            },
        )
    actual = _evaluate_prepared(
        loaded, prepared, additional_outputs={k: LINES[k] for k in expected}
    )
    split_lines = {}
    if row.get("in_s8s") and row.get("in_s8z"):
        # Preparation receives only the line 9 total. Check the original
        # components separately, preserving the line 9 assertion on both paths.
        keys = loaded.coverage["input_nodes"]
        split = replace(
            prepared,
            node_inputs={
                **prepared.node_inputs,
                keys["us_schedule_1_NetOther"]: -float(row["in_s8s"]),
                keys["us_schedule_1_L8z"]: float(row["in_s8z"]),
            },
        )
        components = _evaluate_prepared(
            loaded,
            split,
            additional_outputs={
                "s1_8s": keys["us_schedule_1_NetOther"],
                "s1_8z": LINES["s1_8z"],
                "s1_9": LINES["s1_9"],
            },
        )
        for line in ("8s", "9"):
            assert components["s1_" + line] == pytest.approx(
                float(row["sch1_" + line]), abs=ABS, rel=0
            )
        assert components["L24a"] == pytest.approx(
            expected["f1040_24a"], abs=ABS, rel=0
        )
        split_lines["s1_8z"] = components["s1_8z"]
    for line, value in expected.items():
        measured = split_lines.get(line, actual[line])
        assert measured == pytest.approx(value, abs=ABS, rel=0), line


def test_niit_batch(loaded):
    """Require NIIT and total tax from the same row across all statuses."""
    rows = _rows("niit")
    requests = [_inputs(loaded, r) for r in rows]
    frame = evaluate_returns_2026(
        loaded,
        [facts for facts, _ in requests],
        mode="zip",
        **{
            k: [float(a[k]) if isinstance(a[k], Decimal) else a[k] for _, a in requests]
            for k in requests[0][1]
        },
    )
    for field, cell in (
        ("federal_niit", "PROV_f8960_17"),
        ("federal_total_tax", "PROV_f1040_24a"),
    ):
        assert frame[field].to_list() == pytest.approx(
            [float(row[cell]) for row in rows], abs=ABS, rel=0
        )


def test_separate_iso_requires_living_arrangement_when_credit_could_matter(loaded):
    """A separate filer with low income and AMT can have a credit limit above zero."""
    row = next(
        r for r in _rows("schr") if r["shape"] == "MA65" and r["W"] == "10000.00"
    )
    facts, args = _inputs(loaded, row)
    args["incentive_stock_option_gains"] = 200_000
    for invalid in (None, 1, "False"):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **(args | {"lived_with_spouse": invalid}))
        assert error.value.field == "lived_with_spouse"
    apart = result_2026(loaded, facts, **args)
    together = result_2026(loaded, facts, **(args | {"lived_with_spouse": True}))
    assert apart.federal_amt == together.federal_amt > 0
    assert apart.federal_total_tax < together.federal_total_tax


def test_lifted_input_guards(loaded):
    """Reject mismatched status, negative adjustments and amounts outside coverage."""
    facts, args = _inputs(loaded, _rows("amt")[0])
    for field, value in (
        ("lived_with_spouse", False),
        ("incentive_stock_option_gains", -0.01),
        ("incentive_stock_option_gains", 1_250_000.01),
    ):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **(args | {field: value}))
        assert error.value.field == field
