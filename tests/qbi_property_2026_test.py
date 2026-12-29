"""Independent 2026 Form 8995-A business wages and property limits."""

import csv
from dataclasses import replace
from decimal import Decimal
from fractions import Fraction
from pathlib import Path

import pytest
from hypothesis import given
from hypothesis import strategies as st

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.business_lines_2026 import phase_in_lines, phase_in_request
from tests.fixtures.development_preparation import (
    SCALAR,
    BatchRefusal,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/active-business-2026/property"
with (ROOT / "cases.csv").open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))


@pytest.fixture(scope="module")
def loaded():
    """Authenticate the private graph once."""
    return load_development_year(2026)


def _request(loaded, row):
    """Use Schedule C profit already net of business wages."""
    inputs = {k[3:]: v for k, v in row.items() if k.startswith("in_")}
    assert inputs["materially_participates"] == "Y" and inputs["age"] == "40"
    facts, args = phase_in_request(
        loaded,
        inputs
        | dict(
            status=row["status"],
            mode={"Standard": "Standard", "Itemized (forced)": "Itemized"}[
                inputs["deduction"]
            ],
            QD=inputs["D"],
            LT=inputs["L"],
            ST="0",
            B="",
            F_class="SSTB" if row["sstb"] == "Y" else "other",
            filer_box5=row["w2_filer_box5"],
            filer_covered_wages=row["w2_filer_box3"],
            spouse_box1=row["w2_spouse_box1"],
            spouse_box3=row["w2_spouse_box3"],
            spouse_box5=row["w2_spouse_box5"],
        ),
    )
    flags = dict(facts.business.confirmations)
    del flags["NoBusinessWagesOrUBIA"]
    flags.update(
        dict.fromkeys(
            loaded.coverage["business_extension"]["property_confirmations"], True
        )
    )
    return replace(
        facts, business=replace(facts.business, confirmations=flags)
    ), args | dict(
        tax_exempt_interest=Decimal(inputs["E"]),
        qbi_w2_wages=Decimal(inputs["Y"]),
        qbi_ubia=Decimal(inputs["U"]),
    )


def _names():
    lines = phase_in_lines()
    lines.update(
        w2_filer_box1="wages_First",
        w2_filer_box3="us_schedule_se_L8a_w2_ss_wages",
        w2_filer_box5="wages_FirstMed",
        w2_spouse_box1="wages_Second",
        w2_spouse_box3="us_schedule_se_b_L8a_w2_ss_wages",
        w2_spouse_box5="wages_SecondMed",
        sa_18_gate_amount=lines["sa_18_screen_measure"],
        sa_18ws_1=lines["sa_18"],
        sa_18ws_2=lines["f1040_11b"],
        sa_18ws_3="us_schedule_a_IDW3",
        sa_18ws_4=lines["sa_18_screen_measure"],
        in_Y="us_form_8995_Paid",
        in_U="us_form_8995_UBIA",
        ti_before_qbi=lines["f8995_11"],
        qbi_raw=lines["f8995_2"],
        ctx_threshold=lines["f8995a_21"],
        ctx_phase_in_range=lines["f8995a_23"],
        ctx_phase_in_fraction=lines["f8995a_24"],
        active_qbi_reading_A=lines["f8995a_2"],
        qbi_ordinary_before_minimum=lines["f8995_15"],
        f8995a_15=lines["f8995a_13"],
        sch8995A_C_1a=lines["f8995_2"],
        sch8995A_C_3=lines["f8995_2"],
        sch8995A_C_6=lines["f8995_18"],
        sa_pre_limit_total=lines["sa_18"],
        s1a_3_magi=lines["s1a_3"],
        f8960_4a="us_form_8960_L4a_combined",
        f8960_4b="us_form_8960_L4b_excluded",
    )
    for line, source in enumerate(
        (
            "qbi_raw",
            "in_Y",
            "in_U",
            "ti_before_qbi",
            "ctx_threshold",
            "f8995a_22",
            "ctx_phase_in_range",
            "ctx_phase_in_fraction",
            None,
            "f8995a_2",
            "f8995a_4",
            "f8995a_7",
        ),
        2,
    ):
        lines[f"sch8995A_A_{line}"] = lines[source] if source else "us_form_8995_SA10"
    return lines


NAMES = _names()


def _nodes(row):
    nodes = {}
    for key, value in row.items():
        if not value or key.startswith(("rdB_", "qj_")):
            continue
        if key.startswith(("1040_", "8995_", "8995A_", "6251_", "8959_", "8960_")):
            name = "f" + key.lower()
        elif key.startswith("se_"):
            name = "seF_l" + key[3:]
        else:
            name = key
        if name in NAMES:
            nodes[key] = NAMES[name]
    return nodes


def _expected(value):
    return float(Fraction(value.removeprefix("PROV_")))


@pytest.mark.parametrize("row", ROWS, ids=lambda r: "provisional-" + r["case_id"])
def test_qbi_limits(loaded, row):
    """Compare primary cells, form selection and Part III completion."""
    facts, args = _request(loaded, row)
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    nodes = _nodes(row)
    assert {
        "in_Y",
        "in_U",
        "1040_13b",
        "1040_15",
        "1040_16",
        "6251_11",
        "1040_24a",
    } <= nodes.keys()
    for key in ("8995A_4", "8995A_7", "8995A_10", "8995A_13", "8995A_16", "8995A_41"):
        if row[key]:
            assert key in nodes
    if row["route_part3"] == "completed":
        assert {f"8995A_{n}" for n in range(17, 27)} <= nodes.keys()
    if row["sch8995A_A_2"]:
        assert {f"sch8995A_A_{n}" for n in range(2, 14)} <= nodes.keys()
    actual = _evaluate_prepared(
        loaded,
        prepared,
        additional_outputs=nodes
        | {"part": "us_form_8995_PartIII", "excess": "us_form_8995_A22"},
    )
    assert (actual["excess"] > 0) == (row["route_qbi_form"] == "8995-A")
    assert actual["part"] == int(row["route_part3"] == "completed")
    for key in nodes:
        assert actual[key] == pytest.approx(_expected(row[key]), abs=1e-8, rel=0), key
    result = result_2026(loaded, facts, **args)
    assert result.federal_qbi_deduction == pytest.approx(
        _expected(row["1040_13b"]), abs=1e-8, rel=0
    )
    assert result.federal_total_tax == pytest.approx(
        _expected(row["1040_24a"]), abs=1e-8, rel=0
    )


def test_property_zip(loaded):
    """Exercise all five statuses, both forms and itemized returns in one batch."""
    assert len(ROWS) == 198
    requests = [_request(loaded, r) for r in ROWS]
    frame = evaluate_returns_2026(
        loaded,
        [f for f, _ in requests],
        mode="zip",
        **{
            k: [a.get(k, SCALAR.parameters[k].default) for _, a in requests]
            for k in set().union(*(a for _, a in requests))
        },
    )
    for field, key in (
        ("federal_adjusted_gross_income", "1040_11a"),
        ("federal_qbi_deduction", "1040_13b"),
        ("federal_taxable_income", "1040_15"),
        ("federal_amt", "6251_11"),
        ("federal_total_tax", "1040_24a"),
    ):
        assert frame[field].to_list() == pytest.approx(
            [_expected(r[key]) for r in ROWS], abs=1e-8, rel=0
        )


@pytest.mark.parametrize("name", ["qbi_w2_wages", "qbi_ubia"])
def test_property_inputs(loaded, name):
    """Require a single business and nonnegative cents in each input."""
    facts, args = _request(loaded, next(r for r in ROWS if r["status"] == "J"))
    for value in (-1, True, None, Decimal("0.001"), float("inf")):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **(args | {name: value}))
        assert error.value.field == name
    two = replace(facts, business=replace(facts.business, spouse_business=True))
    with pytest.raises(BatchRefusal) as error:
        evaluate_returns_2026(
            loaded,
            [facts, two],
            mode="zip",
            **(args | {"qbi_w2_wages": 0, "qbi_ubia": 0, name: [0, 1]}),
        )
    assert (error.value.row_index, error.value.field) == (1, name)


def test_property_confirmations(loaded):
    """Require wage expense and basis verification, including at zero."""
    facts, args = _request(
        loaded, next(r for r in ROWS if r["in_Y"] == r["in_U"] == "0.00")
    )
    flags = facts.business.confirmations
    keys = {"VerifiedBusinessWagesAlreadyExpensed", "VerifiedQualifiedPropertyBasis"}
    assert keys <= flags.keys()
    for k in keys:
        for bad in (flags | {k: False}, {n: v for n, v in flags.items() if n != k}):
            with pytest.raises(DevelopmentRefusalError) as error:
                result_2026(
                    loaded,
                    replace(facts, business=replace(facts.business, confirmations=bad)),
                    **args,
                )
            assert error.value.field == "confirmations." + k
    legacy = {k: v for k, v in flags.items() if k not in keys} | {
        "NoBusinessWagesOrUBIA": True
    }
    original = replace(facts, business=replace(facts.business, confirmations=legacy))
    assert result_2026(loaded, original, **args) == result_2026(loaded, facts, **args)


@given(
    index=st.integers(0, len(ROWS) - 1),
    field=st.sampled_from(("qbi_w2_wages", "qbi_ubia")),
    step=st.integers(1, 1_000_000),
)
def test_increasing_business_limit(loaded, index, field, step):
    """Increasing either limit input alone cannot cut the deduction or change AGI."""
    facts, args = _request(loaded, ROWS[index])
    original = result_2026(loaded, facts, **args)
    increased = result_2026(
        loaded, facts, **(args | {field: args[field] + Decimal(step) / 100})
    )
    assert (
        original.federal_adjusted_gross_income
        == increased.federal_adjusted_gross_income
    )
    assert original.federal_se_tax == increased.federal_se_tax
    assert original.federal_qbi_deduction <= increased.federal_qbi_deduction
