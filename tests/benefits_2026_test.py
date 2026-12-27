"""Social Security Benefits Worksheet, Schedule R and MFS decisions for 2026."""

import csv
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    PreparedDevelopmentInputs,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.business_lines_2026 import phase_in_lines
from tests.fixtures.child_lines_2026 import child_lines
from tests.fixtures.development_preparation import (
    SCALAR,
    BatchRefusal,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import AGE, STATUS
from tests.fixtures.retirement_request_2026 import retirement_request

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/benefits-2026"
with (ROOT / "cases.csv").open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))
CASES = [r for r in ROWS if r["status"] in {"computed", "control", "alt_reading"}]
MISSING = [r for r in ROWS if r["status"] == "missing_info"]
PUBLISHED = [r for r in ROWS if r["case_id"].startswith("PUB915-")]


@pytest.fixture(scope="module")
def loaded():
    """Authenticate the development graph once."""
    return load_development_year(2026)


def _request(loaded, row):
    def total(key):
        return sum(
            Decimal(row[f"in_{key}_{owner}"] or 0) for owner in ("filer", "spouse")
        )

    facts, args = retirement_request(
        loaded,
        row
        | {
            "in_filing_status": row["in_fs"],
            "in_mfs_lived_apart_all_year": {
                "yes-at-some-time": "no",
                "no-apart-all-year": "yes",
                "MISSING": "",
                "": "",
            }[row["in_mfs_lived_with_spouse"]],
            "in_deduction_mode": row["in_deduction"].replace("-", " "),
            "in_W": str(total("W")),
            "in_r13b_nonIRC_excluded": "0",
        },
    )
    policy = loaded.coverage["retirement"]
    ordinary = dict(facts.ordinary)
    retirement = dict(facts.retirement)
    benefits = total("B")
    if benefits:
        del ordinary["NoDisabilityOrNontaxableBenefits"]
        retirement.update(dict.fromkeys(policy["benefit_confirmations"], True))
    children = int(row["in_ctc_children"])
    if children:
        retirement.update(dict.fromkeys(policy["child_confirmations"], True))
        del ordinary["NoCreditsBeyondAgeOrOtherTaxes"]
    return replace(facts, ordinary=ordinary, retirement=retirement), args | dict(
        social_security_benefits=benefits,
        num_dependents=children,
        num_ctc_dependents=children,
    )


def _prepared(loaded, facts, args):
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    return _prepare(loaded, facts, bound.arguments)


def _names():
    names = phase_in_lines() | AGE | child_lines()
    names.update(
        f1040_28="refunds_L28_actc",
        schC_l31="us_schedule_1_FirstBusiness",
        f1040_4a="wages_GrossIRA",
        f1040_4b="wages_L4b_taxable_ira",
        f1040_5a="wages_GrossPension",
        f1040_5b="wages_L5b_taxable_pension",
        f1040_6a="wages_L6a_benefits",
        f1040_6b="wages_L6b_taxable_benefits",
        s1_7="us_schedule_1_L7_unemployment",
        std_deduction="us_schedule_a_Standard",
        s1a_39="us_schedule_1a_L39_senior_excess",
        schr_13a="us_schedule_r_L13a_untaxed",
        schr_13c="us_schedule_r_L13a_untaxed",
        clw_2="us_schedule_3_L2_care",
        f8960_4a="us_form_8960_L4a_combined",
        f8960_4b="us_form_8960_L4b_excluded",
        s8812_clwA_l1=names["f1040_18"],
        s8812_clwA_l2=names["f1040_20"],
        s8812_clwA_l3=names["s8812_13"],
        ssb_l1="wages_L6a_benefits",
        ssb_l4="wages_L2a_exempt_interest",
        ssb_l6="us_schedule_1_L26_adjustments",
        ssb_l18="wages_L6b_taxable_benefits",
        pub915_ws1_l19="wages_L6b_taxable_benefits",
    )
    for line in (2, 3, 5, *range(7, 18)):
        names[f"ssb_l{line}"] = f"wages_SS{line}"
    return names


NAMES = _names()


def _nodes(row):
    nodes = {}
    for col, value in row.items():
        if not value:
            continue
        key = (
            col.replace("schR_clw_l", "clw_")
            .replace("schR_l", "schr_")
            .replace("se_l", "seF_l")
            .replace("schA_l", "sa_")
            .replace("schD_l", "sd_")
            .replace("qdcg_l", "qdcgtw_")
            .replace("f8995_l1c", "f8995_1i_c")
        )
        if key.startswith(
            (
                "s1_l",
                "s2_l",
                "s3_l",
                "s1a_l",
                "s8812_l",
                "f6251_l",
                "f8959_l",
                "f8960_l",
                "f8995_l",
            )
        ):
            key = key.replace("_l", "_", 1)
        if key in NAMES:
            nodes[col] = NAMES[key]
    return nodes


def _expected(cell):
    return pytest.approx(float(Decimal(cell.removeprefix("PROV_"))), abs=1e-8, rel=0)


@pytest.mark.parametrize("row", CASES, ids=lambda r: "provisional-" + r["case_id"])
def test_benefits(loaded, row):
    """Check the worksheet and reached downstream transfers."""
    facts, args = _request(loaded, row)
    nodes = _nodes(row)
    assert {
        "ssb_l18",
        "f1040_6a",
        "f1040_6b",
        "f1040_11a",
        "f1040_15",
        "f1040_16",
        "f1040_24a",
    } <= nodes.keys()
    result = _evaluate_prepared(
        loaded,
        _prepared(loaded, facts, args),
        additional_outputs=nodes
        | {
            "apart": "wages_L6d_apart",
            "4a": "wages_L4a_ira",
            "5a": "wages_L5a_pension",
        },
    )
    assert {f"ssb_l{i}" for i in range(1, 19) if row[f"ssb_l{i}"]} <= nodes.keys()
    if row["schR_l13a"]:
        assert {"schR_l13a", "schR_l13c", "schR_l18"} <= nodes.keys()
    if row["group"] == "F":
        assert {"s8812_l13", "s8812_l14", "f1040_19", "f1040_28"} <= nodes.keys()
        assert result["L27a"] == 0
        assert result["L28"] == _expected(row["f1040_28"])
    assert result["apart"] == int(row["f1040_6d"] == "X")
    # The deriver stores gross receipts even where draft 1040 pp. 29-30
    # leave the form line blank. Check both the receipt and its placement.
    for line in ("4", "5"):
        gross = Decimal(row[f"f1040_{line}a"])
        taxable = Decimal(row[f"f1040_{line}b"])
        assert result[line + "a"] == float(gross if gross > taxable else 0)
    for key in nodes:
        assert result[key] == _expected(row[key]), key
    assert result_2026(loaded, facts, **args).federal_total_tax == _expected(
        row["f1040_24a"]
    )


@pytest.mark.parametrize("row", MISSING, ids=lambda r: r["case_id"])
def test_living_required(loaded, row):
    """Ask even if the answers agree, except with no benefits."""
    facts, args = _request(loaded, row)
    if args["social_security_benefits"]:
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert (error.value.stage, error.value.field) == (
            "prepare",
            "lived_with_spouse",
        )
    else:
        assert result_2026(loaded, facts, **args).federal_total_tax == _expected(
            row["miss_apart_24a"]
        )
    for lived, branch in ((True, "together"), (False, "apart")):
        nodes = {
            "schR": NAMES["schr_22"],
            **{k: NAMES["f1040_" + k] for k in ("6b", "15", "24a")},
        }
        result = _evaluate_prepared(
            loaded,
            _prepared(loaded, facts, args | {"lived_with_spouse": lived}),
            additional_outputs=nodes,
        )
        for k in nodes:
            assert result[k] == _expected(row[f"miss_{branch}_{k}"]), k


@pytest.mark.parametrize("row", PUBLISHED, ids=lambda row: row["case_id"])
def test_pub915_worksheet(loaded, row):
    """Replay only the published worksheet, using its supplied combined income and adjustment."""
    # Use the raw wage and Schedule 1 deduction inputs solely to deliver
    # worksheet lines 3 and 6. Example 2 has an IRA deduction. No HSA
    # is inferred and no other line of a synthetic return is an oracle.
    inputs = dict.fromkeys(loaded.graph.input_names(), 0)
    for node, key in (
        ("wages_L6a_benefits", "f1040_6a"),
        ("wages_First", "ssb_l3"),
        ("wages_L2a_exempt_interest", "ssb_l4"),
        ("us_form_8889_L2A_directA", "ssb_l6"),
    ):
        assert node in inputs
        inputs[node] = float(row[key])
    prepared = PreparedDevelopmentInputs(
        STATUS[row["in_fs"]],
        inputs,
        allow_nonzero=tuple(loaded.coverage["ordinary_income"]["allow_nonzero"]),
    )
    nodes = _nodes(row)
    result = _evaluate_prepared(loaded, prepared, additional_outputs=nodes)
    for key in nodes:
        assert result[key] == _expected(row[key]), key
    assert result["f1040_6b"] == _expected(row["pub_expected_6b"].split()[0])


def test_benefits_zip(loaded):
    """Compare the same inputs and transfers in a heterogeneous batch."""
    assert (len(ROWS), len(CASES), len(MISSING), len(PUBLISHED)) == (160, 122, 31, 6)
    requests = [_request(loaded, r) for r in CASES]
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
        ("federal_adjusted_gross_income", "f1040_11a"),
        ("federal_taxable_income", "f1040_15"),
        ("federal_amt", "f6251_l11"),
        ("federal_total_tax", "f1040_24a"),
        ("federal_child_tax_credit", "f1040_19"),
    ):
        for actual, row in zip(frame[field], CASES, strict=True):
            assert actual == _expected(row[key]), row["case_id"]


def test_living_batch(loaded):
    """One cent of benefits requires an answer at the original batch position."""
    facts, args = _request(
        loaded, next(r for r in MISSING if Decimal(r["in_B_filer"]) == Decimal(".01"))
    )
    with pytest.raises(BatchRefusal) as error:
        evaluate_returns_2026(
            loaded,
            [facts, facts],
            mode="zip",
            **(args | dict(lived_with_spouse=[False, None])),
        )
    assert (error.value.row_index, error.value.field) == (1, "lived_with_spouse")


def test_benefit_admission(loaded):
    """Neither a missing household fact nor a false one can stand for confirmation."""
    facts, args = _request(loaded, next(r for r in CASES if r["group"] == "F"))
    policy = loaded.coverage["retirement"]
    for key in (*policy["benefit_confirmations"], *policy["child_confirmations"]):
        for flags in (
            facts.retirement | {key: False},
            {k: v for k, v in facts.retirement.items() if k != key},
        ):
            with pytest.raises(DevelopmentRefusalError) as error:
                result_2026(loaded, replace(facts, retirement=flags), **args)
            assert (error.value.stage, error.value.field) == (
                "admit",
                "retirement." + key,
            )
    for key, invalid in (
        ("social_security_benefits", (-1, True, Decimal("0.001"), 1250001)),
        ("num_dependents", (True, 3)),
        ("num_ctc_dependents", (None, True, 0)),
        ("eitc_eligible", (None, True)),
    ):
        for value in invalid:
            with pytest.raises(DevelopmentRefusalError) as error:
                result_2026(loaded, facts, **(args | {key: value}))
            assert error.value.field == key


def test_living_boolean(loaded):
    """An unanswered question or a truthy substitute cannot select either worksheet."""
    facts, args = _request(
        loaded, next(r for r in MISSING if r["in_B_filer"] == "0.01")
    )
    del args["lived_with_spouse"]
    for choice in ({}, {"lived_with_spouse": 1}, {"lived_with_spouse": "no"}):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **(args | choice))
        assert (error.value.stage, error.value.field) == (
            "prepare",
            "lived_with_spouse",
        )


def test_child_credit_scope(loaded):
    """Both supported counts compute before the three-child payroll branch."""
    facts, args = _request(loaded, next(r for r in CASES if r["group"] == "F"))
    two = _prepared(loaded, facts, args | dict(num_dependents=2, num_ctc_dependents=2))
    outputs = _evaluate_prepared(
        loaded, two, additional_outputs={"count": NAMES["s8812_4"]}
    )
    assert outputs["count"] == 2
    assert outputs["L27a"] == 0
