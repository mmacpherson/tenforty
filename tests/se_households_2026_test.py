"""2026 Schedule C profit only. See se-households-2026/evidence.md."""

import csv
import json
from dataclasses import replace
from decimal import Decimal
from fractions import Fraction
from pathlib import Path

import pytest

from tests.development_runner import (
    DEVELOPMENT_DIR,
    DevelopmentRefusalError,
    DevelopmentReturnRequest,
    admit_and_prepare,
    evaluate_development_return,
    load_development_year,
)

pytestmark = pytest.mark.requires_graph
DIR = Path(__file__).parent / "fixtures/se-households-2026"
with (DIR / "cases.csv").open(encoding="utf-8") as stream:
    CASES = list(csv.DictReader(stream))

REFUSALS = {
    **dict.fromkeys(("R01", "R02", "R03", "X-AGI-lo"), "us_schedule_1_LowAGI_eic"),
    "X-AGI-hi": "se_scope_LowSE_earnings",
    "R04": "se_scope_LowSE_earnings",
    **dict.fromkeys(("X-TIB-hi", "R18", "R19"), "se_scope_Ceiling"),
}


def _request(loaded, row):
    single = next(
        h for h in loaded.coverage["households"] if h["filing_status"] == "Single"
    )
    return DevelopmentReturnRequest(
        filing_status="Single",
        route="Ordinary",
        variant="self_employment",
        confirmations=dict.fromkeys(single["self_employment"]["confirm_true"], True),
        exclusions=dict.fromkeys(single["exclude_true"], True),
        w2_boxes={},
        variant_amounts={
            "primary": {"schedule_c_profit": Decimal(row["profit"])},
            # Rejected probes need a syntactically complete request. The
            # sentinel is never an expectation or a default in preparation.
            "return": {
                "provisional_line_13b": Decimal(row["F1040_L13b"])
                if row["admit"] == "yes"
                else 1
            },
        },
    )


def test_scope():
    """Require an explicit SE-only election, amount pair and all confirmations."""
    loaded = load_development_year(2026)
    assert len(CASES) == len({r["id"] for r in CASES}) == 25
    assert {r["id"] for r in CASES if r["admit"] == "no"} == REFUSALS.keys()
    (single,) = [h for h in loaded.coverage["households"] if "self_employment" in h]
    assert single["filing_status"] == "Single"
    policy = single["self_employment"]
    assert policy["no_w2"] is True
    assert policy["scope"]["max_pre_qbi_taxable"] == 201750
    assert policy["scope"]["min_se_earnings_and_agi"] == 19540
    assert policy["scope"]["minimum_deduction_excluded"] == 400
    assert set(policy["confirm_true"]) == set(
        """
    Under65 NotBlind NotClaimable NoDependents StandardDeduction NoCredits NoForm1062
    NoW2 ScheduleCLine31Only OneActiveDomesticQualifiedNonSSTB RegularNonfarmSEOnly
    NoChurchIncome NoOptionalMethodsOrExemptions NoOtherAdjustments
    NoOtherTaxesBeyondSEAndMedicare NoSchedule1AOrCharity NoQBICarryoversOrOtherQBIItems
    NoCooperativeREITOrPTP ProvisionalLine13bConfirmed""".split()
    )
    row = next(r for r in CASES if r["id"] == "R08")
    req = _request(loaded, row)
    evaluate_development_return(loaded, req)
    for kw in (
        {"variant": None},
        {"route": "Preferential"},
        {"filing_status": "Married/Joint"},
        {"w2_boxes": {"primary": {1: 0, 5: 0}}},
    ):
        with pytest.raises(DevelopmentRefusalError):
            admit_and_prepare(loaded, replace(req, **kw))
    for attr in ("confirmations", "exclusions", "variant_amounts"):
        facts = getattr(req, attr)
        for key in facts:
            changed = dict(facts)
            del changed[key]
            with pytest.raises(DevelopmentRefusalError):
                admit_and_prepare(loaded, replace(req, **{attr: changed}))
            if attr != "variant_amounts":
                changed[key] = False
                with pytest.raises(DevelopmentRefusalError):
                    admit_and_prepare(loaded, replace(req, **{attr: changed}))
    for bad in (-1, 0, Decimal("50000.001"), float("inf")):
        req.variant_amounts["primary"]["schedule_c_profit"] = bad
        with pytest.raises(DevelopmentRefusalError):
            admit_and_prepare(loaded, req)


LINES = {
    "SE_L4a": "us_schedule_se_L4a_adjusted_se_earnings",
    "SE_L6": "us_schedule_se_L6_se_earnings_subject_to_tax",
    "SE_L9": "us_schedule_se_L9_remaining_wage_base",
    "SE_L10": "us_schedule_se_L10_ss_tax",
    "SE_L11": "us_schedule_se_L11_medicare_tax",
    "SE_L12": "us_schedule_se_L12_se_tax",
    "SE_L13": "us_schedule_se_L13_se_tax_deduction",
    "S1_L3": "us_schedule_1_L3_business",
    "S1_L10": "us_schedule_1_L10_other_income",
    "S1_L15": "us_schedule_se_L13_se_tax_deduction",
    "S1_L26": "us_schedule_1_L26_adjustments",
    "F8959_L4": "us_form_8959_L4_total_medicare_wages",
    "F8959_L12": "us_form_8959_L12_additional_medicare_wages_rrta",
    "F8959_L13": "us_form_8959_L13_se_income",
    "F8959_L14": "us_form_8959_L14_threshold_se",
    "F8959_L16": "us_form_8959_L16_remaining_threshold",
    "F8959_L17": "us_form_8959_L17_se_subject_to_tax",
    "F8959_L18": "us_form_8959_L18_additional_medicare_se",
    "S2_L3": "us_schedule_2_L3_additional_tax",
    "S2_L15": "us_schedule_2_L15_subtotal",
    "S2_L17d": "us_schedule_2_L17d_medicare_total",
    "S2_L20": "us_schedule_2_L20_subtotal_two",
    "S2_L21": "us_schedule_2_L21_other_taxes",
    "TI_before_QBI": "se_scope_Before",
    **{
        f"F6251_L{k}": f"us_form_6251_A{k}" for k in ("1a", "1b", 4, 5, 6, 7, 9, 10, 11)
    },
    "F1040_L9": "wages_L9_income",
    "F1040_L11a": "us_1040_L11a_agi",
    "F1040_L12e": "wages_L12e_deduction",
    "F1040_L13b": "se_scope_Supplied",
    "F1040_L14": "us_1040_L14_deductions",
    "F1040_L15": "us_1040_L15_taxable_income",
    "F1040_L16": "us_1040_L16_ordinary_tax",
    "F1040_L17": "us_1040_L17_additional_income_tax",
    "F1040_L18": "us_1040_L18_tax_before_credits",
    "F1040_L22": "us_1040_L22_tax_after_credits",
    "F1040_L23": "us_schedule_2_L21_other_taxes",
}


@pytest.mark.parametrize("row", CASES, ids=lambda row: row["id"])
def test_profit(row):
    """Check each admitted carry and total or the specific first refusal."""
    from tenforty.graphlib import FilingStatus, Runtime

    loaded = load_development_year(2026)
    req = _request(loaded, row)
    runtime = Runtime(loaded.graph, FilingStatus.single())
    for k, v in admit_and_prepare(loaded, req).node_inputs.items():
        runtime.set(k, v)
    if row["id"] in REFUSALS:
        with pytest.raises(DevelopmentRefusalError) as error:
            evaluate_development_return(loaded, req)
        assert (error.value.stage, error.value.field) == (
            "evaluate",
            REFUSALS[row["id"]],
        )
        return
    assert row["QBI_deduction_basis"] == "stipulated"
    assert evaluate_development_return(loaded, req) == pytest.approx(
        float(row["F1040_L24a"]), abs=1e-8, rel=0
    )
    for field, node in LINES.items():
        assert runtime.eval(node) == pytest.approx(
            float(row[field]), abs=1e-8, rel=0
        ), field
    req.variant_amounts["return"]["provisional_line_13b"] += Decimal("0.00000001")
    with pytest.raises(DevelopmentRefusalError) as error:
        evaluate_development_return(loaded, req)
    assert error.value.field == "se_scope_Mismatch"


def test_isolated_ceiling():
    """The exact pre-QBI boundary is unreachable with whole-cent profit."""
    from tenforty.graphlib import FilingStatus, Graph, Runtime

    loaded = load_development_year(2026)
    row = next(r for r in CASES if r["id"] == "R08")
    inputs = admit_and_prepare(loaded, _request(loaded, row)).node_inputs
    raw = json.loads((DEVELOPMENT_DIR / "us_tax_graph_2026.json").read_bytes())
    (before,) = [n for n in raw["nodes"].values() if n.get("name") == "se_scope_Before"]
    with (DIR / "ceiling.csv").open(encoding="utf-8") as f:
        controls = list(csv.DictReader(f))
    assert [r["id"] for r in controls] == ["C-lo", "C-at", "C-hi"]
    for control in controls:
        income = Fraction(control["TI_before_QBI"])
        before["op"] = {
            "type": "literal",
            "value": {"n": str(income.numerator), "d": str(income.denominator)},
        }
        runtime = Runtime(Graph.from_json(json.dumps(raw)), FilingStatus.single())
        for name, value in inputs.items():
            runtime.set(name, value)
        assert (runtime.eval("se_scope_Ceiling") == 0) == (control["admit"] == "yes")


def test_minimum_is_excluded():
    """Synthetic probe below the EIC floor with at most $900 before QBI."""
    from tenforty.graphlib import FilingStatus, Runtime

    loaded = load_development_year(2026)
    row = {"profit": "17000", "admit": "no"}
    inputs = admit_and_prepare(loaded, _request(loaded, row)).node_inputs
    runtime = Runtime(loaded.graph, FilingStatus.single())
    for name, value in inputs.items():
        runtime.set(name, value)
    assert runtime.eval("se_scope_Minimum") > 0
