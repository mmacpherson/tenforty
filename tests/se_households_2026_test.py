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
from tests.fixtures.se_lines_2026 import LINES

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
    Under65 NotBlind NotClaimable ResidentAllYear NoDependents StandardDeduction NoCredits NoForm1062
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
        with pytest.raises(DevelopmentRefusalError) as refusal:
            admit_and_prepare(loaded, replace(req, **kw))
        assert (
            refusal.value.field
            == (
                {
                    "variant": "confirmations.NoAdditionalDeductions",
                    "route": "route",
                    "filing_status": "variant",
                    "w2_boxes": "w2_boxes.primary",
                }[next(iter(kw))]
            )
        )
    for attr in ("confirmations", "exclusions", "variant_amounts"):
        facts = getattr(req, attr)
        for key in facts:
            changed = dict(facts)
            del changed[key]
            with pytest.raises(DevelopmentRefusalError) as refusal:
                admit_and_prepare(loaded, replace(req, **{attr: changed}))
            assert refusal.value.field == f"{attr}.{key}"
            if attr != "variant_amounts":
                changed[key] = False
                with pytest.raises(DevelopmentRefusalError) as refusal:
                    admit_and_prepare(loaded, replace(req, **{attr: changed}))
                assert refusal.value.field == f"{attr}.{key}"
    for bad in (-1, 0, Decimal("50000.001"), float("inf")):
        req.variant_amounts["primary"]["schedule_c_profit"] = bad
        with pytest.raises(DevelopmentRefusalError) as refusal:
            admit_and_prepare(loaded, req)
        assert refusal.value.field == (
            "us_schedule_1_FirstBusiness"
            if bad == 0
            else "variant_amounts.primary.schedule_c_profit"
        )


@pytest.mark.parametrize("row", CASES, ids=lambda row: row["id"])
def test_profit(row):
    """Check each admitted carry and total or the specific first refusal."""
    from tenforty.graphlib import FilingStatus

    loaded = load_development_year(2026)
    req = _request(loaded, row)
    runtime = loaded.graph.runtime(FilingStatus.single())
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
    from tenforty.graphlib import FilingStatus
    from tests.development_runner import DevelopmentGraph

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
        runtime = DevelopmentGraph.from_json(json.dumps(raw)).runtime(
            FilingStatus.single()
        )
        for name, value in inputs.items():
            runtime.set(name, value)
        assert (runtime.eval("se_scope_Ceiling") == 0) == (control["admit"] == "yes")


def test_minimum_is_excluded():
    """Synthetic probe below the EIC floor with at most $900 before QBI."""
    from tenforty.graphlib import FilingStatus

    loaded = load_development_year(2026)
    row = {"profit": "17000", "admit": "no"}
    inputs = admit_and_prepare(loaded, _request(loaded, row)).node_inputs
    runtime = loaded.graph.runtime(FilingStatus.single())
    for name, value in inputs.items():
        runtime.set(name, value)
    assert runtime.eval("se_scope_Minimum") > 0
