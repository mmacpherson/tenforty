"""Private 2026 ordinary income with Schedule A, AMT and the age credit."""

import csv
from decimal import Decimal
from pathlib import Path

import pytest

from tenforty import FederalItemized
from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.development_preparation import (
    SCALAR,
    BatchRefusal,
    CombinedFacts,
    WageOwners,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import AGE, INVESTMENT, ITEMIZED, STATUS

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/ordinary-itemized-2026"
ABS = 1e-8

LINES = {
    **ITEMIZED,
    **AGE,
    **INVESTMENT,
    "std_amount": "us_schedule_a_Standard",
    "itemized_after_overall": "us_schedule_a_L18_itemized",
    "overall_screen_threshold": "us_schedule_a_IDW5",
    "f6251_4_before_mfs_adj": "us_form_6251_Before",
    "f8960_13_magi": INVESTMENT["f8960_13"],
    "s1a_37": ITEMIZED["f1040_11b"],
}


@pytest.fixture(scope="module")
def loaded():
    """Use the authenticated development graph for both prepared and batch calls."""
    return load_development_year(2026)


def _credits():
    with (ROOT / "credits/cases.csv").open(encoding="utf-8") as stream:
        rows = list(csv.DictReader(stream))
    assert len(rows) == 78
    return rows


def _request(loaded, row):
    policy = loaded.coverage["ordinary_itemized"]
    flags = dict.fromkeys(policy["confirmations"], True)
    item = {k: flags.pop(k) for k in policy["deduction_confirmations"]}
    if row["status"] == "M":
        flags[
            "SpouseItemizes"
            if row["spouse_itemizes"] == "yes"
            else "SpouseNotItemizing"
        ] = True
    spouse = 0 if row["status"] == "J" else None
    facts = CombinedFacts(
        WageOwners(Decimal(row["W"]), spouse, spouse), ordinary=flags, itemized=item
    )
    args = dict(
        year=2026,
        filing_status=STATUS[row["status"]],
        w2_income=Decimal(row["W"]),
        standard_or_itemized=row["election"],
        eitc_eligible=False,
        filer_65_or_older=row["filer_dob"] < "1962-01-02",
        spouse_65_or_older=bool(row["spouse_dob"] and row["spouse_dob"] < "1962-01-02"),
        lived_with_spouse={"yes": False, "no": True, "": None}[
            row["lived_apart_all_2026"]
        ],
        state_and_local_taxes=Decimal(row["T"]),
        federal_itemized=FederalItemized(
            regular_tax=float(row["R"]), amt=float(row["A"])
        ),
        incentive_stock_option_gains=Decimal(row["X"]),
        ordinary_dividends=Decimal(row["D"]),
        taxable_interest=Decimal(row["I"]),
        rental_income=Decimal(row["P"]),
        schedule_1_income=Decimal(row["N"]),
    )
    return facts, args


def _expected(row):
    cells = {}
    for key, cell in row.items():
        if not cell:
            continue
        name = (
            key.removeprefix("PROV_")
            .lower()
            .replace("sch", "s")
            .replace("sr_", "schr_")
            .replace("sb_", "schb_")
        )
        if name in LINES:
            assert name not in cells
            cells[name] = float(cell)
    return cells


@pytest.mark.parametrize(
    "row", _credits(), ids=lambda r: "provisional-schedule-a-" + r["id"]
)
def test_credit_lines(loaded, row):
    """Keep skipped cells distinct from explicit zeros and test the actual election."""
    facts, args = _request(loaded, row)
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    expected = _expected(row)
    actual = _evaluate_prepared(
        loaded,
        prepared,
        additional_outputs={k: LINES[k] for k in expected}
        | {"selected": "us_schedule_a_Selected", "elect": "us_schedule_a_Elect"},
    )
    assert actual["selected"] == int(row["deduction_selected"] == "Itemized")
    assert actual["elect"] == int(row["schA_19_elect_below_std"] == "X")
    for name, amount in expected.items():
        assert actual[name] == pytest.approx(amount, abs=ABS, rel=0), name
    result = result_2026(loaded, facts, **args)
    assert result.federal_total_tax == pytest.approx(
        expected["f1040_24a"], abs=ABS, rel=0
    )


def test_credit_zip(loaded):
    """Exercise the entire age-credit grid through one mixed-status batch."""
    rows = _credits()
    requests = [_request(loaded, r) for r in rows]
    frame = evaluate_returns_2026(
        loaded,
        [f for f, _ in requests],
        mode="zip",
        **{k: [v[k] for _, v in requests] for k in requests[0][1]},
    )
    assert frame["federal_total_tax"].to_list() == pytest.approx(
        [float(r["f1040_24a"]) for r in rows], abs=ABS, rel=0
    )


def test_missing_living_answer_follows_auto_election(loaded):
    """Vary only the raw component amount and keep original row coordinates."""
    row = next(
        r
        for r in _credits()
        if r["shape"] == "M65apart"
        and r["election"] == "Auto"
        and r["spouse_itemizes"] == "no"
        and not Decimal(r["X"])
    )
    facts, args = _request(loaded, row)
    args["lived_with_spouse"] = None
    result_2026(loaded, facts, **args)
    more = FederalItemized(regular_tax=30_000, amt=30_000)
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, facts, **(args | {"federal_itemized": more}))
    assert (error.value.stage, error.value.field) == ("evaluate", "lived_with_spouse")
    with pytest.raises(BatchRefusal) as batch:
        evaluate_returns_2026(
            loaded,
            facts,
            mode="zip",
            **(args | {"federal_itemized": [args["federal_itemized"], more]}),
        )
    assert (batch.value.row_index, batch.value.field) == (1, "lived_with_spouse")
