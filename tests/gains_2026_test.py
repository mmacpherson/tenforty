"""Independent 2026 Schedule D, line 16 and preferential AMT worksheet cases."""

import csv
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest
from hypothesis import given
from hypothesis import strategies as st

from tenforty import FederalItemized
from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.development_preparation import (
    SCALAR,
    CombinedFacts,
    WageOwners,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.gain_lines_2026 import LINES
from tests.fixtures.ordinary_lines_2026 import STATUS

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/gains-2026"
ABS = 1e-8


def _expected(row):
    for key, v in row.items():
        if not v or key.startswith(("STAT1_", "STAT2_", "PROV_L10_")):
            continue
        if key == "schD_20" and v == "Yes (QDCGTW)":
            v = "Yes"
        k = (
            key.removeprefix("PROV_")
            .lower()
            .replace("sch", "s")
            .replace("_l", "_")
            .replace("qdcg_", "qdcgtw_")
        )
        if "regular_route" in row:
            # This set uses schD for the form and SD for its tax worksheet.
            if key.startswith("PROV_SD_"):
                k = k.replace("sd_", "sdtw_")
            k = k.replace("qd_", "qdcgtw_").replace("saltws_", "sw_")
        if k[0].isdigit():
            k = "f" + k
        if k in LINES:
            yield k, (int(v == "Yes") if v in ("Yes", "No") else float(v))


def _cases():
    for group, count in (
        ("net", 75),
        ("qualified", 133),
        ("special", 77),
        ("amt", 101),
        ("amt-transfer", 6),
        ("itemized", 94),
    ):
        with (ROOT / group / "cases.csv").open(encoding="utf-8") as stream:
            rows = list(csv.DictReader(stream))
        assert len(rows) == count
        yield from rows


ROWS = list(_cases())


@pytest.fixture(scope="module")
def loaded():
    """Load the checked development graph for scalar and batch evaluation."""
    return load_development_year(2026)


def _request(loaded, row):
    status = row["status"]
    itemizing = "election" in row
    policy = loaded.coverage[
        "preferential_itemized" if itemizing else "preferential_income"
    ]
    flags = dict.fromkeys(policy["confirmations"], True)
    if status == "M":
        flags[
            "SpouseItemizes"
            if row.get("spouse_itemizes") == "Y"
            else "SpouseNotItemizing"
        ] = True
    spouse = 0 if status == "J" else None
    deductions = (
        {key: flags.pop(key) for key in policy["deduction_confirmations"]}
        if itemizing
        else None
    )
    facts = CombinedFacts(
        WageOwners(Decimal(row["W"]), spouse, spouse),
        ordinary=flags,
        itemized=deductions,
        gains=dict.fromkeys(policy["gain_confirmations"], True),
    )
    return facts, dict(
        year=2026,
        standard_or_itemized=row.get("election", "Auto"),
        state_and_local_taxes=Decimal(row.get("T", "0")),
        federal_itemized=FederalItemized(
            regular_tax=float(row["R"]), amt=float(row["A"])
        )
        if itemizing
        else None,
        filer_65_or_older=row.get("filer_age") == "65",
        filer_blind=row.get("filer_blind") == "Y",
        qualified_tips=Decimal(row.get("tips", "0")),
        qualified_overtime=Decimal(row.get("overtime", "0")),
        vehicle_loan_interest=Decimal(row.get("vehicle_interest", "0")),
        filing_status=STATUS[status],
        eitc_eligible=False,
        w2_income=Decimal(row["W"]),
        ordinary_dividends=Decimal(row["O"]),
        qualified_dividends=Decimal(row["QD"]),
        short_term_capital_gains=Decimal(row["ST"]),
        long_term_capital_gains=Decimal(row["LT"]),
        collectibles_gain=Decimal(row["C"]),
        unrecaptured_section_1250_gain=Decimal(row["U"]),
        incentive_stock_option_gains=Decimal(row["X"]),
    )


def _control(row):
    return row["status"] == "M" and Decimal(row["W"]) > 640200


def _prepared(loaded, facts, args):
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    return _prepare(loaded, facts, bound.arguments)


@pytest.mark.parametrize(
    "row",
    ROWS,
    ids=lambda r: (
        "provisional-" + ("addback-control-" if _control(r) else "") + r["id"]
    ),
)
def test_preferential_lines(loaded, row):
    """Compare each populated line, the selected route and the prepared result."""
    facts, args = _request(loaded, row)
    cells = list(_expected(row))
    expected = dict(cells)
    assert len(cells) == len(expected)
    assert {"f1040_15", "f1040_16", "f1040_24a"} <= expected.keys()
    if _control(row):
        with pytest.raises(DevelopmentRefusalError) as refusal:
            result_2026(loaded, facts, **args)
        assert (refusal.value.stage, refusal.value.field) == ("prepare", "w2_income")
        # Exercise the draft MFS add-back only below the private adapter.
        prepared = _prepared(
            loaded, replace(facts, owners=WageOwners(0)), args | {"w2_income": 0}
        )
        nodes = loaded.coverage["input_nodes"]
        prepared = replace(
            prepared,
            node_inputs=prepared.node_inputs
            | {nodes[k]: float(row["W"]) for k in ("wages_First", "wages_FirstMed")},
        )
    else:
        prepared = _prepared(loaded, facts, args)
        result = result_2026(loaded, facts, **args)
        assert result.federal_total_tax == pytest.approx(
            expected["f1040_24a"], abs=ABS, rel=0
        )
    actual = _evaluate_prepared(
        loaded,
        prepared,
        additional_outputs={k: LINES[k] for k in expected}
        | {
            "itemized": "us_schedule_a_Selected",
            "elect": "us_schedule_a_Elect",
            "over": "us_schedule_a_Over",
            "special": "us_schedule_d_Special",
            "preferred": "us_schedule_d_Preferential",
        },
    )
    route = row.get("route", row.get("PROV_route"))
    if "line4_minus_TI" in row:
        route = route.partition(" (")[0]
        assert actual["f6251_13"] == pytest.approx(expected["qdcgtw_4"], abs=ABS, rel=0)
        assert actual["f6251_11"] > 0
    if "regular_route" in row:
        route = {
            "QDCG Tax Worksheet": "QDCGTW",
            "Schedule D Tax Worksheet": "SDTW",
            "Tax Computation Worksheet": "TT/TCW",
        }[row["regular_route"]]
        assert actual["itemized"] == int(row["selection"] == "Itemized")
        assert actual["over"] == 0
        if row["PROV_SA_19_box"]:
            assert actual["elect"] == int(row["PROV_SA_19_box"] == "Yes")
        assert (actual["sa_18_screen_measure"] > 384350) == (
            row["PROV_SA_18_screen_yes"] == "Yes"
        )
        if row["PROV_SA_18_screen_yes"] == "Yes":
            assert row["PROV_IDW_6"] == "No"
            assert actual["idw_4"] <= actual["idw_5"]
    assert route in ("SDTW", "QDCGTW", "TT/TCW")
    assert actual["special"] == int(route == "SDTW")
    assert actual["preferred"] == int(route != "TT/TCW")
    for k, value in expected.items():
        assert actual[k] == pytest.approx(value, rel=0, abs=ABS), k


def test_gain_zip(loaded):
    """Mix statuses and both worksheet routes in the same batch."""
    rows = [r for r in ROWS if not _control(r)]
    requests = [_request(loaded, r) for r in rows]
    frame = evaluate_returns_2026(
        loaded,
        [f for f, _ in requests],
        mode="zip",
        **{k: [v[k] for _, v in requests] for k in requests[0][1]},
    )
    assert frame["federal_total_tax"].to_list() == pytest.approx(
        [dict(_expected(r))["f1040_24a"] for r in rows], abs=ABS, rel=0
    )


@pytest.mark.parametrize(
    ("updates", "field"),
    [
        (dict(short_term_capital_gains=-0.01), "short_term_capital_gains"),
        (dict(collectibles_gain=10000.01), "long_term_capital_gains"),
        (dict(unrecaptured_section_1250_gain=0.01), "long_term_capital_gains"),
        (dict(collectibles_gain=-1), "collectibles_gain"),
        (dict(qualified_dividends=-1), "qualified_dividends"),
        (dict(long_term_capital_gains=10000.001), "long_term_capital_gains"),
        (dict(incentive_stock_option_gains=1500000.01), "incentive_stock_option_gains"),
        (dict(filing_status="Married/Sep", w2_income=640200), "income"),
    ],
)
def test_invalid_gain(loaded, updates, field):
    """A loss with either special part requires unsupported character netting."""
    facts, args = _request(loaded, ROWS[0])
    args.update(
        short_term_capital_gains=0,
        long_term_capital_gains=10000,
        collectibles_gain=10000,
    )
    if field == "income":
        facts = replace(
            facts,
            owners=WageOwners(640200),
            ordinary=facts.ordinary | {"SpouseNotItemizing": True},
        )
    with pytest.raises(DevelopmentRefusalError) as e:
        result_2026(loaded, facts, **(args | updates))
    assert e.value.field == field


@pytest.mark.parametrize(
    "flag",
    [
        "EligibleQualifiedDividends",
        "FinalScheduleDComponents",
        "NoForm4952OrBasisDifference",
        "AcceptDraftGainWorksheets",
    ],
)
@pytest.mark.parametrize("answer", [False, None])
def test_requires_gain_scope(loaded, flag, answer):
    """Refuse a missing or negative answer to each scope question."""
    facts, args = _request(loaded, ROWS[0])
    gains = dict(facts.gains)
    if answer is None:
        del gains[flag]
    else:
        gains[flag] = answer
    with pytest.raises(DevelopmentRefusalError, match=flag):
        result_2026(loaded, replace(facts, gains=gains), **args)


@given(
    status=st.sampled_from(tuple(STATUS)),
    w=st.integers(0, 500_000_000),
    dividends=st.integers(0, 125_000_000),
)
def test_zero_gains_reduce_to_ordinary(loaded, status, w, dividends):
    """Zero components preserve assignments, income and taxes across statuses."""
    if status == "M":
        w = min(w, 64_020_000)
    facts, args = _request(
        loaded,
        ROWS[0] | dict(status=status, W=str(Decimal(w) / 100), O="0", ST="0", LT="0"),
    )
    args["ordinary_dividends"] = (
        min(dividends, 64_020_000 - w if status == "M" else dividends) / 100
    )
    ordinary = replace(facts, gains=None)
    assert _prepared(loaded, facts, args) == _prepared(loaded, ordinary, args)
    assert result_2026(loaded, facts, **args) == result_2026(loaded, ordinary, **args)


def test_qualified_floor_and_owner_checks(loaded):
    """Normalize total dividends and reject incompatible groups."""
    facts, args = _request(loaded, ROWS[0])
    args.update(qualified_dividends=6000, ordinary_dividends=100)
    assert _prepared(loaded, facts, args) == _prepared(
        loaded, facts, args | {"ordinary_dividends": 6000}
    )
    with pytest.raises(DevelopmentRefusalError, match="Missing required confirmations"):
        result_2026(loaded, replace(facts, itemized={}), **args)
    for extra in (dict(business={}), dict(ordinary=None)):
        with pytest.raises(DevelopmentRefusalError) as err:
            result_2026(loaded, replace(facts, **extra), **args)
        assert err.value.field == "facts.gains"


@given(
    status=st.sampled_from(tuple(STATUS)),
    cents=st.integers(0, 30_000_000),
    taxes=st.integers(0, 8_000_000),
    other=st.integers(0, 8_000_000),
)
def test_zero_gains_preserve_schedule_a(loaded, status, cents, taxes, other):
    """Drop the gain group and keep both the elected deduction and the result."""
    row = ROWS[0] | dict(
        status=status,
        W=str(Decimal(cents) / 100),
        election="Auto",
        R=str(Decimal(other) / 100),
        A="0",
        T=str(Decimal(taxes) / 100),
        ST="0",
        LT="0",
    )
    facts, args = _request(loaded, row)
    ordinary = replace(facts, gains=None)
    assert _prepared(loaded, facts, args) == _prepared(loaded, ordinary, args)
    assert result_2026(loaded, facts, **args) == result_2026(loaded, ordinary, **args)


def test_gains_move_itemized_return_across_both_guards(loaded):
    """A cent of LT gain can cross section 68 or the separate add-back threshold."""
    for status, wages, election, stage, field in [
        ("S", 640600, "Auto", "evaluate", "us_schedule_a_Over"),
        ("M", 640200, "Standard", "prepare", "income"),
    ]:
        facts, args = _request(
            loaded,
            ROWS[0]
            | dict(
                status=status,
                W=str(wages),
                election=election,
                T="0",
                R="0",
                A="0",
                ST="0",
                LT="0",
            ),
        )
        if election == "Auto":
            # A gain alone cannot make an empty Schedule A relevant.
            result_2026(loaded, facts, **(args | dict(long_term_capital_gains=0.01)))
            args["state_and_local_taxes"] = Decimal("0.01")
        result_2026(loaded, facts, **args)
        with pytest.raises(DevelopmentRefusalError) as err:
            result_2026(loaded, facts, **(args | dict(long_term_capital_gains=0.01)))
        assert (err.value.stage, err.value.field) == (stage, field)


@pytest.mark.parametrize(
    "status,wages,dividends,short,long,base,total",
    [
        ("H", 90350, "6085.53", "-10685.35", "317480.23", 66200, 62247.81708),
        ("M", 65550, "15438.84", "-9677.90", "323229.22", 49450, 68859.55808),
    ],
)
def test_large_gain_at_table_edge(
    loaded, status, wages, dividends, short, long, base, total
):
    """Independent review calculations in active-business-2026/high/evidence.md."""
    facts, args = _request(
        loaded,
        dict(
            status=status,
            W=wages,
            O=dividends,
            QD=dividends,
            ST=short,
            LT=long,
            C=0,
            U=0,
            X=0,
        ),
    )
    result = _evaluate_prepared(
        loaded,
        _prepared(loaded, facts, args),
        additional_outputs={k: LINES[k] for k in ("qdcgtw_5", "f1040_24a")},
    )
    assert result["qdcgtw_5"] == base
    assert result["f1040_24a"] == pytest.approx(total, rel=0, abs=ABS)


@pytest.mark.parametrize(
    "status,wages,base", [("S", 65550, 49450), ("H", 90350, 66200)]
)
def test_large_gain_preserves_table_row(loaded, status, wages, base):
    """Hold the ordinary component fixed while increasing preferential income."""
    row = dict(status=status, W=wages, O=0, QD=0, ST=0, LT=0, C=0, U=0, X=0)
    facts, args = _request(loaded, row)
    control = _evaluate_prepared(
        loaded,
        _prepared(loaded, facts, args),
        additional_outputs={"regular": LINES["f1040_16"]},
    )
    for gain in range(300000, 1250001, 25000):
        for special in (0, 100):
            # D14 includes the collectibles, so reduce wages by the same amount.
            facts, args = _request(
                loaded,
                row
                | dict(
                    W=wages - special, O="6085.53", QD="6085.53", LT=gain, C=special
                ),
            )
            line, table = (
                ("sdtw_14", "sdtw_44") if special else ("qdcgtw_5", "qdcgtw_22")
            )
            result = _evaluate_prepared(
                loaded,
                _prepared(loaded, facts, args),
                additional_outputs={k: LINES[k] for k in (line, table)},
            )
            assert result[line] == base, (gain, line)
            assert result[table] == control["regular"], (gain, table)
