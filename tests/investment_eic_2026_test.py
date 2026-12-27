"""Independent 2026 EIC investment, age and separated-spouse cases."""

import csv
from dataclasses import replace
from datetime import date
from decimal import Decimal
from pathlib import Path

import pytest

from tests.development_runner import (
    DevelopmentRefusalError,
    _evaluate_prepared,
    load_development_year,
)
from tests.fixtures.development_preparation import (
    SCALAR,
    CombinedFacts,
    InvestmentEIC,
    WageOwners,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import NODES

pytestmark = pytest.mark.requires_graph
with (Path(__file__).parent / "fixtures/eic-actc-2026/investment/cases.csv").open(
    encoding="utf-8"
) as stream:
    ROWS = list(csv.DictReader(stream))


@pytest.fixture(scope="module")
def loaded():
    """Use the private development graph."""
    return load_development_year(2026)


def _request(loaded, row):
    status = {
        "S": "Single",
        "J": "Married/Joint",
        "H": "Head_of_House",
        "M": "Married/Sep",
        "Q": "Widow(er)",
    }[row["status"]]
    policy = loaded.coverage["preferential_income"]
    ordinary = dict.fromkeys(policy["confirmations"], True)
    del ordinary["NoCreditsBeyondAgeOrOtherTaxes"]
    if status == "Married/Sep":
        ordinary["SpouseNotItemizing"] = True

    def birth(who):
        age = row["age_" + who]
        return date(2026 - int(age), 1, 2) if age else None

    def answer(key):
        return {"Y": True, "N": False, "": None}[row["m_" + key]]

    spouse = Decimal(row["w2_spouse_box1"]) if status == "Married/Joint" else None
    facts = CombinedFacts(
        WageOwners(Decimal(row["w2_filer_box1"]), spouse, spouse),
        ordinary=ordinary,
        gains=dict.fromkeys(policy["gain_confirmations"], True),
        investment_eic=InvestmentEIC(
            dict.fromkeys(loaded.coverage["investment_eic"]["confirmations"], True),
            birth("filer"),
            birth("spouse"),
            answer("same_residence_last6"),
            answer("legal_separation_decree"),
            answer("apart_at_year_end"),
        ),
    )
    children = int(row["n_children"])
    dividends = Decimal(row["ordinary_dividends_all_qualified"])
    return facts, dict(
        year=2026,
        filing_status=status,
        w2_income=Decimal(row["W"]),
        taxable_interest=Decimal(row["I_taxable_interest"]),
        tax_exempt_interest=Decimal(row["tax_exempt_interest"]),
        ordinary_dividends=dividends,
        qualified_dividends=dividends,
        rental_income=Decimal(row["passive_rental_net_schE26"]),
        short_term_capital_gains=Decimal(row["schD_net_short_term"]),
        long_term_capital_gains=Decimal(row["schD_net_long_term"]),
        filer_65_or_older=int(row["age_filer"]) >= 65,
        spouse_65_or_older=int(row["age_spouse"] or 0) >= 65,
        num_dependents=children,
        num_ctc_dependents=children,
        num_eitc_children=children,
    )


def _nodes():
    nodes = {
        k: v
        for k, v in NODES.items()
        if k.startswith(("f1040_", "s1_", "s1a_"))
        and (k in ROWS[0] or "PROV_" + k in ROWS[0])
    }
    nodes.update(
        {
            "f1040_7a": "us_schedule_d_Allowed",
            "eic_invest_income": "refunds_Investment",
            "eicA_1": "wages_L1z_earned",
            "eicA_2": "refunds_A2",
            "eicA_3": "us_1040_L11a_agi",
            "eicA_5": "refunds_A5",
            "eicA_6": "refunds_L27a_eic",
            "s8812_1": "us_1040_L11a_agi",
            "s8812_13": "us_form_8812_Limit_worksheet_a",
        }
    )
    for line, label in enumerate(
        (
            "modified",
            "children",
            "child_credit",
            "others",
            "other_credit",
            "combined",
            "threshold",
            "excess",
            "reduction",
            "remaining",
        ),
        3,
    ):
        nodes[f"s8812_{line}"] = f"us_form_8812_L{line}_{label}"
    nodes["s8812_14"] = nodes["f1040_19"]
    for line, label in zip(
        (
            "16a",
            "16b",
            "17",
            "18a",
            "19",
            "20",
            "21",
            "22",
            "23",
            "24",
            "25",
            "26",
            "27",
        ),
        (
            "unused",
            "cap",
            "available",
            "earned",
            "excess",
            "earned_credit",
            "withheld",
            "other",
            "taxes",
            "offset",
            "net",
            "larger",
            "additional",
        ),
        strict=True,
    ):
        nodes["s8812_" + line] = f"refunds_L{line}_{label}"
    return nodes


LINES = _nodes()


@pytest.mark.parametrize("row", ROWS, ids=lambda r: "provisional-8812-" + r["case_id"])
def test_investment_eic(loaded, row):
    """Compare reached EIC, Schedule 8812 and 1040 lines on each independent row."""
    facts, args = _request(loaded, row)
    if row["eic_outcome"] == "unknown_fact":
        with pytest.raises(DevelopmentRefusalError) as exc:
            result_2026(loaded, facts, **args)
        assert (exc.value.stage, exc.value.field) == ("prepare", "separation_agreement")
        return
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    lines = _evaluate_prepared(
        loaded, prepared, additional_outputs=LINES | {"branch": "refunds_IIB"}
    )
    for key in (*LINES, "L24a", "L27a", "L28"):
        column = "f1040_" + key[1:] if key.startswith("L") else key
        expected = row.get("PROV_" + column) or row.get(column)
        if expected:
            assert lines[key] == pytest.approx(float(expected), abs=1e-8, rel=0), column
    route = row["PROV_s8812_IIB_route"]
    if route:
        assert lines["branch"] == int(route == "Part II-B")
    assert lines["L27a"] == float(row["f1040_27a"])
    result = result_2026(loaded, facts, **args)
    assert result.federal_earned_income_credit == lines["L27a"]
    assert result.federal_total_tax == lines["L24a"]


def test_eic_zip(loaded):
    """Keep the EIC and total for each admitted household in input order."""
    rows = [r for r in ROWS if r["eic_outcome"] != "unknown_fact"]
    assert len(rows) == 209
    facts, args = zip(*(_request(loaded, r) for r in rows), strict=True)
    batch = evaluate_returns_2026(
        loaded, list(facts), mode="zip", **{k: [a[k] for a in args] for k in args[0]}
    )
    assert batch["federal_total_tax"].to_list() == pytest.approx(
        [float(r["PROV_f1040_24a"]) for r in rows], abs=1e-8, rel=0
    )
    assert batch["federal_earned_income_credit"].to_list() == [
        float(r["f1040_27a"]) for r in rows
    ]


def test_separate_alternative(loaded):
    """Both a written separation and separate homes at year end can establish eligibility."""
    facts, args = _request(
        loaded, next(r for r in ROWS if r["case_id"] == "C-M1-only6-same")
    )

    def credit(agreement, apart):
        policy = replace(
            facts.investment_eic,
            separation_agreement=agreement,
            apart_at_year_end=apart,
        )
        return result_2026(
            loaded, replace(facts, investment_eic=policy), **args
        ).federal_earned_income_credit

    assert credit(True, True) > 0
    assert credit(False, True) == credit(True, False) == 0
    with pytest.raises(DevelopmentRefusalError) as exc:
        credit(True, None)
    assert exc.value.field == "apart_at_year_end"


@pytest.mark.parametrize(
    ("name", "bad_value"),
    [
        ("num_eitc_children", None),
        ("num_ctc_dependents", 1),
        ("num_dependents", True),
        ("eitc_eligible", True),
        ("filer_65_or_older", True),
        ("incentive_stock_option_gains", 1),
    ],
)
def test_scope(loaded, name, bad_value):
    """Do not infer child counts or override eligibility with the released flag."""
    facts, args = _request(loaded, ROWS[0])
    args[name] = bad_value
    with pytest.raises(DevelopmentRefusalError) as exc:
        result_2026(loaded, facts, **args)
    assert exc.value.field == name


def test_missing_confirmation(loaded):
    """Every additional credit confirmation must be present and affirmative."""
    facts, args = _request(loaded, ROWS[0])
    for key in facts.investment_eic.confirmations:
        flags = dict(facts.investment_eic.confirmations)
        flags.pop(key)
        policy = replace(facts.investment_eic, confirmations=flags)
        with pytest.raises(DevelopmentRefusalError) as exc:
            result_2026(loaded, replace(facts, investment_eic=policy), **args)
        assert exc.value.field == "confirmations." + key
