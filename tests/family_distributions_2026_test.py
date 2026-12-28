"""Independent private 2026 family returns with distributions and Social Security."""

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
from tests.fixtures.benefit_lines_2026 import NAMES
from tests.fixtures.development_preparation import (
    SCALAR,
    BatchRefusal,
    CreditChain,
    FamilyCredits,
    InvestmentEIC,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.development_rates import marginal_rate_2026, marginal_rates_2026
from tests.fixtures.retirement_request_2026 import retirement_request

pytestmark = pytest.mark.requires_graph
with (
    Path(__file__).parent / "fixtures/family-credits-2026/distributions/cases.csv"
).open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))
CASES = [r for r in ROWS if r["kind"] != "alternative"]
WRITTEN = "P1.2-M-res-shared-thru-aug-written-sep"


@pytest.fixture(scope="module")
def loaded():
    """Use the authenticated development graph."""
    return load_development_year(2026)


def _request(loaded, row):
    joint = row["status"] == "J"
    facts, args = retirement_request(
        loaded,
        row
        | {
            "in_filing_status": row["status"],
            "in_W_filer": row["w2_p_box1"],
            "in_W_spouse": row["w2_s_box1"],
            "in_mfs_lived_apart_all_year": {
                "Y": "yes",
                "N": "no",
                "missing": "",
                "": "",
            }[row["in_m_lived_apart_all_year"]],
            "in_deduction_mode": "forced itemized"
            if row["in_deduction"] == "Itemized (forced)"
            else "Standard",
            "in_age_filer": row["in_primary_age"],
            "in_age_spouse": row["in_spouse_age"],
            "in_r13b_nonIRC_excluded": "0",
            "in_L": row["in_LT"],
            "in_unemployment": row["in_U"],
        },
    )
    del args["eitc_eligible"]
    ages = [int(n) for n in row["in_children"].split(";") if n]
    args.update(
        num_dependents=len(ages),
        num_ctc_dependents=sum(n < 17 for n in ages),
        num_eitc_children=sum(n < 19 for n in ages),
        social_security_benefits=Decimal(row["in_B"]),
        rental_income=Decimal(row["in_P"]),
        short_term_capital_gains=Decimal(row["in_ST"]),
    )
    cov = loaded.coverage
    flags = dict(facts.ordinary)
    del flags["NoCreditsBeyondAgeOrOtherTaxes"]
    retirement = dict(facts.retirement)
    if args["social_security_benefits"]:
        del flags["NoDisabilityOrNontaxableBenefits"]
        retirement.update(
            dict.fromkeys(cov["retirement"]["benefit_confirmations"], True)
        )
    credit = dict.fromkeys(cov["investment_eic"]["confirmations"], True)
    del (
        credit["OnlySameEligibleChildrenForCTCAndEIC"],
        credit["ChildrenInUSHomeAllYear"],
        credit["EachW2Boxes1And3And5Equal"],
    )
    if args["num_ctc_dependents"] < 3 or args["w2_income"] > 125000:
        del credit["NoAdditionalMedicareOrRailroadWithholding"]
    credit[cov["family_credits"]["payroll_confirmation"]] = True
    shared = {"Y": False, "N": True, "": None, "missing": None}[
        row["in_m_apart_last_6_months"]
    ]
    written = row["in_m_written_sep_and_apart_at_year_end"]
    # Only the together-all-year controls establish a shared year-end home.
    apart = None
    if shared is False or written == "Y":
        apart = True
    elif "-together-" in row["case_id"]:
        apart = False
    policy = FamilyCredits(
        credit,
        date(2026 - int(row["in_primary_age"]), 1, 2),
        date(2026 - int(row["in_spouse_age"]), 1, 2) if joint else None,
        shared_last_six_months=shared,
        apart_at_year_end=apart,
        # The file gives a written agreement but leaves its legal effect unknown.
        separation_agreement=None,
        family_confirmations=dict.fromkeys(
            cov["family_credits"]["confirmations"], True
        ),
    )
    return replace(
        facts, ordinary=flags, retirement=retirement, investment_eic=policy
    ), args


LINES = NAMES | {
    "f1040_24a": "us_1040_L24a_total_tax",
    "f1040_27a": "refunds_L27a_eic",
    "ss_untaxed": NAMES["schr_13a"],
    "eic_inv_total": "refunds_Investment",
    "eic_earned": "refunds_Earned",
    "eic_l2": "refunds_A2",
    "eic_l3_agi": NAMES["f1040_11a"],
    "eic_l6": "refunds_L27a_eic",
    "eic_l5": "refunds_A5",
    "clwa_1": NAMES["f1040_18"],
    "clwa_2": NAMES["f1040_20"],
    "clwa_3": NAMES["s8812_13"],
    "clwa_5": NAMES["s8812_13"],
    "q_1c": NAMES["f8995_1i_c"],
    "sr_clw_1": NAMES["clw_1"],
    "sr_clw_2": NAMES["clw_2"],
    "sr_clw_3": NAMES["clw_3"],
}
# Pub 915 Worksheet 1 includes a foreign exclusion line 5 (zero here).
for n in range(1, 20):
    if n != 5:
        LINES[f"ssw_{n}"] = NAMES[f"ssb_l{n if n < 5 else n - 1}"]
for source, destination in (
    ("sr_", "schr_"),
    ("s8_", "s8812_"),
    ("se_", "seF_l"),
    ("q_", "f8995_"),
    ("amt_", "f6251_"),
):
    for key, node in NAMES.items():
        if key.startswith(destination):
            LINES[source + key.removeprefix(destination)] = node


def _cells(row):
    return {k: float(v) for k, v in row.items() if v and k in LINES}


@pytest.mark.parametrize("row", CASES, ids=lambda r: "provisional-" + r["case_id"])
def test_family_distributions(loaded, row):
    """Check each primary reading, subject to the two missing residence facts."""
    facts, args = _request(loaded, row)
    if row["kind"] == "missing-fact" or row["case_id"] == WRITTEN:
        with pytest.raises(DevelopmentRefusalError) as caught:
            result_2026(loaded, facts, **args)
        assert (caught.value.stage, caught.value.field) == (
            "prepare",
            "separation_agreement"
            if row["case_id"] == WRITTEN
            else "lived_with_spouse",
        )
        if row["kind"] == "missing-fact":
            return
        facts = replace(
            facts,
            investment_eic=replace(facts.investment_eic, separation_agreement=True),
        )
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    cells = _cells(row)
    assert {
        "f1040_" + k
        for k in (
            "6b",
            "11a",
            "12e",
            "13a",
            "15",
            "16",
            "18",
            "19",
            "23",
            "24a",
            "27a",
            "28",
        )
    } <= cells.keys()
    actual = _evaluate_prepared(
        loaded,
        prepared,
        additional_outputs={k: LINES[k] for k in cells}
        | {"branch": "refunds_IIB", "apart": "wages_L6d_apart"},
    )
    for k, v in cells.items():
        if k == "s1a_39":
            # The form skips to line 41 at a nonpositive difference.
            # The file reports only the positive excess used on line 40.
            assert actual[k] == float(Decimal(row["s1a_37"]) - Decimal(row["s1a_38"]))
            assert max(0, actual[k]) == v
            continue
        assert actual[k] == v, (k, row["case_id"], actual[k], v)
    assert actual["branch"] == int(row["s8_iib_reached"] == "Y")
    assert actual["apart"] == int(row["f1040_6d_box"] == "Y")
    result = result_2026(loaded, facts, **args)
    assert result.federal_total_tax == cells["f1040_24a"]
    assert result.federal_earned_income_credit == cells["f1040_27a"]


def _case(case_id):
    return next(r for r in CASES if r["case_id"] == case_id)


@pytest.mark.parametrize(
    "row", [r for r in ROWS if r["kind"] == "alternative"], ids=lambda r: r["case_id"]
)
def test_alternate_reading_uses_same_facts(loaded, row):
    """Distinguish the readings on 6b or 28 using only the primary as the oracle."""
    primary = _case(row["case_id"].split("-alt-")[0])
    facts, args = _request(loaded, row)
    assert (facts, args) == _request(loaded, primary)
    key = "f1040_6b" if row["case_id"].endswith("-7703b") else "f1040_28"
    assert Decimal(primary[key]) != Decimal(row[key])
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    actual = _evaluate_prepared(
        loaded,
        _prepare(loaded, facts, bound.arguments),
        additional_outputs={key: LINES[key]},
    )
    assert actual[key] == float(primary[key])


def test_separate_residence_answers(loaded):
    """Sharing until August makes the state-law effect of the agreement material."""
    facts, args = _request(loaded, _case(WRITTEN))
    no = replace(
        facts, investment_eic=replace(facts.investment_eic, separation_agreement=False)
    )
    assert result_2026(loaded, no, **args).federal_earned_income_credit == 0
    with pytest.raises(BatchRefusal) as error:
        evaluate_returns_2026(
            loaded,
            [no, facts],
            mode="zip",
            **(args | dict(lived_with_spouse=[True, True])),
        )
    assert (error.value.row_index, error.value.field) == (1, "separation_agreement")
    apart, _ = _request(loaded, _case("P1.2-M-res-apart-all-year"))
    with pytest.raises(BatchRefusal) as error:
        evaluate_returns_2026(
            loaded,
            [apart, apart],
            mode="zip",
            **(args | dict(lived_with_spouse=[False, None])),
        )
    assert (error.value.row_index, error.value.field) == (1, "lived_with_spouse")


def test_distribution_confirmations_with_children(loaded):
    """The family facts cannot supply the character of a pension or benefits."""
    row = next(
        r
        for r in CASES
        if Decimal(r["in_pension_gross"]) > Decimal(r["in_pension_taxable"])
        and Decimal(r["in_B"])
    )
    facts, args = _request(loaded, row)
    for key in (
        "UntaxedPensionIsCodeCostRecovery",
        *loaded.coverage["retirement"]["benefit_confirmations"],
    ):
        flags = facts.retirement | {key: False}
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, replace(facts, retirement=flags), **args)
        assert error.value.field == "retirement." + key


def test_retirement_family_scope(loaded):
    """Care and saver credits require distribution history outside these facts."""
    facts, args = _request(loaded, _case("P1.1-H-W20000-c4-combined"))
    for credit in (
        InvestmentEIC(
            facts.investment_eic.confirmations, facts.investment_eic.filer_birth
        ),
        replace(facts.investment_eic, chain=CreditChain({}, 1, 200, 500)),
    ):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, replace(facts, investment_eic=credit), **args)
        assert (error.value.stage, error.value.field) == ("prepare", "retirement")


def test_distributions_rates(loaded):
    """Both planning interfaces use a single wage direction with the family facts."""
    facts, args = _request(loaded, _case("P1.1-S-W20000-c3-combined"))
    rates = marginal_rates_2026(loaded, facts, **args)
    for key in (
        "w2_income",
        "taxable_ira_distributions",
        "taxable_pensions",
        "unemployment_compensation",
        "social_security_benefits",
    ):
        assert rates[key] == marginal_rate_2026(loaded, facts, wrt=key, **args)
