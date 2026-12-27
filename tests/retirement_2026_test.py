"""Private 2026 IRA, pension, unemployment and Schedule R evidence."""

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
from tests.fixtures.business_lines_2026 import phase_in_lines
from tests.fixtures.development_preparation import (
    SCALAR,
    BatchRefusal,
    BusinessPolicy,
    CombinedFacts,
    WageOwners,
    _prepare,
    evaluate_returns_2026,
    result_2026,
)
from tests.fixtures.ordinary_lines_2026 import AGE, STATUS

pytestmark = pytest.mark.requires_graph
ROOT = Path(__file__).parent / "fixtures/retirement-2026"
with (ROOT / "cases.csv").open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))


@pytest.fixture(scope="module")
def loaded():
    """Authenticate the development graph once."""
    return load_development_year(2026)


def _request(loaded, row):
    def amount(key):
        return Decimal(row["in_" + key] or 0)

    status = STATUS[row["in_filing_status"]]
    joint = status == "Married/Joint"
    itemized = row["in_deduction_mode"] == "forced itemized"
    preferred = amount("D") or amount("L")
    policy = loaded.coverage[
        ("preferential" if preferred else "ordinary")
        + ("_itemized" if itemized else "_income")
    ]
    flags = dict.fromkeys(policy["confirmations"], True)
    if status == "Married/Sep":
        flags["SpouseNotItemizing"] = True
    retirement = dict.fromkeys(loaded.coverage["retirement"]["confirmations"], True)
    retirement["UntaxedPensionIsCodeCostRecovery"] = not amount("r13b_nonIRC_excluded")
    business = None
    if amount("F"):
        del flags["NoQBIOrCarryovers"]
        active = dict.fromkeys(
            loaded.coverage["business_extension"]["confirmations"], True
        )
        active["CoveredWagesEqualCappedBox1"] = True
        business = BusinessPolicy(active, False)
    spouse = amount("W_spouse") if joint else None
    deductions = (
        {key: flags.pop(key) for key in policy["deduction_confirmations"]}
        if itemized
        else None
    )
    facts = CombinedFacts(
        WageOwners(amount("W_filer"), spouse, spouse),
        ordinary=flags,
        retirement=retirement,
        gains=dict.fromkeys(policy["gain_confirmations"], True) if preferred else None,
        itemized=deductions,
        business=business,
    )
    return facts, dict(
        year=2026,
        filing_status=status,
        w2_income=amount("W"),
        filer_65_or_older=amount("age_filer") >= 65,
        spouse_65_or_older=amount("age_spouse") >= 65,
        lived_with_spouse={"yes": False, "no": True, "": None}[
            row["in_mfs_lived_apart_all_year"]
        ],
        eitc_eligible=False,
        standard_or_itemized="Itemized" if itemized else "Standard",
        state_and_local_taxes=amount("T"),
        incentive_stock_option_gains=amount("X"),
        ira_distributions=amount("ira_gross"),
        taxable_ira_distributions=amount("ira_taxable"),
        pensions=amount("pension_gross"),
        taxable_pensions=amount("pension_taxable"),
        unemployment_compensation=amount("unemployment"),
        taxable_interest=amount("I"),
        tax_exempt_interest=amount("E"),
        ordinary_dividends=amount("O"),
        qualified_dividends=amount("D"),
        long_term_capital_gains=amount("L"),
        self_employment_income=amount("F"),
    )


def _expected(cell):
    return float(Decimal(cell.removeprefix("PROV_")))


def _nodes(row):
    names = (
        phase_in_lines()
        | AGE
        | {
            "gross_ira": "wages_GrossIRA",
            "gross_pension": "wages_GrossPension",
            "f1040_4a": "wages_L4a_ira",
            "f1040_4b": "wages_L4b_taxable_ira",
            "f1040_5a": "wages_L5a_pension",
            "f1040_5b": "wages_L5b_taxable_pension",
            "s1_7": "us_schedule_1_L7_unemployment",
            "std_deduction": "us_schedule_a_Standard",
            "s1a_39": "us_schedule_1a_L39_senior_excess",
            "clw_2": "us_schedule_3_L2_care",
            "f8960_4a": "us_form_8960_L4a_combined",
            "f8960_4b": "us_form_8960_L4b_excluded",
            "earned_income": "refunds_Earned",
        }
    )
    nodes = {}
    for col, value in row.items():
        key = (
            col.replace("schR_", "schr_")
            .replace("qd_", "qdcgtw_")
            .replace("se_", "seF_l")
            .replace("q8995_1c", "f8995_1i_c")
            .replace("q8995_", "f8995_")
        )
        if value and key in names:
            nodes[col] = names[key]
    return nodes


def _excluded(row):
    return Decimal(row["in_r13b_nonIRC_excluded"]) != 0


@pytest.mark.parametrize(
    "row",
    ROWS,
    ids=lambda row: ("refuse-" if _excluded(row) else "provisional-") + row["case_id"],
)
def test_retirement_lines(loaded, row):
    """Check entered amounts, every mapped reached line and the scalar result."""
    facts, args = _request(loaded, row)
    if _excluded(row):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert (error.value.stage, error.value.field) == (
            "admit",
            "retirement.UntaxedPensionIsCodeCostRecovery",
        )
        return
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    nodes = _nodes(row)
    assert {
        "f1040_4b",
        "f1040_5b",
        "s1_7",
        "f1040_11a",
        "f1040_15",
        "f1040_16",
        "f1040_24a",
    } <= nodes.keys()
    placement = {"f1040_4a": "wages_L4a_ira", "f1040_5a": "wages_L5a_pension"}
    actual = _evaluate_prepared(loaded, prepared, additional_outputs=nodes | placement)
    for k in nodes:
        assert actual[k] == pytest.approx(_expected(row[k]), abs=1e-8, rel=0), k
    for gross, taxable in (("4a", "4b"), ("5a", "5b")):
        if not row["f1040_" + gross]:
            # Blank on the form, represented by zero in the graph.
            assert actual["f1040_" + gross] == 0
            assert (
                row["gross_ira" if taxable == "4b" else "gross_pension"]
                == row["f1040_" + taxable]
            )
    assert result_2026(loaded, facts, **args).federal_total_tax == pytest.approx(
        _expected(row["f1040_24a"]), abs=1e-8, rel=0
    )


def test_retirement_zip(loaded):
    """Preserve the order and the evidence's distinction between tax and gross receipts."""
    rows = [r for r in ROWS if not _excluded(r)]
    assert (len(ROWS), len(rows)) == (130, 128)
    requests = [_request(loaded, r) for r in rows]
    frame = evaluate_returns_2026(
        loaded,
        [f for f, _ in requests],
        mode="zip",
        **{k: [a[k] for _, a in requests] for k in requests[0][1]},
    )
    for field, cell in (
        ("federal_adjusted_gross_income", "f1040_11a"),
        ("federal_taxable_income", "f1040_15"),
        ("federal_amt", "f6251_11"),
        ("federal_total_tax", "f1040_24a"),
    ):
        assert frame[field].to_list() == pytest.approx(
            [_expected(r[cell]) for r in rows], abs=1e-8, rel=0
        )


def test_character_required(loaded):
    """Require every exclusion, even on a row with both kinds of untaxed amounts."""
    facts, args = _request(
        loaded, next(r for r in ROWS if r["case_id"] == "B-S65-ITM-U0-R13B1000")
    )
    assert set(facts.retirement) == {
        "UntaxedIRAIsRolloverOrBasis",
        "UntaxedPensionIsCodeCostRecovery",
        "QualifiedPlansOnly",
        "NoEarlyDistributionTax",
        "NoMissedDistributionTax",
        "NoPreRetirementDisabilityPension",
        "NoOtherScheduleRExclusions",
    }
    flags = dict.fromkeys(facts.retirement, True)
    good = replace(facts, retirement=flags)
    for key in flags:
        for invalid in (flags | {key: False}, {k: True for k in flags if k != key}):
            with pytest.raises(BatchRefusal) as error:
                evaluate_returns_2026(
                    loaded,
                    [good, replace(good, retirement=invalid)],
                    mode="zip",
                    **(args | {"year": [2026, 2026]}),
                )
            assert (error.value.row_index, error.value.field) == (
                1,
                "retirement." + key,
            )


@pytest.mark.parametrize("field", ["ira_distributions", "pensions"])
def test_distribution_pair(loaded, field):
    """Gross does not imply taxable, even when the intended taxable amount is zero."""
    facts, args = _request(loaded, ROWS[0])
    taxable = "taxable_" + field
    for invalid in (None, -1, Decimal("0.001"), 101, True):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **(args | {field: 100, taxable: invalid}))
        assert error.value.field == taxable
    result_2026(loaded, facts, **(args | {field: 100, taxable: 0}))


@pytest.mark.parametrize(
    "field", ["ira_distributions", "pensions", "unemployment_compensation"]
)
def test_retirement_admission(loaded, field):
    """Enforce the group boundary and whole-cent amounts."""
    facts, args = _request(loaded, ROWS[0])
    for invalid in (-1, True, Decimal("0.001"), Decimal("1250000.01")):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **(args | {field: invalid}))
        assert error.value.field == field
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(
            loaded,
            replace(facts, retirement=None),
            year=2026,
            filing_status="Single",
            w2_income=args["w2_income"],
            eitc_eligible=False,
            **{field: 1},
        )
    assert error.value.field == field


def test_retirement_separate_screens(loaded):
    """Use taxable amounts for both the living question and the AMT screen."""
    facts, args = _request(
        loaded, next(row for row in ROWS if row["case_id"] == "B-M65apart-ITM-U4500")
    )
    args["lived_with_spouse"] = None
    result_2026(loaded, facts, **args)
    for amount, field in (
        (Decimal("4499.99"), "lived_with_spouse"),
        (Decimal("632200.01"), "income"),
    ):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **(args | {"unemployment_compensation": amount}))
        assert error.value.field == field
