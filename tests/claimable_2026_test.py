"""Independent 2026 dependent deduction cases and private admission checks."""

import csv
from dataclasses import replace
from decimal import Decimal
from pathlib import Path

import pytest

from tenforty import FederalItemized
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
ROOT = Path(__file__).parent / "fixtures/claimable-2026"
with (ROOT / "cases.csv").open(encoding="utf-8") as stream:
    ROWS = list(csv.DictReader(stream))


@pytest.fixture(scope="module")
def loaded():
    """Authenticate the private development graph."""
    return load_development_year(2026)


def _request(loaded, row):
    def amount(key):
        return Decimal(row["in_" + key] or 0)

    joint = row["status"] == "J"
    itemized = bool(amount("T") or amount("R") or amount("A"))
    preferred = amount("D") or amount("L")
    policy = loaded.coverage[
        ("preferential" if preferred else "ordinary")
        + ("_itemized" if itemized else "_income")
    ]
    flags = dict.fromkeys(policy["confirmations"], True)
    if row["in_filer_claimable"] == "Y":
        del flags["NotClaimable"]
        flags["ClaimableStatusVerified"] = True
    if row["status"] == "M":
        flags[
            "SpouseItemizes"
            if row["in_mfs_spouse_itemizes_12b"] == "Y"
            else "SpouseNotItemizing"
        ] = True
    business = None
    if amount("F_filer") or amount("F_spouse"):
        del flags["NoQBIOrCarryovers"]
        active = dict.fromkeys(
            loaded.coverage["business_extension"]["confirmations"], True
        )
        if not joint:
            active["CoveredWagesEqualCappedBox1"] = True
        business = BusinessPolicy(active, joint)
    spouse = amount("W_spouse") if joint else None
    deductions = (
        {k: flags.pop(k) for k in policy["deduction_confirmations"]}
        if itemized
        else None
    )
    facts = CombinedFacts(
        WageOwners(amount("W_filer"), spouse, spouse),
        ordinary=flags,
        retirement=dict.fromkeys(loaded.coverage["retirement"]["confirmations"], True),
        gains=dict.fromkeys(policy["gain_confirmations"], True) if preferred else None,
        itemized=deductions,
        business=business,
    )
    args = dict(
        year=2026,
        filing_status=STATUS[row["status"]],
        eitc_eligible=False,
        w2_income=amount("W"),
        filer_claimable_as_dependent=row["in_filer_claimable"] == "Y",
        spouse_claimable_as_dependent=row["in_spouse_claimable"] == "Y",
        filer_65_or_older=row["in_filer_birth"] < "1962-01-02",
        filer_blind=row["in_filer_blind"] == "Y",
        spouse_65_or_older=joint and row["in_spouse_birth"] < "1962-01-02",
        spouse_blind=row["in_spouse_blind"] == "Y",
        standard_or_itemized=row["in_deduction_mode"],
        state_and_local_taxes=amount("T"),
        federal_itemized=FederalItemized(
            regular_tax=float(amount("R")), amt=float(amount("A"))
        )
        if itemized
        else None,
        taxable_interest=amount("I"),
        tax_exempt_interest=amount("E"),
        ordinary_dividends=amount("O"),
        qualified_dividends=amount("D"),
        long_term_capital_gains=amount("L"),
        incentive_stock_option_gains=amount("X"),
        pensions=amount("pension_gross"),
        taxable_pensions=amount("pension_taxable"),
        ira_distributions=amount("IRA_gross"),
        taxable_ira_distributions=amount("IRA_taxable"),
        unemployment_compensation=amount("unemployment"),
        social_security_benefits=amount("SS_benefits"),
        self_employment_income=amount("F_filer"),
    )
    if joint and business:
        args.update(
            filer_self_employment_income=args.pop("self_employment_income"),
            spouse_self_employment_income=amount("F_spouse"),
            filer_social_security_wages=amount("W_filer"),
            spouse_social_security_wages=spouse,
        )
    return facts, args


def _nodes(row):
    names = (
        phase_in_lines()
        | AGE
        | {
            "sdwd_1": "wages_L12d_boxes",
            "sdwd_earned_income": "wages_EarnedA",
            "sdwd_2": "wages_Dep2",
            "sdwd_3": "wages_Dep3",
            "sdwd_4a": "wages_Dep4a",
            "sdwd_4b": "wages_Dep4b",
            "sdwd_4c": "wages_L12e_deduction",
            "std_deduction_amount": "us_schedule_a_Standard",
            "f1040_12a_you": "wages_Claimable",
            "f1040_12b": "us_schedule_a_SpouseItemizes",
            "f1040_4b": "wages_L4b_taxable_ira",
            "f1040_5b": "wages_L5b_taxable_pension",
            "s1_7": "us_schedule_1_L7_unemployment",
            "f8995_1i_filer": "us_form_8995_L1i_filer",
            "sa_19_election": "us_schedule_a_Elect",
        }
    )
    aliases = {
        "a": "f6251",
        "r": "schr",
        "sch1": "s1",
        "sch2": "s2",
        "sch3": "s3",
        "qd": "qdcgtw",
    }
    nodes = {}
    for col, value in row.items():
        prefix, _, suffix = col.partition("_")
        key = aliases.get(prefix, prefix) + "_" + suffix
        if key.startswith("se_f_"):
            key = "seF_l" + key[5:]
        if value and key in names:
            nodes[col] = names[key]
    return nodes


def _expected(cell):
    value = cell.removeprefix("PROV_")
    if value in ("Y", "N"):
        return int(value == "Y")
    return float(Decimal(value))


def _refusal(row):
    if row["in_spouse_claimable"] == "Y":
        return "spouse_claimable_as_dependent"
    if row["status"] in ("J", "Q") or _expected(row["unearned_income"]) > 2700:
        return "filer_claimable_as_dependent"
    return None


@pytest.mark.parametrize(
    "row",
    ROWS,
    ids=lambda r: ("refuse-" if _refusal(r) else "provisional-") + r["case_id"],
)
def test_dependent_worksheet(loaded, row):
    """Compare reached lines only, including zero standard when the spouse itemizes."""
    facts, args = _request(loaded, row)
    if field := _refusal(row):
        with pytest.raises(DevelopmentRefusalError) as error:
            result_2026(loaded, facts, **args)
        assert (error.value.stage, error.value.field) == ("prepare", field)
        if row["status"] == "J":
            assert "refund-only" in error.value.reason
        if row["status"] == "Q":
            assert "line 3" in error.value.reason
        if _expected(row["unearned_income"]) > 2700:
            assert "Form 8615" in error.value.reason
        return
    bound = SCALAR.bind(**args)
    bound.apply_defaults()
    prepared = _prepare(loaded, facts, bound.arguments)
    nodes = _nodes(row)
    assert {
        "std_deduction_amount",
        "f1040_12e",
        "f1040_15",
        "f1040_16",
        "a_11",
        "f1040_24a",
    } <= nodes.keys()
    if row["sdwd_used"] == "Y":
        assert {
            "sdwd_1",
            "sdwd_earned_income",
            "sdwd_2",
            "sdwd_3",
            "sdwd_4a",
        } <= nodes.keys()
    actual = _evaluate_prepared(
        loaded,
        prepared,
        additional_outputs=nodes | {"selected": "us_schedule_a_Selected"},
    )
    for key in nodes:
        assert actual[key] == pytest.approx(_expected(row[key]), abs=1e-8, rel=0), key
    assert actual["selected"] == int(row["deduction_chosen"] == "Itemized")


def test_claimable_zip(loaded):
    """Check batch tax and preserve the original index of an unsupported claim."""
    rows = [r for r in ROWS if not _refusal(r)]
    assert (len(ROWS), len(rows)) == (88, 63)
    requests = [_request(loaded, r) for r in rows]
    frame = evaluate_returns_2026(
        loaded,
        [f for f, _ in requests],
        mode="zip",
        **{k: [a[k] for _, a in requests] for k in requests[0][1]},
    )
    for field, cell in (
        ("federal_taxable_income", "f1040_15"),
        ("federal_total_tax", "f1040_24a"),
    ):
        assert frame[field].to_list() == pytest.approx(
            [_expected(r[cell]) for r in rows], abs=1e-8, rel=0
        )
    facts, args = requests[0]
    with pytest.raises(BatchRefusal) as error:
        evaluate_returns_2026(
            loaded, facts, mode="zip", **(args | {"taxable_interest": [2700, 2700.01]})
        )
    assert (error.value.row_index, error.value.field) == (
        1,
        "filer_claimable_as_dependent",
    )


def test_claimable_confirmation(loaded):
    """A true flag also needs a verified status."""
    facts, args = _request(loaded, ROWS[0])
    flags = dict(facts.ordinary, ClaimableStatusVerified=False)
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, replace(facts, ordinary=flags), **args)
    assert error.value.field == "confirmations.ClaimableStatusVerified"


def test_form_8615_screen(loaded):
    """Qualified dividends count once. A rental loss cannot absorb interest."""
    facts, args = _request(loaded, next(r for r in ROWS if r["in_D"] == "1200"))
    args.update(taxable_interest=1500, rental_income=-500)
    result_2026(loaded, facts, **args)
    with pytest.raises(DevelopmentRefusalError, match="Form 8615"):
        result_2026(loaded, facts, **(args | {"taxable_interest": 1500.01}))


@pytest.mark.parametrize(
    "name",
    ["schedule_1_income", "social_security_benefits", "incentive_stock_option_gains"],
)
def test_claimable_scope(loaded, name):
    """Refuse unclassified earnings, benefits and ISO adjustments."""
    facts, args = _request(loaded, ROWS[0])
    if name == "social_security_benefits":
        flags = dict.fromkeys(
            loaded.coverage["retirement"]["benefit_confirmations"], True
        )
        facts = replace(facts, retirement=dict(facts.retirement, **flags))
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, facts, **(args | {name: 1}))
    assert error.value.field == name


def test_separate_claimable_schedule_r(loaded):
    """A reduced deduction can leave tax while the age credit is available."""
    facts, args = _request(loaded, next(r for r in ROWS if r["in_F_filer"] == "300"))
    facts = replace(facts, ordinary=dict(facts.ordinary, SpouseNotItemizing=True))
    args.update(filing_status="Married/Sep", filer_65_or_older=True)
    with pytest.raises(DevelopmentRefusalError) as error:
        result_2026(loaded, facts, **args)
    assert error.value.field == "lived_with_spouse"
