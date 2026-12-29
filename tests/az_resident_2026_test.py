"""Structural checks only. No expected tax figures are taken from the graph."""

import pytest

from tenforty import FederalItemized
from tests.development_runner import DevelopmentRefusalError
from tests.fixtures.arizona_2026 import evaluate_arizona
from tests.fixtures.ordinary_lines_2026 import STATUS

SINGLE = dict(year=2026, filing_status=STATUS["S"], w2_income=80_000)
RESIDENT = dict(resident_scope=True, excise_household=True, election="Standard")


@pytest.mark.parametrize(
    "federal, state, field",
    [
        ({}, {"resident_scope": False}, "resident_scope"),
        ({}, {"excise_household": False}, "excise_household"),
        ({}, {"election": "Auto"}, "election"),
        ({"taxable_interest": 200}, {}, "treasury"),
        ({"taxable_interest": 200}, {"treasury": 201}, "treasury"),
        ({"tax_exempt_interest": 200}, {}, "other_muni"),
        ({"tax_exempt_interest": 200}, {"other_muni": 201}, "other_muni"),
        ({"long_term_capital_gains": 6000}, {}, "later_net"),
        (
            {"long_term_capital_gains": 6000},
            {"earlier_net": 1000, "later_net": 6000},
            "long_term_capital_gains",
        ),
        ({"pensions": 9000, "taxable_pensions": 9000}, {}, "public_filer"),
        (
            {"pensions": 9000, "taxable_pensions": 9000},
            {"public_filer": 9000, "private": 9000, "military": 0},
            "pensions",
        ),
        ({"num_dependents": 1}, {}, "under17"),
        (
            {"num_dependents": 1},
            {"under17": 0, "older": 1, "parents": 1, "parent_assistance": True},
            "num_dependents",
        ),
        (
            {"num_dependents": 1},
            {"under17": 0, "older": 0, "parents": 1, "parent_assistance": False},
            "parent_assistance",
        ),
        ({"filing_status": STATUS["M"]}, {}, "community_allocated"),
        (
            {"filing_status": STATUS["M"]},
            {"community_allocated": True},
            "spouse_itemizes",
        ),
        (
            {"filing_status": STATUS["M"]},
            {
                "community_allocated": True,
                "spouse_itemizes": True,
                "separate_reading": "unknown",
            },
            "separate_reading",
        ),
        ({"self_employment_income": 8000}, {}, "ordinary_business"),
        ({"schedule_1_income": 8000}, {}, "cash_prize"),
        ({}, {"medical": 7000}, "allowed_medical"),
        ({}, {"care_expenses": 2000}, "federal_care_credit"),
        ({}, {"small_business_election": True}, "small_business_election"),
    ],
)
def test_arizona_scope(federal, state, field):
    """Name the missing or inconsistent resident fact before calculating state tax."""
    with pytest.raises(DevelopmentRefusalError) as exc:
        evaluate_arizona(SINGLE | federal, RESIDENT | state)
    assert exc.value.field == field


@pytest.mark.parametrize("status", STATUS.values())
def test_arizona_state_election_is_independent(status):
    """Changing the federal election alone leaves the Arizona lines unchanged."""
    federal = SINGLE | dict(
        filing_status=status,
        state_and_local_taxes=10000,
        federal_itemized=FederalItemized(regular_tax=21000, amt=21000),
    )
    if status in (STATUS["H"], STATUS["Q"]):
        federal.update(num_dependents=1, num_ctc_dependents=1)
    for election in ("Itemized", "Standard"):
        state = RESIDENT | dict(election=election)
        if status == STATUS["M"]:
            state.update(
                community_allocated=True, spouse_itemizes=election == "Itemized"
            )
        if federal.get("num_dependents"):
            state.update(under17=1, older=0, parents=0)
        first, second = [
            evaluate_arizona(federal | dict(standard_or_itemized=method), state)
            for method in ("Standard", "Itemized")
        ]
        assert first == second
        if election == "Itemized":
            assert first["L43"] == first["A18"]


def test_arizona_spouse_pension_swap():
    """Swapping spouses preserves the exclusion while splitting can raise it."""
    federal = SINGLE | dict(
        filing_status=STATUS["J"],
        pensions=9000,
        taxable_pensions=9000,
        filer_65_or_older=True,
        spouse_65_or_older=True,
    )
    state = RESIDENT | dict(private=0, military=0)
    a, b, split = [
        evaluate_arizona(federal, state | dict(public_filer=x, public_spouse=9000 - x))
        for x in (0, 9000, 4500)
    ]
    assert a == b
    assert split["L29a"] > a["L29a"]


def test_arizona_uses_only_verified_later_net():
    """Moving a gain between acquisition pools keeps the federal gain fixed."""
    federal = SINGLE | dict(long_term_capital_gains=9000)
    early, late = [
        evaluate_arizona(federal, RESIDENT | dict(earlier_net=x, later_net=9000 - x))
        for x in (9000, 0)
    ]
    assert early["L20"] == late["L20"]
    assert early["L24"] < late["L24"]
    assert late["L42"] < early["L42"]


def test_arizona_honors_federal_q_as_head():
    """Box 5 applies to both federal statuses."""
    child = dict(num_dependents=1, num_ctc_dependents=1)
    state = RESIDENT | dict(under17=1, older=0, parents=0)
    head, survivor = [
        evaluate_arizona(SINGLE | child | dict(filing_status=STATUS[status]), state)
        for status in ("H", "Q")
    ]
    assert head == survivor


def test_arizona_separates_exempt_and_taxable_interest():
    """The two classes affect opposite sides of Arizona gross income."""
    federal = SINGLE | dict(taxable_interest=2000, tax_exempt_interest=2000)
    bank, treasury, other = [
        evaluate_arizona(federal, RESIDENT | dict(treasury=t, other_muni=m))
        for t, m in ((0, 0), (2000, 0), (0, 2000))
    ]
    assert treasury["L12"] == bank["L12"] == other["L12"]
    assert treasury["L42"] < bank["L42"] < other["L42"]


@pytest.mark.parametrize(
    "field", ["qualified_tips", "qualified_overtime", "vehicle_loan_interest"]
)
def test_arizona_schedule_1a_categories(field):
    """Only the named Schedule 1-A deductions enter the other subtractions."""
    baseline = evaluate_arizona(SINGLE, RESIDENT)
    changed = evaluate_arizona(SINGLE | {field: 2000}, RESIDENT)
    assert baseline["L12"] == changed["L12"]
    if field == "vehicle_loan_interest":
        assert baseline == changed
    else:
        assert changed["L36"] > baseline["L36"]


def test_arizona_parent_election_preserves_household_count():
    """Counting a parent in box 11a instead of 10b preserves both household sizes."""
    federal = SINGLE | dict(
        filing_status=STATUS["H"],
        num_dependents=1,
        num_ctc_dependents=0,
        w2_income=19_000,
    )
    state = RESIDENT | dict(
        under17=0,
        parent_assistance=True,
        household_costs=True,
        parent_profile=(73, 12, 100, 0, 0),
    )
    exempt, dependent = [
        evaluate_arizona(federal, state | dict(parents=count, older=1 - count))
        for count in (1, 0)
    ]
    assert exempt["L41"] > dependent["L41"]
    assert exempt["L49"] < dependent["L49"]
    assert exempt["L50"] == dependent["L50"]
    assert exempt["L56"] == dependent["L56"]


def test_arizona_settlement_does_not_change_tax():
    """Moving payments changes the settlement while leaving the liability fixed."""
    before = evaluate_arizona(SINGLE, RESIDENT)
    after = evaluate_arizona(
        SINGLE, RESIDENT | dict(estimated=500, withheld=3000, extension=100)
    )
    assert before["L52"] == after["L52"]
    assert after["L59"] > before["L59"]
    assert before["L60"] > after["L60"]
    assert before["L61"] < after["L61"]
