"""filer_claimable_as_dependent and spouse_claimable_as_dependent: rules, refusals, records, properties.

Structural checks; the federal values are pinned against an independent
derivation in tests/claimable_dependent_fixture_test.py. The few amounts here
are worked from the published Standard Deduction Worksheet for Dependents
(Form 1040 instructions: 2024 printed p.34, 2025 PDF p.35; the parameters are
tabulated in tests/fixtures/claimable-dependent/evidence.md): line 2 is
earned income plus $450 when earned income is over $850 (2024) or $900
(2025), otherwise $1,300 or $1,350; line 3 is the basic amount, $14,600 or
$15,750 single.

The state record tests check which records a return carries, never a state
tax amount.
"""

from __future__ import annotations

import functools
import warnings

import pytest
from hypothesis import given
from hypothesis import strategies as st

import tenforty
from tenforty import UnsupportedInputError, state_facts
from tenforty.graph_scope import NO_INCOME_TAX_STATES
from tests.fixtures import ots_reference

FORM_8615 = state_facts.FORM_8615_ID
JOINT_WITH_TAX = state_facts.DEPENDENT_JOINT_RETURN_ID
FOLLOWS = state_facts.CLAIMABLE_FOLLOWS_FEDERAL_ID
NOT_RESEARCHED = state_facts.CLAIMABLE_NOT_RESEARCHED_ID
CLAIMABLE_IDS = frozenset({FORM_8615, JOINT_WITH_TAX, FOLLOWS, NOT_RESEARCHED})

BASIC = {2024: 14_600.0, 2025: 15_750.0}
"""Worksheet line 3, single (published)."""
TEST_AMOUNT = {2024: 850.0, 2025: 900.0}
MINIMUM = {2024: 1_300.0, 2025: 1_350.0}
FORM_8615_THRESHOLD = {2024: 2_600.0, 2025: 2_700.0}
"""Instructions for Form 8615, Who Must File, condition 1 (published)."""


def _graph(**kwargs):
    return tenforty.evaluate_return(backend="graph", allow_unvalidated=True, **kwargs)


def _ids(result) -> set[str]:
    return {record.id for record in result.assumptions if record.id in CLAIMABLE_IDS}


# --- refusals -----------------------------------------------------------------


@pytest.mark.parametrize(
    "status", ["Single", "Married/Sep", "Head_of_House", "Widow(er)"]
)
@pytest.mark.parametrize("year", [2024, 2025])
def test_spouse_flag_is_refused_off_a_joint_return(status, year):
    """The worksheet counts a claimable spouse only 'if filing jointly'."""
    with pytest.raises(ValueError, match="spouse_claimable_as_dependent"):
        tenforty.evaluate_return(
            year=year,
            filing_status=status,
            **_lived_with_spouse(status),
            w2_income=10_000,
            spouse_claimable_as_dependent=True,
        )
    with pytest.raises(ValueError, match="spouse_claimable_as_dependent"):
        tenforty.evaluate_returns(
            year=[year],
            filing_status=[status],
            w2_income=[10_000],
            spouse_claimable_as_dependent=[True],
        )


@pytest.mark.parametrize("year", [2024, 2025])
def test_filer_flag_is_refused_for_a_qualifying_surviving_spouse(year):
    """Worksheet line 3 names no amount for a qualifying surviving spouse."""
    with pytest.raises(ValueError, match="Widow"):
        tenforty.evaluate_return(
            year=year,
            filing_status="Widow(er)",
            w2_income=10_000,
            filer_claimable_as_dependent=True,
        )


@pytest.mark.parametrize(
    ("status", "flags"),
    [
        ("Single", {"filer_claimable_as_dependent": True}),
        ("Head_of_House", {"filer_claimable_as_dependent": True}),
        ("Married/Joint", {"spouse_claimable_as_dependent": True}),
    ],
)
@pytest.mark.parametrize(
    "dependents",
    [{"num_dependents": 1}, {"num_dependents": 2, "num_ctc_dependents": 1}],
)
def test_a_claimable_return_cannot_claim_dependents(status, flags, dependents):
    """Refused, not silently zeroed: a claimable filer can claim no dependents."""
    with pytest.raises(ValueError, match="cannot claim any dependents"):
        tenforty.evaluate_return(
            year=2025, filing_status=status, w2_income=10_000, **flags, **dependents
        )
    with pytest.raises(ValueError, match="cannot claim any dependents"):
        tenforty.evaluate_returns(
            year=[2025],
            filing_status=[status],
            w2_income=[10_000],
            **{name: [value] for name, value in {**flags, **dependents}.items()},
        )


def test_a_claimable_filer_without_a_child_is_not_eic_eligible():
    """eitc_eligible asserts Rule 12 (nobody's dependent) when there is no child."""
    with pytest.raises(ValueError, match="eitc_eligible"):
        tenforty.evaluate_return(
            year=2025,
            w2_income=10_000,
            filer_claimable_as_dependent=True,
            eitc_eligible=True,
            num_eitc_children=0,
        )
    result = _graph(
        year=2025,
        w2_income=10_000,
        filer_claimable_as_dependent=True,
        eitc_eligible=False,
    )
    assert result.federal_earned_income_credit == 0


@pytest.mark.requires_graph
def test_explicit_zero_dependents_is_accepted():
    """Zero dependents is the claimable filer's only count, so it is accepted."""
    result = _graph(
        year=2025,
        w2_income=8_000,
        taxable_interest=2_000,
        filer_claimable_as_dependent=True,
        num_dependents=0,
    )
    assert result.federal_taxable_income == 1_550


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", range(2018, 2024))
def test_ots_refuses_where_the_worksheet_limits_the_deduction(year):
    """No OTS year has the worksheet: refused, naming the year and engine."""
    with pytest.raises(UnsupportedInputError, match=rf"OTS .*{year} federal"):
        tenforty.evaluate_return(
            year=year,
            w2_income=5_000,
            taxable_interest=3_000,
            filer_claimable_as_dependent=True,
        )


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", range(2018, 2024))
def test_ots_computes_where_the_worksheet_gives_the_basic_amount(year):
    """With wages of $40,000 the worksheet amount is the basic amount every year."""
    claimable = tenforty.evaluate_return(
        year=year, w2_income=40_000, filer_claimable_as_dependent=True
    )
    plain = tenforty.evaluate_return(year=year, w2_income=40_000)
    assert claimable.federal_total_tax == plain.federal_total_tax


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2024, 2025])
def test_ots_reference_refuses_as_the_public_route(year):
    """The test-only OTS years refuse on the same rule."""
    with pytest.raises(UnsupportedInputError, match="Standard Deduction Worksheet"):
        ots_reference.evaluate_return(
            year=year,
            w2_income=5_000,
            taxable_interest=3_000,
            filer_claimable_as_dependent=True,
            backend="ots",
        )


@pytest.mark.requires_ots
def test_ots_spouse_flag_counts_only_on_a_joint_return():
    """A joint OTS return with a claimable spouse is refused where the worksheet binds."""
    with pytest.raises(UnsupportedInputError, match="spouse_claimable_as_dependent"):
        tenforty.evaluate_return(
            year=2023,
            filing_status="Married/Joint",
            w2_income=5_000,
            spouse_claimable_as_dependent=True,
        )


@pytest.mark.requires_ots
@pytest.mark.parametrize("route", ["public", "reference"])
def test_ots_takes_a_profit_under_the_schedule_se_stop_in_full(route):
    """2025 Single, wages $15,000 and profit $300: computed, not refused.

    Net earnings are $277.05, under the $400 of Schedule SE line 4c, so there
    is no self-employment tax and no deduction for half of it; earned income
    is $15,300, and with the $450 add-on it reaches the $15,750 basic amount.
    """
    kwargs = dict(year=2025, w2_income=15_000, self_employment_income=300)
    evaluate = (
        ots_reference.evaluate_return
        if route == "reference"
        else functools.partial(tenforty.evaluate_return, allow_unvalidated=True)
    )
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        claimable = evaluate(backend="ots", filer_claimable_as_dependent=True, **kwargs)
        plain = evaluate(backend="ots", **kwargs)
    assert claimable.federal_taxable_income == plain.federal_taxable_income
    assert claimable.federal_total_tax == plain.federal_total_tax


@pytest.mark.requires_ots
@pytest.mark.parametrize("route", ["public", "reference"])
def test_ots_refusal_above_the_stop_says_only_what_it_can_establish(route):
    """2025 Single, wages $14,000 and profit $1,200: the bound, not a finding."""
    evaluate = (
        ots_reference.evaluate_return
        if route == "reference"
        else functools.partial(tenforty.evaluate_return, allow_unvalidated=True)
    )
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        with pytest.raises(UnsupportedInputError) as refused:
            evaluate(
                year=2025,
                backend="ots",
                w2_income=14_000,
                self_employment_income=1_200,
                filer_claimable_as_dependent=True,
            )
    message = str(refused.value)
    assert "cannot establish that the worksheet allows the full basic amount" in message
    assert "limits the standard deduction" not in message
    assert "overstate" not in message


@pytest.mark.requires_ots
@pytest.mark.parametrize("route", ["public", "reference"])
@pytest.mark.parametrize(
    ("year", "wages", "loss"),
    [(2025, 16_384.01, -1_084.01), (2024, 16_384.03, -2_234.03)],
)
@pytest.mark.parametrize(("cents", "computed"), [(-1, False), (0, True), (1, True)])
def test_ots_compares_earned_income_with_the_cap_exactly(
    route, year, wages, loss, cents, computed
):
    """Wages less a whole-cent loss that equal the cap exactly reach the basic amount.

    2025: 16,384.01 - 1,084.01 = 15,300, plus $450 is the $15,750 basic
    amount; 2024: 16,384.03 - 2,234.03 = 14,150, plus $450 is $14,600. Binary
    addition gives 15,299.999999999998 for the first; the guard sums the
    decimals as written. One cent less wages is limited and refused.
    """
    evaluate = (
        ots_reference.evaluate_return
        if route == "reference"
        else functools.partial(tenforty.evaluate_return, allow_unvalidated=True)
    )
    kwargs = dict(
        year=year,
        backend="ots",
        w2_income=round(wages + cents / 100, 2),
        self_employment_income=loss,
    )
    with warnings.catch_warnings():
        warnings.simplefilter("ignore")
        if not computed:
            with pytest.raises(UnsupportedInputError, match="limits the standard"):
                evaluate(filer_claimable_as_dependent=True, **kwargs)
            return
        claimable = evaluate(filer_claimable_as_dependent=True, **kwargs)
        plain = evaluate(**kwargs)
    assert claimable.federal_taxable_income == plain.federal_taxable_income
    assert claimable.federal_total_tax == plain.federal_total_tax


@pytest.mark.requires_ots
def test_ots_wage_refusal_states_the_limit():
    """With wages only, earned income is exact, and the message says the worksheet limits."""
    with pytest.raises(UnsupportedInputError) as refused:
        tenforty.evaluate_return(
            year=2023, w2_income=5_000, filer_claimable_as_dependent=True
        )
    assert "so the worksheet limits the standard deduction" in str(refused.value)


# --- the worksheet ------------------------------------------------------------


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_line_2_is_continuous_at_the_test_amount(year):
    """Earned income X - 1, X, X + 1 gives M, M, M + 1 (X + A = M).

    With $5,000 of interest taxable income is wages + 5,000 - line 2:
    X + 4,999 - M, X + 5,000 - M, X + 5,000 - M.
    """
    x, m = TEST_AMOUNT[year], MINIMUM[year]
    taxable = [
        _graph(
            year=year,
            w2_income=wages,
            taxable_interest=5_000,
            filer_claimable_as_dependent=True,
        ).federal_taxable_income
        for wages in (x - 1, x, x + 1)
    ]
    assert taxable == [x + 4_999 - m, x + 5_000 - m, x + 5_000 - m]


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_auto_itemizes_against_the_limited_deduction(year):
    """Schedule A between the limited and the basic amount wins only when claimable.

    Wages 3,000 and interest 20,000: the worksheet gives 3,450; Schedule A of
    5,000 beats it, so Auto itemizes and taxable income is 23,000 - 5,000.
    Without the flag the basic amount beats Schedule A.
    """
    common = dict(
        year=year,
        w2_income=3_000,
        taxable_interest=20_000,
        federal_itemized=tenforty.FederalItemized(regular_tax=5_000, amt=5_000),
    )
    claimable = _graph(**common, filer_claimable_as_dependent=True)
    plain = _graph(**common)
    assert claimable.federal_taxable_income == 18_000
    assert plain.federal_taxable_income == 23_000 - BASIC[year]
    forced = _graph(
        **common, filer_claimable_as_dependent=True, standard_or_itemized="Standard"
    )
    assert forced.federal_taxable_income == 23_000 - 3_450


@pytest.mark.requires_graph
def test_marginal_rate_reads_the_worksheet():
    """While the worksheet limits it, a wage dollar adds a deduction dollar.

    2025 Single, wages 3,000 and interest 20,000: claimable, line 2 is wages
    plus $450, so taxable income does not move with wages and the federal
    rate is 0, while an interest dollar is taxed in the 12% bracket (taxable
    income 19,550); unflagged, taxable income is 7,250, in the 10% bracket
    (Rev. Proc. 2024-40, Table 3).
    """
    common = dict(year=2025, w2_income=3_000, taxable_interest=20_000)
    claimable = tenforty.marginal_rate(**common, filer_claimable_as_dependent=True)
    plain = tenforty.marginal_rate(**common)
    assert claimable == pytest.approx(0.0, abs=1e-9)
    assert plain == pytest.approx(0.10, abs=1e-9)
    rates = tenforty.marginal_rates(**common, filer_claimable_as_dependent=True)
    assert rates["w2_income"] == pytest.approx(0.0, abs=1e-9)
    assert rates["taxable_interest"] == pytest.approx(0.12, abs=1e-9)


@pytest.mark.requires_graph
def test_solve_for_income_round_trips_with_a_claimable_filer():
    """solve_for_income reads the flag: it recovers the wages of the reference row's tax."""
    common = dict(
        year=2025,
        taxable_interest=2_000,
        filer_claimable_as_dependent=True,
        eitc_eligible=False,
    )
    income = tenforty.solve_for_income(target_tax=156, **common)
    replay = tenforty.evaluate_return(w2_income=income, **common)
    assert replay.federal_total_tax == pytest.approx(156, abs=0.5)


@pytest.mark.requires_graph
def test_solve_for_income_refuses_what_evaluate_return_refuses():
    """The dependent and spouse rules apply to a solve too."""
    with pytest.raises(ValueError, match="cannot claim any dependents"):
        tenforty.solve_for_income(
            target_tax=100,
            year=2025,
            num_dependents=1,
            filer_claimable_as_dependent=True,
        )
    with pytest.raises(ValueError, match="spouse_claimable_as_dependent"):
        tenforty.solve_for_income(
            target_tax=100, year=2025, spouse_claimable_as_dependent=True
        )


# --- records --------------------------------------------------------------------


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_form_8615_record_starts_one_dollar_over_the_threshold(year):
    """'More than $K of unearned income': none at K, the record at K + 1."""
    threshold = FORM_8615_THRESHOLD[year]
    at = _graph(
        year=year, taxable_interest=threshold, filer_claimable_as_dependent=True
    )
    over = _graph(
        year=year, taxable_interest=threshold + 1, filer_claimable_as_dependent=True
    )
    unflagged = _graph(year=year, taxable_interest=threshold + 1)
    assert FORM_8615 not in _ids(at)
    assert FORM_8615 in _ids(over)
    assert FORM_8615 not in _ids(unflagged)
    (record,) = [r for r in over.assumptions if r.id == FORM_8615]
    assert record.state is None and record.value == "not_applied"
    assert f"${threshold:,.0f}" in record.text and "AMT exemption" in record.text


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("short_term", "expected"),
    [(2_048.00, False), (2_048.01, False), (2_048.02, True)],
)
def test_form_8615_screen_sums_the_decimals_written(short_term, expected):
    """2,048.01 + 123.32 + 528.67 is exactly $2,700, not more (binary: 2,700.0000000000005)."""
    result = _graph(
        year=2025,
        short_term_capital_gains=short_term,
        long_term_capital_gains=123.32,
        taxable_interest=528.67,
        filer_claimable_as_dependent=True,
    )
    assert (FORM_8615 in _ids(result)) is expected


@pytest.mark.requires_graph
def test_form_8615_screen_counts_qualified_dividends_once():
    """Qualified dividends are part of ordinary dividends, not added to them."""
    within = _graph(
        year=2025,
        ordinary_dividends=1_500,
        qualified_dividends=1_500,
        taxable_interest=1_200,
        filer_claimable_as_dependent=True,
    )
    over = _graph(
        year=2025,
        ordinary_dividends=1_500,
        qualified_dividends=1_500,
        taxable_interest=1_200.01,
        filer_claimable_as_dependent=True,
    )
    assert FORM_8615 not in _ids(within)
    assert FORM_8615 in _ids(over)


@pytest.mark.requires_graph
@pytest.mark.parametrize(("age_box", "expected"), [(True, False), (False, True)])
def test_form_8615_record_is_suppressed_for_a_filer_65_or_older(age_box, expected):
    """filer_65_or_older=True rules out every age condition of Form 8615."""
    result = _graph(
        year=2025,
        taxable_interest=4_000,
        filer_65_or_older=age_box,
        filer_claimable_as_dependent=True,
    )
    assert (FORM_8615 in _ids(result)) is expected


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2018, 2019])
def test_form_8615_record_for_2018_and_2019_names_the_trust_rates(year):
    """2018-19: estates and trusts rates, parent's rate only by election, no child AMT limit.

    Instructions for Form 8615 (2019), p. 1; Instructions for Form 6251
    (2019), p. 10.
    """
    result = tenforty.evaluate_return(
        year=year,
        w2_income=17_000,
        taxable_interest=5_000,
        filer_claimable_as_dependent=True,
    )
    (record,) = [r for r in result.assumptions if r.id == FORM_8615]
    assert f"for {year} at the rates for estates and trusts" in record.text
    assert "parent's rate if elected" in record.text
    assert "AMT" not in record.text


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", range(2020, 2024))
def test_form_8615_record_from_2020_names_the_parent_rate(year):
    """From 2020 the parent's rate applies again, and the child's AMT exemption limit."""
    result = tenforty.evaluate_return(
        year=year,
        w2_income=17_000,
        taxable_interest=5_000,
        filer_claimable_as_dependent=True,
    )
    (record,) = [r for r in result.assumptions if r.id == FORM_8615]
    assert "taxed at the parent's rate" in record.text
    assert "AMT exemption can be limited" in record.text
    assert "estates and trusts" not in record.text


@pytest.mark.requires_graph
def test_form_8615_record_counts_dividends_and_gains():
    """Dividends and net capital gain are unearned income too."""
    result = _graph(
        year=2025,
        ordinary_dividends=1_500,
        long_term_capital_gains=1_500,
        filer_claimable_as_dependent=True,
    )
    assert FORM_8615 in _ids(result)


@pytest.mark.requires_graph
def test_form_8615_record_is_not_on_a_joint_return():
    """Condition 5: the child does not file a joint return."""
    result = _graph(
        year=2025,
        filing_status="Married/Joint",
        taxable_interest=10_000,
        filer_claimable_as_dependent=True,
    )
    assert FORM_8615 not in _ids(result)


@pytest.mark.requires_graph
def test_joint_record_follows_the_tax():
    """A joint claimable return records the conflict only when it shows tax."""
    common = dict(year=2025, filing_status="Married/Joint")
    no_tax = _graph(**common, w2_income=3_000, spouse_claimable_as_dependent=True)
    with_tax = _graph(
        **common,
        w2_income=3_000,
        taxable_interest=2_000,
        spouse_claimable_as_dependent=True,
    )
    assert no_tax.federal_total_tax == 0
    assert JOINT_WITH_TAX not in _ids(no_tax)
    assert with_tax.federal_total_tax > 0
    assert JOINT_WITH_TAX in _ids(with_tax)
    plain = _graph(**common, w2_income=3_000, taxable_interest=40_000)
    assert JOINT_WITH_TAX not in _ids(plain)


FOLLOWING_STATES = ("CO", "IA", "MT", "NM", "SC", "UT")


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", FOLLOWING_STATES)
def test_states_reading_a_federal_figure_record_that_they_follow_it(state, year):
    """The spec imports federal line 15 or line 12, which carries the limit."""
    result = _graph(
        year=year,
        state=state,
        w2_income=8_000,
        taxable_interest=2_000,
        filer_claimable_as_dependent=True,
        **(
            {"state_facts": state_facts.IA(county=77, district=1737, treasury=0)}
            if (state, year) == ("IA", 2025)
            else {}
        ),
    )
    assert _ids(result) == {FOLLOWS}


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("state", "reach"),
    [
        ("MO", "federal income tax"),
        ("OR", "federal income tax"),
        ("MA", "itemizes"),
        ("VA", "itemizes"),
        ("CA", None),
        ("NY", None),
    ],
)
def test_other_states_record_the_research_gap(state, reach):
    """Every other taxing state records that its own rule was not researched."""
    facts = {"eitc_eligible": False} if state == "MO" else {}
    result = _graph(
        year=2025,
        state=state,
        w2_income=8_000,
        taxable_interest=2_000,
        filer_claimable_as_dependent=True,
        **facts,
    )
    (record,) = [r for r in result.assumptions if r.id == NOT_RESEARCHED]
    assert record.state == state and record.value == "not_researched"
    assert (reach is not None and reach in record.text) or (
        reach is None and "reaches" not in record.text
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("state", sorted(s.value for s in NO_INCOME_TAX_STATES))
def test_no_income_tax_states_record_nothing(state):
    """A state without an income tax has no rule to apply."""
    result = _graph(
        year=2025,
        state=state,
        w2_income=8_000,
        taxable_interest=2_000,
        filer_claimable_as_dependent=True,
    )
    assert _ids(result) == set()


@pytest.mark.requires_ots
def test_ots_state_years_record_the_research_gap():
    """An OTS-year state return the worksheet does not limit records the gap."""
    result = tenforty.evaluate_return(
        year=2023, state="CA", w2_income=40_000, filer_claimable_as_dependent=True
    )
    assert _ids(result) == {NOT_RESEARCHED}


@pytest.mark.requires_graph
def test_no_record_without_a_flag():
    """Unflagged returns carry none of the new records."""
    result = _graph(year=2025, state="CO", w2_income=8_000, taxable_interest=9_000)
    assert _ids(result) == set()


# --- properties (inherit the profile's example count) -------------------------

_STATUS = st.sampled_from(["Single", "Married/Joint", "Married/Sep", "Head_of_House"])


def _lived_with_spouse(status: str) -> dict:
    """Say a separate filer lived with the spouse, which bars Schedule R.

    A 65-or-older separate filer's credit for the elderly needs the fact, and
    living together bars the credit, so these returns vary only the standard
    deduction.
    """
    return {"lived_with_spouse": True} if status == "Married/Sep" else {}


_DOLLARS = st.integers(0, 300_000).map(float)


@pytest.mark.requires_graph
@given(
    year=st.sampled_from([2024, 2025]),
    status=_STATUS,
    wages=_DOLLARS,
    interest=_DOLLARS,
    business=st.integers(-20_000, 200_000).map(float),
    age=st.booleans(),
    blind=st.booleans(),
)
def test_explicit_false_is_the_default(
    year, status, wages, interest, business, age, blind
):
    """Both flags False give exactly the omitted-flag return."""
    common = dict(
        year=year,
        filing_status=status,
        **_lived_with_spouse(status),
        w2_income=wages,
        taxable_interest=interest,
        self_employment_income=business,
        qbi_is_sstb=False,
        filer_65_or_older=age,
        filer_blind=blind,
    )
    omitted = _graph(**common)
    explicit = _graph(
        **common,
        filer_claimable_as_dependent=False,
        spouse_claimable_as_dependent=False,
    )
    assert explicit.model_dump() == omitted.model_dump()


@pytest.mark.requires_graph
@given(
    year=st.sampled_from([2024, 2025]),
    status=_STATUS,
    wages=_DOLLARS,
    interest=_DOLLARS,
    business=st.integers(-20_000, 200_000).map(float),
    age=st.booleans(),
    blind=st.booleans(),
    spouse=st.booleans(),
)
def test_the_limited_deduction_never_exceeds_the_full_one(
    year, status, wages, interest, business, age, blind, spouse
):
    """Same AGI; taxable income never falls below the unflagged return's (forced Standard)."""
    flags = (
        {"spouse_claimable_as_dependent": True}
        if spouse and status == "Married/Joint"
        else {"filer_claimable_as_dependent": True}
    )
    common = dict(
        year=year,
        filing_status=status,
        **_lived_with_spouse(status),
        w2_income=wages,
        taxable_interest=interest,
        self_employment_income=business,
        qbi_is_sstb=False,
        filer_65_or_older=age,
        filer_blind=blind,
        standard_or_itemized="Standard",
    )
    plain = _graph(**common)
    claimable = _graph(**common, **flags)
    assert (
        claimable.federal_adjusted_gross_income == plain.federal_adjusted_gross_income
    )
    assert claimable.federal_taxable_income >= plain.federal_taxable_income


@pytest.mark.requires_graph
@given(
    year=st.sampled_from([2024, 2025]),
    status=_STATUS,
    low=st.integers(0, 60_000),
    step=st.integers(1, 30_000),
    age=st.booleans(),
)
def test_the_deduction_is_monotone_in_earned_income(year, status, low, step, age):
    """More wages never lower the deduction, nor raise it by more than the wages.

    $300,000 of interest keeps taxable income positive and phases the 2025
    senior deduction out entirely (6% of MAGI over $75,000, or $150,000
    joint, removes $6,000 per person), so the deduction is AGI less taxable
    income.
    """
    common = dict(
        year=year,
        filing_status=status,
        **_lived_with_spouse(status),
        taxable_interest=300_000,
        filer_65_or_older=age,
        filer_claimable_as_dependent=True,
        standard_or_itemized="Standard",
    )
    returns = [_graph(**common, w2_income=float(wages)) for wages in (low, low + step)]
    deductions = [
        r.federal_adjusted_gross_income - r.federal_taxable_income for r in returns
    ]
    assert deductions[0] <= deductions[1] <= deductions[0] + step
