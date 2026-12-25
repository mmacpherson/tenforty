"""Structural properties and validation of collectibles_gain and unrecaptured_section_1250_gain.

These check shape, not values: the values are pinned against an independent
derivation in special_rate_gains_fixture_test.py. The properties inherit the
profile's example count (500 under ci, 10,000 under deep).

- Both inputs zero give the result of omitting them.
- Reclassifying part of the long-term gain as special-rate gain never lowers
  tax, and never raises regular tax plus AMT above taxing that part as
  ordinary income (Schedule D Tax Worksheet line 47 is the smaller of the
  special-rate tax and the tax on all taxable income at ordinary rates).
- Tax is nondecreasing in each special-rate amount, the long-term total held.

Tolerance. Where the ordinary amount is under $100,000 the worksheets take its tax
from the Tax Table, which prices a $50 row at its midpoint:
up to $25 x 24% = $6 from the rate schedule. Reclassifying gain moves the
ordinary amount (Schedule D Tax Worksheet line 21 against QDCGTW line 5), so
two such returns can invert by up to twice that, $12. The tests allow it when
taxable income less the long-term gain and qualified dividends (a floor on
that ordinary amount) is under $100,000; above, the Tax Computation Worksheet
is exact and the tolerance is a cent.
"""

from __future__ import annotations

import pytest
from hypothesis import assume, given
from hypothesis import strategies as st
from pydantic import ValidationError

import tenforty
from tenforty.models import UnsupportedInputError

STATUSES = ("Single", "Married/Joint", "Married/Sep", "Head_of_House")
CENTS = 0.01

money = st.integers(min_value=0, max_value=200_000_000).map(lambda c: c / 100)


@st.composite
def returns(draw):
    """Draw a 2024-2025 federal return with a long-term gain to split."""
    long_term = draw(
        st.integers(min_value=0, max_value=100_000_000).map(lambda c: c / 100)
    )
    qualified = draw(
        st.integers(min_value=0, max_value=20_000_000).map(lambda c: c / 100)
    )
    return {
        "year": draw(st.sampled_from((2024, 2025))),
        "filing_status": draw(st.sampled_from(STATUSES)),
        "w2_income": draw(money),
        "taxable_interest": draw(st.integers(0, 5_000_000).map(lambda c: c / 100)),
        "qualified_dividends": qualified,
        "ordinary_dividends": qualified,
        "short_term_capital_gains": draw(
            st.integers(0, 5_000_000).map(lambda c: c / 100)
        ),
        "long_term_capital_gains": long_term,
        "incentive_stock_option_gains": draw(
            st.one_of(st.just(0.0), st.integers(0, 80_000_000).map(lambda c: c / 100))
        ),
    }


def _split(draw, total: float) -> tuple[float, float]:
    cents = round(total * 100)
    collectibles = draw(st.integers(0, cents))
    unrecaptured = draw(st.integers(0, cents - collectibles))
    return collectibles / 100, unrecaptured / 100


def _evaluate(**kwargs) -> tenforty.InterpretedTaxReturn:
    return tenforty.evaluate_return(backend="graph", **kwargs)


def _regular_plus_amt(result: tenforty.InterpretedTaxReturn) -> float:
    return result.federal_income_tax


def _tolerance(base: dict, *results: tenforty.InterpretedTaxReturn) -> float:
    preferential = base["long_term_capital_gains"] + base["qualified_dividends"]
    table = any(
        result.federal_taxable_income - preferential < 100_000 for result in results
    )
    return 2 * 25 * 0.24 if table else CENTS


@pytest.mark.requires_graph
@given(base=returns())
def test_zero_special_amounts_are_the_omitted_inputs(base):
    """Explicit zeros give exactly the result of not passing the inputs."""
    explicit = _evaluate(
        **base, collectibles_gain=0.0, unrecaptured_section_1250_gain=0.0
    )
    assert explicit.model_dump() == _evaluate(**base).model_dump()


@pytest.mark.requires_graph
@given(base=returns(), data=st.data())
def test_special_rate_gain_lies_between_preferential_and_ordinary(base, data):
    """Taxing part of the gain at 25%/28% sits between 0/15/20% and ordinary rates."""
    collectibles, unrecaptured = _split(data.draw, base["long_term_capital_gains"])
    special = round(collectibles + unrecaptured, 2)
    assume(special > 0)
    preferential = _evaluate(**base)
    reclassified = _evaluate(
        **base,
        collectibles_gain=collectibles,
        unrecaptured_section_1250_gain=unrecaptured,
    )
    ordinary = _evaluate(
        **{
            **base,
            "long_term_capital_gains": round(
                base["long_term_capital_gains"] - special, 2
            ),
        },
        schedule_1_income=special,
    )
    assert reclassified.federal_taxable_income == preferential.federal_taxable_income
    assert reclassified.federal_niit == preferential.federal_niit
    tolerance = _tolerance(base, preferential, reclassified, ordinary)
    assert reclassified.federal_total_tax >= preferential.federal_total_tax - tolerance
    assert _regular_plus_amt(reclassified) <= _regular_plus_amt(ordinary) + tolerance


@pytest.mark.requires_graph
@given(
    base=returns(),
    data=st.data(),
    which=st.sampled_from(("collectibles_gain", "unrecaptured_section_1250_gain")),
)
def test_tax_is_nondecreasing_in_each_special_amount(base, data, which):
    """More of the same long-term gain at a special rate never lowers tax."""
    collectibles, unrecaptured = _split(data.draw, base["long_term_capital_gains"])
    amounts = {
        "collectibles_gain": collectibles,
        "unrecaptured_section_1250_gain": unrecaptured,
    }
    room = round(base["long_term_capital_gains"] - collectibles - unrecaptured, 2)
    step = data.draw(st.integers(0, round(room * 100))) / 100
    assume(step > 0)
    lower = _evaluate(**base, **amounts)
    amounts[which] = round(amounts[which] + step, 2)
    higher = _evaluate(**base, **amounts)
    assert higher.federal_total_tax >= lower.federal_total_tax - _tolerance(
        base, lower, higher
    )


def test_special_amounts_beyond_the_long_term_gain_are_rejected():
    """The two parts may not add up to more than the long-term gain."""
    with pytest.raises(
        ValidationError,
        match=r"collectibles_gain \+ unrecaptured_section_1250_gain = 70000\.0 "
        r"exceeds long_term_capital_gains=60000\.0",
    ):
        tenforty.evaluate_return(
            year=2025,
            filing_status="Single",
            long_term_capital_gains=60_000,
            collectibles_gain=40_000,
            unrecaptured_section_1250_gain=30_000,
        )


@pytest.mark.parametrize(
    "name", ["collectibles_gain", "unrecaptured_section_1250_gain"]
)
def test_negative_special_amounts_are_rejected(name):
    """Neither part can be negative."""
    with pytest.raises(ValidationError, match=name):
        tenforty.evaluate_return(
            year=2025,
            filing_status="Single",
            long_term_capital_gains=10_000,
            **{name: -1},
        )


@pytest.mark.parametrize("backend", ["graph", "ots", "auto"])
def test_special_amount_with_a_short_term_loss_is_refused(backend):
    """A short-term loss would net against the gains; that netting is not modeled."""
    with pytest.raises(
        UnsupportedInputError, match="short_term_capital_gains=-5000"
    ) as raised:
        tenforty.evaluate_return(
            year=2025 if backend != "ots" else 2023,
            filing_status="Single",
            short_term_capital_gains=-5_000,
            long_term_capital_gains=60_000,
            collectibles_gain=10_000,
            backend=backend,
        )
    assert raised.value.code == "special_rate_gain_with_loss"
    assert raised.value.identifier == "short_term_capital_gains"


@pytest.mark.requires_graph
def test_short_term_loss_without_a_special_amount_still_computes():
    """The refusal needs a special-rate amount; a loss alone computes as before."""
    result = tenforty.evaluate_return(
        year=2025,
        filing_status="Single",
        short_term_capital_gains=-5_000,
        long_term_capital_gains=60_000,
        backend="graph",
    )
    assert result.federal_total_tax >= 0


def test_batch_refuses_the_loss_row_before_computing():
    """A batch refuses the row under every policy, before computing."""
    with pytest.raises(
        UnsupportedInputError, match=r"special_rate_gain|short_term_capital_gains"
    ):
        tenforty.evaluate_returns(
            year=[2025, 2025],
            filing_status="Single",
            short_term_capital_gains=[0, -5_000],
            long_term_capital_gains=60_000,
            collectibles_gain=10_000,
        )


@pytest.mark.requires_graph
@pytest.mark.parametrize("entry", ["marginal_rate", "solve_for_income"])
def test_rate_and_solver_entries_refuse_the_loss(entry):
    """marginal_rate and solve_for_income refuse as evaluate_return does."""
    kwargs = {
        "year": 2025,
        "filing_status": "Single",
        "short_term_capital_gains": -5_000,
        "long_term_capital_gains": 60_000,
        "collectibles_gain": 10_000,
    }
    with pytest.raises(UnsupportedInputError, match="short_term_capital_gains"):
        if entry == "marginal_rate":
            tenforty.marginal_rate(**kwargs)
        else:
            tenforty.solve_for_income(target_tax=10_000, **kwargs)


@pytest.mark.parametrize(
    ("year", "name", "fragment"),
    [
        (2018, "collectibles_gain", "pre-2018 layout"),
        (2019, "collectibles_gain", "starts from wages"),
        (2021, "collectibles_gain", "never clears"),
        (2023, "collectibles_gain", "lines 33-43 only when line 1"),
        (2019, "unrecaptured_section_1250_gain", "no line for Schedule D line 19"),
        (2022, "unrecaptured_section_1250_gain", "lines 35-37"),
    ],
)
def test_ots_refuses_each_year_with_its_reason(year, name, fragment):
    """OTS refuses each year with that year's defect, naming year and engine."""
    with pytest.raises(UnsupportedInputError, match=fragment) as raised:
        tenforty.evaluate_return(
            year=year,
            filing_status="Single",
            w2_income=100_000,
            long_term_capital_gains=20_000,
            backend="ots",
            **{name: 5_000},
        )
    assert raised.value.code == "ots_special_rate_gain"
    assert raised.value.identifier == name
    assert f"No backend computes it for {year}" in str(raised.value)


@pytest.mark.requires_graph
def test_auto_routes_2025_special_gain_to_the_graph():
    """The default backend computes the reference return (fixture row reference)."""
    result = tenforty.evaluate_return(
        year=2025,
        filing_status="Single",
        w2_income=700_000,
        long_term_capital_gains=100_000,
        collectibles_gain=100_000,
    )
    assert result.federal_total_tax == pytest.approx(246_492.75, abs=0.005)
