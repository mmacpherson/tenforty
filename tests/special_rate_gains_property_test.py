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

Tolerance. Where the ordinary amount is under $100,000 the worksheets take its
tax from the Tax Table, which prices a $50 row at its midpoint and rounds to
whole dollars. The top rate below $100,000 in 2024 and 2025 is 22%, so one
lookup is at most $25 x 22% + $0.50 = $6 from the exact rate schedule.
Reclassifying gain moves the ordinary amount (Schedule D Tax Worksheet line 21
against QDCGTW line 5), so two returns compared can invert by twice that, $12.
The tests allow it when taxable income less the long-term gain and qualified
dividends (a floor on that ordinary amount) is under $100,000; above, the Tax
Computation Worksheet is exact to the cent and the tolerance is a cent.
"""

from __future__ import annotations

import math

import pytest
from hypothesis import assume, given
from hypothesis import strategies as st
from pydantic import ValidationError

import tenforty
from tenforty.errors import GraphInputError, GraphSolverError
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
    return 2 * (25 * 0.22 + 0.50) if table else CENTS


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


def test_oversum_of_huge_amounts_is_a_validation_error():
    """Amounts whose float sum overflows still get the validation error, not OverflowError."""
    with pytest.raises(
        ValidationError,
        match=r"collectibles_gain=1e\+308 \+ unrecaptured_section_1250_gain=1e\+308 "
        r"exceeds long_term_capital_gains=1e\+308",
    ):
        tenforty.evaluate_return(
            year=2025,
            filing_status="Single",
            long_term_capital_gains=1e308,
            collectibles_gain=1e308,
            unrecaptured_section_1250_gain=1e308,
        )


def test_special_amounts_beyond_the_long_term_gain_are_rejected():
    """The two parts may not add up to more than the long-term gain."""
    with pytest.raises(
        ValidationError,
        match=r"collectibles_gain=40000\.0 \+ unrecaptured_section_1250_gain=30000\.0 "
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


@pytest.mark.requires_ots
@pytest.mark.parametrize(
    ("year", "name", "fragment"),
    [
        (2018, "collectibles_gain", "pre-2018 layout"),
        (2019, "collectibles_gain", "starts from wages"),
        (2021, "collectibles_gain", "has not enabled it for 2020 and 2021"),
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


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "special",
    [{"collectibles_gain": 20_000}, {"unrecaptured_section_1250_gain": 5_000}],
)
def test_direct_graph_backend_refuses_the_loss(special):
    """The graph backend itself refuses, not only the convenience functions."""
    from tenforty.backends import get_backend
    from tenforty.models import TaxReturnInput

    tax_input = TaxReturnInput(
        year=2025,
        filing_status="Single",
        w2_income=200_000,
        long_term_capital_gains=20_000,
        short_term_capital_gains=-1_000,
        **special,
    )
    backend = get_backend("graph", 2025)
    for call in (
        lambda: backend.evaluate(tax_input),
        lambda: backend.evaluate_batch(
            2025,
            None,
            {
                "w2_income": [200_000],
                "long_term_capital_gains": [20_000],
                "short_term_capital_gains": [-1_000],
                **{name: [value] for name, value in special.items()},
            },
            ["Single"],
            mode="zip",
        ),
        lambda: backend.solve(tax_input, "federal_total_tax", 50_000, "w2_income"),
        lambda: backend.gradients(tax_input, "federal_total_tax"),
        lambda: backend.gradient(tax_input, "federal_total_tax", "w2_income"),
    ):
        with pytest.raises(UnsupportedInputError) as raised:
            call()
        assert raised.value.code == "special_rate_gain_with_loss"


@pytest.mark.parametrize(
    ("long_term", "collectibles", "unrecaptured", "admitted"),
    [
        (10_000, 10_000, 1, False),
        (10_009, 10_009, 0, True),
        (1.64, 0.16, 1.48, True),
        (1.64, 0.16, 1.49, False),
    ],
)
@pytest.mark.parametrize("traps", [False, True])
def test_sum_check_ignores_the_callers_decimal_context(
    long_term, collectibles, unrecaptured, admitted, traps
):
    """Admission is exact, whatever decimal precision or traps the caller set."""
    from decimal import Inexact, Rounded, localcontext

    from tenforty.models import TaxReturnInput

    with localcontext() as context:
        context.prec = 4
        if traps:
            context.traps[Inexact] = True
            context.traps[Rounded] = True
        kwargs = {
            "year": 2025,
            "filing_status": "Single",
            "w2_income": 100_000,
            "long_term_capital_gains": long_term,
            "collectibles_gain": collectibles,
            "unrecaptured_section_1250_gain": unrecaptured,
        }
        if admitted:
            TaxReturnInput(**kwargs)
        else:
            with pytest.raises(
                ValidationError, match="exceeds long_term_capital_gains"
            ):
                TaxReturnInput(**kwargs)


def test_field_help_says_ots_refuses_every_year():
    """The public field help names the graph as the only engine, OTS refusing every year."""
    from tenforty.models import TaxReturnInput

    for name in ("collectibles_gain", "unrecaptured_section_1250_gain"):
        help_text = TaxReturnInput.model_fields[name].description
        assert "federal graph for 2024-2025 only" in help_text
        assert "OTS refuses a positive amount in every year" in help_text
        assert "OTS 2020-2021;" not in help_text


FINAL_AMOUNTS = "federal.schedule_d.lines_18_19.final_amounts_as_supplied"


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("special", "reported"),
    [
        ({}, False),
        ({"collectibles_gain": 10_000}, True),
        ({"unrecaptured_section_1250_gain": 10_000}, True),
    ],
)
def test_final_amounts_record_on_positive_special_gain(year, special, reported):
    """A positive amount reports that lines 18 and 19 are used as supplied."""
    result = tenforty.evaluate_return(
        year=year,
        filing_status="Single",
        w2_income=80_000,
        long_term_capital_gains=30_000,
        backend="graph",
        **special,
    )
    ids = {record.id for record in result.assumptions}
    assert (FINAL_AMOUNTS in ids) is reported


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    ("state", "special", "record"),
    [
        (
            "MA",
            {"collectibles_gain": 10_000},
            "ma.schedule_b.line_11.collectibles_not_separated",
        ),
        ("MA", {"unrecaptured_section_1250_gain": 10_000}, None),
        (
            "MT",
            {"collectibles_gain": 10_000},
            "mt.form_2.line_2.net_long_term_gain_not_entered",
        ),
        (
            "MT",
            {"unrecaptured_section_1250_gain": 10_000},
            "mt.form_2.line_2.net_long_term_gain_not_entered",
        ),
    ],
)
def test_state_special_gain_records(year, state, special, record):
    """MA records collectibles only; MT records either amount."""
    result = tenforty.evaluate_return(
        year=year,
        state=state,
        filing_status="Single",
        w2_income=80_000,
        long_term_capital_gains=30_000,
        backend="graph",
        allow_unvalidated=True,
        **special,
    )
    ids = {r.id for r in result.assumptions if r.state == state}
    special_ids = {
        "ma.schedule_b.line_11.collectibles_not_separated",
        "mt.form_2.line_2.net_long_term_gain_not_entered",
    }
    assert ids & special_ids == ({record} if record else set())


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("state", ["MO", "OR"])
def test_federal_tax_deduction_states_can_lower_state_tax(year, state):
    """Missouri and Oregon deduct federal tax: a higher federal tax can lower theirs."""
    base = {
        "year": year,
        "state": state,
        "filing_status": "Single",
        "w2_income": 45_000,
        "long_term_capital_gains": 30_000,
        "eitc_eligible": False,
        "backend": "graph",
        "allow_unvalidated": True,
    }
    preferential = tenforty.evaluate_return(**base)
    collectibles = tenforty.evaluate_return(**base, collectibles_gain=30_000)
    assert collectibles.federal_total_tax > preferential.federal_total_tax
    assert collectibles.state_total_tax < preferential.state_total_tax


SPECIAL_AXES = [
    ("collectibles_gain", "unrecaptured_section_1250_gain"),
    ("unrecaptured_section_1250_gain", "collectibles_gain"),
]


def _solve_base(year: int, other: str) -> dict:
    return {
        "year": year,
        "filing_status": "Single",
        "w2_income": 150_000,
        "long_term_capital_gains": 100_000,
        other: 30_000,
    }


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(("axis", "other"), SPECIAL_AXES)
@pytest.mark.parametrize("at", [0, 25_000, 70_000])
@pytest.mark.parametrize("on_step", ["raise", "closer"])
def test_special_axis_solves_within_the_long_term_gain(year, axis, other, at, on_step):
    """A target the axis reaches at 0, inside, or at the long-term gain less the other part solves.

    The answer stays within [0, 70,000] (100,000 less the other part's 30,000)
    and replays to the target; the endpoint target solves to the endpoint.
    """
    base = _solve_base(year, other)
    target = tenforty.evaluate_return(**base, **{axis: at}).federal_total_tax
    solved = tenforty.solve_for_income(
        target, **base, **{axis: 35_000}, for_input=axis, on_step=on_step
    )
    value = solved if on_step == "raise" else solved.value
    assert 0 <= value <= 70_000
    replayed = tenforty.evaluate_return(**base, **{axis: value}).federal_total_tax
    assert abs(replayed - target) <= tenforty.SOLVE_TOLERANCE
    if at == 70_000:
        assert value == 70_000


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(("axis", "other"), SPECIAL_AXES)
def test_special_axis_target_beyond_the_long_term_gain_is_a_solver_outcome(
    year, axis, other
):
    """A target only an oversized part would reach is no_bracket, never a model error."""
    base = _solve_base(year, other)
    top = tenforty.evaluate_return(**base, **{axis: 70_000}).federal_total_tax
    with pytest.raises(GraphSolverError) as raised:
        tenforty.solve_for_income(top + 5_000, **base, for_input=axis)
    assert raised.value.code == "no_bracket"


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize(
    "axis", ["collectibles_gain", "unrecaptured_section_1250_gain"]
)
def test_special_axis_beside_a_short_term_loss_stays_at_zero(year, axis):
    """With a short-term loss any positive part is refused, so the search holds 0."""
    base = {
        "year": year,
        "filing_status": "Single",
        "w2_income": 150_000,
        "long_term_capital_gains": 100_000,
        "short_term_capital_gains": -3_000,
    }
    start = tenforty.evaluate_return(**base).federal_total_tax
    with pytest.raises(GraphSolverError) as raised:
        tenforty.solve_for_income(start + 1_000, **base, for_input=axis)
    assert raised.value.code == "no_bracket"
    assert raised.value.details["domain"] == [0.0, 0.0] or "[0.0, 0.0]" in str(
        raised.value
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_long_term_gain_axis_stops_at_the_special_parts(year):
    """Solving long_term_capital_gains never goes below collectibles plus 1250 gain."""
    base = {
        "year": year,
        "filing_status": "Single",
        "w2_income": 150_000,
        "collectibles_gain": 20_000,
        "unrecaptured_section_1250_gain": 10_000,
    }
    floor = tenforty.evaluate_return(
        **base, long_term_capital_gains=30_000
    ).federal_total_tax
    solved = tenforty.solve_for_income(
        floor,
        **base,
        long_term_capital_gains=80_000,
        for_input="long_term_capital_gains",
    )
    assert solved >= 30_000
    replayed = tenforty.evaluate_return(**base, long_term_capital_gains=solved)
    assert abs(replayed.federal_total_tax - floor) <= tenforty.SOLVE_TOLERANCE
    with pytest.raises(GraphSolverError) as raised:
        tenforty.solve_for_income(
            floor - 500,
            **base,
            long_term_capital_gains=80_000,
            for_input="long_term_capital_gains",
        )
    assert raised.value.code == "no_bracket"


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    ("long_term", "other", "expected"),
    [
        (100_000, 30_000, 70_000.0),
        (0.3, 0.1, 0.2),
        (1.64, 1.48, 0.16),
    ],
)
def test_special_axis_domain_is_read_as_the_model_reads_decimals(
    long_term, other, expected
):
    """The upper end is the largest float the model accepts, rounded inward."""
    from tenforty.backends.graph import _solve_domain
    from tenforty.models import TaxReturnInput

    model = TaxReturnInput(
        year=2025,
        filing_status="Single",
        long_term_capital_gains=long_term,
        unrecaptured_section_1250_gain=other,
    )
    lower, upper = _solve_domain(model, "collectibles_gain", 0.0)
    assert (lower, upper) == (0.0, expected)
    TaxReturnInput(
        **model.model_dump(exclude={"state", "collectibles_gain"}),
        collectibles_gain=upper,
    )
    with pytest.raises(ValidationError):
        TaxReturnInput(
            **model.model_dump(exclude={"state", "collectibles_gain"}),
            collectibles_gain=math.nextafter(upper, math.inf),
        )


@pytest.mark.requires_graph
@pytest.mark.parametrize("upper", [70_000.01, 2.0**50])
def test_native_solver_refuses_a_domain_beyond_the_long_term_gain(upper):
    """The Rust exact solver refuses bounds past the legal range on its own."""
    from fractions import Fraction

    from tenforty._exact_federal_qa import solve_row
    from tenforty.models import TaxReturnInput

    model = TaxReturnInput(
        **_solve_base(2025, "unrecaptured_section_1250_gain"),
    )
    with pytest.raises(GraphInputError) as raised:
        solve_row(
            model,
            original_ordinary=0.0,
            outputs=("us_1040_L24_total_tax",),
            axis="collectibles_gain",
            target=Fraction(40_000),
            tolerance=Fraction(1, 200),
            seed=0.0,
            domain=(0.0, upper),
        )
    assert raised.value.code == "invalid_config"


@pytest.mark.requires_graph
def test_float_solver_refuses_a_special_gain_node():
    """The float solver has no domain, so a special-gain node is not an axis."""
    with pytest.raises(GraphInputError) as raised:
        tenforty.solve_for_income(
            50_000,
            year=2025,
            w2_income=150_000,
            long_term_capital_gains=100_000,
            for_input="us_schedule_d_L18_collectibles_28_rate_gain",
        )
    assert raised.value.code == "invalid_axis"


def _native_solve(model, axis: str, domain: tuple[float, float]):
    from fractions import Fraction

    from tenforty._exact_federal_qa import solve_row

    return solve_row(
        model,
        original_ordinary=0.0,
        outputs=("us_1040_L24_total_tax",),
        axis=axis,
        target=Fraction(45_379),
        tolerance=Fraction(1, 1_000_000),
        seed=domain[0],
        domain=domain,
    )


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "part", ["collectibles_gain", "unrecaptured_section_1250_gain"]
)
@pytest.mark.parametrize(
    ("axis", "domain"),
    [
        ("short_term_capital_gains", (-1_000.0, -1_000.0)),
        ("short_term_capital_gains", (-0.01, 50_000.0)),
        ("long_term_capital_gains", (39_999.99, 100_000.0)),
    ],
)
def test_native_solver_refuses_totals_past_a_positive_part(part, axis, domain):
    """Beside a positive part, the totals may not go into a loss or below the part."""
    from tenforty.models import TaxReturnInput

    model = TaxReturnInput(
        year=2025,
        filing_status="Single",
        w2_income=150_000,
        long_term_capital_gains=100_000,
        **{part: 40_000},
    )
    with pytest.raises(GraphInputError) as raised:
        _native_solve(model, axis, domain)
    assert raised.value.code == "invalid_config"


@pytest.mark.requires_graph
@pytest.mark.parametrize(
    "axis", ["short_term_capital_gains", "long_term_capital_gains"]
)
def test_native_solver_keeps_signed_totals_with_no_part(axis):
    """With both parts zero a signed total may still be searched below zero."""
    from tenforty.models import TaxReturnInput

    model = TaxReturnInput(
        year=2025, filing_status="Single", w2_income=150_000, **{axis: -1_000}
    )
    try:
        _native_solve(model, axis, (-1_000.0, -1_000.0))
    except GraphSolverError:
        pass


@pytest.mark.requires_graph
def test_claimable_filer_with_collectibles_composes_both_worksheets():
    """The dependent standard deduction and the Schedule D Tax Worksheet compose.

    Independent derivation (2025 Form 1040 instructions, Standard Deduction
    Worksheet for Dependents and Schedule D Tax Worksheet; 2025 Single): wages
    5,000, long-term gain 20,000, all collectibles, claimable. Standard
    deduction: larger of 1,350 and 5,000 + 450 = 5,450, below 15,000.
    Taxable income 25,000 - 5,450 = 19,550, all of it below the gain, so the
    worksheet taxes the 28% gain at the ordinary rates: Tax Table row
    19,550-19,600, midpoint 19,575: 1,192.50 + 12% x (19,575 - 11,925) =
    2,110.50, rounded 2,111.
    """
    kwargs = {
        "year": 2025,
        "filing_status": "Single",
        "w2_income": 5_000,
        "long_term_capital_gains": 20_000,
        "collectibles_gain": 20_000,
        "filer_claimable_as_dependent": True,
        "backend": "graph",
    }
    result = tenforty.evaluate_return(**kwargs)
    assert result.federal_taxable_income == 19_550
    assert result.federal_income_tax == 2_111
    ids = {record.id for record in result.assumptions}
    assert {FINAL_AMOUNTS, "federal.form_8615.not_applied"} <= ids
    del kwargs["backend"]
    solved = tenforty.solve_for_income(
        2_111, **kwargs | {"collectibles_gain": 5_000}, for_input="collectibles_gain"
    )
    replayed = tenforty.evaluate_return(**kwargs | {"collectibles_gain": solved})
    assert abs(replayed.federal_income_tax - 2_111) <= tenforty.SOLVE_TOLERANCE


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("loss", [-0.01, -4715.40])
def test_special_gain_directions_require_supported_netting(year, loss):
    """The wage direction remains available when both gain directions are barred."""
    from tenforty.mappings import federal_nodes_for

    args = dict(
        year=year,
        filing_status="Head_of_House",
        w2_income=342593.06,
        taxable_interest=5632.19,
        ordinary_dividends=25760.83,
        long_term_capital_gains=39207.95,
        short_term_capital_gains=loss,
        self_employment_income=66372.26,
        qbi_is_sstb=False,
    )
    rates = tenforty.marginal_rates(**args)
    assert rates["w2_income"] == tenforty.marginal_rate(**args)
    at_zero = tenforty.marginal_rates(**(args | {"short_term_capital_gains": 0}))
    for field in ("collectibles_gain", "unrecaptured_section_1250_gain"):
        assert rates[field] is None
        assert at_zero[field] is not None
        with pytest.raises(UnsupportedInputError) as forward:
            tenforty.evaluate_return(**args, **{field: 0.01})
        for axis in (field, *federal_nodes_for(field, year)):
            with pytest.raises(UnsupportedInputError, match=axis) as direction:
                tenforty.marginal_rate(**args, wrt=axis)
            assert (
                direction.value.code
                == forward.value.code
                == "special_rate_gain_with_loss"
            )
            assert direction.value.identifier == "short_term_capital_gains"
