"""A negative count of people or W-2 wage is refused on every public entry point.

Each refusal is a pydantic ``ValidationError`` (a ``ValueError``) naming the
input and the rule, raised while the input is validated, before any backend
computes or any ``on_error`` policy applies. Zero and negative zero stay valid.
"""

import math
import warnings
from collections.abc import Callable

import pytest
from hypothesis import given
from hypothesis import strategies as st
from pydantic import ValidationError

import tenforty
from tenforty import state_facts
from tenforty.models import OTSBackendDeprecationWarning

COUNT_INPUTS = ("num_dependents", "num_ctc_dependents", "num_eitc_children")
NEGATIVE_VALUES: dict[str, st.SearchStrategy] = {
    name: st.integers(max_value=-1) for name in COUNT_INPUTS
} | {
    "w2_income": st.floats(
        max_value=-math.ulp(0.0), allow_nan=False, allow_infinity=False
    )
    | st.integers(max_value=-1)
}
ZERO_VALUES: dict[str, tuple] = {name: (0,) for name in COUNT_INPUTS} | {
    "w2_income": (0, 0.0, -0.0)
}

OTS_YEARS = tuple(range(2018, 2024))
GRAPH_YEARS = (2024, 2025)
BASE = {"w2_income": 60_000.0}


def _evaluate_return(year, backend, inputs):
    return tenforty.evaluate_return(year=year, backend=backend, **BASE | inputs)


def _evaluate_return_ignoring_errors(year, backend, inputs):
    return tenforty.evaluate_return(
        year=year, backend=backend, on_error="ignore", **BASE | inputs
    )


def _cross(year, backend, inputs):
    rows = {name: [0 if name in COUNT_INPUTS else 1.0, v] for name, v in inputs.items()}
    return tenforty.evaluate_returns(
        year=year, backend=backend, on_error="ignore", **BASE | rows
    )


def _zip(year, backend, inputs):
    rows = {name: [0 if name in COUNT_INPUTS else 1.0, v] for name, v in inputs.items()}
    return tenforty.evaluate_returns(
        year=year, backend=backend, mode="zip", **BASE | rows
    )


def _zip_across_engines(year, backend, inputs):
    """Put the negative row in an OTS group and the other row on graph."""
    rows = {name: [0 if name in COUNT_INPUTS else 1.0, v] for name, v in inputs.items()}
    return tenforty.evaluate_returns(
        year=[2025, 2023], backend="auto", mode="zip", **BASE | rows
    )


def _marginal_rate(year, backend, inputs):
    return tenforty.marginal_rate(year=year, **BASE | inputs)


def _marginal_rates(year, backend, inputs):
    return tenforty.marginal_rates(year=year, **BASE | inputs)


def _solve_for_income(year, backend, inputs):
    return tenforty.solve_for_income(
        5_000.0, year=year, on_step="closer", **BASE | inputs
    )


ANY_ENGINE: dict[str, Callable] = {
    "evaluate_return": _evaluate_return,
    "evaluate_return_ignore": _evaluate_return_ignoring_errors,
    "evaluate_returns_cross": _cross,
    "evaluate_returns_zip": _zip,
}
GRAPH_ONLY: dict[str, Callable] = {
    "marginal_rate": _marginal_rate,
    "marginal_rates": _marginal_rates,
    "solve_for_income": _solve_for_income,
}


def _assert_refused(error: ValidationError, name: str) -> None:
    (problem,) = error.errors()
    assert problem["loc"] == (name,)
    assert problem["type"] == "greater_than_equal"
    assert problem["ctx"] == {"ge": 0}
    assert "greater than or equal to 0" in str(error)
    assert name in str(error)


def _negatives():
    return st.sampled_from(sorted(NEGATIVE_VALUES)).flatmap(
        lambda name: st.tuples(st.just(name), NEGATIVE_VALUES[name])
    )


def _refuses(function, year, backend, name, value):
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", OTSBackendDeprecationWarning)
        with pytest.raises(ValidationError) as caught:
            function(year, backend, {name: value})
    _assert_refused(caught.value, name)


@given(
    _negatives(),
    st.sampled_from(sorted(ANY_ENGINE | GRAPH_ONLY)),
    st.sampled_from(GRAPH_YEARS),
)
def test_every_entry_point_refuses_a_negative_count_or_wage_on_graph(
    negative, entry, year
):
    """Every graph year and entry point refuses the input before computing."""
    name, value = negative
    _refuses((ANY_ENGINE | GRAPH_ONLY)[entry], year, "graph", name, value)


@pytest.mark.requires_ots
@given(
    _negatives(),
    st.sampled_from(sorted(ANY_ENGINE)),
    st.sampled_from(["auto", "ots"]),
    st.sampled_from(OTS_YEARS + GRAPH_YEARS),
)
def test_every_entry_point_refuses_a_negative_count_or_wage_on_ots(
    negative, entry, backend, year
):
    """Every OTS year, routed or explicit, refuses the input before computing.

    Needs OTS: without it, a batch for an OTS-only year is refused as
    unavailable before its rows are validated, so --graph-only deselects this.
    """
    name, value = negative
    if (
        backend == "ots"
        and year in GRAPH_YEARS
        and entry.startswith("evaluate_returns")
    ):
        # A batch selects the engine before validating the row values.
        with pytest.raises(tenforty.UnsupportedReturnError) as exc:
            ANY_ENGINE[entry](year, backend, {name: value})
        assert exc.value.code == "graph_only_year"
        return
    _refuses(ANY_ENGINE[entry], year, backend, name, value)


@pytest.mark.requires_ots
@given(_negatives())
def test_a_batch_across_engines_refuses_a_negative_count_or_wage(negative):
    """A zip batch that routes one row to graph and one to OTS refuses it too.

    Needs OTS: without it, the 2023 row makes the whole batch unavailable
    before any row is validated, so --graph-only deselects this test.
    """
    name, value = negative
    _refuses(_zip_across_engines, None, "auto", name, value)


ZERO_ENTRIES = [
    *sorted(ANY_ENGINE | GRAPH_ONLY),
    pytest.param("evaluate_returns_zip_across_engines", marks=pytest.mark.requires_ots),
]
ZERO_FUNCTIONS = (
    ANY_ENGINE
    | GRAPH_ONLY
    | {"evaluate_returns_zip_across_engines": _zip_across_engines}
)


@pytest.mark.parametrize("entry", ZERO_ENTRIES)
@pytest.mark.parametrize(
    ("name", "zero"),
    [(name, zero) for name, zeros in ZERO_VALUES.items() for zero in zeros],
)
def test_zero_is_still_accepted(entry, name, zero):
    """0 (and -0.0 for an amount) is in the domain on every entry point."""
    function = ZERO_FUNCTIONS[entry]
    inputs = {name: zero}
    if name == "num_eitc_children":
        inputs["eitc_eligible"] = True
    backend = "graph" if name == "num_eitc_children" else "auto"
    function(2025, backend, inputs)


def test_the_refusal_names_the_input_and_the_rule():
    """The user sees pydantic's message for the field, as for num_ctc_dependents."""
    with pytest.raises(ValidationError) as caught:
        tenforty.evaluate_return(year=2025, num_dependents=-1, w2_income=50_000)
    assert str(caught.value).splitlines()[:3] == [
        "1 validation error for TaxReturnInput",
        "num_dependents",
        (
            "  Input should be greater than or equal to 0 "
            "[type=greater_than_equal, input_value=-1, input_type=int]"
        ),
    ]
    assert isinstance(caught.value, ValueError)


STATE_FACT_COUNTS = sorted(
    (state, name)
    for (state, name), rows in state_facts._DECLARED_FACTS.items()
    if rows[-1][1]["unit"] == "Count"
)


def test_state_fact_counts_are_found():
    """The counts below are every Count fact, not a hand-kept list."""
    assert ("IN", "additional_exemption_children") in STATE_FACT_COUNTS
    assert ("NY", "spouse_dependents") in STATE_FACT_COUNTS


@pytest.mark.parametrize(("state", "name"), STATE_FACT_COUNTS)
@given(value=st.integers(max_value=-1))
def test_state_fact_counts_refuse_a_negative_count(state, name, value):
    """A state fact count is refused below 0 when the model is built."""
    model = state_facts.MODELS[state]
    with pytest.raises(ValidationError) as caught:
        model(**{name: value})
    _assert_refused(caught.value, name)
    assert getattr(model(**{name: 0}), name) == 0


def test_the_wage_refusal_names_the_input_and_the_rule():
    """W-2 box 1 cannot be negative; the message is the field's own."""
    with pytest.raises(ValidationError) as caught:
        tenforty.evaluate_return(year=2025, w2_income=-5000)
    assert str(caught.value).splitlines()[:3] == [
        "1 validation error for TaxReturnInput",
        "w2_income",
        (
            "  Input should be greater than or equal to 0 "
            "[type=greater_than_equal, input_value=-5000, input_type=int]"
        ),
    ]


def test_negative_zero_wages_are_kept_as_given():
    """-0.0 is not refused, and its return is the return of 0."""
    signed = tenforty.evaluate_return(year=2025, w2_income=-0.0, taxable_interest=1e4)
    plain = tenforty.evaluate_return(year=2025, w2_income=0.0, taxable_interest=1e4)
    assert signed.model_dump() == plain.model_dump()
