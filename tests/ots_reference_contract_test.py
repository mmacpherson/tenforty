"""The tests' OTS entry computes what the public ``backend="ots"`` route refuses.

From ``OTS_REFERENCE_FROM_YEAR`` the graph backend is the only engine tenforty
runs: every public ``backend="ots"`` call on those years refuses with
``UnsupportedReturnError`` code ``"graph_only_year"``, unless validation refuses
the call first in the same words either way. ``tests/fixtures/ots_reference``
keeps OTS on those years for the comparison tests, and its outcome is OTS's
own: a return, or an OTS refusal, never the graph-only one. Each case runs both
ways over the grid that held the two routes equal while both computed.
"""

from __future__ import annotations

import math
import warnings
from collections.abc import Callable
from typing import Any

import polars as pl
import pytest
from hypothesis import given, settings
from hypothesis import strategies as st

import tenforty
from tenforty import FederalItemized, UnsupportedReturnError, core, routing
from tenforty._ots_catalog import use_ots_catalog
from tenforty.models import OTSState
from tests.fixtures import ots_reference
from tests.fixtures.required_facts import credit_neutral_facts

pytestmark = pytest.mark.requires_ots

YEARS = tuple(
    year for year in (2024, 2025) if year >= ots_reference.OTS_REFERENCE_FROM_YEAR
)
STATES = (None, *(state.value for state in OTSState if state is not OTSState.NONE))
FILING_STATUSES = (
    "Single",
    "Married/Joint",
    "Married/Sep",
    "Head_of_House",
    "Widow(er)",
)

PROFILES: dict[str, dict[str, Any]] = {
    "zero": {},
    "wages": {"w2_income": 85_000},
    "high_wages": {"w2_income": 640_000},
    "investments": {
        "w2_income": 60_000,
        "taxable_interest": 1_200,
        "ordinary_dividends": 3_000,
        "qualified_dividends": 2_000,
        "short_term_capital_gains": 4_000,
        "long_term_capital_gains": 25_000,
    },
    "self_employed": {
        "self_employment_income": 70_000,
        "qbi_w2_wages": 10_000,
        "qbi_ubia": 5_000,
        "rental_income": 8_000,
        "schedule_1_income": 2_000,
    },
    "family": {
        "w2_income": 120_000,
        "num_dependents": 2,
        "filer_65_or_older": True,
        "state_and_local_taxes": 12_000,
        "federal_itemized": FederalItemized(regular_tax=30_000, amt=30_000),
    },
    "legacy_itemized": {"w2_income": 150_000, "itemized_deductions": 40_000},
    "schedule_1a": {
        "w2_income": 90_000,
        "qualified_tips": 5_000,
        "qualified_overtime": 3_000,
        "vehicle_loan_interest": 2_000,
        "tax_exempt_interest": 500,
    },
    "amt": {"w2_income": 300_000, "incentive_stock_option_gains": 200_000},
    "forced_standard": {
        "w2_income": 95_000,
        "standard_or_itemized": "Standard",
        "state_and_local_taxes": 9_000,
    },
}


def _same_value(left: object, right: object) -> bool:
    if isinstance(left, float) and isinstance(right, float):
        return (math.isnan(left) and math.isnan(right)) or left == right
    return left == right


def _comparable(result: object) -> object:
    if isinstance(result, pl.DataFrame):
        return (result.schema, result.to_dicts())
    return result.model_dump()


def _outcome(call: Callable[..., object], **kwargs: Any) -> tuple:
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        try:
            result: tuple = ("result", _comparable(call(**kwargs)))
        except Exception as error:
            result = ("raise", type(error), str(error))
    return result, [(w.category, str(w.message)) for w in caught]


def _assert_same(left: object, right: object, path: str = "") -> None:
    if isinstance(left, dict) and isinstance(right, dict):
        assert left.keys() == right.keys(), path
        for key in left:
            _assert_same(left[key], right[key], f"{path}.{key}")
    elif isinstance(left, list | tuple) and isinstance(right, list | tuple):
        assert len(left) == len(right), path
        for index, (a, b) in enumerate(zip(left, right, strict=True)):
            _assert_same(a, b, f"{path}[{index}]")
    else:
        assert _same_value(left, right), f"{path}: {left!r} != {right!r}"


GRAPH_ONLY = "is graph-only:"


def _is_graph_only(outcome: tuple) -> bool:
    return (
        outcome[0] == "raise"
        and outcome[1] is UnsupportedReturnError
        and GRAPH_ONLY in outcome[2]
    )


def assert_public_refuses(
    public: Callable, reference: Callable, **kwargs: Any
) -> tuple:
    """Run one call both ways; the public route refuses, the entry runs OTS.

    The public call refuses as graph-only, or with the entry's own refusal when
    validation refuses the call before the year is routed. Returns the entry's
    outcome.
    """
    public_outcome, _ = _outcome(public, **kwargs)
    reference_outcome = _outcome(reference, **kwargs)
    assert public_outcome[0] == "raise", public_outcome
    if not _is_graph_only(public_outcome):
        _assert_same(public_outcome, reference_outcome[0])
    assert not _is_graph_only(reference_outcome[0]), reference_outcome
    return reference_outcome


def assert_scalar_refused(**kwargs: Any) -> tuple:
    """Compare one ``evaluate_return`` call both ways."""
    return assert_public_refuses(
        tenforty.evaluate_return, ots_reference.evaluate_return, **kwargs
    )


def assert_batch_refused(**kwargs: Any) -> tuple:
    """Compare one ``evaluate_returns`` call both ways."""
    return assert_public_refuses(
        tenforty.evaluate_returns, ots_reference.evaluate_returns, **kwargs
    )


def test_the_reference_years_start_at_the_test_only_ots_module():
    """The entry's first year is the from-2024 module's, from the generated map."""
    from tenforty._ots_modules import OTS_MODULE_YEARS
    from tests.fixtures.ots_reference._ots_modules import (
        OTS_MODULE_YEARS as REFERENCE_MODULE_YEARS,
    )

    assert ots_reference.OTS_REFERENCE_FROM_YEAR == min(
        REFERENCE_MODULE_YEARS["tenforty.otslib_from2024"]
    )
    assert "tenforty.otslib_from2024" not in OTS_MODULE_YEARS


@pytest.mark.parametrize("state", STATES)
@pytest.mark.parametrize("year", YEARS)
def test_every_state_status_and_profile_is_refused_publicly(year, state):
    """Every state, status and input profile: the public route refuses it."""
    outcomes = {"result": 0, "raise": 0}
    for filing_status in FILING_STATUSES:
        for profile in PROFILES.values():
            (kind, *_), _ = assert_scalar_refused(
                year=year,
                state=state,
                filing_status=filing_status,
                backend="ots",
                **profile,
            )
            outcomes[kind] += 1
    assert sum(outcomes.values()) == len(FILING_STATUSES) * len(PROFILES)
    with use_ots_catalog(ots_reference.REFERENCE_OTS):
        served = routing.ots_serves(year, OTSState(state) if state else None)
    if served:
        assert outcomes["result"], "OTS serves this return, so some profile computes"


@pytest.mark.parametrize("year", YEARS)
def test_federal_wage_returns_compute_rather_than_refuse(year):
    """The comparison is between computed returns, not only between refusals."""
    (kind, *_), _ = assert_scalar_refused(year=year, w2_income=50_000, backend="ots")
    assert kind == "result"


@pytest.mark.parametrize("state", ["MI", "WA", "XX", ""])
@pytest.mark.parametrize("year", YEARS)
def test_route_refusals_stay_the_entrys(year, state):
    """A return OTS refuses or has no program for is refused by the entry too."""
    (kind, *_), _ = assert_scalar_refused(
        year=year, state=state, w2_income=50_000, backend="ots"
    )
    if state in ("MI", "XX"):
        assert kind == "raise"


@pytest.mark.parametrize(
    "year", [float("inf"), float("-inf"), float("nan"), 2024.5, "2024", None, True]
)
@pytest.mark.parametrize("on_error", ["raise", "abc"])
def test_years_that_are_not_tax_years_are_refused(year, on_error):
    """A year that is no tax year fails, scalar and batch, on either route."""
    assert_scalar_refused(year=year, w2_income=50_000, backend="ots", on_error=on_error)
    assert_batch_refused(
        year=[2024, year], w2_income=50_000.0, backend="ots", on_error=on_error
    )


@pytest.mark.parametrize(
    "kwargs",
    [
        {"dependent_exemptions": 4_000, "state": "NY"},
        {
            "itemized_deductions": 1,
            "federal_itemized": FederalItemized(regular_tax=1, amt=1),
        },
        {"federal_itemized": FederalItemized(regular_tax=10, amt=50)},
        {"filing_status": "Married/Joint", "state": "OH"},
        {"w2_income": float("nan")},
        {"w2_income": -5.0},
        {"on_error": "explode"},
        {"allow_unvalidated": "yes"},
        {"allow_unvalidated": True, "state": "CA"},
        {"filing_status": "Married/Joint", "state": "OH", "state_facts": "credit"},
        {"state": "MA", "state_facts": "credit_va"},
    ],
    ids=lambda kwargs: ",".join(sorted(kwargs)),
)
@pytest.mark.parametrize("year", YEARS)
def test_refused_and_invalid_inputs_are_refused_publicly(year, kwargs):
    """Input refusals, validation errors and state facts: the public route refuses."""
    kwargs = dict(kwargs)
    if kwargs.get("state_facts") == "credit":
        kwargs["state_facts"] = credit_neutral_facts("OH", "Married/Joint")
    elif kwargs.get("state_facts") == "credit_va":
        kwargs["state_facts"] = credit_neutral_facts("VA", "Married/Joint")
    assert_scalar_refused(year=year, backend="ots", **{"w2_income": 70_000} | kwargs)


@pytest.fixture
def ots_fails(monkeypatch):
    """Make every OTS evaluation fail after routing and preflight."""

    def fail(year, state, natural_form_values):
        raise RuntimeError(f"OTS failed for {year}/{state}")

    monkeypatch.setattr(core, "evaluate_natural_input_form", fail)


@pytest.mark.parametrize(
    "on_error", ["raise", "warn", "ignore", tenforty.OTSErrorPolicy.WARN]
)
@pytest.mark.parametrize("year", YEARS)
def test_failure_policies_apply_in_the_entry_alone(ots_fails, year, on_error):
    """The entry raises, warns or returns NaN; the public route refuses first."""
    (kind, *_), caught = assert_scalar_refused(
        year=year, state="NY", w2_income=50_000, on_error=on_error, backend="ots"
    )
    assert kind == ("raise" if on_error == "raise" else "result")
    assert bool(caught) == (on_error in ("warn", tenforty.OTSErrorPolicy.WARN))
    (kind, *_), _ = assert_batch_refused(
        year=[year, year - 1],
        state=["NY", None],
        w2_income=[10_000, 50_000],
        on_error=on_error,
        backend="ots",
    )
    assert kind == ("raise" if on_error == "raise" else "result")


@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_batches_across_years_states_and_statuses_are_refused_publicly(mode):
    """A batch mixing earlier and reference years: refused publicly, framed by the entry."""
    years = [2023, *YEARS, YEARS[-1]] if mode == "zip" else [2023, *YEARS]
    count = len(years)
    columns = {
        "year": years,
        "state": (["CA", "NY", None, "NJ"] * count)[:count]
        if mode == "zip"
        else ["CA", "NY", None, "NJ", "TX"],
        "filing_status": (list(FILING_STATUSES) * count)[:count]
        if mode == "zip"
        else list(FILING_STATUSES),
        "w2_income": [25_000.0 * (index + 1) for index in range(count)]
        if mode == "zip"
        else [30_000.0, 180_000.0],
        "long_term_capital_gains": 5_000.0,
        "num_dependents": 1,
    }
    (kind, payload), _ = assert_batch_refused(backend="ots", mode=mode, **columns)
    assert kind == "result"
    assert payload[1]


@pytest.mark.parametrize(
    "kwargs",
    [
        {"state": ["NY", "MI"]},
        {"state": ["NY", "ZZ"]},
        {"state": "NY", "dependent_exemptions": [0.0, 4_000.0]},
        {"w2_income": [1.0, float("inf")]},
        {
            "itemized_deductions": 5.0,
            "federal_itemized": FederalItemized(regular_tax=1, amt=1),
        },
        {"state": None, "w2_income": []},
        {"mode": "zip", "w2_income": [1.0, 2.0], "state": ["NY", "CA", "NJ"]},
        {
            "state": ["MA", "OH"],
            "filing_status": "Married/Joint",
            "state_facts": "credit",
        },
        {"allow_unvalidated": 1},
        {"itemized_deductions": [0.0, 30_000.0], "w2_income": 200_000.0},
    ],
    ids=lambda kwargs: ",".join(sorted(kwargs)),
)
@pytest.mark.parametrize("year", YEARS)
def test_batch_refusals_and_conventions_are_refused_publicly(year, kwargs):
    """Whole-batch refusals, empty batches and per-row conventions: refused publicly."""
    kwargs = dict(kwargs)
    if kwargs.get("state_facts") == "credit":
        kwargs["state_facts"] = credit_neutral_facts("OH", "Married/Joint")
    assert_batch_refused(year=year, backend="ots", **{"w2_income": 60_000.0} | kwargs)


def test_positional_and_enum_year_calls_are_refused_publicly():
    """Enum years and the old positional call: refused publicly, run by the entry."""
    from tenforty.models import OTSYear

    year = OTSYear(YEARS[0])
    assert_scalar_refused(year=year, state="NC", w2_income=40_000, backend="ots")
    assert_public_refuses(
        lambda **_: tenforty.evaluate_return(
            YEARS[0], "VA", "Single", 0, 0.0, "Auto", 55_000.0, backend="ots"
        ),
        lambda **_: ots_reference.evaluate_return(
            YEARS[0], "VA", "Single", 0, 0.0, "Auto", 55_000.0, backend="ots"
        ),
    )
    assert_batch_refused(year=[year], state="NC", w2_income=[40_000.0], backend="ots")


def test_non_ots_and_earlier_calls_go_to_the_public_functions(monkeypatch):
    """Only OTS on a reference year leaves the public function."""
    calls = []
    monkeypatch.setattr(
        tenforty, "evaluate_return", lambda *a, **k: calls.append(k) or "public"
    )
    monkeypatch.setattr(
        tenforty, "evaluate_returns", lambda *a, **k: calls.append(k) or "public"
    )
    assert ots_reference.evaluate_return(year=2023, backend="ots") == "public"
    assert ots_reference.evaluate_return(year=YEARS[0], backend="graph") == "public"
    assert ots_reference.evaluate_return(year=YEARS[0]) == "public"
    assert ots_reference.evaluate_returns(year=[2022, 2023], backend="ots") == "public"
    assert len(calls) == 4


def _inputs() -> st.SearchStrategy[dict[str, Any]]:
    amounts = st.integers(0, 400_000).map(float)
    return st.fixed_dictionaries(
        {
            "year": st.sampled_from(YEARS),
            "state": st.sampled_from(STATES),
            "filing_status": st.sampled_from(FILING_STATUSES),
            "num_dependents": st.integers(0, 4),
            "w2_income": amounts,
        },
        optional={
            "taxable_interest": amounts,
            "ordinary_dividends": amounts,
            "short_term_capital_gains": st.integers(-5_000, 100_000).map(float),
            "long_term_capital_gains": amounts,
            "self_employment_income": amounts,
            "rental_income": st.integers(-20_000, 50_000).map(float),
            "schedule_1_income": amounts,
            "state_and_local_taxes": amounts,
            "qualified_tips": amounts,
            "filer_65_or_older": st.booleans(),
            "spouse_65_or_older": st.booleans(),
            "incentive_stock_option_gains": amounts,
            "standard_or_itemized": st.sampled_from(["Auto", "Standard", "Itemized"]),
            "on_error": st.sampled_from(["raise", "warn", "ignore"]),
        },
    )


@given(kwargs=_inputs())
@settings(max_examples=300)
def test_random_returns_are_refused_publicly(kwargs):
    """Bounded, as each example runs OTS: more examples add runtime, not coverage."""
    assert_scalar_refused(backend="ots", **kwargs)
