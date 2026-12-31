"""The tests' OTS entry computes what the public ``backend="ots"`` route refuses.

From ``OTS_REFERENCE_FROM_YEAR`` the graph backend is the only engine tenforty
runs: every public ``backend="ots"`` call on those years refuses with
``UnsupportedReturnError`` code ``"graph_only_year"``, unless validation refuses
the call first in the same words either way. ``tests/fixtures/ots_reference``
keeps OTS on those years for the comparison tests, and its outcome is OTS's
own: a return, or an OTS refusal, never the graph-only one. Each case states
the entry's expected outcome, a computed return or a refusal of a named type
and reason, and runs both ways over the grid that held the two routes equal
while both computed; any other outcome fails.
"""

from __future__ import annotations

import math
import re
import warnings
from collections.abc import Callable
from dataclasses import dataclass
from typing import Any

import pytest
from hypothesis import example, given, settings
from hypothesis import strategies as st
from pydantic import ValidationError

import tenforty
from tenforty import (
    FederalItemized,
    UnsupportedInputError,
    UnsupportedReturnError,
    core,
    routing,
)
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
    "retirement": {
        "w2_income": 20_000,
        "social_security_benefits": 24_000,
        "ira_distributions": 9_000,
        "taxable_ira_distributions": 9_000,
        "pensions": 15_000,
        "taxable_pensions": 12_000,
        "unemployment_compensation": 4_000,
        "tax_exempt_interest": 1_000,
    },
    "forced_standard": {
        "w2_income": 95_000,
        "standard_or_itemized": "Standard",
        "state_and_local_taxes": 9_000,
    },
}


RESULT = "result"


@dataclass(frozen=True)
class Refused:
    """An expected refusal: its exact type and a pattern its message matches.

    ``before_routing`` marks a refusal that validation raises before the year
    is routed, so the public route raises the same error; any other expected
    refusal is the entry's alone, and the public route refuses as graph-only.
    """

    error: type[BaseException]
    reason: str
    before_routing: bool = False


Expected = str | Refused


def _outcome(call: Callable[..., object], **kwargs: Any) -> tuple:
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        try:
            result: tuple = (RESULT, call(**kwargs))
        except Exception as error:
            result = ("raise", error)
    return result, [(w.category, str(w.message)) for w in caught]


def assert_graph_only_refusal(error: BaseException, year: int) -> None:
    """Check the public refusal for a graph-only year by its stable code and year."""
    assert type(error) is UnsupportedReturnError, repr(error)
    assert error.code == routing.GRAPH_ONLY_YEAR_CODE, repr(error)
    assert error.details == {"tax_year": year}, repr(error)


def _assert_expected(outcome: tuple, expected: Expected) -> None:
    kind, value = outcome
    if expected == RESULT:
        assert kind == RESULT, f"expected a computed return, got {value!r}"
        return
    assert kind == "raise", f"expected {expected}, got a computed return"
    assert type(value) is expected.error, f"expected {expected}, got {value!r}"
    assert re.search(expected.reason, str(value)), f"expected {expected}, got {value!r}"


def assert_public_refuses(
    public: Callable,
    reference: Callable,
    *,
    expected: Expected,
    refused_year: int | None,
    **kwargs: Any,
) -> tuple:
    """Run one call both ways; the entry's outcome is ``expected``.

    The public route refuses as graph-only for ``refused_year``, or, for a refusal
    validation raises before routing, with the entry's own error. Any other
    outcome on either route fails. Returns the entry's outcome and warnings.
    """
    public_outcome, _ = _outcome(public, **kwargs)
    reference_outcome, caught = _outcome(reference, **kwargs)
    _assert_expected(reference_outcome, expected)
    assert public_outcome[0] == "raise", "the public route computed a graph-only year"
    public_error = public_outcome[1]
    if isinstance(expected, Refused) and expected.before_routing:
        assert type(public_error) is type(reference_outcome[1]), repr(public_error)
        assert str(public_error) == str(reference_outcome[1])
    else:
        assert_graph_only_refusal(public_error, refused_year)
    return reference_outcome, caught


def assert_scalar_refused(*, expected: Expected, **kwargs: Any) -> tuple:
    """Compare one ``evaluate_return`` call both ways."""
    return assert_public_refuses(
        tenforty.evaluate_return,
        ots_reference.evaluate_return,
        expected=expected,
        refused_year=_routed_year(kwargs.get("year")),
        **kwargs,
    )


def assert_batch_refused(*, expected: Expected, **kwargs: Any) -> tuple:
    """Compare one ``evaluate_returns`` call both ways."""
    return assert_public_refuses(
        tenforty.evaluate_returns,
        ots_reference.evaluate_returns,
        expected=expected,
        refused_year=_routed_year(kwargs.get("year")),
        **kwargs,
    )


def _routed_year(year: object) -> int | None:
    years = year if isinstance(year, list) else [year]
    values = (getattr(value, "value", value) for value in years)
    graph_only = [
        value
        for value in values
        if type(value) is int and value >= ots_reference.OTS_REFERENCE_FROM_YEAR
    ]
    return graph_only[0] if graph_only else None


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


# What the vendored OTS release computes for the reference years, and what
# tenforty's OTS mapping refuses there. States with no income tax compute the
# federal return alone; the others have no OTS program for these years.
NO_INCOME_TAX = frozenset({"AK", "FL", "NV", "SD", "TN", "TX", "WA", "WY"})
OTS_STATE_PROGRAMS = frozenset(
    {"AZ", "CA", "MA", "MI", "NC", "NJ", "NY", "OH", "OR", "PA", "VA"}
)
_UNMAPPED = r"{field}=.* is not yet mapped for {state} on OTS"
_NO_FORCED_STANDARD = (
    r"OTS cannot force standard_or_itemized='Standard' for {state} with Schedule A"
)
_NO_FEDERAL_ITEMIZED = r"OTS cannot yet take a nonzero federal_itemized for {state}"
INPUT_REFUSALS: dict[tuple[str, str], str] = {
    ("AZ", "family"): _UNMAPPED.format(field="num_dependents", state="AZ"),
    ("AZ", "forced_standard"): _NO_FORCED_STANDARD.format(state="AZ"),
    ("CA", "family"): _NO_FEDERAL_ITEMIZED.format(state="CA"),
    ("CA", "forced_standard"): _NO_FORCED_STANDARD.format(state="CA"),
    ("MA", "family"): _UNMAPPED.format(field="filer_65_or_older", state="MA"),
    ("MA", "investments"): _UNMAPPED.format(
        field="short_term_capital_gains", state="MA"
    ),
    ("NC", "family"): _UNMAPPED.format(field="federal_itemized", state="NC"),
    ("NC", "legacy_itemized"): _UNMAPPED.format(
        field="itemized_deductions", state="NC"
    ),
    ("NY", "family"): _NO_FEDERAL_ITEMIZED.format(state="NY"),
    ("NY", "forced_standard"): _NO_FORCED_STANDARD.format(state="NY"),
    ("OR", "schedule_1a"): _UNMAPPED.format(field="qualified_tips", state="OR"),
    ("VA", "family"): _UNMAPPED.format(field="filer_65_or_older", state="VA"),
    ("VA", "legacy_itemized"): _UNMAPPED.format(
        field="itemized_deductions", state="VA"
    ),
}
NO_SCHEDULE_1A_IN_2024 = Refused(
    ValidationError, r"qualified_tips feeds Schedule 1-A", before_routing=True
)


def expected_grid_outcome(
    year: int, state: str | None, filing_status: str, profile: str
) -> Expected:
    """Return the entry's outcome for one grid return, in the order OTS refuses."""
    if year == 2024 and profile == "schedule_1a":
        return NO_SCHEDULE_1A_IN_2024
    if state is None or state in NO_INCOME_TAX:
        return RESULT
    if state not in OTS_STATE_PROGRAMS:
        return Refused(UnsupportedReturnError, rf"OTS does not support {year}/")
    if state == "MI":
        return Refused(UnsupportedReturnError, rf"OTS refuses the MI {year} return")
    if (state, profile) in INPUT_REFUSALS:
        return Refused(UnsupportedInputError, INPUT_REFUSALS[state, profile])
    if state == "MA" and filing_status == "Widow(er)":
        return Refused(
            UnsupportedInputError,
            r"OTS MA_1 cannot compute filing status 'Widow\(er\)'",
        )
    return RESULT


@pytest.mark.requires_ots_reference
@pytest.mark.parametrize("state", STATES)
@pytest.mark.parametrize("year", YEARS)
def test_every_state_status_and_profile_is_refused_publicly(year, state):
    """Every state, status and input profile: refused publicly, run by the entry."""
    for filing_status in FILING_STATUSES:
        for name, profile in PROFILES.items():
            if name == "retirement" and filing_status == "Married/Sep":
                profile = dict(profile, lived_with_spouse=False)
            assert_scalar_refused(
                expected=expected_grid_outcome(year, state, filing_status, name),
                year=year,
                state=state,
                filing_status=filing_status,
                backend="ots",
                **profile,
            )


@pytest.mark.requires_ots_reference
@pytest.mark.parametrize("year", YEARS)
def test_federal_wage_returns_compute_rather_than_refuse(year):
    """The comparison is between computed returns, not only between refusals."""
    (_, result), _ = assert_scalar_refused(
        expected=RESULT, year=year, w2_income=50_000, backend="ots"
    )
    assert result.federal_total_tax > 0


def test_a_reference_that_fails_a_valid_return_fails_the_helper(monkeypatch):
    """A broken reference cannot pass: an unexpected error is not an outcome."""

    def broken(**kwargs):
        raise RuntimeError("the reference is broken")

    with pytest.raises(AssertionError, match="expected a computed return"):
        assert_public_refuses(
            tenforty.evaluate_return,
            broken,
            expected=RESULT,
            refused_year=2025,
            year=2025,
            w2_income=50_000,
            backend="ots",
        )
    with pytest.raises(AssertionError, match="expected Refused"):
        assert_public_refuses(
            tenforty.evaluate_return,
            broken,
            expected=Refused(UnsupportedReturnError, "OTS refuses the MI 2025"),
            refused_year=2025,
            year=2025,
            state="MI",
            w2_income=50_000,
            backend="ots",
        )


def test_a_public_route_that_computes_fails_the_helper():
    """The public route must refuse; a computed public return fails the helper."""
    with pytest.raises(AssertionError, match="public route computed"):
        assert_public_refuses(
            lambda **kwargs: "computed",
            lambda **kwargs: "computed",
            expected=RESULT,
            refused_year=2025,
        )


@pytest.mark.parametrize("year", YEARS)
def test_the_public_refusal_names_its_code_and_year(year):
    """Scalar and batch: the stable code and the refused year, not the wording."""
    with pytest.raises(UnsupportedReturnError) as scalar:
        tenforty.evaluate_return(year=year, w2_income=50_000, backend="ots")
    assert_graph_only_refusal(scalar.value, year)
    with pytest.raises(UnsupportedReturnError) as batch:
        tenforty.evaluate_returns(
            year=[2023, year], w2_income=[50_000.0], backend="ots"
        )
    assert_graph_only_refusal(batch.value, year)


ROUTE_REFUSALS: dict[str, Expected] = {
    "MI": Refused(UnsupportedReturnError, r"OTS refuses the MI \d{4} return"),
    "WA": RESULT,
    "XX": Refused(
        ValidationError, r"state\n  Input should be None", before_routing=True
    ),
    "": Refused(ValidationError, r"state\n  Input should be None", before_routing=True),
}


@pytest.mark.requires_ots_reference
@pytest.mark.parametrize("state", ROUTE_REFUSALS)
@pytest.mark.parametrize("year", YEARS)
def test_route_refusals_stay_the_entrys(year, state):
    """A return OTS refuses or has no program for is refused by the entry too."""
    assert_scalar_refused(
        expected=ROUTE_REFUSALS[state],
        year=year,
        state=state,
        w2_income=50_000,
        backend="ots",
    )


_NOT_A_TAX_YEAR = Refused(
    ValidationError, r"year\n  Input should be 2018", before_routing=True
)
_NOT_A_TAX_YEAR_IN_THE_ENTRY = Refused(ValidationError, r"year\n  Input should be 2018")
_UNKNOWN_POLICY = Refused(
    ValueError, r"Unknown on_error policy: 'abc'", before_routing=True
)
# The batch refuses publicly on its 2024 row before it reads the second year,
# unless that year cannot be read as a number at all.
NOT_TAX_YEARS: dict[str, tuple[object, Expected]] = {
    "inf": (
        float("inf"),
        Refused(OverflowError, "cannot convert float infinity", before_routing=True),
    ),
    "-inf": (
        float("-inf"),
        Refused(OverflowError, "cannot convert float infinity", before_routing=True),
    ),
    "nan": (
        float("nan"),
        Refused(ValueError, "cannot convert float NaN", before_routing=True),
    ),
    "2024.5": (2024.5, _NOT_A_TAX_YEAR_IN_THE_ENTRY),
    "str": ("2024", _NOT_A_TAX_YEAR_IN_THE_ENTRY),
    "None": (
        None,
        Refused(TypeError, r"int\(\) argument must be", before_routing=True),
    ),
    "True": (
        True,
        Refused(UnsupportedReturnError, r"The OTS backend computes tax years .*; 1 is"),
    ),
}


@pytest.mark.parametrize("case", NOT_TAX_YEARS)
@pytest.mark.parametrize("on_error", ["raise", "abc"])
def test_years_that_are_not_tax_years_are_refused(case, on_error):
    """A year that is no tax year fails, scalar and batch, on either route."""
    year, batch_expected = NOT_TAX_YEARS[case]
    assert_scalar_refused(
        expected=_UNKNOWN_POLICY if on_error == "abc" else _NOT_A_TAX_YEAR,
        year=year,
        w2_income=50_000,
        backend="ots",
        on_error=on_error,
    )
    assert_batch_refused(
        expected=_UNKNOWN_POLICY if on_error == "abc" else batch_expected,
        year=[2024, year],
        w2_income=50_000.0,
        backend="ots",
        on_error=on_error,
    )


def _ots_input_refusal(reason: str) -> Refused:
    return Refused(UnsupportedInputError, reason)


INPUT_CASES: list = [
    pytest.param(
        {"dependent_exemptions": 4_000, "state": "NY"},
        _ots_input_refusal(r"OTS does not use dependent_exemptions=4000.0 on NY"),
        id="dependent_exemptions,state",
    ),
    pytest.param(
        {
            "itemized_deductions": 1,
            "federal_itemized": FederalItemized(regular_tax=1, amt=1),
        },
        Refused(
            ValidationError,
            r"Pass federal_itemized or the deprecated itemized_deductions",
            before_routing=True,
        ),
        id="federal_itemized,itemized_deductions",
    ),
    pytest.param(
        {"federal_itemized": FederalItemized(regular_tax=10, amt=50)},
        _ots_input_refusal(r"OTS cannot take federal_itemized with amt \(50.0\)"),
        id="federal_itemized",
    ),
    pytest.param(
        {"filing_status": "Married/Joint", "state": "OH"},
        RESULT,
        id="filing_status,state",
    ),
    pytest.param(
        {"w2_income": float("nan")},
        Refused(
            ValidationError,
            r"w2_income\n  Input should be a finite",
            before_routing=True,
        ),
        id="w2_income-nan",
    ),
    pytest.param(
        {"w2_income": -5.0},
        Refused(ValidationError, "w2_income", before_routing=True),
        id="w2_income-negative",
    ),
    pytest.param(
        {"on_error": "explode"},
        Refused(ValueError, r"Unknown on_error policy: 'explode'", before_routing=True),
        id="on_error",
    ),
    pytest.param(
        {"allow_unvalidated": "yes"},
        Refused(
            TypeError, r"allow_unvalidated must be True or False", before_routing=True
        ),
        id="allow_unvalidated",
    ),
    pytest.param(
        {"allow_unvalidated": True, "state": "CA"}, RESULT, id="allow_unvalidated,state"
    ),
    pytest.param(
        {"filing_status": "Married/Joint", "state": "OH", "state_facts": "credit"},
        _ots_input_refusal(
            r"The ots backend does not take "
            r"state_facts.OH.spouses_both_have_qualifying_income"
        ),
        id="filing_status,state,state_facts",
    ),
    pytest.param(
        {"state": "MA", "state_facts": "credit_va"},
        Refused(
            UnsupportedInputError,
            r"state_facts has a model for VA, but no requested return is for VA",
            before_routing=True,
        ),
        id="state,state_facts",
    ),
]


@pytest.mark.requires_ots_reference
@pytest.mark.parametrize(("kwargs", "expected"), INPUT_CASES)
@pytest.mark.parametrize("year", YEARS)
def test_refused_and_invalid_inputs_are_refused_publicly(year, kwargs, expected):
    """Input refusals, validation errors and state facts: the public route refuses."""
    kwargs = dict(kwargs)
    if kwargs.get("state_facts") == "credit":
        kwargs["state_facts"] = credit_neutral_facts("OH", "Married/Joint")
    elif kwargs.get("state_facts") == "credit_va":
        kwargs["state_facts"] = credit_neutral_facts("VA", "Married/Joint")
    assert_scalar_refused(
        expected=expected, year=year, backend="ots", **{"w2_income": 70_000} | kwargs
    )


@pytest.fixture
def ots_fails(monkeypatch):
    """Make every OTS evaluation fail after routing and preflight."""

    def fail(year, state, natural_form_values):
        raise RuntimeError(f"OTS failed for {year}/{state}")

    monkeypatch.setattr(core, "evaluate_natural_input_form", fail)


@pytest.mark.requires_ots_reference
@pytest.mark.parametrize(
    "on_error", ["raise", "warn", "ignore", tenforty.OTSErrorPolicy.WARN]
)
@pytest.mark.parametrize("year", YEARS)
def test_failure_policies_apply_in_the_entry_alone(ots_fails, year, on_error):
    """The entry raises, warns or returns NaN; the public route refuses first."""
    expected = (
        Refused(RuntimeError, rf"OTS failed for OTSYear.YEAR_{year}/OTSState.NY")
        if on_error == "raise"
        else RESULT
    )
    (_, result), caught = assert_scalar_refused(
        expected=expected,
        year=year,
        state="NY",
        w2_income=50_000,
        on_error=on_error,
        backend="ots",
    )
    assert bool(caught) == (on_error in ("warn", tenforty.OTSErrorPolicy.WARN))
    if expected == RESULT:
        assert math.isnan(result.state_total_tax)
    (_, frame), _ = assert_batch_refused(
        expected=expected,
        year=[year, year - 1],
        state=["NY", None],
        w2_income=[10_000, 50_000],
        on_error=on_error,
        backend="ots",
    )
    if expected == RESULT:
        assert frame.height == 8


@pytest.mark.requires_ots_reference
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
    (_, frame), _ = assert_batch_refused(
        expected=RESULT, backend="ots", mode=mode, **columns
    )
    assert frame.height == (count if mode == "zip" else count * 5 * 5 * 2)
    assert set(frame["year"]) == set(years)


BATCH_CASES: list = [
    pytest.param(
        {"state": ["NY", "MI"]},
        Refused(UnsupportedReturnError, r"OTS refuses the MI \d{4} return"),
        id="state-MI",
    ),
    pytest.param(
        {"state": ["NY", "ZZ"]},
        Refused(ValueError, r"'ZZ' is not a valid OTSState"),
        id="state-ZZ",
    ),
    pytest.param(
        {"state": "NY", "dependent_exemptions": [0.0, 4_000.0]},
        _ots_input_refusal(r"OTS does not use dependent_exemptions=4000.0 on NY"),
        id="dependent_exemptions,state",
    ),
    pytest.param(
        {"w2_income": [1.0, float("inf")]},
        Refused(
            ValidationError,
            r"w2_income.1\n  Input should be a finite",
            before_routing=True,
        ),
        id="w2_income",
    ),
    pytest.param(
        {
            "itemized_deductions": 5.0,
            "federal_itemized": FederalItemized(regular_tax=1, amt=1),
        },
        Refused(
            ValueError,
            r"Pass federal_itemized or the deprecated itemized_deductions",
            before_routing=True,
        ),
        id="federal_itemized,itemized_deductions",
    ),
    pytest.param({"state": None, "w2_income": []}, RESULT, id="state,w2_income"),
    pytest.param(
        {"mode": "zip", "w2_income": [1.0, 2.0], "state": ["NY", "CA", "NJ"]},
        Refused(
            ValueError,
            r"All list inputs must have the same length",
            before_routing=True,
        ),
        id="mode,state,w2_income",
    ),
    pytest.param(
        {
            "state": ["MA", "OH"],
            "filing_status": "Married/Joint",
            "state_facts": "credit",
        },
        _ots_input_refusal(
            r"The ots backend does not take "
            r"state_facts.OH.spouses_both_have_qualifying_income"
        ),
        id="filing_status,state,state_facts",
    ),
    pytest.param(
        {"allow_unvalidated": 1},
        Refused(
            TypeError, r"allow_unvalidated must be True or False", before_routing=True
        ),
        id="allow_unvalidated",
    ),
    pytest.param(
        {"itemized_deductions": [0.0, 30_000.0], "w2_income": 200_000.0},
        RESULT,
        id="itemized_deductions,w2_income",
    ),
]


@pytest.mark.requires_ots_reference
@pytest.mark.parametrize(("kwargs", "expected"), BATCH_CASES)
@pytest.mark.parametrize("year", YEARS)
def test_batch_refusals_and_conventions_are_refused_publicly(year, kwargs, expected):
    """Whole-batch refusals, empty batches and per-row conventions: refused publicly."""
    kwargs = dict(kwargs)
    if kwargs.get("state_facts") == "credit":
        kwargs["state_facts"] = credit_neutral_facts("OH", "Married/Joint")
    assert_batch_refused(
        expected=expected, year=year, backend="ots", **{"w2_income": 60_000.0} | kwargs
    )


@pytest.mark.requires_ots_reference
def test_positional_and_enum_year_calls_are_refused_publicly():
    """Enum years and the old positional call: refused publicly, run by the entry."""
    from tenforty.models import OTSYear

    year = OTSYear(YEARS[0])
    assert_scalar_refused(
        expected=RESULT, year=year, state="NC", w2_income=40_000, backend="ots"
    )
    assert_public_refuses(
        lambda **_: tenforty.evaluate_return(
            YEARS[0], "VA", "Single", 0, 0.0, "Auto", 55_000.0, backend="ots"
        ),
        lambda **_: ots_reference.evaluate_return(
            YEARS[0], "VA", "Single", 0, 0.0, "Auto", 55_000.0, backend="ots"
        ),
        expected=RESULT,
        refused_year=YEARS[0],
    )
    assert_batch_refused(
        expected=RESULT, year=[year], state="NC", w2_income=[40_000.0], backend="ots"
    )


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
            "filer_blind": st.booleans(),
            "spouse_blind": st.booleans(),
            "filer_claimable_as_dependent": st.booleans(),
            "spouse_claimable_as_dependent": st.booleans(),
            "incentive_stock_option_gains": amounts,
            "social_security_benefits": st.integers(0, 60_000).map(float),
            "ira_distributions": st.integers(0, 60_000).map(float),
            "taxable_ira_distributions": st.integers(0, 60_000).map(float),
            "pensions": st.integers(0, 60_000).map(float),
            "taxable_pensions": st.integers(0, 60_000).map(float),
            "unemployment_compensation": st.integers(0, 20_000).map(float),
            "lived_with_spouse": st.booleans(),
            "standard_or_itemized": st.sampled_from(["Auto", "Standard", "Itemized"]),
            "on_error": st.sampled_from(["raise", "warn", "ignore"]),
        },
    )


@pytest.mark.requires_ots_reference
@given(kwargs=_inputs())
@example(kwargs={"year": 2025, "w2_income": 0, "qualified_tips": 1})
@settings(max_examples=300)
def test_random_returns_are_refused_publicly(kwargs):
    """Bounded, as each example runs OTS: more examples add runtime, not coverage."""
    public_outcome, _ = _outcome(tenforty.evaluate_return, backend="ots", **kwargs)
    reference_outcome, _ = _outcome(
        ots_reference.evaluate_return, backend="ots", **kwargs
    )
    assert public_outcome[0] == "raise", "the public route computed a graph-only year"
    if reference_outcome[0] == "raise" and isinstance(
        reference_outcome[1], ValidationError
    ):
        assert type(public_outcome[1]) is ValidationError
        assert str(public_outcome[1]) == str(reference_outcome[1])
        return
    # Released wage validation runs before either route selects an engine.
    if kwargs["year"] == 2025 and kwargs.get("qualified_tips", 0) > kwargs["w2_income"]:
        for kind, error in (public_outcome, reference_outcome):
            assert kind == "raise"
            assert type(error) is UnsupportedInputError
            assert error.code == "unsupported_input"
            assert error.identifier == "w2_income"
        return
    if reference_outcome[0] == "raise":
        error = reference_outcome[1]
        assert type(error) in (UnsupportedReturnError, UnsupportedInputError), repr(
            error
        )
        assert error.code != routing.GRAPH_ONLY_YEAR_CODE, repr(error)
    assert_graph_only_refusal(public_outcome[1], kwargs["year"])
