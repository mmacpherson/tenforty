"""Explicit ``backend="ots"`` refuses the tax years only the graph backend computes.

The package ships OTS for the years of ``tenforty.otslib`` (2018-2023). From
the next year the graph backend is the only engine: every public way into OTS
refuses those years with ``UnsupportedReturnError`` and code
``"graph_only_year"``, before anything is evaluated and whatever ``on_error``
says. The year alone picks the engine, so omitting ``backend`` (or passing
``"auto"`` or ``"graph"``) computes them.
"""

from __future__ import annotations

import warnings

import pytest

import tenforty
from tenforty import _ots_extension, core
from tenforty._ots_modules import OTS_MODULE_YEARS
from tenforty.backends import OTSBackend, get_backend
from tenforty.graph_scope import NO_INCOME_TAX_STATES
from tenforty.models import (
    BackendUnavailableError,
    FederalYear,
    LegacyItemizedDeductionsWarning,
    OTSBackendDeprecationWarning,
    OTSState,
    OTSYear,
    TaxReturnInput,
    UnsupportedInputError,
    UnsupportedReturnError,
)
from tenforty.routing import (
    GRAPH_ONLY_FROM_YEAR,
    GRAPH_ONLY_YEAR_CODE,
    GRAPH_YEARS,
    OTS_YEARS,
    select_backend,
)
from tests.fixtures import ots_reference
from tests.fixtures.helpers import is_state_supported

GRAPH_ONLY_YEARS = [year for year in GRAPH_YEARS if year >= GRAPH_ONLY_FROM_YEAR]
LAST_OTS_YEAR = OTS_YEARS[-1]
YEAR_MEMBERS = {year.value: year for year in (*OTSYear, *FederalYear)}

requires_ots = pytest.mark.requires_ots


def _refusal_text(year: int) -> str:
    return (
        f"Tax year {year} is graph-only: from {GRAPH_ONLY_FROM_YEAR} the graph "
        "backend is the only engine tenforty runs, so backend='ots' cannot "
        "compute it. Omit backend, or pass backend='auto' or backend='graph'. "
        f"OTS computes tax years {OTS_YEARS[0]}-{LAST_OTS_YEAR}. "
        "See docs/backends.md."
    )


def _form_refusal_text(year: int) -> str:
    return (
        f"Tax year {year} is graph-only: from {GRAPH_ONLY_FROM_YEAR} the graph "
        "backend is the only engine tenforty runs, so OTS cannot compute it. "
        "tenforty.evaluate_return computes it on the graph backend. "
        f"OTS computes tax years {OTS_YEARS[0]}-{LAST_OTS_YEAR}. "
        "See docs/backends.md."
    )


def _assert_graph_only(
    error: pytest.ExceptionInfo, year: int, text: str, *, batch: bool = False
) -> None:
    assert error.type is UnsupportedReturnError
    assert error.value.code == GRAPH_ONLY_YEAR_CODE
    details = {"tax_year": year}
    if batch and year == 2026:
        details["row_index"] = 0
        text = f"Row 0: {text}"
    assert error.value.details == details
    if hasattr(error.value, "next_call"):
        text += " Next: " + error.value.next_call
    assert str(error.value) == text


def test_graph_only_years_start_after_the_shipped_ots_module():
    """The split comes from the generated module table, not a literal."""
    assert list(OTS_MODULE_YEARS) == [_ots_extension.OTS_MODULE]
    shipped = OTS_MODULE_YEARS[_ots_extension.OTS_MODULE]
    assert OTS_YEARS == shipped
    assert GRAPH_ONLY_FROM_YEAR == max(shipped) + 1
    assert GRAPH_ONLY_FROM_YEAR == ots_reference.OTS_REFERENCE_FROM_YEAR
    assert GRAPH_ONLY_YEARS == [2024, 2025, 2026]


@pytest.mark.parametrize("year", GRAPH_ONLY_YEARS)
def test_the_remedy_holds_auto_computes_every_return_ots_covered_on_graph(year):
    """The refusal says to omit backend: auto sends every such return to graph."""
    served = [
        state
        for state in OTSState
        if is_state_supported(year, state.value if state.value else None)
    ]
    if year == 2026:
        assert set(served) == {OTSState.NONE, *NO_INCOME_TAX_STATES}
    else:
        assert len(served) > 10
    assert {
        state: select_backend("auto", year, state.value) for state in served
    } == dict.fromkeys(served, "graph")


def test_warning_class_stays_importable_and_is_never_emitted():
    """The category stays exported for callers' filters; nothing emits it."""
    assert issubclass(OTSBackendDeprecationWarning, FutureWarning)
    assert tenforty.OTSBackendDeprecationWarning is OTSBackendDeprecationWarning
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        with pytest.raises(UnsupportedReturnError):
            tenforty.evaluate_return(year=GRAPH_ONLY_YEARS[0], backend="ots")
    assert not [w for w in caught if w.category is OTSBackendDeprecationWarning]


@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
@pytest.mark.parametrize("year", GRAPH_ONLY_YEARS)
def test_scalar_explicit_ots_refuses_a_graph_only_year(year, on_error):
    """The refusal names the year, the engine and the remedy, whatever on_error."""
    with pytest.raises(UnsupportedReturnError) as error:
        tenforty.evaluate_return(
            year=year, w2_income=50_000, backend="ots", on_error=on_error
        )
    _assert_graph_only(error, year, _refusal_text(year))


@pytest.mark.parametrize("year", GRAPH_ONLY_YEARS)
def test_enum_year_refuses_like_an_integer_year(year):
    """A year enum member is the same request as its integer."""
    with pytest.raises(UnsupportedReturnError) as error:
        tenforty.evaluate_return(year=YEAR_MEMBERS[year], backend="ots")
    _assert_graph_only(error, year, _refusal_text(year))


@pytest.mark.parametrize("mode", ["cross", "zip"])
@pytest.mark.parametrize("year", GRAPH_ONLY_YEARS)
def test_batch_explicit_ots_refuses_a_graph_only_year(mode, year):
    """A batch of several rows and states refuses before any row runs."""
    batch = {"year": year, "state": [None, "CA"], "w2_income": [40_000, 80_000]}
    with pytest.raises(UnsupportedReturnError) as error:
        tenforty.evaluate_returns(**batch, backend="ots", mode=mode)
    _assert_graph_only(error, year, _refusal_text(year), batch=True)


@pytest.mark.parametrize("on_error", ["raise", "warn", "ignore"])
def test_mixed_year_batch_refuses_whole_naming_a_graph_only_year(on_error):
    """A batch across the split refuses whole; its OTS years do not run alone."""
    reference = [
        year for year in GRAPH_ONLY_YEARS if isinstance(YEAR_MEMBERS[year], OTSYear)
    ]
    assert reference == [2024, 2025]
    with pytest.raises(UnsupportedReturnError) as error:
        ots_reference.evaluate_return(year=2026, w2_income=50_000, backend="ots")
    assert error.value.code == GRAPH_ONLY_YEAR_CODE
    years = [LAST_OTS_YEAR, *reference]
    with pytest.raises(UnsupportedReturnError) as error:
        tenforty.evaluate_returns(
            year=years, w2_income=[30_000, 60_000], backend="ots", on_error=on_error
        )
    assert error.value.code == GRAPH_ONLY_YEAR_CODE
    assert error.value.details["tax_year"] in GRAPH_ONLY_YEARS


@pytest.mark.parametrize("backend", [None, "auto", "graph"])
@pytest.mark.parametrize("year", GRAPH_ONLY_YEARS)
def test_default_auto_and_graph_compute_graph_only_years(backend, year):
    """Omitted, auto and graph backends compute these years on graph, silently."""
    kwargs = {} if backend is None else {"backend": backend}
    with warnings.catch_warnings():
        warnings.simplefilter("error", OTSBackendDeprecationWarning)
        result = tenforty.evaluate_return(year=year, w2_income=50_000, **kwargs)
        frame = tenforty.evaluate_returns(
            year=year, w2_income=[50_000, 90_000], **kwargs
        )
    assert result.federal_total_tax > 0
    assert frame.height == 2


@requires_ots
@pytest.mark.parametrize("year", OTS_YEARS)
def test_explicit_ots_computes_the_years_it_ships(year):
    """Explicit OTS computes its own years, scalar, batch and backend."""
    with warnings.catch_warnings():
        warnings.simplefilter("error", OTSBackendDeprecationWarning)
        result = tenforty.evaluate_return(year=year, w2_income=50_000, backend="ots")
        frame = tenforty.evaluate_returns(year=year, w2_income=[50_000], backend="ots")
        selected = get_backend("ots", year)
    assert result.federal_total_tax > 0
    assert frame["federal_total_tax"].to_list() == [result.federal_total_tax]
    assert isinstance(selected, OTSBackend)


@pytest.mark.parametrize(
    ("call", "error"),
    [
        (
            lambda year: tenforty.evaluate_return(
                year=year, w2_income=float("nan"), backend="ots"
            ),
            ValueError,
        ),
        (
            lambda year: tenforty.evaluate_returns(
                year=year, w2_income=[float("inf")], backend="ots"
            ),
            ValueError,
        ),
        (
            lambda year: tenforty.evaluate_return(year=year, backend="nope"),
            ValueError,
        ),
    ],
    ids=["nan", "batch-inf", "unknown-backend"],
)
def test_validation_still_refuses_before_routing(call, error):
    """An invalid request is refused by validation, before the year is routed."""
    with pytest.raises(error) as raised:
        call(GRAPH_ONLY_YEARS[0])
    assert getattr(raised.value, "code", None) != GRAPH_ONLY_YEAR_CODE


@pytest.mark.parametrize(
    "call",
    [
        lambda year: tenforty.evaluate_return(year=year, state="MI", backend="ots"),
        lambda year: tenforty.evaluate_returns(
            year=year, state=[None, "MI"], backend="ots"
        ),
        lambda year: get_backend("ots", year, "MI"),
        lambda year: tenforty.evaluate_return(
            year=year, dependent_exemptions=1.0, backend="ots"
        ),
        lambda year: tenforty.evaluate_return(year=year, state="CO", backend="ots"),
    ],
    ids=["MI", "batch-MI", "get_backend-MI", "unread-input", "state-ots-lacked"],
)
def test_graph_only_refusal_comes_before_every_ots_refusal(call):
    """Returns OTS refused for a state or an input now meet the year refusal first."""
    year = GRAPH_ONLY_YEARS[0]
    with pytest.raises(UnsupportedReturnError) as error:
        call(year)
    assert error.value.code == GRAPH_ONLY_YEAR_CODE
    assert error.value.details == {"tax_year": year}
    assert str(error.value).startswith(f"Tax year {year} is graph-only: ")


@pytest.mark.parametrize("year", GRAPH_ONLY_YEARS)
def test_the_remedy_names_the_opt_in_where_auto_refuses_too(year):
    """For a state outside graph scope, omitting backend would refuse as well."""
    with pytest.raises(UnsupportedReturnError) as error:
        tenforty.evaluate_return(year=year, state="CO", backend="ots")
    if year == 2026:
        _assert_graph_only(
            error,
            year,
            _refusal_text(year).replace(
                "Omit backend, or pass backend='auto' or backend='graph'.",
                "No tenforty backend computes the 2026/CO return.",
            ),
        )
        return
    _assert_graph_only(
        error,
        year,
        f"Tax year {year} is graph-only: from {GRAPH_ONLY_FROM_YEAR} the graph "
        "backend is the only engine tenforty runs, so backend='ots' cannot "
        f"compute it. The graph backend is not yet validated for the {year}/CO "
        "return, so only backend='graph' with allow_unvalidated=True computes "
        f"it. OTS computes tax years {OTS_YEARS[0]}-{LAST_OTS_YEAR}. "
        "See docs/backends.md.",
    )


def test_other_warnings_are_unchanged():
    """The legacy itemized deprecation is still emitted, once, before the refusal."""
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        with pytest.raises(UnsupportedReturnError) as error:
            tenforty.evaluate_return(
                year=GRAPH_ONLY_YEARS[0],
                w2_income=200_000,
                itemized_deductions=30_000,
                backend="ots",
            )
    assert error.value.code == GRAPH_ONLY_YEAR_CODE
    categories = [w.category for w in caught]
    assert categories.count(LegacyItemizedDeductionsWarning) == 1
    assert OTSBackendDeprecationWarning not in categories


@pytest.mark.parametrize("year", GRAPH_ONLY_YEARS)
def test_california_state_adjustment_has_no_engine_from_the_split(year):
    """California's state_adjustment was read only by OTS; graph rejects it.

    ``state_facts.CA(itemized_deductions=...)`` is the replacement the graph
    takes.
    """
    arguments = {
        "year": year,
        "state": "CA",
        "w2_income": 90_000,
        "state_adjustment": 1_000,
    }
    with pytest.raises(UnsupportedReturnError) as error:
        tenforty.evaluate_return(**arguments, backend="ots")
    assert error.value.code == GRAPH_ONLY_YEAR_CODE
    if year == 2026:
        with pytest.raises(UnsupportedReturnError) as unavailable:
            tenforty.evaluate_return(**arguments)
        assert unavailable.value.code == "state_year_unavailable"
        return
    with pytest.raises(UnsupportedInputError, match="state_adjustment"):
        tenforty.evaluate_return(**arguments)


@pytest.mark.parametrize("year", GRAPH_ONLY_YEARS)
def test_get_backend_explicit_ots_refuses_a_graph_only_year(year):
    """get_backend with backend 'ots' refuses those years like evaluate_return."""
    with pytest.raises(UnsupportedReturnError) as error:
        get_backend("ots", year)
    _assert_graph_only(error, year, _refusal_text(year) + GET_BACKEND_YEAR_HINT)


GET_BACKEND_YEAR_HINT = (
    " get_backend's year defaults to 2024: for the OTS backend, pass a tax year "
    "it computes (2018-2023) explicitly."
)


def test_get_backend_explicit_ots_defaults_to_a_graph_only_year():
    """get_backend's default year is graph-only: refused, with the year to pass."""
    with pytest.raises(UnsupportedReturnError) as error:
        get_backend("ots")
    _assert_graph_only(error, 2024, _refusal_text(2024) + GET_BACKEND_YEAR_HINT)


@pytest.mark.requires_ots
@pytest.mark.parametrize("year", [2018, 2023])
def test_get_backend_explicit_ots_takes_an_explicit_shipped_year(year):
    """The hint's remedy works: an explicit 2018-2023 year selects OTS."""
    assert isinstance(get_backend("ots", year), OTSBackend)


@pytest.mark.parametrize("backend", ["auto", "graph"])
def test_get_backend_auto_and_graph_select_graph(backend):
    """get_backend for auto and graph selects the graph backend."""
    assert get_backend(backend, GRAPH_ONLY_YEARS[0]).name == "graph"


@requires_ots
def test_ots_backend_evaluate_refuses_graph_only_years_and_computes_its_own():
    """OTSBackend.evaluate refuses from the split year on, and computes before."""
    backend = OTSBackend()
    assert backend.supported_years == OTS_YEARS
    with pytest.raises(UnsupportedReturnError) as error:
        backend.evaluate(TaxReturnInput(year=GRAPH_ONLY_YEARS[0], w2_income=50_000))
    _assert_graph_only(error, GRAPH_ONLY_YEARS[0], _form_refusal_text(2024))
    result = backend.evaluate(TaxReturnInput(year=LAST_OTS_YEAR, w2_income=50_000))
    assert result.federal_total_tax > 0


@pytest.mark.parametrize("year", GRAPH_ONLY_YEARS)
def test_raw_ots_form_entry_points_refuse_graph_only_years(year):
    """evaluate_form and evaluate_natural_input_form refuse before any native call."""
    with pytest.raises(UnsupportedReturnError) as error:
        core.evaluate_form(year, federal_form_values={"L1a": 50_000})
    _assert_graph_only(error, year, _form_refusal_text(year))
    with pytest.raises(UnsupportedReturnError) as error:
        core.evaluate_natural_input_form(
            YEAR_MEMBERS[year],
            OTSState.NONE,
            {"w2_income": 50_000.0},
        )
    _assert_graph_only(error, year, _form_refusal_text(year))


@requires_ots
@pytest.mark.requires_ots_reference
def test_the_tests_ots_reference_still_computes_graph_only_years():
    """The tests' OTS reference runs those years, without any warning."""
    reference = [
        year for year in GRAPH_ONLY_YEARS if isinstance(YEAR_MEMBERS[year], OTSYear)
    ]
    assert reference == [2024, 2025]
    with pytest.raises(UnsupportedReturnError) as error:
        ots_reference.evaluate_return(year=2026, w2_income=50_000, backend="ots")
    assert error.value.code == GRAPH_ONLY_YEAR_CODE
    years = [LAST_OTS_YEAR, *reference]
    with warnings.catch_warnings():
        warnings.simplefilter("error", OTSBackendDeprecationWarning)
        for year in reference:
            result = ots_reference.evaluate_return(
                year=year, w2_income=50_000, backend="ots"
            )
            assert result.federal_total_tax > 0
        assert ots_reference.evaluate_returns(
            year=years, w2_income=[50_000], backend="ots"
        ).height == len(years)
        assert ots_reference.evaluate_returns(
            year=years, w2_income=[50_000] * len(years), backend="ots", mode="zip"
        ).height == len(years)


def test_graph_only_refusal_comes_before_a_missing_extension(monkeypatch):
    """No install computes a graph-only year on OTS: the year is refused first."""

    def unavailable():
        raise BackendUnavailableError("OTS backend is not available")

    monkeypatch.setattr(_ots_extension, "_require_ots", unavailable)
    with pytest.raises(UnsupportedReturnError) as error:
        OTSBackend().evaluate(TaxReturnInput(year=GRAPH_ONLY_FROM_YEAR, w2_income=1))
    assert error.value.code == GRAPH_ONLY_YEAR_CODE
    with pytest.raises(BackendUnavailableError):
        OTSBackend().evaluate(TaxReturnInput(year=LAST_OTS_YEAR, w2_income=1))
