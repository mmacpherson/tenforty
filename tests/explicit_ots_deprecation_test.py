"""Explicit ``backend="ots"`` warns for the tax years OTS stops running.

The first release that supports tax year 2026 stops running OTS from the first
year of the second compiled OTS module (``_ots_modules.OTS_MODULE_YEARS``).
Until then, a public call that names OTS for those years warns once, at the
caller's line, and computes exactly as before.
"""

from __future__ import annotations

import inspect
import math
import warnings

import pytest

import tenforty
from tenforty._ots_extension import OTS_MODULE, OTS_RETIRING_FROM_YEAR
from tenforty._ots_modules import OTS_MODULE_YEARS
from tenforty.backends import OTSBackend, get_backend
from tenforty.models import (
    LegacyItemizedDeductionsWarning,
    OTSBackendDeprecationWarning,
    OTSState,
    TaxReturnInput,
    UnsupportedInputError,
    UnsupportedReturnError,
)
from tenforty.routing import OTS_YEARS, select_backend
from tests.fixtures import ots_reference

RETIRING_YEARS = [year for year in OTS_YEARS if year >= OTS_RETIRING_FROM_YEAR]
KEPT_YEARS = [year for year in OTS_YEARS if year < OTS_RETIRING_FROM_YEAR]
LAST_KEPT_YEAR = KEPT_YEARS[-1]

requires_ots = pytest.mark.requires_ots


def _line_after(frame) -> int:
    return frame.f_lineno + 1


def _deprecations(caught) -> list[warnings.WarningMessage]:
    return [w for w in caught if w.category is OTSBackendDeprecationWarning]


def _same(left, right) -> bool:
    return left == right or (
        isinstance(left, float)
        and isinstance(right, float)
        and math.isnan(left)
        and math.isnan(right)
    )


def test_split_year_is_the_first_year_of_the_second_ots_module():
    """The split year comes from the generated module table, not a literal."""
    later_modules = [
        years for name, years in OTS_MODULE_YEARS.items() if name != OTS_MODULE
    ]
    assert later_modules
    assert min(min(years) for years in later_modules) == OTS_RETIRING_FROM_YEAR
    assert RETIRING_YEARS
    assert KEPT_YEARS


@pytest.mark.parametrize("year", RETIRING_YEARS)
def test_the_remedy_holds_auto_computes_every_explicit_ots_return_on_graph(year):
    """The warning says graph is already the default for these returns."""
    served = []
    for state in OTSState:
        try:
            select_backend("ots", year, state.value)
        except UnsupportedReturnError:
            continue
        served.append(state.value)
    assert served
    assert {
        state: select_backend("auto", year, state) for state in served
    } == dict.fromkeys(served, "graph")


def test_warning_is_a_public_future_warning():
    """The category is exported and shown by default, also to imported callers."""
    assert issubclass(OTSBackendDeprecationWarning, FutureWarning)
    assert not issubclass(OTSBackendDeprecationWarning, DeprecationWarning)
    assert tenforty.OTSBackendDeprecationWarning is OTSBackendDeprecationWarning


@requires_ots
@pytest.mark.parametrize("year", RETIRING_YEARS)
def test_scalar_explicit_ots_warns_once_at_the_callers_line(year):
    """One warning, attributed to the caller, naming the year and the remedy."""
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        line = _line_after(inspect.currentframe())
        tenforty.evaluate_return(year=year, w2_income=50_000, backend="ots")

    [warning] = _deprecations(caught)
    assert warning.filename == __file__
    assert warning.lineno == line
    message = str(warning.message)
    assert f"backend='ots' for tax year {year} is deprecated" in message
    assert "first tenforty release that supports tax year 2026" in message
    assert "Omit backend, or pass backend='auto' or backend='graph'" in message
    assert "already the default" in message
    assert f"OTS remains for tax years {OTS_YEARS[0]}-{LAST_KEPT_YEAR}" in message


@requires_ots
@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_batch_warns_once_per_call_at_the_callers_line(mode):
    """A batch of several rows and states warns once, at the caller's line."""
    year = RETIRING_YEARS[-1]
    batch = {"year": year, "state": [None, "CA"], "w2_income": [40_000, 80_000]}
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        line = _line_after(inspect.currentframe())
        frame = tenforty.evaluate_returns(**batch, backend="ots", mode=mode)

    assert frame.height > 1
    [warning] = _deprecations(caught)
    assert warning.filename == __file__
    assert warning.lineno == line
    assert f"for tax year {year} is deprecated" in str(warning.message)


@requires_ots
def test_mixed_year_batch_warns_once_naming_only_the_deprecated_years():
    """A batch across the split names its deprecated years and no earlier one."""
    years = [LAST_KEPT_YEAR, *RETIRING_YEARS]
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        tenforty.evaluate_returns(year=years, w2_income=[30_000, 60_000], backend="ots")

    [warning] = _deprecations(caught)
    named_years = str(warning.message).split(" is deprecated")[0]
    for year in RETIRING_YEARS:
        assert str(year) in named_years
    assert str(LAST_KEPT_YEAR) not in named_years


@pytest.mark.parametrize("backend", [None, "auto", "graph"])
@pytest.mark.parametrize("year", RETIRING_YEARS)
def test_default_auto_and_graph_do_not_warn(backend, year):
    """Omitted, auto and graph backends never warn."""
    kwargs = {} if backend is None else {"backend": backend}
    with warnings.catch_warnings():
        warnings.simplefilter("error", OTSBackendDeprecationWarning)
        tenforty.evaluate_return(year=year, w2_income=50_000, **kwargs)
        tenforty.evaluate_returns(year=year, w2_income=[50_000, 90_000], **kwargs)


@requires_ots
@pytest.mark.parametrize("year", KEPT_YEARS)
def test_explicit_ots_before_the_split_does_not_warn(year):
    """Explicit OTS stays silent for the years it keeps."""
    with warnings.catch_warnings():
        warnings.simplefilter("error", OTSBackendDeprecationWarning)
        tenforty.evaluate_return(year=year, w2_income=50_000, backend="ots")
        tenforty.evaluate_returns(year=year, w2_income=[50_000], backend="ots")
        get_backend("ots", year)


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
        (
            lambda year: tenforty.evaluate_return(year=year, state="MI", backend="ots"),
            UnsupportedReturnError,
        ),
        (
            lambda year: tenforty.evaluate_returns(
                year=year, state=[None, "MI"], backend="ots"
            ),
            UnsupportedReturnError,
        ),
        (lambda year: get_backend("ots", year, "MI"), UnsupportedReturnError),
    ],
    ids=["nan", "batch-inf", "unknown-backend", "MI", "batch-MI", "get_backend-MI"],
)
def test_calls_refused_before_or_at_routing_do_not_warn(call, error):
    """A call refused before an engine is chosen, or by routing, does not warn."""
    with warnings.catch_warnings():
        warnings.simplefilter("error", OTSBackendDeprecationWarning)
        with pytest.raises(error):
            call(RETIRING_YEARS[0])


@requires_ots
def test_refusal_after_routing_to_ots_still_warns_and_raises_as_before():
    """A call routed to OTS warns before its OTS preflight refuses it."""
    year = RETIRING_YEARS[0]
    with pytest.warns(OTSBackendDeprecationWarning):
        with pytest.raises(UnsupportedInputError):
            tenforty.evaluate_return(year=year, dependent_exemptions=1.0, backend="ots")


@requires_ots
@pytest.mark.parametrize("year", RETIRING_YEARS)
def test_results_are_those_of_the_same_call_with_the_warning_suppressed(year):
    """The warning changes no figure, assumption or frame."""
    arguments = {
        "year": year,
        "state": "CA",
        "filing_status": "Married/Joint",
        "w2_income": 120_000,
        "long_term_capital_gains": 5_000,
        "backend": "ots",
    }
    with pytest.warns(OTSBackendDeprecationWarning):
        warned = tenforty.evaluate_return(**arguments)
        warned_frame = tenforty.evaluate_returns(**arguments)
    with warnings.catch_warnings():
        warnings.simplefilter("ignore", OTSBackendDeprecationWarning)
        quiet = tenforty.evaluate_return(**arguments)
        quiet_frame = tenforty.evaluate_returns(**arguments)

    for field, value in warned.model_dump().items():
        assert _same(value, quiet.model_dump()[field]), field
    assert warned.assumptions == quiet.assumptions
    assert warned_frame.equals(quiet_frame)


@requires_ots
def test_other_warnings_are_unchanged():
    """Other warnings are still emitted alongside, once each."""
    year = RETIRING_YEARS[0]
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        tenforty.evaluate_return(
            year=year, w2_income=200_000, itemized_deductions=30_000, backend="ots"
        )
    categories = [w.category for w in caught]
    assert categories.count(OTSBackendDeprecationWarning) == 1
    assert categories.count(LegacyItemizedDeductionsWarning) == 1


@requires_ots
def test_california_state_adjustment_on_explicit_ots_gets_both_deprecations():
    """California's OTS-only state_adjustment keeps its own deprecation too."""
    year = RETIRING_YEARS[0]
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        tenforty.evaluate_return(
            year=year,
            state="CA",
            w2_income=90_000,
            state_adjustment=1_000,
            backend="ots",
        )
    assert len(_deprecations(caught)) == 1
    assert any(
        w.category is DeprecationWarning
        and str(w.message).startswith("state_adjustment is deprecated")
        for w in caught
    )


@requires_ots
@pytest.mark.parametrize("year", RETIRING_YEARS)
def test_get_backend_explicit_ots_warns_at_the_callers_line(year):
    """get_backend with backend 'ots' warns at the caller's line."""
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        line = _line_after(inspect.currentframe())
        selected = get_backend("ots", year)

    assert isinstance(selected, OTSBackend)
    [warning] = _deprecations(caught)
    assert (warning.filename, warning.lineno) == (__file__, line)
    assert f"for tax year {year} is deprecated" in str(warning.message)


@pytest.mark.parametrize("backend", ["auto", "graph"])
def test_get_backend_auto_and_graph_do_not_warn(backend):
    """get_backend for auto and graph stays silent."""
    with warnings.catch_warnings():
        warnings.simplefilter("error", OTSBackendDeprecationWarning)
        get_backend(backend, RETIRING_YEARS[0])


@requires_ots
def test_ots_backend_evaluate_warns_from_the_split_at_the_callers_line():
    """OTSBackend.evaluate warns from the split year on, and not before."""
    backend = OTSBackend()
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        line = _line_after(inspect.currentframe())
        backend.evaluate(TaxReturnInput(year=RETIRING_YEARS[0], w2_income=50_000))

    [warning] = _deprecations(caught)
    assert (warning.filename, warning.lineno) == (__file__, line)

    with warnings.catch_warnings():
        warnings.simplefilter("error", OTSBackendDeprecationWarning)
        backend.evaluate(TaxReturnInput(year=LAST_KEPT_YEAR, w2_income=50_000))


@requires_ots
def test_the_tests_ots_reference_entry_does_not_warn():
    """The tests' private OTS entry is not the public route and never warns."""
    years = [LAST_KEPT_YEAR, *RETIRING_YEARS]
    with warnings.catch_warnings():
        warnings.simplefilter("error", OTSBackendDeprecationWarning)
        for year in RETIRING_YEARS:
            ots_reference.evaluate_return(year=year, w2_income=50_000, backend="ots")
        ots_reference.evaluate_returns(year=years, w2_income=[50_000], backend="ots")
        ots_reference.evaluate_returns(
            year=years, w2_income=[50_000] * len(years), backend="ots", mode="zip"
        )


def test_ots_backend_without_the_extension_raises_before_warning(monkeypatch):
    """A graph-only install reports the missing extension, not the deprecation."""
    from tenforty import _ots_extension
    from tenforty.models import BackendUnavailableError, TaxReturnInput

    def unavailable():
        raise BackendUnavailableError("OTS backend is not available")

    monkeypatch.setattr(_ots_extension, "_require_ots", unavailable)
    tax_input = TaxReturnInput(year=OTS_RETIRING_FROM_YEAR, w2_income=50_000)
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        with pytest.raises(BackendUnavailableError):
            OTSBackend().evaluate(tax_input)
