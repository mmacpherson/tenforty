"""Choose the backend that computes a return, from the request's year and state.

The year alone picks the engine: OTS for ``OTS_YEARS``, graph from
``GRAPH_ONLY_FROM_YEAR``. The default is ``backend="auto"``, on every install
and in every entry point. ``backend="ots"`` and ``backend="graph"`` are never
reinterpreted: each is validated against what that backend covers and either
honoured or refused. ``backend="ots"`` for a graph-only year raises
``UnsupportedReturnError`` with code ``"graph_only_year"``.
``backend="graph"`` also refuses a state return outside graph scope
(``graph_scope``), which is not yet validated, unless the caller passes
``allow_unvalidated=True``. ``backend="auto"`` selects graph for the years in
``AUTO_GRAPH_YEARS`` when the state is in graph scope and OTS for ``OTS_YEARS``;
it refuses a graph-only year's state return outside graph scope, which neither
engine computes on ``"auto"``.
"""

from __future__ import annotations

from collections.abc import Iterable
from typing import Literal

from ._ots_catalog import SHIPPED_OTS, ots_catalog
from .form_manifest import manifest_years
from .graph_scope import NO_INCOME_TAX_STATES, exclusion_reasons, graph_state_in_scope
from .mappings import STATE_FORM_NAMES
from .models import (
    STATE_TO_FORM,
    OTSState,
    UnsupportedReturnError,
)

BackendChoice = Literal["auto", "ots", "graph"]
Engine = Literal["ots", "graph"]

BACKEND_CHOICES: tuple[BackendChoice, ...] = ("auto", "ots", "graph")
GRAPH_YEARS: tuple[int, ...] = (*manifest_years(), 2026)
AUTO_GRAPH_YEARS: frozenset[int] = frozenset({2024, 2025, 2026})
OTS_YEARS: tuple[int, ...] = SHIPPED_OTS.years
GRAPH_ONLY_FROM_YEAR: int = OTS_YEARS[-1] + 1
"""The first tax year only the graph backend computes."""
GRAPH_ONLY_YEAR_CODE = "graph_only_year"


def _year_value(year: object) -> int:
    return int(getattr(year, "value", year))


def _state_value(state: object) -> OTSState | None:
    if state is None or state == "" or state == OTSState.NONE:
        return None
    return OTSState(state)


def _years_text(years: tuple[int, ...]) -> str:
    return ", ".join(str(year) for year in years)


def graph_covers(year: int, state: OTSState | None) -> bool:
    """Whether the graph backend ships a return for this year and state."""
    if year == 2026:
        return state is None or state == OTSState.NONE or state in NO_INCOME_TAX_STATES
    return year in GRAPH_YEARS and (state is None or state in STATE_FORM_NAMES)


def ots_covers(year: int, state: OTSState | None) -> bool:
    """Whether tenforty maps this year's federal and state return onto OTS."""
    catalog = ots_catalog()
    if year not in catalog.years:
        return False
    if state is None:
        return True
    state_form = STATE_TO_FORM.get(state)
    return state_form is None or (year, state_form) in catalog.natural


def is_graph_only_year(year: int) -> bool:
    """Whether the graph backend is the only engine for this released tax year."""
    return (
        year >= GRAPH_ONLY_FROM_YEAR
        and year in GRAPH_YEARS
        and year not in ots_catalog().years
    )


def graph_only_year_error(
    year: int, refused: str, remedy: str
) -> UnsupportedReturnError:
    """Refuse OTS for a graph-only tax year, naming the engine that computes it."""
    return UnsupportedReturnError(
        f"Tax year {year} is graph-only: from {GRAPH_ONLY_FROM_YEAR} the graph "
        f"backend is the only engine tenforty runs, so {refused} cannot compute "
        f"it. {remedy} OTS computes tax years {OTS_YEARS[0]}-{OTS_YEARS[-1]}. "
        "See docs/backends.md.",
        code=GRAPH_ONLY_YEAR_CODE,
        details={"tax_year": year},
    )


def require_ots_year(year: object) -> None:
    """Raise before any OTS form runs if the year is graph-only."""
    tax_year = _year_value(year)
    if is_graph_only_year(tax_year):
        raise graph_only_year_error(
            tax_year,
            "OTS",
            "tenforty.evaluate_return computes it on the graph backend.",
        )


def _graph_only_remedy(year: int, state: OTSState | None) -> str:
    """How to compute a graph-only year's return that explicit OTS refuses."""
    if not graph_covers(year, state):
        return f"No tenforty backend computes the {_where(year, state)} return."
    if graph_state_in_scope(state, year):
        return "Omit backend, or pass backend='auto' or backend='graph'."
    return (
        f"The graph backend is not yet validated for the {_where(year, state)} "
        "return, so only backend='graph' with allow_unvalidated=True computes it."
    )


def _graph_remedy(year: int, state: OTSState | None) -> str:
    """How to compute this return on graph, for a refusal from another backend."""
    where = f"{year}" if state is None else f"{year}/{state.value}"
    if graph_state_in_scope(state, year):
        return f" Use backend='graph' for {where}."
    return (
        f" backend='graph' with allow_unvalidated=True computes {where} on the "
        "graph backend, which is not yet validated for it."
    )


def _refuse_unvalidated(year: int, state: OTSState) -> UnsupportedReturnError:
    remedy = (
        f" Use backend='ots' for {year}/{state.value}, or pass"
        if ots_serves(year, state)
        else " Pass"
    )
    return UnsupportedReturnError(
        f"The graph backend is not yet validated for the {state.value} {year} "
        f"return, so backend='graph' refuses it rather than compute "
        f"a figure that may be wrong.{remedy} allow_unvalidated=True to compute "
        "it on the graph backend anyway."
    )


def ots_serves(year: int, state: OTSState | None) -> bool:
    """Whether OTS covers the return and does not refuse it."""
    return (
        ots_covers(year, state) and (state, year) not in ots_catalog().refused_returns
    )


def _refuse_ots_return(year: int, state: OTSState) -> UnsupportedReturnError:
    if not graph_covers(year, state):
        graph = ""
    elif graph_state_in_scope(state, year):
        graph = " Use backend='graph' or backend='auto' for it."
    else:
        graph = (
            " The graph backend is not yet validated for it either; "
            "backend='graph' with allow_unvalidated=True computes it there."
        )
    return UnsupportedReturnError(
        f"OTS refuses the {state.value} {year} return: "
        f"{ots_catalog().refused_returns[(state, year)]}.{graph}"
    )


def require_ots_serves(year: object, state: object) -> None:
    """Raise if OTS refuses this return outright (the catalog's ``refused_returns``)."""
    tax_year = _year_value(year)
    tax_state = _state_value(state)
    if tax_state is not None and (tax_state, tax_year) in ots_catalog().refused_returns:
        raise _refuse_ots_return(tax_year, tax_state)


def _ots_route(year: int, state: OTSState | None) -> Engine:
    if state is not None and (state, year) in ots_catalog().refused_returns:
        raise _refuse_ots_return(year, state)
    return "ots"


def _refuse(backend: str, year: int, state: OTSState | None) -> UnsupportedReturnError:
    where = f"{year}" if state is None else f"{year}/{state.value}"
    if backend == "graph":
        if year not in GRAPH_YEARS:
            reason = (
                f"The graph backend computes tax years {_years_text(GRAPH_YEARS)}; "
                f"{year} is not one of them."
            )
        else:
            reason = f"The graph backend has no {state.value} return for {year}."
        if ots_serves(year, state):
            reason += f" Use backend='ots' or backend='auto' for {where}."
        return UnsupportedReturnError(reason)
    if backend == "ots":
        ots_years = ots_catalog().years
        if year not in ots_years:
            reason = (
                f"The OTS backend computes tax years {_years_text(ots_years)}; "
                f"{year} is not one of them."
            )
        else:
            reason = (
                f"OTS does not support {year}/{STATE_TO_FORM[state]}: the OTS "
                f"backend has no {state.value} return for {year}."
            )
        if graph_covers(year, state):
            reason += _graph_remedy(year, state)
        return UnsupportedReturnError(reason)
    reasons = (
        exclusion_reasons(state, year)
        if year in AUTO_GRAPH_YEARS and graph_covers(year, state)
        else ()
    )
    if reasons:
        other = (
            f"the graph backend is the only engine for {year}"
            if is_graph_only_year(year)
            else f"OTS has no {state.value} return for {year}"
        )
        return UnsupportedReturnError(
            f"backend='auto' keeps the {state.value} {year} return off the graph "
            f"backend, which is not yet validated for it, and "
            f"{other}. Use backend='graph' with "
            "allow_unvalidated=True to compute it on the graph backend anyway."
        )
    return UnsupportedReturnError(f"No backend computes the return for {where}.")


def _require_bool_allow_unvalidated(allow_unvalidated: object) -> None:
    if not isinstance(allow_unvalidated, bool):
        raise TypeError(
            f"allow_unvalidated must be True or False, not {allow_unvalidated!r}: "
            "it is an explicit acknowledgment that the graph is not yet "
            "validated for the return."
        )


def _ots_choice(tax_year: int, tax_state: OTSState | None) -> Engine:
    """Select as ``backend="ots"`` does: OTS where it serves the return, else refuse."""
    if ots_covers(tax_year, tax_state):
        return _ots_route(tax_year, tax_state)
    raise _refuse("ots", tax_year, tax_state)


def select_backend(
    backend: str,
    year: object,
    state: object,
    *,
    allow_unvalidated: bool = False,
) -> Engine:
    """Return the engine that computes this return, or raise before evaluation.

    ``allow_unvalidated`` lets ``backend="graph"`` compute a state return outside
    graph scope; it changes nothing for "ots" or "auto".

    Raises:
        ValueError: ``backend`` is not one of ``BACKEND_CHOICES``.
        UnsupportedReturnError: the selected backend cannot compute the return,
            or ``backend="graph"`` was asked for a return outside graph scope
            without ``allow_unvalidated=True``.

    """
    _require_bool_allow_unvalidated(allow_unvalidated)
    if backend not in BACKEND_CHOICES:
        choices = ", ".join(repr(choice) for choice in BACKEND_CHOICES)
        raise ValueError(f"Unknown backend: {backend!r}; expected one of {choices}")
    tax_year = _year_value(year)
    tax_state = _state_value(state)

    if tax_year == 2026 and getattr(year, "value", year) != tax_year:
        raise UnsupportedReturnError(f"Use the integer year 2026, received {year!r}")
    if backend == "ots":
        if is_graph_only_year(tax_year):
            raise graph_only_year_error(
                tax_year, "backend='ots'", _graph_only_remedy(tax_year, tax_state)
            )
        return _ots_choice(tax_year, tax_state)
    if tax_year == 2026 and tax_state and not graph_covers(tax_year, tax_state):
        raise UnsupportedReturnError(
            f"The 2026 state estimate is not yet available for {tax_state.value}. Available states: "
            + ", ".join(sorted(s.value for s in NO_INCOME_TAX_STATES))
            + ".",
            code="state_year_unavailable",
            identifier=tax_state.value,
            details={"year": tax_year},
        )
    if backend == "graph":
        if graph_covers(tax_year, tax_state):
            if allow_unvalidated or graph_state_in_scope(tax_state, tax_year):
                return "graph"
            raise _refuse_unvalidated(tax_year, tax_state)
    else:
        if (
            tax_year in AUTO_GRAPH_YEARS
            and graph_covers(tax_year, tax_state)
            and graph_state_in_scope(tax_state, tax_year)
        ):
            return "graph"
        if ots_covers(tax_year, tax_state):
            return _ots_route(tax_year, tax_state)
    raise _refuse(backend, tax_year, tax_state)


def _where(year: int, state: OTSState | None) -> str:
    return f"{year} federal" if state is None else f"{year}/{state.value}"


def _the_returns(wheres: list[str]) -> str:
    if len(wheres) == 1:
        return f"the {wheres[0]} return"
    return f"the {', '.join(wheres[:-1])} and {wheres[-1]} returns"


def explain_ots_route(groups: Iterable[tuple[object, object]]) -> str:
    """Say why these returns need OTS.

    Used when the OTS backend is not installed, so that the error names the
    returns that need it. Only OTS years reach OTS, and the graph backend
    covers none of them.
    """
    wheres = [_where(_year_value(year), _state_value(state)) for year, state in groups]
    verb = "needs" if len(wheres) == 1 else "need"
    return (
        f"The graph backend covers tax years {_years_text(GRAPH_YEARS)} only, so "
        f"{_the_returns(wheres)} {verb} OTS."
    )


def explain_graph_route(groups: Iterable[tuple[object, object]]) -> str:
    """Say what to do when returns routed to graph meet an install without it.

    Used on the OTS-only package: the graph backend is the only engine for
    the years it covers.
    """
    wheres = [_where(_year_value(year), _state_value(state)) for year, state in groups]
    return (
        "This install has no graph backend (an OTS-only build), and "
        f"{_the_returns(wheres)} {'is' if len(wheres) == 1 else 'are'} routed "
        f"to it; from {GRAPH_ONLY_FROM_YEAR} the graph backend is the only engine "
        "tenforty runs. Install a build with the graph engine: the published "
        "wheels include it, and a source build does unless "
        "TENFORTY_WITHOUT_GRAPH=1 is set."
    )
