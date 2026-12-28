"""Choose the backend that computes a return, from the request's year and state.

The default is ``backend="auto"``, on every install and in every entry point.
``backend="ots"`` and ``backend="graph"`` are never reinterpreted: each is
validated against what that backend covers and either honoured or refused.
``backend="graph"`` also refuses a state return outside graph scope
(``graph_scope``), which is not yet validated, unless the caller passes
``allow_unvalidated=True``. ``backend="auto"`` selects graph for the years in
``AUTO_GRAPH_YEARS`` when the state is in graph scope, and OTS otherwise.
"""

from __future__ import annotations

import warnings
from collections.abc import Iterable, Mapping
from typing import Literal

from ._ots_extension import OTS_RETIRING_FROM_YEAR
from .form_manifest import manifest_years
from .graph_scope import NO_INCOME_TAX_STATES, exclusion_reasons, graph_state_in_scope
from .mappings import STATE_FORM_NAMES
from .models import (
    NATURAL_FORM_CONFIG,
    STATE_TO_FORM,
    OTSBackendDeprecationWarning,
    OTSState,
    UnsupportedReturnError,
)

BackendChoice = Literal["auto", "ots", "graph"]
Engine = Literal["ots", "graph"]

BACKEND_CHOICES: tuple[BackendChoice, ...] = ("auto", "ots", "graph")
GRAPH_YEARS: tuple[int, ...] = (*manifest_years(), 2026)
AUTO_GRAPH_YEARS: frozenset[int] = frozenset({2024, 2025, 2026})
OTS_YEARS: tuple[int, ...] = tuple(
    sorted({year for (year, form_id) in NATURAL_FORM_CONFIG if form_id == "US_1040"})
)


OTS_REFUSED_RETURNS: dict[tuple[OTSState, int], str] = {
    (OTSState.MI, year): (
        "OTS Michigan applies no personal exemption: tenforty's MI_1040 map "
        "passes no exemption count, so MI-1040 line 9a ($5,600 per exemption "
        "in 2024, $5,800 in 2025, for the filer, the spouse and each dependent) "
        "is zero for every return (tenforty-r91.10)"
    )
    for year in (2024, 2025)
}
"""Returns OTS covers but computes wrongly for every caller, refused until fixed.

They are refused under ``"ots"`` and under ``"auto"`` wherever auto would send
them to OTS. ``ots_covers`` still reports them, so the refusal names its
reason rather than claiming OTS has no such return.
"""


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
    if year not in OTS_YEARS:
        return False
    if state is None:
        return True
    state_form = STATE_TO_FORM.get(state)
    return state_form is None or (year, state_form) in NATURAL_FORM_CONFIG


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
    reasons = ", ".join(exclusion_reasons(state, year))
    remedy = (
        f" Use backend='ots' for {year}/{state.value}, or pass"
        if ots_serves(year, state)
        else " Pass"
    )
    return UnsupportedReturnError(
        f"The graph backend is not yet validated for the {state.value} {year} "
        f"return ({reasons}), so backend='graph' refuses it rather than compute "
        f"a figure that may be wrong.{remedy} allow_unvalidated=True to compute "
        "it on the graph backend anyway."
    )


def ots_serves(year: int, state: OTSState | None) -> bool:
    """Whether OTS covers the return and does not refuse it."""
    return ots_covers(year, state) and (state, year) not in OTS_REFUSED_RETURNS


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
        f"{OTS_REFUSED_RETURNS[(state, year)]}.{graph}"
    )


def require_ots_serves(year: object, state: object) -> None:
    """Raise if OTS refuses this return outright (``OTS_REFUSED_RETURNS``)."""
    tax_year = _year_value(year)
    tax_state = _state_value(state)
    if tax_state is not None and (tax_state, tax_year) in OTS_REFUSED_RETURNS:
        raise _refuse_ots_return(tax_year, tax_state)


def _ots_route(year: int, state: OTSState | None) -> Engine:
    if state is not None and (state, year) in OTS_REFUSED_RETURNS:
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
        if year not in OTS_YEARS:
            reason = (
                f"The OTS backend computes tax years {_years_text(OTS_YEARS)}; "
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
        return UnsupportedReturnError(
            f"backend='auto' keeps the {state.value} {year} return off the graph "
            f"backend, which is not yet validated for it ({', '.join(reasons)}), and "
            f"OTS has no {state.value} return for {year}. Use backend='graph' with "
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

    if tax_year == 2026 and type(getattr(year, "value", year)) is not int:
        raise UnsupportedReturnError(f"Use the integer year 2026, received {year!r}")
    if tax_year == 2026 and tax_state and not graph_covers(tax_year, tax_state):
        raise UnsupportedReturnError(
            f"The 2026 state estimate is not yet available for {tax_state.value}.",
            code="state_year_unavailable",
            identifier=tax_state.value,
            details={"year": tax_year},
        )
    if backend == "ots":
        return _ots_choice(tax_year, tax_state)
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


def explicit_ots_deprecation_message(years: Iterable[int]) -> str:
    """Say that explicit OTS for these tax years will stop working, and what to use."""
    retiring = sorted(set(years))
    named = (
        str(retiring[0])
        if len(retiring) == 1
        else f"{', '.join(map(str, retiring[:-1]))} and {retiring[-1]}"
    )
    noun = "year" if len(retiring) == 1 else "years"
    kept = f"{OTS_YEARS[0]}-{OTS_RETIRING_FROM_YEAR - 1}"
    return (
        f"backend='ots' for tax {noun} {named} is deprecated and will stop working "
        "in the first tenforty release that supports tax year 2026. Omit backend, "
        "or pass backend='auto' or backend='graph', to compute these returns on the "
        "graph engine, which is already the default for them. OTS remains for tax "
        f"years {kept}. See docs/backends.md."
    )


def warn_explicit_ots(
    backend: str, engines: Mapping[tuple[object, object], Engine], stacklevel: int
) -> None:
    """Warn once if an explicit ``backend="ots"`` sent a deprecated year to OTS.

    ``engines`` maps each routed (year, state) group to its engine; one warning
    names every deprecated year among them. ``stacklevel`` is passed to
    ``warnings.warn`` from this frame.
    """
    if backend != "ots":
        return
    years = [
        _year_value(year)
        for (year, _state), engine in engines.items()
        if engine == "ots" and _year_value(year) >= OTS_RETIRING_FROM_YEAR
    ]
    if years:
        warnings.warn(
            explicit_ots_deprecation_message(years),
            OTSBackendDeprecationWarning,
            stacklevel=stacklevel,
        )


def _where(year: int, state: OTSState | None) -> str:
    return f"{year} federal" if state is None else f"{year}/{state.value}"


def _the_returns(wheres: list[str]) -> str:
    if len(wheres) == 1:
        return f"the {wheres[0]} return"
    return f"the {', '.join(wheres[:-1])} and {wheres[-1]} returns"


def explain_ots_route(groups: Iterable[tuple[object, object]]) -> str:
    """Say why these returns need OTS, and what the graph backend can do instead.

    Used when the OTS backend is not installed, so that the error names the
    returns that need it and the remedy, if there is one.
    """
    off_graph: list[str] = []
    not_validated: list[str] = []
    graph_capable: list[str] = []
    for year, state in groups:
        tax_year = _year_value(year)
        tax_state = _state_value(state)
        where = _where(tax_year, tax_state)
        if not graph_covers(tax_year, tax_state):
            off_graph.append(where)
        elif graph_state_in_scope(tax_state, tax_year):
            graph_capable.append(where)
        else:
            reasons = exclusion_reasons(tax_state, tax_year)
            not_validated.append(f"{where} ({', '.join(reasons)})")

    sentences = []
    if off_graph:
        verb = "needs" if len(off_graph) == 1 else "need"
        sentences.append(
            f"The graph backend covers tax years {_years_text(GRAPH_YEARS)} and "
            f"its states only, so {_the_returns(off_graph)} {verb} OTS."
        )
    if not_validated:
        it = "it" if len(not_validated) == 1 else "them"
        sentences.append(
            f"backend='auto' keeps {_the_returns(not_validated)} off the graph "
            f"backend, which is not yet validated for {it}; only backend='graph' "
            f"with allow_unvalidated=True computes {it} on the graph backend."
        )
    if graph_capable:
        it = "it" if len(graph_capable) == 1 else "them"
        sentences.append(
            f"backend='ots' sends {_the_returns(graph_capable)} "
            "to OTS; "
            f"backend='graph' or backend='auto' computes {it} on the graph backend."
        )
    return " ".join(sentences)


def explain_graph_route(groups: Iterable[tuple[object, object]]) -> str:
    """Say what to do when returns routed to graph meet an install without it.

    Used on the OTS-only package, where the "auto" default still routes 2024
    and 2025 returns in graph scope to the graph backend.
    """
    wheres = []
    all_on_ots = True
    for year, state in groups:
        tax_year = _year_value(year)
        tax_state = _state_value(state)
        wheres.append(_where(tax_year, tax_state))
        all_on_ots = all_on_ots and ots_serves(tax_year, tax_state)
    remedy = (
        f"Pass backend='ots' to compute {_the_returns(wheres)} on OTS, or install"
        if wheres and all_on_ots
        else "Install"
    )
    return (
        "This install has no graph backend (an OTS-only build), and "
        f"{_the_returns(wheres)} {'is' if len(wheres) == 1 else 'are'} routed "
        "to it; under the default, backend='auto', every 2024 or 2025 return in "
        "graph scope is. "
        f"{remedy} a build with the graph engine: the published wheels include "
        "it, and a source build does unless TENFORTY_WITHOUT_GRAPH=1 is set."
    )
