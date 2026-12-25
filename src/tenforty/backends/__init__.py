"""Backend detection and selection for tax computation."""

from __future__ import annotations

from functools import lru_cache

from .._ots_extension import ots_unavailable_reason
from ..models import BackendUnavailableError, UnsupportedReturnError
from ..routing import (
    GRAPH_ONLY_YEAR_CODE,
    OTS_YEARS,
    BackendChoice,
    Engine,
    explain_graph_route,
    select_backend,
)
from .ots import OTSBackend
from .protocol import TaxBackend

try:
    from .graph import GraphBackend
except ImportError:
    GraphBackend = None

__all__ = [
    "BackendUnavailableError",
    "GraphBackend",
    "OTSBackend",
    "TaxBackend",
    "available_backends",
    "get_backend",
    "require_available",
]


@lru_cache(maxsize=1)
def _ots_backend() -> OTSBackend:
    return OTSBackend()


@lru_cache(maxsize=1)
def _graph_backend() -> GraphBackend | None:
    if GraphBackend is None:
        return None
    return GraphBackend()


def available_backends() -> list[str]:
    """Return list of available backend names."""
    backends = []
    if _ots_backend().is_available():
        backends.append("ots")
    graph = _graph_backend()
    if graph is not None and graph.is_available():
        backends.append("graph")
    return backends


def require_available(engine: Engine) -> TaxBackend:
    """Return the engine's backend instance, or raise if it is not installed."""
    if engine == "ots":
        ots = _ots_backend()
        if not ots.is_available():
            raise BackendUnavailableError(
                f"The OTS backend is not available: {ots_unavailable_reason()}."
            )
        return ots
    graph = _graph_backend()
    if graph is None or not graph.is_available():
        raise BackendUnavailableError("Graph backend is not available")
    return graph


def get_backend(
    backend: BackendChoice = "auto",
    year: int = 2024,
    state: str | None = None,
    *,
    allow_unvalidated: bool = False,
) -> TaxBackend:
    """Get the backend instance that computes this year's return.

    Args:
        backend: "auto" (the default: graph for 2024-2025 within graph scope,
            OTS for 2018-2023, refused for a 2024-2025 state return outside
            graph scope), "ots" (2018-2023; refused for a graph-only year), or
            "graph".
        year: Tax year.
        state: State code (e.g., "CA") or None for federal only.
        allow_unvalidated: Let "graph" serve a state return outside graph
            scope, which graph is not yet validated for.

    Returns:
        TaxBackend instance

    Raises:
        ValueError: If ``backend`` is not a known backend name.
        UnsupportedReturnError: If the backend cannot compute this year/state,
            "ots" was asked for 2024 or later (code "graph_only_year"), or
            "graph" was asked for a return outside graph scope without
            ``allow_unvalidated=True``.
        BackendUnavailableError: If the selected backend is not installed.

    """
    try:
        engine = select_backend(
            backend, year, state, allow_unvalidated=allow_unvalidated
        )
    except UnsupportedReturnError as error:
        if error.code != GRAPH_ONLY_YEAR_CODE:
            raise
        raise UnsupportedReturnError(
            f"{error} get_backend's year defaults to 2024: for the OTS backend, "
            f"pass a tax year it computes ({OTS_YEARS[0]}-{OTS_YEARS[-1]}) "
            "explicitly.",
            code=error.code,
            identifier=error.identifier,
            details=error.details,
        ) from None
    try:
        selected = require_available(engine)
    except BackendUnavailableError as error:
        if engine != "graph":
            raise
        raise BackendUnavailableError(
            f"{error}. {explain_graph_route([(year, state)])}"
        ) from None
    return selected
