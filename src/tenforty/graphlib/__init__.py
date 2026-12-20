"""Python bindings for tenforty-graph Rust library."""

from ..errors import (
    GraphDirectionalError,
    GraphDomainError,
    GraphInputError,
    GraphResourceError,
    GraphRuntimeError,
    GraphSolverError,
)
from ..form_manifest import by_jurisdiction, require_writable_node
from . import graphlib as _graphlib
from .graphlib import (
    FilingStatus,
    Graph,
    Runtime,
)

__all__ = [
    "FilingStatus",
    "Graph",
    "GraphDirectionalError",
    "GraphDomainError",
    "GraphInputError",
    "GraphResourceError",
    "GraphRuntimeError",
    "GraphSolverError",
    "ResolvedRuntime",
    "Runtime",
]


class ResolvedRuntime:
    """Python raw-node access to a packaged graph with its declared setters.

    Values come from the exact runtime, as for evaluate_return: each float set
    is read as its shortest decimal and each value returned is the nearest
    float to the exact result.
    """

    def __init__(self, year: int, filing_status: FilingStatus) -> None:
        """Open the verified graph for one packaged year and filing status."""
        from ..backends.graph import _load_exact_graph

        self._runtime = _graphlib._ExactRuntime(_load_exact_graph(year), filing_status)
        self._declarations = tuple(by_jurisdiction(year).values())

    def set(self, node: str, value: int | float | bool) -> None:
        """Set a raw input after checking the resolved graph's declarations."""
        for form in self._declarations:
            require_writable_node(form, node, value, validate_discrete=True)
        self._runtime.set(node, float(value))

    def unset(self, node: str) -> None:
        """Remove a supplied raw input value."""
        self._runtime.unset(node)

    def check_invariants(self, ids: list[str]) -> None:
        """Check the requested invariant IDs in the current scenario."""
        self._runtime.check_invariants(ids)

    def eval(self, node: str) -> float:
        """Evaluate a named raw node in the selected filing status."""
        return self._runtime.eval(node)


__doc__ = _graphlib.__doc__ or __doc__
