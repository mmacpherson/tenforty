"""Every graph solver failure surfaces as a typed graph error (yxun.6 PR1).

Until this change the public float solver's failures reached callers as a raw
RuntimeError ("did not converge") or ValueError ("repeated an input"), and the
exact runtime with its structured errors existed only in test and QA builds.
These tests fix the error contract only. The public solve is now exact
(yxun.6 PR4, tenforty-s48h.79) and reports its own codes; the raw float
runtime entry points keep the float solver's. Either outcome is accepted as
long as a success verifies and a failure is typed.

No expected tax amount appears: targets are taken from evaluations, and a
success is checked by re-evaluating its answer.
"""

import math
import re

import pytest

import tenforty
from tenforty import GraphRuntimeError, GraphSolverError, evaluate_return
from tenforty.backends.graph import GraphBackend
from tenforty.models import TaxReturnInput

from .fixtures.graph_json import upgraded_dumps

pytestmark = pytest.mark.requires_graph

SOLVER_TOLERANCE = 1e-6
"""The graph solver's declared residual tolerance (SolverConfig::default)."""

SOLVER_CODES = {"no_progress", "iteration_limit"}
"""The float solver never certifies an opposite-sign bracket, so it reports
only stalls; bracket_exhausted is reserved for the exact solver's evidence."""

EXACT_SOLVER_CODES = {"no_bracket", "bracket_exhausted", "iteration_limit"}
"""The exact public solve's failures: no bracket found, a local bracket of
adjacent floats with no accepted input, or its trial budget."""

NODE_ID = re.compile(r"\b(us|ca|az|ny|in)_[a-z0-9_]+|\bnode \d+", re.IGNORECASE)

STATES = [None, "CA", "AZ", "NY", "IN"]


def _return_kw(state: str | None) -> dict:
    kw = {"year": 2025, "state": state, "filing_status": "Single"}
    if state == "IN":
        kw["state_facts"] = tenforty.state_facts.IN(county_code=49)
    return kw


def _total_tax(kw: dict, wages: float) -> float:
    return evaluate_return(backend="graph", **kw, w2_income=wages).total_tax


def _assert_typed_solver_failure(error: BaseException) -> None:
    assert type(error) is GraphSolverError, repr(error)
    assert error.category == "solver"
    assert error.code in SOLVER_CODES
    assert error.stage == "solve"
    assert NODE_ID.search(str(error)) is None, str(error)
    assert "between two steps" in str(error)


def _assert_typed_exact_solve_failure(error: BaseException) -> None:
    assert type(error) is GraphSolverError, repr(error)
    assert error.category == "solver"
    assert error.code in EXACT_SOLVER_CODES
    assert error.stage == "solve"
    assert NODE_ID.search(str(error)) is None, str(error)
    assert "nearest" not in str(error).lower()


@pytest.mark.parametrize("delta", [1000, 1000.37])
@pytest.mark.parametrize("wages", [30_000.0, 100_000.0, 400_000.0])
@pytest.mark.parametrize("state", STATES)
def test_bead_probe_verifies_or_raises_a_typed_solver_error(state, wages, delta):
    """The s48h.79 probe: target = round(total_tax) + delta, from the same wages."""
    kw = _return_kw(state)
    target = round(_total_tax(kw, wages)) + delta
    try:
        solved = tenforty.solve_for_income(target_tax=target, **kw, w2_income=wages)
    except GraphRuntimeError as error:
        _assert_typed_exact_solve_failure(error)
    else:
        assert math.isfinite(solved)
        assert _total_tax(kw, solved) == pytest.approx(target, abs=SOLVER_TOLERANCE)


@pytest.mark.parametrize("state", [None, "CA", "AZ", "NY"])
def test_backend_solve_raises_instead_of_returning_none(state):
    """Half a dollar off a whole-dollar total cannot be met; the backend says so."""
    kw = _return_kw(state)
    observed = _total_tax(kw, 31_000.0)
    assert observed.is_integer()
    with pytest.raises(GraphRuntimeError) as raised:
        GraphBackend().solve(
            TaxReturnInput(**kw, w2_income=30_000.0),
            "total_tax",
            observed + 0.5,
            "w2_income",
        )
    _assert_typed_exact_solve_failure(raised.value)


def _runtime(nodes: dict, inputs: list[int], outputs: list[int]):
    from tenforty.graphlib import FilingStatus, Graph, Runtime

    graph = Graph.from_json(
        upgraded_dumps({"nodes": nodes, "inputs": inputs, "outputs": outputs})
    )
    return Runtime(graph, FilingStatus.single())


def _floor_runtime():
    return _runtime(
        {
            "0": {"id": 0, "name": "x", "op": {"type": "input"}},
            "1": {
                "id": 1,
                "name": "y",
                "op": {
                    "type": "tax_table_quantize",
                    "arg": 0,
                    "step": 1.0,
                    "output_offset": 0.0,
                    "mode": "floor",
                },
            },
        },
        [0],
        [1],
    )


@pytest.mark.parametrize(
    "solve",
    [
        pytest.param(
            lambda rt: rt.solve("y", 0.5, "x", initial_guess=0.25), id="solve"
        ),
        pytest.param(
            lambda rt: rt.solve_multi("y", 0.5, ["x"], initial_guess=0.25),
            id="solve_multi",
        ),
        pytest.param(
            lambda rt: rt.solve_multi_output(["y"], 0.5, ["x"], initial_guess=0.25),
            id="solve_multi_output",
        ),
    ],
)
def test_raw_runtime_solver_failure_is_typed(solve):
    """Y = floor(x) never equals 0.5; each raw solve entry point raises typed."""
    with pytest.raises(GraphRuntimeError) as raised:
        solve(_floor_runtime())
    _assert_typed_solver_failure(raised.value)


def test_evaluation_failure_inside_a_solve_keeps_its_own_category():
    """A division by zero met while solving is a domain error at the solve stage."""
    from tenforty import GraphDomainError

    runtime = _runtime(
        {
            "0": {"id": 0, "name": "x", "op": {"type": "input"}},
            "1": {"id": 1, "name": "d", "op": {"type": "input"}},
            "2": {"id": 2, "name": "y", "op": {"type": "div", "left": 0, "right": 1}},
        },
        [0, 1],
        [2],
    )
    runtime.set("d", 0.0)
    with pytest.raises(GraphDomainError) as raised:
        runtime.solve("y", 1.0, "x", initial_guess=1.0)
    assert raised.value.code == "division_by_zero"
    assert raised.value.stage == "solve"


def test_shipped_extension_carries_the_exact_runtime_and_structured_errors():
    """The default build exports the private exact hooks; no QA build is needed."""
    from tenforty.graphlib import graphlib as native

    for hook in ("_qa_natural_federal", "_qa_ms_prepared", "_qa_raise_structured"):
        assert callable(getattr(native, hook, None)), hook
    with pytest.raises(GraphSolverError) as raised:
        native._qa_raise_structured("bracket_exhausted", "solve", None, None)
    assert raised.value.code == "bracket_exhausted"
