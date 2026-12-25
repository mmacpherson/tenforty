"""Auto computes a 2025 return with an omitted or a zero ``dependent_exemptions``.

The held-out witness of tests/ots_unread_inputs_test.py is, outside that
module's fixture, a state in graph scope: auto computes its 2025 return on the
graph backend, the same for an omitted field and an explicit zero, scalar and
batch, and the same as ``backend="graph"``.
"""

import pytest

import tenforty
from tenforty.graph_scope import graph_state_in_scope
from tenforty.models import InterpretedTaxReturn, OTSState

from .fixtures.helpers import out_of_scope_ots_state

WITNESS_2025 = OTSState(out_of_scope_ots_state(2025)[0])

pytestmark = pytest.mark.requires_graph


def _scalar(backend: str, **extra) -> InterpretedTaxReturn:
    return tenforty.evaluate_return(
        year=2025, state=WITNESS_2025.value, w2_income=60_000, backend=backend, **extra
    )


def test_the_witness_is_in_graph_scope_outside_the_fixture():
    """Without the held-out fixture, auto has a graph route for the witness."""
    assert graph_state_in_scope(WITNESS_2025, 2025)


@pytest.mark.parametrize("backend", ["auto", "graph"])
def test_zero_dependent_exemptions_computes_the_omitted_return(backend):
    """Explicit zero and an omitted field: one return, on auto as on graph."""
    omitted = _scalar(backend)
    explicit = _scalar(backend, dependent_exemptions=0)
    assert explicit == omitted
    assert omitted == _scalar("graph")
    frame = tenforty.evaluate_returns(
        year=[2025],
        state=WITNESS_2025.value,
        w2_income=[60_000.0],
        dependent_exemptions=[0.0],
        backend=backend,
    )
    assert frame.height == 1
    assert frame["state_total_tax"][0] == omitted.state_total_tax
    assert frame["federal_total_tax"][0] == omitted.federal_total_tax
