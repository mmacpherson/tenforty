"""state_adjustment is a deprecated escape hatch whose meaning depends on state and backend.

OTS CA: Schedule CA Part II itemized addition (CA540_P2_Add_6). Graph CA
refuses it; California itemized deductions go in state_facts.CA. Graph AL: the
standard deduction amount (al_40_L12_std). Refused or ignored everywhere else.
tenforty-yu51; named single-meaning inputs replace it under tenforty-tj2.1/tj2.2.
"""

import warnings

import pytest

from tenforty.graph_scope import KNOWN_GRAPH_DEFECTS
from tenforty.models import OTSState, TaxReturnInput, UnsupportedInputError
from tests.fixtures.ots_reference import evaluate_return, evaluate_returns


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_nonzero_state_adjustment_warns_deprecated():
    """A nonzero state_adjustment emits a DeprecationWarning."""
    with pytest.warns(DeprecationWarning, match="state_adjustment"):
        evaluate_return(
            year=2025,
            state="CA",
            w2_income=80_000,
            state_adjustment=1_000,
            backend="ots",
        )


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_batch_with_nonzero_state_adjustment_warns_deprecated():
    """The batch API warns too."""
    with pytest.warns(DeprecationWarning, match="state_adjustment"):
        evaluate_returns(
            year=2025,
            state="CA",
            w2_income=[80_000.0],
            state_adjustment=[1_000.0],
            backend="ots",
        )


@pytest.mark.requires_ots
@pytest.mark.requires_ots_reference
def test_zero_state_adjustment_does_not_warn():
    """The default never warns."""
    with warnings.catch_warnings():
        warnings.simplefilter("error", DeprecationWarning)
        evaluate_return(year=2025, state="CA", w2_income=80_000, backend="ots")


def test_description_documents_the_per_backend_meanings():
    """The field description carries the deprecation and the meaning table."""
    description = TaxReturnInput.model_fields["state_adjustment"].description or ""
    for needle in (
        "eprecated",
        "CA540_P2_Add_6",
        "state_facts.CA(itemized_deductions=...)",
        "al_40_L12_std",
        "DeprecationWarning",
    ):
        assert needle in description, needle


@pytest.mark.parametrize("year", [2024, 2025])
def test_al_is_held_out_of_graph_scope_while_its_meaning_differs(year):
    """AL stays out of auto's graph scope until tenforty-yu51 is resolved."""
    assert "tenforty-yu51" in KNOWN_GRAPH_DEFECTS[(OTSState.AL, year)]


@pytest.mark.requires_graph
@pytest.mark.parametrize("backend", ["graph", "auto"])
@pytest.mark.parametrize("year", [2024, 2025])
def test_graph_ca_refuses_a_nonzero_state_adjustment(backend, year):
    """Graph CA refuses it and names the California itemized fact instead."""
    with pytest.raises(UnsupportedInputError, match=r"state_facts\.CA\(itemized"):
        evaluate_return(
            year=year,
            state="CA",
            w2_income=80_000,
            state_adjustment=1_000,
            backend=backend,
        )
