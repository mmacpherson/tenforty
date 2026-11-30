"""Prepared-return selector domains on the verified Python graph surface."""

import pytest

from tenforty.backends import GraphBackend
from tenforty.form_manifest import by_jurisdiction
from tenforty.models import TaxReturnInput, UnsupportedInputError

SELECTORS = (
    "ms_80105_UsePreparedAGI",
    "ms_80105_UsePreparedAllocation",
)


@pytest.mark.parametrize("year", [2024, 2025])
def test_prepared_selectors_are_declared_controls(year):
    """The compiler classifies both selectors as compatibility controls."""
    form = by_jurisdiction(year)["MS"]
    assert set(SELECTORS) <= {
        fact["node"] for fact in form["facts"] if fact["unit"] == "Bool"
    }


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("node", SELECTORS)
@pytest.mark.parametrize("value", [0.5, -3, 2])
def test_prepared_selectors_reject_nonboolean_writes(year, node, value):
    """Reject values before changing the raw setter state."""
    from tenforty.graphlib import FilingStatus, ResolvedRuntime

    runtime = ResolvedRuntime(year, FilingStatus.married_joint())
    runtime.set(node, 1)
    with pytest.raises(UnsupportedInputError, match="Boolean") as failure:
        runtime.set(node, value)
    assert failure.value.code == "fact_value_domain"
    assert failure.value.identifier == node
    assert runtime.eval(node) == 1


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
def test_zero_and_one_still_select_each_prepared_branch(year):
    """Preserve both valid control values and the branches they select."""
    from tenforty.graphlib import FilingStatus, ResolvedRuntime

    runtime = ResolvedRuntime(year, FilingStatus.married_joint())
    runtime.set("ms_80105_L38_wages", 40_000)
    runtime.set("ms_80105_PreparedHouseholdAGI", 50_000)
    runtime.set("ms_80105_SpouseAGI", 25_000)
    runtime.set(SELECTORS[0], 0)
    assert runtime.eval("ms_80105_L13_ms_agi") == 40_000
    runtime.set(SELECTORS[0], 1)
    assert runtime.eval("ms_80105_L13_ms_agi") == 50_000

    # The same prepared-return split appears in the archived allocation witness
    # in ms_exemptions_rounding_test.py. Probe the pre-rate balance only.
    runtime.set(SELECTORS[1], 0)
    assert runtime.eval("ms_80105_TaxedBalance") == 13_400
    runtime.set(SELECTORS[1], 1)
    assert runtime.eval("ms_80105_TaxedBalance") == 15_000


@pytest.mark.requires_graph
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("node", SELECTORS)
@pytest.mark.parametrize("state", [None, "MS"])
def test_prepared_selectors_are_never_continuous_axes(year, node, state):
    """Refuse raw control axes for federal and state requests."""
    backend = GraphBackend()
    model = TaxReturnInput(year=year, state=state, w2_income=50_000)
    output = "state_total_tax" if state else "federal_total_tax"
    with pytest.raises(ValueError, match="Discrete graph inputs"):
        backend.gradient(model, output, node, allow_unvalidated=True)
    with pytest.raises(ValueError, match="Discrete graph inputs"):
        backend.solve(model, output, 0.0, node, allow_unvalidated=True)
