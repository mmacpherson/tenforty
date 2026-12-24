"""The tests' OTS entry runs reference years without the public routing decision.

``tests/fixtures/ots_reference`` is how the comparison tests reach OTS on tax
years from ``OTS_REFERENCE_FROM_YEAR``. Here the public selector refuses
``backend="ots"`` on those years, as it will once the shipped library stops
running OTS there, and the entry must still compute, scalar and batch.
"""

import math

import pytest

from tenforty import UnsupportedReturnError, core, routing
from tests.fixtures import ots_reference

pytestmark = pytest.mark.requires_ots

REFERENCE_YEAR = ots_reference.OTS_REFERENCE_FROM_YEAR


@pytest.fixture
def public_route_refuses_reference_years(monkeypatch):
    """Refuse ``backend="ots"`` from the reference year in every public selector."""
    select_backend = routing.select_backend

    def refusing(backend, year, state, **kwargs):
        if backend == "ots" and routing._year_value(year) >= REFERENCE_YEAR:
            raise UnsupportedReturnError("public route refuses this year")
        return select_backend(backend, year, state, **kwargs)

    monkeypatch.setattr(routing, "select_backend", refusing)
    monkeypatch.setattr(core, "select_backend", refusing)


def test_scalar_reference_year_computes_off_the_public_route(
    public_route_refuses_reference_years,
):
    """A refused public route does not reach the entry's scalar call."""
    result = ots_reference.evaluate_return(
        year=REFERENCE_YEAR, state="NY", w2_income=80_000, backend="ots"
    )
    assert result.state_total_tax > 0
    assert not math.isnan(result.federal_total_tax)


@pytest.mark.parametrize("mode", ["cross", "zip"])
def test_batch_reference_years_compute_off_the_public_route(
    public_route_refuses_reference_years, mode
):
    """Every batch row, including one evaluated row by row, avoids it too."""
    frame = ots_reference.evaluate_returns(
        year=[REFERENCE_YEAR - 1, REFERENCE_YEAR],
        state=["NJ", "CA"] if mode == "zip" else "NJ",
        w2_income=[40_000.0, 90_000.0],
        backend="ots",
        mode=mode,
    )
    assert frame["state_total_tax"].min() > 0


def test_earlier_years_still_take_the_public_route(
    public_route_refuses_reference_years,
):
    """The refusal applies to reference years only, so earlier years still compute."""
    result = ots_reference.evaluate_return(
        year=REFERENCE_YEAR - 1, w2_income=80_000, backend="ots"
    )
    assert result.federal_total_tax > 0


def test_the_public_route_is_what_the_fixture_refuses(
    public_route_refuses_reference_years,
):
    """The fixture does take effect: the public call refuses the reference year."""
    import tenforty

    with pytest.raises(UnsupportedReturnError, match="public route refuses"):
        tenforty.evaluate_return(year=REFERENCE_YEAR, w2_income=1.0, backend="ots")
