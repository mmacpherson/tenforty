"""The tests' OTS entry runs reference years the public route refuses.

``tests/fixtures/ots_reference`` is how the comparison tests reach OTS on tax
years from ``OTS_REFERENCE_FROM_YEAR``. The public selector refuses
``backend="ots"`` on those years, and the entry must still compute, scalar,
batch and raw form.
"""

import json
import math

import pytest

from tenforty import UnsupportedReturnError, core
from tenforty._ots_catalog import ots_catalog
from tests.fixtures import ots_reference

pytestmark = pytest.mark.requires_ots

REFERENCE_YEAR = ots_reference.OTS_REFERENCE_FROM_YEAR


@pytest.mark.requires_ots_reference
def test_scalar_reference_year_computes_off_the_public_route():
    """A refused public route does not reach the entry's scalar call."""
    result = ots_reference.evaluate_return(
        year=REFERENCE_YEAR, state="NY", w2_income=80_000, backend="ots"
    )
    assert result.state_total_tax > 0
    assert not math.isnan(result.federal_total_tax)


@pytest.mark.parametrize("mode", ["cross", "zip"])
@pytest.mark.requires_ots_reference
def test_batch_reference_years_compute_off_the_public_route(mode):
    """Every batch row, including one evaluated row by row, avoids it too."""
    frame = ots_reference.evaluate_returns(
        year=[REFERENCE_YEAR - 1, REFERENCE_YEAR],
        state=["NJ", "CA"] if mode == "zip" else "NJ",
        w2_income=[40_000.0, 90_000.0],
        backend="ots",
        mode=mode,
    )
    assert frame["state_total_tax"].min() > 0


def test_earlier_years_still_take_the_public_route():
    """The refusal applies to reference years only, so earlier years still compute."""
    result = ots_reference.evaluate_return(
        year=REFERENCE_YEAR - 1, w2_income=80_000, backend="ots"
    )
    assert result.federal_total_tax > 0


def test_the_public_route_refuses_the_reference_year():
    """The public call refuses the reference year, so the entry is what computes."""
    import tenforty

    with pytest.raises(UnsupportedReturnError) as refusal:
        tenforty.evaluate_return(year=REFERENCE_YEAR, w2_income=1.0, backend="ots")
    assert refusal.value.code == "graph_only_year"


@pytest.mark.requires_ots_reference
def test_raw_form_reference_year_computes_off_the_public_route():
    """The entry's evaluate_form runs the year the public evaluate_form refuses."""
    with pytest.raises(UnsupportedReturnError):
        core.evaluate_form(REFERENCE_YEAR, federal_form_values={"L1a": 50_000})
    result = ots_reference.evaluate_form(
        REFERENCE_YEAR, federal_form_values={"L1a": 50_000}
    )
    assert result["federal"]["L1a"] == 50_000


@pytest.mark.requires_ots_reference
def test_the_entry_leaves_the_shipped_catalog_in_place():
    """After an entry call the active catalog is the package's again."""
    ots_reference.evaluate_return(year=REFERENCE_YEAR, w2_income=1.0, backend="ots")
    assert REFERENCE_YEAR not in ots_catalog().years


@pytest.mark.requires_ots_reference
@pytest.mark.parametrize("year", [2024, 2025])
@pytest.mark.parametrize("status", ["Single", "Married/Joint"])
@pytest.mark.parametrize("supplied", [True, False])
def test_reference_preserves_omitted_dividend_breakdown(year, status, supplied):
    """Carry a missing box 1b and an explicit zero through both reference calls."""
    args = dict(
        year=year,
        filing_status=status,
        backend="ots",
        w2_income=75000,
        ordinary_dividends=2000,
    )
    if supplied:
        args["qualified_dividends"] = 0
    key = "federal.form_1040.line_3a.none_qualified"
    scalar = ots_reference.evaluate_return(**args)
    frame = ots_reference.evaluate_returns(**args)
    assert (key in {a.id for a in scalar.assumptions}) == (not supplied)
    assert (key in {json.loads(s)["id"] for s in frame["assumptions"][0]}) == (
        not supplied
    )
