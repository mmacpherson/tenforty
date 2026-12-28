"""Public 2024 and 2025 exact marginal-rate regressions.

Independent derivation for Single, sources retrieved 2026-12-28 UTC.
Qualified Dividends and Capital Gain Tax Worksheet lines 5-12, 18-25,
standard deduction (Form 1040 line 12) and Tax Table Single column:

https://www.irs.gov/pub/irs-prior/i1040gi--2024.pdf pp. 36, 69
https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf pp. 38, 74
https://www.irs.gov/pub/irs-drop/rp-23-34.pdf Table 3
https://www.irs.gov/pub/irs-drop/rp-24-40.pdf Table 3

Ordinary income is wages less the standard deduction. The Single table
rows [47,000, 47,050) in 2024 and [48,350, 48,400) in 2025 have midpoints
in the 12% bracket. The preceding 2025 row also lies in that bracket.
At the line 6 ceiling the smaller amount on line 8 stops rising with wages.
The 15% layer then stays fixed. One cent below, increasing wages also moves
a dollar per dollar of gain from 0% to 15%. Preferential tax binds with
these gains. No AMT, NIIT, credits or additional wage tax enters the slope.
"""

import pytest

from tenforty import (
    GraphDirectionalError,
    evaluate_return,
    marginal_rate,
    marginal_rates,
)
from tenforty.backends.graph import GraphBackend

pytestmark = pytest.mark.requires_graph


@pytest.mark.parametrize(
    "year,deduction,ceiling", [(2024, 14600, 47025), (2025, 15750, 48350)]
)
@pytest.mark.parametrize("offset,rate", [(-0.01, 0.27), (0, 0.12), (0.01, 0.12)])
def test_zero_rate_band(year, deduction, ceiling, offset, rate):
    """The full dividend and gain cancel from the ordinary base, down to the cent."""
    args = dict(
        year=year,
        w2_income=deduction + ceiling + offset,
        ordinary_dividends=465.02,
        qualified_dividends=465.02,
        long_term_capital_gains=42987.34,
    )
    assert marginal_rate(**args) == marginal_rates(**args)["w2_income"] == rate


@pytest.mark.parametrize("year", [2024, 2025])
def test_unavailable_exact_direction(monkeypatch, year):
    """A failed wage direction cannot silently pick up a float approximation."""
    create = GraphBackend._create_evaluator

    class Limited:
        def __init__(self, runtime):
            self.runtime = runtime

        def __getattr__(self, name):
            return getattr(self.runtime, name)

        def _planning_rate(self, outputs, nodes):
            if nodes == wage_nodes:
                raise ValueError("work limit")
            return self.runtime._planning_rate(outputs, nodes)

        def _planning_rates(self, outputs, groups):
            rates = self.runtime._planning_rates(outputs, groups)
            rates[groups.index(wage_nodes)] = None
            return rates

    from tenforty.models import TaxReturnInput

    args = dict(year=year, w2_income=120000)
    wage_nodes = GraphBackend()._input_nodes(TaxReturnInput(**args), "w2_income")

    def limited(self, *args, **kwargs):
        evaluator, graph = create(self, *args, **kwargs)
        return Limited(evaluator), graph

    monkeypatch.setattr(GraphBackend, "_create_evaluator", limited)
    with pytest.raises(GraphDirectionalError, match=r"total_tax.*w2_income") as exc:
        marginal_rate(**args)
    assert exc.value.field == "w2_income"
    rates = marginal_rates(**args)
    assert rates["w2_income"] is None
    assert rates["taxable_interest"] == marginal_rate(**args, wrt="taxable_interest")


@pytest.mark.parametrize("year", [2024, 2025])
def test_unknown_output_is_a_request_error(year):
    """An invalid output must not become a dictionary of missing rates."""
    with pytest.raises(ValueError, match="no_such_line"):
        marginal_rates(year=year, output="no_such_line")


def test_subcent_resource_refusal():
    """A 2024 phase-in can exhaust the work budget on a 325-digit denominator."""
    from tenforty import GraphResourceError

    args = dict(
        year=2024,
        filing_status="Married/Joint",
        self_employment_income=2.2250738585072014e-308,
        short_term_capital_gains=13100,
        schedule_1_income=200000,
        rental_income=200000,
    )
    with pytest.raises(GraphDirectionalError) as error:
        marginal_rate(**args)
    assert isinstance(error.value.__cause__, GraphResourceError)
    assert error.value.field == "w2_income"
    assert marginal_rates(**args)["w2_income"] is None


@pytest.mark.parametrize(
    "axis,cap", [("collectibles_gain", 28), ("unrecaptured_section_1250_gain", 25)]
)
def test_reclassifying_long_gain_from_zero(axis, cap):
    """Independent derivation, 2025 Single, retrieved 2026-12-28 UTC.

    https://www.irs.gov/pub/irs-prior/i1040sd--2025.pdf pp. 15-16,
    Schedule D Tax Worksheet lines 9-14, 18-21, 25-31 and 35-47.
    Form 1040 line 12 deduction $15,750 (instructions linked above).
    At $300,000 taxable income, $250,000 ordinary exceeds $197,300.
    Reclassifying $1 of the $50,000 gain keeps line 21 fixed, drops
    line 30 by $1 and raises line 39 or 42 by $1. The ordinary tax cap
    is slack. AGI, NIIT and wages are fixed, and regular tax exceeds
    tentative minimum tax.
    """
    args = dict(year=2025, w2_income=265750, long_term_capital_gains=50000)
    assert (
        marginal_rate(**args, wrt=axis)
        == marginal_rates(**args)[axis]
        == (cap - 15) / 100
    )


def test_return_cache_can_establish_point_after_isolated_work_limit():
    """Deep sweep regression. A valid return can have unavailable directions."""
    from tenforty import GraphResourceError

    args = dict(
        year=2024,
        filing_status="Single",
        self_employment_income=2.2250738585e-313,
        long_term_capital_gains=144926,
        rental_income=61624,
    )
    point = evaluate_return(**args, backend="graph")
    assert point.total_tax == point.federal_total_tax
    with pytest.raises(GraphDirectionalError) as error:
        marginal_rate(**args, wrt="w2_income")
    assert isinstance(error.value.__cause__, GraphResourceError)
    assert error.value.field == "w2_income"
    rates = marginal_rates(**args)
    assert rates["w2_income"] is None
    assert rates == marginal_rates(**args, output="federal_total_tax")
