"""MS 2025 line 17 rounds every exact half-dollar tie up (tenforty-s48h.77).

Form 80-105 line 17 is the taxed balance (taxable income over the first
$10,000) times 4.4%, entered in whole dollars, with 50 cents and over rounding
up (2025 Form 80-100 instructions, printed p.22; schedule p.27). With a
whole-dollar taxed balance n the exact tax is 44n/1000 dollars, a tie exactly
when n = 125 (mod 250), and the form's figure is (44n + 500) // 1000 by integer
arithmetic.

A Single wage-only return has taxable income = wages - $2,300 standard
deduction - $6,000 exemption (p.5), so wages = n + $18,300 put the taxed
balance at n. Source: independent derivation
docs/validation/derivations/ms-2024-2025-exemptions-rounding.md, from
https://www.dor.ms.gov/sites/default/files/tax-forms/individual/80100251%202.pdf.

The graph used to multiply in binary floating point before rounding, so at
some ties the product landed just under the half and rounded down: 259 of the
4,000 ties under $1,000,000 did. Line 17 now multiplies the whole-dollar
balance by the rate in thousandths (an exact integer) and divides by 1,000,
which lands exactly on each tie. Every expected value comes from integer
arithmetic. The same check covers 2024 (4.7%, ties at 47n = 500 mod 1000),
which was already exact. MS 2025 stays out of auto scope until the maintainer
re-admits it (tenforty-s48h.77, tenforty-yxun.7).
"""

import math

import pytest

import tenforty

pytestmark = pytest.mark.requires_graph

SINGLE_ALLOWANCES = 2_300 + 6_000
BAND = 10_000
TIES = range(125, 100_001, 250)


def test_every_enumerated_balance_is_an_exact_tie():
    """Guard: each n gives an exact half-dollar product, by integer arithmetic."""
    assert len(TIES) == 400
    assert all((44 * n) % 1000 == 500 for n in TIES)


def _tie_balances(per_mille: int, limit: int) -> list[int]:
    return [n for n in range(1, limit + 1) if (per_mille * n) % 1000 == 500]


@pytest.mark.parametrize("year,per_mille,count", [(2024, 47, 100), (2025, 44, 400)])
def test_ms_line_17_rounds_every_tie_up(year, per_mille, count):
    """Every Single wage return at a tie under $100,000 gets the half-up tax."""
    ties = _tie_balances(per_mille, 100_000)
    assert len(ties) == count
    wages = [float(n + BAND + SINGLE_ALLOWANCES) for n in ties]
    frame = tenforty.evaluate_returns(
        year=year,
        state="MS",
        filing_status="Single",
        w2_income=wages,
        backend="graph",
        allow_unvalidated=True,
    )
    taxes = frame["state_total_tax"].to_list()
    assert len(taxes) == len(ties)
    assert all(isinstance(tax, float) and math.isfinite(tax) for tax in taxes)
    departures = {
        n: tax - (per_mille * n + 500) // 1000
        for n, tax in zip(ties, taxes, strict=True)
        if tax != (per_mille * n + 500) // 1000
    }
    assert not departures, (
        f"{len(departures)} ties misrounded: {sorted(departures)[:5]}"
    )


# The s48h.77 witnesses, Single wage returns, 2025, on auto (now in scope).
# Form arithmetic (2025 instructions pp. 5, 22, 27): taxable income = wages -
# $2,300 standard deduction - $6,000 exemption; line 17 = 4.4% of the excess
# over $10,000, 50 cents and over rounded up.
#   21,175 -> balance  2,875 x 0.044 = 126.50 -> 127
#   23,925 -> balance  5,625 x 0.044 = 247.50 -> 248
#   29,675 -> balance 11,375 x 0.044 = 500.50 -> 501
#   29,925 -> balance 11,625 x 0.044 = 511.50 -> 512
WITNESSES = [(21_175, 127), (23_925, 248), (29_675, 501), (29_925, 512)]


@pytest.mark.parametrize("wages,tax", WITNESSES)
def test_s48h77_witnesses_round_up_on_auto(wages, tax):
    """The four returns the bead found $1 low now carry the form's tax."""
    balance = wages - SINGLE_ALLOWANCES - BAND
    assert (44 * balance) % 1000 == 500
    assert (44 * balance + 500) // 1000 == tax
    result = tenforty.evaluate_return(
        year=2025, state="MS", filing_status="Single", w2_income=wages, backend="auto"
    )
    assert result.state_total_tax == tax
