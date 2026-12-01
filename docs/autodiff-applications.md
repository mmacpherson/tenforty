# Where graph autodiff helps tax analysis

The graph backend's derivatives are useful today, but the strongest result is
narrower than “autodiff makes tax planning fast.” This assessment tests three
workflows and separates the current wins from the remaining product work.

Reproduce the examples:

```sh
uv run python examples/autodiff_planning.py
uv run python examples/autodiff_planning.py --benchmark
```

The examples use 2024 law and the graph backend, on federal-only returns. They
are analysis examples, not tax advice or a general optimizer.

The examples use federal-only returns. The
[backend scope table](../README.md#which-backend-computes-your-return) lists
state/year coverage. On supported state returns `marginal_rates` includes
the state slope where available. Prepared state itemized amounts are held
fixed during planning. Whole-dollar rounding passes the underlying slope
through. A stepwise phase-out, reduced per
whole $1,000 or per interval (Forms 2441 and 8812, Schedule 1-A, California's
exemption credit), contributes no planning slope (tenforty-s48h.78).

## 1. Which next dollar costs the most?

`marginal_rates(...)` returns the local tax effect of every continuous public
input in one call. On the example return (2024, Single, $120,000 of wages plus
investment, self-employment and rental income), the largest positive effect is
self-employment income at about 31.97 cents of tax per dollar: 14.13 cents of
self-employment tax (15.3% of 92.35%), plus 24% of the 74.34 cents it adds to
taxable income once half the self-employment tax and the 20% QBI deduction come
off. An
itemized-deduction dollar reduces tax by 24 cents.

Qualified dividends are negative 9 cents in this scenario. That is not a claim
that receiving a dividend reduces tax. Form 1040's ordinary-dividend amount
already includes its qualified part, so increasing `qualified_dividends` while
holding `ordinary_dividends` fixed reclassifies one existing dollar from
ordinary to preferential income.

This table is the clearest current application:

- it ranks all modeled levers without hand-reading several interacting forms;
- it keeps natural-input fan-out in the derivative;
- negative rates and stacked preferential income make hidden interactions
  visible.

The performance claim needs care. Two local runs on 2026-11-07, on this
15-lever federal return, measured:

| Method | Milliseconds per table | Relative to vector |
|---|---:|---:|
| Vector autodiff | 23.6–24.3 | 1.00× |
| Scalar-autodiff loop | 90.5–95.7 | 3.84–3.95× |
| $1 forward-difference loop | 62.0–62.7 | 2.58–2.63× |

An earlier measurement, on a 2024 California return computed on the graph
(2026-07-31, a different machine), found the forward-difference loop
competitive: 0.80–0.99× of the vector's time, against the vector's 41.2–41.8 ms
per table. Which method wins end to end therefore depends on the return, so
these are illustrative timings, not a stable benchmark promise; run
`--benchmark` on the target machine. The structural result holds in both: the
vector removes repeated reverse traversals and is materially faster than
calling scalar autodiff for every input. The public scalar-loop timing also
includes constructing a fresh evaluator for every call, so its ratio measures
both evaluator reuse and reverse-traversal reuse; it does not isolate the
latter. Active tax kinks also require independent right-hand probes for
affected inputs.

Forward simulation can therefore be competitive for this workflow. The vector
API wins on semantics, ergonomics, and exact smooth-region slopes, not on a
universal runtime advantage.

## 2. Why the bracket is not the marginal rate

Hold $50,000 of long-term gains fixed for a single filer and vary wages:

| W-2 income | Total tax | Tax on the next wage dollar |
|---:|---:|---:|
| $30,000 | $4,375.25 | 27% |
| $50,000 | $9,775.25 | 27% |
| $60,000 | $12,475.25 | 27% |
| $61,700 | $12,923.00 | 12% |
| $65,000 | $13,647.00 | 22% |
| $70,000 | $14,747.00 | 22% |

Total tax is the legal value: the Qualified Dividends and Capital Gain Tax
Worksheet prices ordinary taxable income under $100,000 from the IRS Tax Table.
The local rate is the planning slope, the rate at the table row's midpoint.

At the lower wage values, another ordinary dollar both incurs the 12% ordinary
rate and pushes a gain dollar from the 0% preferential band into the 15% band:
12% + 15% = 27%. At $61,625 of wages, ordinary taxable income reaches the
$47,025 ceiling of the 0% gain band, so the stacking interaction ends and the
local rate falls to 12%. Only $125 later, ordinary taxable income reaches the
$47,150 boundary of the 22% ordinary bracket, and the local rate rises to 22%.
The $61,700 row exposes the short middle regime that a coarser table would miss.

This is a good explanatory and diagnostic use of autodiff. It gives the exact
local slope under the library's documented right-hand convention. Above the
$100,000 Tax Table ceiling a small forward difference usually gives the same
answer inside a linear segment, but a step that crosses a boundary returns an
average of both sides. Below it, the reported tax is a staircase: a small
forward difference reads zero inside a table row and a jump at its edge.

## 3. Sizing additional ordinary income

The example uses `schedule_1_income` as a taxable ordinary-income proxy. It is
not a dedicated Roth-conversion input.

For a single filer with $80,000 of wages, the next local rate increase occurs
at $35,125 of additional ordinary income. Three bounded methods search for it:

| Method | Result | Point-value or derivative evaluations |
|---|---:|---:|
| Coarse scan + derivative bisection | $35,125.01 | 28 |
| Coarse scan + forward-difference bisection | $34,600.00 | 54 |
| $100 point-value grid | $35,200.00 | 353 |

The forward-difference search no longer finds the bracket. Below $100,000 of
taxable income the reported tax comes from the Tax Table, so a cent-wide
difference reads zero inside every row; the first positive difference appears
where the table gives way to the continuous Tax Computation Worksheet, at
$100,000 of taxable income, $525 short of the bracket. The dense grid averages
over whole rows and still finds it, $75 late. Before table pricing (2026-07-31
local run) the derivative, forward-difference and grid searches took about
129 ms, 88 ms and 473 ms; autodiff is slower in wall-clock time because a
reverse pass costs more than two point evaluations.

This is promising, not yet a production optimizer. The example first performs
a coarse scan and bisects only the bracket it found. Marginal rates can be
non-monotonic—as the gain-stacking table demonstrates—so unconstrained Newton
or bisection is not generally safe. A short regime can also fall between coarse
samples.

## Derivatives do not find cliffs

Autodiff detects changes in slope: brackets, stacking interactions, phase-outs,
and smooth surtax thresholds. It does not detect a separate cost that jumps at
a threshold. On either side of a hypothetical $900 premium cliff, that
premium's derivative is zero even though crossing the threshold costs $900.

Any planning optimizer involving IRMAA tiers, subsidy cliffs, filing choices,
or other discrete rules needs a hybrid:

1. derivatives for continuous local movement;
2. point-value scans or explicit breakpoint metadata for jumps;
3. separate evaluation of discrete choices.

## Recommendation

- **Go:** expose and demonstrate the next-dollar sensitivity table. It is
  useful now and reveals interactions a bracket table hides.
- **Go, bounded:** use derivatives inside a bracketed search after a coarse
  value scan when exact slope semantics or expensive point oracles make the
  lower evaluation count valuable.
- **No-go:** market autodiff as categorically faster than forward simulation.
  Neither the full-table benchmark nor the fair sizing comparison supports
  that claim today.
- **No-go:** build a general tax optimizer from derivatives alone. Dedicated
  retirement-income inputs, derivative-root solving, breakpoint handling, and
  discrete search are prerequisites.
