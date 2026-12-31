# Exact evaluation and the private exact solver


## Flat outputs

After finding a hit, the Python solver checks whether the same output
holds at the previous input. If so it searches left for the start of
that plateau, even when the initial guess was a hit. The 2024 and 2025
grid uses adjacent floating-point inputs. For 2026 the grid uses cents
and the search shares the 128-evaluation budget with replay. The first
edge found on that branch can be above another solution because a credit
can make tax fall as income rises. A skipped target still has two neighbours.

## What is exact

Since yxun.6 PR2 the graph backend evaluates returns on the exact engine.

Exact:

- Graph evaluation of every form line, federal and state, for
  `evaluate_return(backend="graph")`, `evaluate_returns(backend="graph")`
  (each row on the same exact engine, in parallel), the `"auto"` backend
  whenever it routes to the graph, `tenforty.graphlib.ResolvedRuntime`, and the
  browser calculator (its WASM `Runtime.eval`, `evalDerived` and
  `checkInvariants`). Every operation, rounding step, Tax Table row and
  threshold comparison works on exact rationals.
- How a float that reaches the graph is read: as its shortest round-trip
  decimal, by one canonical Rust conversion. `0.1` means 1/10, and `15049.99`
  means 1504999/100, not the binary fraction nearest to it.
- The derived result fields: `total_tax`, `federal_income_tax` (total federal
  tax less Schedule SE tax, NIIT and Additional Medicare Tax), the effective
  tax rates (tax / taxable income x 100, browser: tax / AGI x 100) and the
  bracket percents are computed on the exact values and converted once, on
  the scalar, batch and browser paths alike.
- The one arithmetic step the Python preparation performs on amounts, the AMT
  difference `federal_itemized.regular_tax - federal_itemized.amt`: the exact
  engine subtracts the two canonical decimals in Rust (`0.3 - 0.1` is `0.2`),
  whatever Python's `decimal` context. Copies, the qualified-into-ordinary
  dividend lift (a maximum) and selections are exact as they are.
- The whole-dollar amounts the state assumptions disclose (for example the
  Illinois and California net-of-entered readings): they are the engine's
  own reading of the input, rounded half up exactly.
- Python `marginal_rate`, `marginal_rates` and `GraphBackend.gradient(s)`
  use one exact directional calculation per input, summing the requested
  outputs before conversion. [Planning conventions](api-reference.md#marginal-rates-for-every-input)
  determine the slope through rounding, tax tables and jumps.
- `solve_for_income` and `GraphBackend.solve` on a natural amount axis
  (since yxun.6 PR4; see "Exact public solve" below): each candidate is
  prepared from the return's natural inputs and evaluated exactly, the
  residual against the target's shortest round-trip decimal is exact, and an
  input is accepted when that residual is within `tenforty.SOLVE_TOLERANCE`,
  inclusively. The accepted input is replayed through public evaluation.
- Declared Require invariants checked before a return is computed, and the
  browser runtime's state after a `solve`: on success both engines hold the
  solved input, on failure both keep the input as set.

Not yet exact:

- The returned numbers: each is the nearest binary64 float to its exact
  value (ties to even). The exact rational itself is not offered yet (PR5).
- Inputs before they reach the graph: each passes the input model and the
  setters as a Python or JavaScript float, so an `int` above 2**53 is already
  rounded (tenforty-yxun.10), and state facts arrive as floats. Decimal, text
  and fraction inputs are PR5.
- The browser calculator's slope plots use the float engine.
- The browser's `solve`, which stays on the float solver for this release.
- `solve_for_income` / `GraphBackend.solve` when the axis is a line alias or
  raw graph node, or when the state has no manifest declaration (reachable
  only with `allow_unvalidated`). These keep the float solver.
- The raw float `tenforty.graphlib.Runtime` and `Graph`, kept for gradients,
  solves and arbitrary graphs.
- The OTS backend, which is OpenTaxSolver's C code working in C doubles; it is
  not ours to change.

Resource limits: every exact evaluation runs under the runtime's size and work
limits. A scalar call gets a fresh work budget for each `eval` and each
`eval_derived`; a batch row gets one budget for all its line outputs and a
second, fresh one for its derived values. No
return in the 625,616-return comparison came near a limit (values at most 32
bits wide, at most about 0.3 million work units against 4.3 billion), but no
worst-case bound over all inputs is established.

## Private exact solver

The private solver works on a prepared exact graph snapshot. It is available
to crate tests and the opt-in source oracle, and the default Python extension
carries it with the exact runtime and structured errors, reachable only
through the private `_qa_*` test seams. The QA WASM overlay uses it for
measurements. The public Python solve drives it through the same transport
(see "Exact public solve"); the WASM and raw Rust solver entry points keep
their float policy, and their Python failures raise `GraphSolverError` or the
matching structured graph error.

A trial's finite binary64 candidate passes through the same canonical
shortest-decimal conversion used by the exact point evaluator. A trial writes
that rational to every axis in its group. Axes must be distinct input nodes.
The solver sums requested outputs in order, subtracts the exact target, and
uses exact residual comparisons for acceptance and bracketing. Targets and
tolerances may be exact ratios or canonicalized binary64 values. Private
tests exercise both strict and inclusive tolerance boundaries. Choosing a
public boundary, including zero tolerance, remains a compatibility decision.

Newton uses an exact planning tangent summed across the requested outputs.
Only candidate proposals use floating-point arithmetic. An unresolved
planning proof or unusable proposal may lead to bounded bisection. A
demanded domain error or resource refusal aborts. Repeated candidate bits
or a repeated canonical coordinate are progress failures. The two signed
zeros share the coordinate 0/1. When two evaluated candidates have opposing
exact residual signs and no representable candidate lies between them,
bracket exhaustion returns both endpoint observations. This is evidence
about the searched interval. Other roots can exist outside it.

Every success re-converts the original candidate bits and re-evaluates on
a fresh traversal over the same immutable snapshot. It returns the original
bits and the replayed exact residual, including the original sign bit for an
accepted negative zero. Future natural-return adapters also need replay
through natural-input preparation, which may change dependent carriers such
as Schedule SE wages. The private snapshot test does not establish that
public replay contract.

The solve owns one cumulative work meter capped by the exact runtime's
evaluation allowance. It charges solver input normalization, trial snapshot
copies and writes, value traversal, directional queries and probes, exact
arithmetic and comparisons, proposal conversion, and replay. Resource
limits for arithmetic widths and traversal depth still apply. Trial limits
are cumulative across proposal modes. Mandatory replay has its own count
and consumes work from the same allowance. An already accepted trial can
still fail if there is insufficient work to replay it.

Run the opt-in source oracle with
`TENFORTY_RUN_EXACT_SOLVER_ORACLE=1 uv run pytest tests/exact_solver_oracle_test.py`.

### Natural-input bisection pilot

A crate-test-only pilot serves verified, pre-resolved mappings with five
distinct plain graph inputs. The natural axis can be W-2 wages,
self-employment income, qualified dividends, or ordinary dividends. The
fifth input holds prepared Schedule SE wages. Fixed raw sources retain
exact-ratio text or binary64 bits and suppliedness, including fixed v3 facts.
Callers provide the selected Require IDs and a loaded graph. This narrow
mapping applies where these two preparation rules and the declared bindings
fully describe how the candidate changes graph inputs.

Point preparation, bracket trials, and mandatory replay share the same
preparer. It derives Schedule SE wages anew from nonzero self-employment
income and W-2 wages, with the existing zero carrier for joint filers.
It lifts ordinary dividends using the original ordinary amount and the
current qualified amount. Bisection requires supplied bounds and checks
each trial's exact residual. Replay starts from the original raw row and
accepted candidate bits. It repeats preparation and point evaluation on
the same cumulative solve ledger.

The public mapping owner still supplies identity verification, the complete
natural-to-carrier map, structural and model preflight, and an admitted
return regime. The pilot has one source binding per supported natural field
and excludes Newton. A graph with additional candidate-dependent fan-out or
derived carriers requires a wider preparation contract before use.

Each trial replaces the original axis slot before scalar ingress. Its old
value remains in the frozen row as provenance and is never parsed or used as a
seed by the bounded bracket. Standalone point preparation has no overlay and
normalizes that slot normally. Fixed fields are checked on both paths.
The natural pilot accepts an exact residual when its absolute value is at
most the exact tolerance, including zero tolerance. Negative tolerance and
strict acceptance mode are refused.

### Federal row binding

The crate-test federal binder admits 2024 and 2025 resolved graphs and named
federal outputs. A checked fixture mirrors the existing Python federal
destination map. Binding resolves those destinations once and charges the
solve ledger for each route. It rejects conflicting or missing nodes and
reads only declared raw fields. The shared preparation path normalizes each
monetary source once per trial and copies the resulting exact carrier to
every destination after applying the dividend lift and SE wage rule. It
also encodes fixed counts and selectors and computes the checked difference
between regular and AMT itemized amounts. An EIC-dependent output requires
the inputs that determine the credit.

These entrypoints take already captured raw slots and a trusted graph from
the adapter boundary. Existing accepted finite-float values can be captured
before the Python dividend validator runs and transported as binary64 bits.
The test-only ratio transport also provides precision witnesses. The public dispatch remains separate from the private transport.

### Python QA transport

The default Python extension exports a private PyO3 transport,
`_qa_natural_federal` and `_qa_ms_prepared`, for scalar federal and state
point and bounded solve checks; `_qa_raise_structured` builds any
structured error record for tests. These are unsupported internal test seams.
They do not activate public exact dispatch, and their limits (four natural
axes, the declared state recipes, and prebuilt models that keep only
normalized values) are not the public exact boundary, which is still to be
designed. The Python adapter binds the
existing solve signature and preserves the supplied field set and pre-lift
ordinary dividends. It passes finite binary64 bits, current federal routes, and
the existing verified graph snapshot. A prebuilt model requires acknowledgment
that only its normalized values remain. A state row (any in-scope state, since
yxun.6 PR3) uses the shipped graph and the state's complete authenticated
Require list from the verified manifest. Its carriers come from the manifest
too, with nothing named per state: each bound fact's concept names the natural
field it reads; a field with a federal route is copied from the prepared
federal values (after the dividend lift and the Schedule SE wage derivation),
and any other field (a count, a state-only amount) carries the row's value,
each set only when nonzero or supplied, as the public path sets it. Declared
presence nodes are set with their facts. Outputs must be federal, the state
form's own, or a node of the selected no-income-tax jurisdiction's own form
that reads no input at all (its literal zero). Eligibility is a positive
declaration, not an absence: the spec's no-tax forms declare
`noIndividualIncomeTax` with the line carrying their zero, and the manifest's
inventory carries it (`no_individual_income_tax`). Rust admits a formless
jurisdiction only with that declaration, and only its declared lines; a row
with a declared form cannot claim one. State
context and fixed facts are checked even for federal outputs requested on a
state row. Each prepared point, trial and replay runs the form's declared
Require invariants and its line-conditional fact requirements (a fact the
return did not supply is required wherever its condition line reads 1, as the
public preflight decides) on a fresh snapshot. A form that declares a perturbation-ownership rule for joint returns
(Mississippi and Virginia) refuses joint solves: `planning_needs_owner` for a
covered state output and axis, otherwise the non-joint requirement, since
fixed joint facts do not identify the owner of an income change.

Python validation and bounded native request decoding precede solve work.
Exact graph load has its own limits. The solve ledger covers named lookups,
destination binding, candidate ingress, dependent carriers, point evaluation,
and fresh replay. Tests invoke the transport on the installed extension, or
on another build named by `TENFORTY_GXK_QA_LIBRARY`.

### Exact public solve

`solve_for_income` and `GraphBackend.solve` send the validated return, its
output nodes, the axis and the target to the natural row transport with a
search domain of `[0, max(2**50, value)]` and the axis's current value as the
seed.

First the starting input is checked exactly, in a native call of its own; if
it is within tolerance it is returned and the float solver never runs. Only
then is the float solver (Newton's method on float slopes) asked for a
candidate from the original request, from its usual starting guess kept
inside the search domain. Its cap is 25 Newton iterations; a stall can add up
to 25 bisection midpoints inside the float solver, so a proposal costs at
most about 50 residual evaluations plus gradients. The candidate and the
search then run in a second native call. The extra call costs 2 to 4 ms on a
solve that reaches the candidate; a solve whose start is accepted is 2 to 6
ms faster, because no proposal is made. The float
solver is an untrusted proposer: the exact check is the only authority. The
candidate is used only if it is finite and inside the search domain, and it
is accepted only through the same single-input exact trial, fresh native
replay and public replay as any other input, with its own work meter. It
never carries the float runtime's state into the exact evaluation: the exact
trial prepares the return from the original request. A candidate that is not
within tolerance, or at which the return would be refused (a failed form
invariant, a missing required fact), is dropped. A replay mismatch on an
accepted candidate is raised, as for any accepted input. Only the float
solver's documented search failures (no progress, its iteration cap) or a
non-finite result mean there is no candidate; any other error from it
propagates.

Otherwise the search below runs from the original seed, with a fresh work
meter holding the request's full allowance and its full trial budget, and
its result, or its error with its evidence, is returned. A failed search's
details carry `proposal`: `not_converged`, `out_of_domain`, `not_accepted`,
or `unavailable` (the float graph has no node for that input). That detail
records how the candidate ended; it is no claim about the target. Each
native reply's `trials` counts the attempts in that call: the seed call's
reply counts the start, and the second call's counts the candidate and the
search. Its `work` is the selected attempt's alone; each attempt has its own
meter. To count a whole solve, add the two replies' trials.

How often the candidate is the answer depends on the input. On 60 round
trips per input (2025 Single; federal, CA, NY, PA; targets observed at
$9,000 to $400,000; starts at $0, $60,000 and $250,000; dividend, gain and
interest rows with $40,000 of wages), at the cap of 25:

| input | candidate accepted | reached the search | median | p90 | worst | failing solve median / worst |
|---|---:|---:|---:|---:|---:|---:|
| `w2_income` | 57 | 3 | 50 ms | 112 ms | 120 ms | 270 / 442 ms |
| `self_employment_income` | 38 | 22 | 167 ms | 369 ms | 465 ms | 184 / 517 ms |
| `qualified_dividends` | 37 | 23 | 136 ms | 338 ms | 441 ms | 182 / 478 ms |
| `long_term_capital_gains` | 49 | 11 | 88 ms | 342 ms | 429 ms | 134 / 485 ms |
| `taxable_interest` | 60 | 0 | 55 ms | 121 ms | 126 ms | 126 / 444 ms |

On qualified dividends many candidates converge and are refused: the float
solver holds derived inputs fixed (here ordinary dividends, which the exact
preparation lifts to match qualified dividends on every candidate), so it
solves a slightly different function.

Which of several acceptable inputs is returned is not promised: on a stepped
or non-monotone output the candidate and the search can find different ones,
and floating-point results can differ between platforms, so the same call
need not return the same input everywhere. Every returned input meets the
exact tolerance and has been replayed.

The search probes the seed, then outward at distances 1, 2, 4, ...
dollars on both sides, clamped to the domain, the side the seed's residual
points to first. A step below the seed's float spacing moves nothing and does
not close a side; only the domain edge does. Two consecutive probes on one
side with opposite residual signs are bisected to an accepted input or to two
adjacent floats (`bracket_exhausted`, with both endpoints). Running out of
domain on both sides is `no_bracket`. Neither failure claims more than its
probes show: a target met only on a plateau the output touches from one side
is found only if a probe lands on it.

The target is in the requested output's public units. A public field is a
fixed multiple of a sum of graph lines: `total_tax` is federal plus state
total tax, and `federal_tax_bracket` and `state_tax_bracket` are their rate
lines times 100, as `evaluate_return` reports them. The solver works on the
line sum against the target divided by that multiple, with the tolerance
divided by it too, so acceptance is still exact in the field's units. A field
that is not such a multiple (the effective tax rates, a ratio, and
`federal_income_tax`, whose lines have different signs) is refused with
`GraphInputError` code `invalid_config`. Every other public field is its
line.

The tolerance bounds the exact output. The float the result reports is the
nearest float to it, and the target's float is the nearest to its decimal, so
at large magnitudes the two floats can differ by more than the tolerance: with
$30,000,000,000.05 of wages, an exact residual of exactly -1/1,000,000 shows
as a float difference of 1.9e-6.

An accepted input passes the solver's own fresh replay, then a public one:
the return is rebuilt with the solved input (the same validation and state
facts as the caller's) and evaluated with `GraphBackend.evaluate`, and the
requested field is read from that result (a raw node or line, which has no
field, is summed exactly from the exact evaluator and rounded once). That
float must equal the nearest float to the exact output the solver accepted,
or the solve raises `replay_mismatch` at stage `replay`.

Cost: the shipped graph and its manifest are loaded once per process (the
transport checks the request's graph is byte-for-byte the compiled-in one; any
other graph is loaded per call), so a solve's time is its trials. A solve
from $50,000 to a target near $123,000 of wages takes 67 trials: about 34
outward probes and about 33 bisection steps to bring an unrounded output
within the tolerance. Each trial prepares the return and evaluates it exactly,
about 1.7 ms federal and 2.5 ms with a state on the development machine, so a
solve takes roughly 0.1 to 0.2 s, against about 6 to 120 ms for the float
solver. That is the price of exact arithmetic and bisection, not setup.

Why it is slower than the float solver it replaces: that solver ran Newton's
method on float slopes, a handful of steps at about 0.1 ms per evaluation.
On stepped totals (Tax Table rows, whole-dollar state rounding) Newton cycled
across a step or stopped, and could report an input whose output was not the
target. The exact solve instead brackets by doubling outward (about 34
evaluations) and bisects to within the tolerance (about 33 more), and each of
its roughly 67 evaluations prepares the whole return and evaluates it in exact
rational arithmetic from scratch. Fewer evaluations (a float hint,
secant-style closing) are planned in a follow-up.

The float solver serves exactly the stated exceptions (a line alias or raw
node as the axis, an undeclared state); every other solve is exact or
refused, typed.

The tolerance, `tenforty.SOLVE_TOLERANCE`, is one millionth of a dollar
(`Fraction(1, 1_000_000)`), exact and inclusive. The float solver before it
compared strictly.

Joint returns in a state whose form declares an ownership rule (MS, VA): a
state-dependent output along an owned axis raises `planning_needs_owner`, as
the rule says. A federal-only output goes on the exact path, and the form's
Require invariants decide every candidate and the replay. VA's hold, so it
solves. MS's two joint AGI facts are held fixed while income moves; if the
solve reaches a candidate income at which they no longer satisfy
Mississippi's consistency rule, that return would be refused, so the solve
raises `UnsupportedInputError` `invariant_failed`
(`ms_agi_fact_consistency`) and returns no income, saying to solve
federal-only outputs with `state=None`. A nearby income that still satisfies
the rule can be returned. Wrong facts at the starting income are reported before the
ownership refusal. Any dollar field can be the axis, a count
cannot (`invalid_axis`). State-only dollar inputs (`dependent_exemptions`,
`state_adjustment`) are overlaid on the state fact the form binds them to;
where the form binds none, the solve raises `invalid_axis`. Any raw amount
field can be the axis. `w2_income`, `self_employment_income`
and the two dividend fields have preparation of their own (the SE wage
carrier and the dividend lift, re-derived on every candidate); the others are
plain carriers that are fanned out like a supplied value. On a 2024–2025
joint return split by spouse, `filer_self_employment_income`,
`spouse_self_employment_income`, `filer_social_security_wages` and
`spouse_social_security_wages` are axes, and each candidate re-derives the
household business income as the pair's sum; `self_employment_income` is
then not an axis (`invalid_axis`), nor are the per-spouse inputs on a return
without the split. Prepared itemized
carriers stay fixed. A candidate the public path would refuse (a
line-conditional fact it needs, a declared invariant) raises that refusal.

### When the output steps over the target

A stepped output (Tax Table rows, whole-dollar state rounding) can jump over
a target: with 2025 Single wages, total tax is $14,995 just below $107,050 of
wages and $15,006 from it, so no wage gives $15,000. The search then ends at
two adjacent floats, one on each side, and by default raises
`bracket_exhausted`, naming both inputs and their outputs in dollars.

`on_step="closer"` asks for one of them instead. The solve returns a
`tenforty.SolveResult`:

| field | meaning |
|---|---|
| `value` | the input |
| `output_value` | the requested output at `value`, from public evaluation |
| `target` | the target as given |
| `residual` | `output_value` minus `target`: the nearest float to the exact difference |
| `hit` | True when the exact output is within `SOLVE_TOLERANCE` of the target |
| `step` | None on a hit; otherwise both ends, `((input, output), (input, output))`, lower input first |

The output figures (`output_value`, `target` and the outputs in `step`) are
floats: nearest to the exact values, and at very large magnitudes two
different exact outputs and the target can share one float (about 9e17 of
total tax, where a few dollars are below the float spacing). `residual` is
the nearest float to the exact difference, so it stays true there, and
`hit` is decided exactly. The exact outputs of a step are in the
`bracket_exhausted` error's `details["endpoints"]` (with
`on_step="raise"`); `details["neighbours"]` holds the same float views as
`step`.

The rules:

- Only `bracket_exhausted` changes. A hit is returned with `hit=True` and
  `step=None`; `no_bracket`, `iteration_limit`, `replay_mismatch` and every
  refusal still raise. A plateau that never reaches the target is not a
  step, and there is no closer value to give.
- Of the two adjacent inputs, the one whose exact output is closer to the
  target is returned, compared exactly. On a tie, the lower input wins: it
  does not depend on which way the output moves, and it is the input the
  bisection holds as its lower end.
- The search does not replay the ends of an exhausted bracket, so the chosen
  end gets its own fresh native trial and replay: one exact evaluation of
  that input, prepared from the request as any trial is, at zero tolerance
  against the output the search recorded. It must give that output exactly
  (not the target), or the solve raises `replay_mismatch`; a refusal at that
  input (a failed invariant, a missing fact) raises as in the search. Then
  it is replayed through public evaluation like an accepted input:
  `output_value` is that replay, and it must equal the nearest float to the
  exact output or the solve raises `replay_mismatch`.
- It is the closer end of the step this solve found, not a proven nearest
  reachable value. On an output that is nondecreasing in the input and
  passes the target once it is the only step over that target, but the
  solve does not check that. Another input elsewhere, on another step or a
  non-monotone stretch, can come closer.
- The returned input is a float as the bisection left it, often one unit
  in the last place below a row edge (107,049.99999999999), not a rounded
  amount. Its output is the exact evaluation of that float.
- The float solver (a line alias or graph node as the input, a state outside
  graph scope) has no step to report and refuses `on_step="closer"` with
  `invalid_config`.

Why a record and not a float: the closer input does not hit the target, and
a bare float would look like an answer that does. The record is opt-in, so a
caller who passes `on_step="closer"` gets the miss in the same object as the
value, every time, hit or not, and existing callers keep a float. A float
subclass carrying the miss would lose it on the first arithmetic, and a
warning can be filtered away unseen.

### The earned income credit on Ohio and Virginia solves

Ohio and Virginia read the federal earned income credit only for an optional
state credit, and evaluation counts an undetermined credit as 0, reporting it
where it can matter. A solve of an output that reads the credit only through
those state lines does not require `eitc_eligible`. It searches with the
credit counted as 0, which is exactly the graph's input for a filer who
cannot claim it, and then checks the inputs it would give the caller: the
returned input, or both inputs of a reported step. At each, the requested
output must be exactly the same, compared as exact rationals from fresh
native evaluations, not as floats, for every value of the facts (not
eligible, which is the searched value, and eligible with 0, 1, 2 and 3
qualifying children; the credit counts at most 3). A float comparison is
not enough: at very large totals a $30 state credit is below the float
spacing. Where it is not the same, the solve raises `UnsupportedInputError`
(`required_fact`) naming the input and output, with `identifier` the
missing fact (`num_eitc_children` when `eitc_eligible=True` is already
given). Probes on the way may have counted the credit as 0 where it
could apply; that changes only which input is found, and a `no_bracket` or
`iteration_limit` message says so. An output that reads the federal credit
itself (`federal_earned_income_credit`), a Missouri return, and every
derivative still refuse an undetermined credit up front.

### Private natural directions

The crate-test composition prepares a signed direction in wages,
self-employment profit, ordinary dividends or qualified dividends from a
frozen natural row. It retains the checked point snapshot and separately
certifies the exact affine right-side value and presence of each changed
carrier. The same meter covers natural preparation, point Require, the
local-constancy proof and the composed directional traversal. A Require
operand is proved constant when no source in its dependency closure carries
a side certificate; changed or unproven active Require dependencies refuse.
Joint rows of a form that declares perturbation ownership still check the
point and require independently established ownership to vary income.

For example, take fixed wages of 10 and exactly zero self-employment profit.
The non-joint SE wage carrier is 0 at the point. With a positive profit
perturbation it is 10 throughout the right side, so its right limit is 10
and its right-side slope is 0. An output summing profit and the wage carrier
has point 0, right limit 10 and a right-side slope of 1. The tests check the
three values separately. The jump precludes a finite directional derivative
at the original point. A future public derivative projection needs a
continuity check or a typed refusal before exposing this case.
