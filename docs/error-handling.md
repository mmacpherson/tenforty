# Error Handling

Run `tf.check(**inputs)` to collect problems before estimating. For each
problem, read `code`, `input`, `message` and `how_to_fix`. Check again after
answering questions because a new answer may reveal another requirement.
When `ok` is true, review `assumptions` before using the estimate.

A return error’s `next_call` gives a guide call you can run with
`import tenforty as tf`. If the year or state is unavailable, it points
to the coverage list. Python’s ordinary error messages include this call.
Pydantic validation errors keep their original type and structured errors.
Their `str(error)` omits the call. Python 3.11 and later show it in a
traceback note. On every supported version, use `error.next_call` or
the problem’s `how_to_fix` in the check result.

`tenforty` separates two kinds of error, and `on_error` governs only the
second:

- A **request no backend can serve** — an unsupported year, state or input for
  the selected backend, an unknown backend or `on_error` value, or a backend
  that is not installed — raises before anything is evaluated, under every
  `on_error` policy. In `evaluate_returns` the whole batch is checked first, so
  it fails before any row runs.
- A **computation that fails** — an engine exception, a non-zero OTS exit, or a
  required OTS subordinate form (Schedule SE, Forms 8812, 8959, 8960, 8995,
  6781) that fails — is handled by `on_error`.


## Locating a 2026 batch error

If you supply a positive gross IRA distribution or pension without its
taxable amount, 2025 raises a Pydantic `ValidationError`. For 2026 catch
`UnsupportedReturnError` with code `federal_missing_fact`. Its `identifier`
names `taxable_ira_distributions` or `taxable_pensions`. The same distinction
applies when the gross amount is missing for a positive taxable amount.

In a 2026 batch, read `error.details["row_index"]` for the zero-based
position in zip or expanded cross order. A negative wage still raises
`ValidationError`, with the first Pydantic error type in `error.code`.
In both scalar and batch calls a genuine fraction of a cent raises `ValueError` with code `invalid_input`.
Float arithmetic within two binary steps of a cent (at most $0.00000001)
is accepted at that cent. A state routing error such as
`state_year_unavailable` stops the batch separately. For federal estimate
refusals, `error.details["refusals"]` lists all refusing positions.

## Failures and `on_error`

| Mode | A failed computation |
|------|----------------------|
| `"raise"` (default) | Raises the engine's own exception (`OTSError` for a non-zero OTS exit) |
| `"warn"` | Logs the failure with its year, state and filing status, emits a `RuntimeWarning`, and returns a **failed return** |
| `"ignore"` | Returns a **failed return** silently |

A **failed return** has NaN in every numeric field and `assumptions` of `None`
(null in a frame): `InterpretedTaxReturn.failed()`.
NaN means "this return failed". (A rate field that is `None`, null in a frame,
is a different thing: the rate is not defined for a successful return.) It is
never a $0 that could pass for a real
return, and it propagates through sums, so check for it before aggregating:

```python
import math

from tenforty import evaluate_return, evaluate_returns
import polars as pl

result = evaluate_return(w2_income=50000, on_error="ignore")
if math.isnan(result.total_tax):
    ...  # the computation failed

df = evaluate_returns(w2_income=[50000, 80000], on_error="warn")
failed = df.filter(pl.col("total_tax").is_nan())
succeeded = df.filter(~pl.col("total_tax").is_nan())
```

`evaluate_returns` keeps one row per requested return, in the requested order,
with its inputs echoed; only a failed row's numeric output columns are NaN, and
its `assumptions` is null. When a
graph batch fails under `"warn"` or `"ignore"`, its rows are re-evaluated one by
one, so one failing return does not fail its neighbours.

OTS output written after a non-zero exit is not used, and a required
subordinate form that fails is never skipped: either would produce a wrong
number that looks like a result.

`"warn"` and `"ignore"` are for batch work where you want the remaining returns
even when some fail. Use `"raise"` (the default) to stop at the first failure.

## Choosing a backend

The default is `"auto"`, on every install. The choices mean:

| `backend` | 2018-2023 | 2024-2025 |
|-----------|-----------|-----------|
| `"ots"` | OTS | raises `UnsupportedReturnError` with code `"graph_only_year"` ([details](backends.md#tax-years-2024-and-later-are-graph-only)) |
| `"graph"` | raises `UnsupportedReturnError` | graph for federal-only returns and states in graph scope; another state raises `UnsupportedReturnError` unless `allow_unvalidated=True` |
| `"auto"` (default) | OTS | graph for federal-only returns and states in graph scope; another state raises `UnsupportedReturnError` |

`"auto"` picks the backend per return: graph for a 2024 or 2025 return that
is federal-only or whose state is in graph scope (below), OTS for 2018–2023.
[Migrating to the graph default](./migrating-to-graph-default.md) lists where
the graph's 2024 and 2025 figures differ from OTS's.

An explicit `"ots"` or `"graph"` is never reinterpreted: it is honoured or
refused before evaluation. `"auto"` splits a mixed-year batch by year and
keeps the row order. `tenforty.backends.get_backend(backend, year, state)`
applies the same selection.

### Graph state scope under `"auto"`

`"auto"` sends a state return to graph only when that state and year are in
**graph scope**: its known graph-side defects are closed and official-value
fixtures support it. For 2024 and 2025 that is currently:

- Arizona, California, Illinois, Indiana, Maine, Massachusetts, Michigan,
  Mississippi, New Jersey, New York, North Carolina, Ohio, Oregon, Pennsylvania
  and Virginia, both years;
- the states without an income tax: Alaska, Florida, Nevada, South Dakota,
  Tennessee, Texas, Washington and Wyoming.

A federal-only return (`state=None`) is always in scope.

For any other state, `"auto"` raises `UnsupportedReturnError`, since the graph
backend is the only engine for 2024 and later. The message names the reason,
and `backend="graph"` with `allow_unvalidated=True` as the way to compute the
return anyway: the open defect
(a `tenforty-...` issue), `evidence: tenforty-b72.12` (no official-value
fixtures yet), or a `policy: ...` decision.

Graph Ohio Married/Joint returns require the explicit `state_facts`
joint-credit fact, which has no default, and Ohio returns with rental income
require `state_facts.OH(other_business_income=...)`.

Virginia is in scope, and its graph Married/Joint return requires
`state_facts.VA(spouse_virginia_adjusted_gross_income=...)` for the Spouse Tax
Adjustment (Form 760 line 17), which has no default; explicit `0` is a
one-earner couple. Under `"auto"` a Virginia joint return without it raises
`UnsupportedInputError`.

Maryland is outside auto scope: its local income tax is not a public input
(`tenforty-scvq`), and for 2025 Form 502CG is also pending (`tenforty-jusn`). When a [prepared state itemized amount](state-facts.md#prepared-state-itemized-deductions)
is required, omission raises `UnsupportedInputError`. An NC
married-filing-separately graph return without
`state_facts.NC(spouse_claims_itemized_deductions=...)` raises
`UnsupportedInputError` naming it (`tenforty-nbkr`).

Retirement income (2024-2025) has these refusals:

- Input model (`ValueError`, before any backend): a positive
  `ira_distributions` or `pensions` without its taxable amount ("taxable_pensions
  is required when pensions is positive (pensions=1000.0): tenforty does not
  assume a distribution is fully taxable. ..."), a taxable amount without its
  gross ("taxable_ira_distributions=5.0 has no ira_distributions: ..."), a
  taxable amount above its gross ("taxable_pensions=2000.0 exceeds
  pensions=1000.0: ..."), a negative amount, and `lived_with_spouse` on any
  status but Married/Sep ("lived_with_spouse applies only to Married/Sep;
  filing status 'Single' does not use it.").
- `UnsupportedInputError` with code `required_fact` and identifier
  `lived_with_spouse`: a Married/Sep return with `social_security_benefits`
  and no `lived_with_spouse`; and a Married/Sep return with
  `filer_65_or_older`, no `lived_with_spouse`, and a positive credit for the
  elderly if the filer lived apart all year (the only case where the fact
  changes the figures). `marginal_rate` and `marginal_rates` ask on the same
  return when Schedule R line 20 is positive, since the credit's slope then
  depends on the fact even where the tax limit makes the credit 0. In a
  batch the message starts `Row N: ` and `details["row_index"]` is the
  row's position in the request.
- `UnsupportedInputError`: OTS 2018-2023 with a positive retirement or
  unemployment input; OTS 2024-2025 with Social Security on a Married/Sep
  return that lived with the spouse (OTS has no input for the $0 base
  amount); a New Jersey return with a positive taxable IRA or pension amount
  and a Mississippi return with unemployment compensation (their returns
  would leave the income out); and a Virginia return giving Social Security
  both as `social_security_benefits` and as
  `state_facts.VA(taxable_social_security=...)`.

`backend="graph"` applies scope too. A state outside graph scope raises
`UnsupportedReturnError` before computing, naming the same reasons, unless the
caller passes `allow_unvalidated=True`; then the graph computes it. Pass it
only when you accept that the graph is not yet validated for that state: its
figure may be wrong. The rule covers every way in:
`evaluate_return`, `evaluate_returns` (one such row refuses the whole batch
before any row runs), `marginal_rate`, `marginal_rates`, `solve_for_income` and
`get_backend`. `allow_unvalidated` has no effect on `"ots"` or `"auto"`.

`tenforty.graph_scope.graph_state_in_scope(state, year)` and
`exclusion_reasons(state, year)` report the same decision.

## Exception Types

### `UnsupportedReturnError`

A `ValueError` raised before evaluation when the selected backend cannot
compute the requested return: for example `backend="graph"` for 2023, a
state the backend has no return for, or `backend="graph"` for a state outside
graph scope without `allow_unvalidated=True`. The message names what is
supported and which backend to use instead.

`backend="ots"` for 2024 or later raises it with `code == "graph_only_year"`
and `details["tax_year"]` set to the requested year, on every public entry point and
whatever `on_error` says: from 2024 the graph backend is the only engine
tenforty runs. For 2026 batches, `details["row_index"]` gives the zero-based position of the first affected row. [Tax years 2024 and later are graph-only](backends.md#tax-years-2024-and-later-are-graph-only)
has the message and the remedy.

`UnsupportedInputError` is the subclass raised when a backend does not compute
a nonzero input it was given: for example `dependent_exemptions`, which OTS
maps for no return and the graph maps only for some states, or
`incentive_stock_option_gains` on 2018 and 2019 OTS returns, whose programs
never use it. OTS also refuses `self_employment_income` and `rental_income` on
2018 returns and `state_adjustment` on CA 2018 and 2019 returns, which tenforty
maps to lines those years' OTS templates do not have. Since 2025.14 OTS also refuses a nonzero state input its map does not deliver to
the state program (for example capital gains on MA_1, NJ_1040 and PA_40); the
list is in
[Migrating between backends](./migrating-to-graph-default.md#ots-refuses-state-inputs-its-maps-do-not-deliver).
A positive `collectibles_gain` or `unrecaptured_section_1250_gain` raises it
with code `ots_special_rate_gain` on every OTS return (the message names the
year and the OTS defect), and with code `special_rate_gain_with_loss` on any
backend when `short_term_capital_gains` is negative, since the worksheets that
net a short-term loss against those gains are not modeled.
It is raised under every `on_error` policy, before any return in
a batch is computed. It is also a `NotImplementedError`, which is what that
refusal raised before.

A joint return whose self-employment income is split by spouse
(`filer_self_employment_income` and `spouse_self_employment_income`) raises
`UnsupportedInputError` in three places:

- OTS figures one Schedule SE, so it refuses the four per-spouse inputs for
  every year (`details["engine"]` is `"ots"`).
- With nonzero `w2_income`, each spouse's covered wages are required: code
  `required_fact`, `identifier` the first of `filer_social_security_wages`
  and `spouse_social_security_wages` that is missing.
- With a business for each spouse and taxable income before the qualified
  business income deduction over the Form 8995 limit ($383,900 for 2024,
  $394,600 for 2025), code `unsupported_input`, `identifier`
  `federal.form_8995a.two_businesses`. In `evaluate_returns` the message
  starts with the row and `details["row_index"]` names it. A rate or solve at
  such a return is refused the same way.

A rate or solve along `self_employment_income` on a split return, or along a
per-spouse input on a return without the split, raises it with code
`invalid_axis`.

### `BackendUnavailableError`

Raised when the selected backend's compiled extension is not installed. It is
an `ImportError`, and also a `RuntimeError` for callers that caught the earlier
`RuntimeError("Graph backend is not available")`.

The OTS-only package (`TENFORTY_WITHOUT_GRAPH=1`) has no graph backend, so it
raises this for `backend="graph"` and for any 2024 or 2025 return that
`"auto"` routes to graph, including a 2024 or 2025 return that names no
backend; it never falls back to OTS. That package computes 2018–2023 only.

A graph-only install (`TENFORTY_GRAPH_ONLY=1`, and every Windows build) has no
OTS extension. Supported 2024–2025 federal-only and in-scope state returns
compute on graph, by default as on every install. A valid request routed
to OTS raises `BackendUnavailableError`: a 2018–2023 return, under the
default or an explicit `backend="ots"`, or `core.evaluate_form` for those
years.
Unsupported or known-defective routes retain their `UnsupportedReturnError`,
and unsupported inputs retain their input errors; those checks can precede
availability. `on_error` does not suppress these preflight refusals.

The availability message names the returns and, where graph covers them, the
explicit graph remedy. Neither install type retries a failed computation on
another backend. A batch needing unavailable OTS is refused before any row runs.

Both are raised before any return is computed, under every `on_error` policy:
a missing backend describes the install, not a failed computation.


### `OTSError`

Raised when the OTS engine returns a non-zero exit code. This typically
indicates a problem with the input data that OTS couldn't process.

```python
from tenforty import OTSError, evaluate_return

try:
    result = evaluate_return(year=2023, w2_income=50000, backend="ots")
except OTSError as e:
    print(f"Exit code: {e.exit_code}")
    print(f"Year: {e.year}")
    print(f"Form: {e.form}")
```

Attributes:
- `exit_code`: The non-zero exit code returned by OTS
- `year`: The tax year being processed
- `form`: The OTS form ID (e.g., `"US_1040"`)

### `OTSInputError`

A `ValueError` raised by the raw `tenforty.core.evaluate_form` before any native
call, when a federal or state form value is one OTS cannot read. OTS's input
parser calls `exit(1)` on such a value, which would end the Python process
whatever `on_error` says, so the value is checked first: the key must be a line
of the form's OTS template, an amount line takes finite ASCII numbers (grouped
thousands such as `1,000` are fine), a yes/no line Y/N (yes/no, true/false,
1/0, any case; written to OTS as `Y` or `N`, which every year's reader
accepts), and a text line one line of text of at most 500 UTF-8 bytes, with no
control characters. A line whose OTS reader tenforty does not identify, such as
Schedule D's `D6` or its capital-gain entries, accepts only its template
default; `Status` takes the filing-status names `Single`, `Married/Joint`,
`Married/Sep`, `Head_of_House` and `Widow(er)`. Any line accepts its exact
template default. An accepted number is written to OTS in a canonical
fixed-point spelling with a leading digit and no exponent (`-.5` becomes
`-0.5`), the same value in a form every OTS number reader accepts.

```python
from tenforty import OTSInputError
from tenforty.core import evaluate_form

try:
    evaluate_form(2023, federal_form_values={"L1a": "not-a-number"})
except OTSInputError as e:
    print(e.year, e.form_id, e.key)  # 2023 US_1040 L1a
```

### `OTSParseError`

Raised when OTS output cannot be parsed. This usually indicates an unexpected
output format from OTS.

```python
from tenforty import OTSParseError, evaluate_return

try:
    result = evaluate_return(year=2023, w2_income=50000, backend="ots")
except OTSParseError as e:
    print(f"Message: {e}")
    if e.raw_output:
        print(f"Raw output: {e.raw_output}")
```

Attributes:
- `raw_output`: The raw OTS output that couldn't be parsed (if available)

The error message is accessible via `str(e)` (inherited from `Exception`).

### `GraphSolverError`

Raised by `solve_for_income` and `GraphBackend.solve` when the graph solver
does not reach the target, and by the raw `Runtime.solve`, `solve_multi` and
`solve_multi_output`. It is a `ValueError`, one of the `GraphRuntimeError`
classes in `tenforty.errors`, and carries `code` and `stage`.

The exact solve (`solve_for_income` and `GraphBackend.solve` on a natural
amount axis; see [the exact solver doc](exact-solver-runtime.md#exact-public-solve)),
at stage `"solve"`:

- `no_bracket`: the outward probes from the input's value found no input on
  the other side of the target, within the search domain (in `details`).
- `bracket_exhausted`: two adjacent float inputs straddle the target and
  neither is within `tenforty.SOLVE_TOLERANCE` of it. The two are adjacent
  floats; the message names the step by the one with the shorter decimal
  (the round figure) and the other as just below or just above it, with the
  output at each, and says how to get the closer one. The outputs, the
  target and the miss are written from their exact values, to the cent (or
  with "about" where an exact value has finer digits), so values a cent or
  more apart stay distinct where their nearest floats coincide; values less
  than a cent apart can share one "about" figure:

  ```
  total_tax steps from 14,995.00 to 15,006.00 at w2_income 107,050.00 (just
  below it: 14,995.00; at it: 15,006.00), skipping the target 15,000.00. Pass
  on_step="closer" to get the closer side (here just below 107,050.00, 5.00
  under the target). This is local evidence: another w2_income elsewhere may
  come closer.
  ```

  `details["neighbours"]` holds the same two as numbers,
  `[{"input", "output"}, ...]`, lower input first, with `details["target"]`
  and `details["output"]`. Like every number in error details, each is a
  float up to 2**53 - 1 in magnitude and beyond that its shortest decimal
  string (`repr`), so the details stay exact JSON.
  `details["endpoints"]` keeps the exact record:
  each one's `bits` (the float, as 16 hex digits), exact `coordinate` and
  exact `residual` (output minus target), as `{"n", "d"}` integer text.
  A target between two Tax Table rows ends this way. Pass
  `on_step="closer"` to receive the closer input instead (see below).
- `iteration_limit`: the solver used its trial budget.

and at stage `"replay"`, `replay_mismatch`: the public evaluation of the
solved return did not reproduce the exact output the solver accepted, or,
with `on_step="closer"`, a fresh exact evaluation of the chosen input did
not reproduce the output the search recorded for it.

Before searching, the exact solve raises `GraphInputError` with code
`invalid_config` for an output that is not a fixed multiple of a sum of lines
(the effective tax rates, `federal_income_tax`), and with code `invalid_axis`
for an input the return has no line for, or a count. On every path the solve
raises `GraphInputError` with code `nonfinite_input` for an infinite or NaN
`target_tax`, `unknown_output` for an `output` that names no result field or
graph line of this return (a state field without a state, or one the state
does not report; the message lists the accepted fields), `unknown_input` for a
`for_input` that is no field of the return and no graph input line,
`discrete_axis` for a yes/no or count input, and `invalid_axis` for a
prepared itemized amount. A state output of a jurisdiction with no income tax
is the constant zero: a target within tolerance of zero is met at the
starting input, any other raises `no_bracket`.

Each says only what the probes showed. `bracket_exhausted` is evidence about
one interval, not a claim that its endpoints are the nearest reachable values;
`no_bracket` does not show the target is unattainable (an output that touches
the target from one side, on a plateau no probe lands on, ends this way too).

With `on_step="closer"`, `solve_for_income` returns a `tenforty.SolveResult`
rather than a float, whether or not the target is hit. Where the default
would raise `bracket_exhausted`, it returns the end of that interval whose
exact output is closer to the target (the lower input on a tie), checked by
a fresh exact evaluation and a public replay, with `hit=False`, the miss
in `residual` and both
ends in `step`. It promises no more than the error does: the closer end of
the step this solve found, not the nearest reachable value. Every other
failure, `no_bracket` included, still raises. See
[the exact solver doc](exact-solver-runtime.md#when-the-output-steps-over-the-target).

On an Ohio or Virginia return without `eitc_eligible`, a solve that would
return or report an input whose output depends on the federal earned income
credit facts raises `UnsupportedInputError` (code `required_fact`,
`identifier` the missing fact, `eitc_eligible` or, when it is already True,
`num_eitc_children`), naming the input (as in the step message,
or to the cent with "about") and the output; `details["value"]` is exact. A
`no_bracket` or `iteration_limit` message there adds that the probes counted
the undetermined credit as 0.

A state fact can be required for planning only: where it cannot change tax,
evaluation takes its default and reports it, but a derivative or solve of a
figure it moves asks for it (New Jersey's 62-or-older facts and
`eligible_spouse_income` for every New Jersey output but tax; see
[docs/states/NJ.md](states/NJ.md)). A solve checks this at every input it
returns or reports: its answer on any axis, both ends of a
`bracket_exhausted` step (`details["neighbours"]`) and the `on_step="closer"`
result. It raises `UnsupportedInputError` (code `required_fact`,
`identifier` the `state_facts` path).

The float solver (raw `Runtime` solves, and `solve_for_income` on a line alias
or raw node axis, or an undeclared state),
at stage `"solve"`:

- `iteration_limit`: the solver used its iteration budget.
- `no_progress`: it stopped without reaching the target: it returned to an
  input it had tried, met a zero planning slope, or narrowed its search
  interval to adjacent floats.

Neither float code says the target is unattainable; the float solver only
reports that its search stopped.

A failure to evaluate the return while solving raises its own class instead
(`GraphDomainError`, `GraphInputError` or `GraphResourceError`). Its `stage`
is usually `"solve"`; an invariant failure keeps `"invariant"`.

### `OTSErrorPolicy` Enum

For type-safe code, you can use the `OTSErrorPolicy` enum instead of string
literals:

```python
from tenforty import evaluate_return, OTSErrorPolicy

result = evaluate_return(w2_income=50000, on_error=OTSErrorPolicy.WARN)
```

Values: `OTSErrorPolicy.RAISE`, `OTSErrorPolicy.WARN`, `OTSErrorPolicy.IGNORE`

## Handling Invalid Inputs

An unknown `on_error` value raises `ValueError`, so a typo cannot select
`"ignore"`.

At the form level, invalid year/form combinations raise `ValueError` before OTS
is invoked:

```python
from tenforty import core

# Raises ValueError: Unknown year/form combination: 1999/US_1040
core.otslib._evaluate_form(1999, "US_1040", "Title: Test")
```

Passing one of `filer_self_employment_income` and
`spouse_self_employment_income` without the other, passing them on a status
other than Married/Joint, passing either spouse's Social Security wages
without them, or passing them with a nonzero `self_employment_income`, raises
`ValueError` (a `ValidationError` from the model).

Input validation errors (invalid state, filing status, etc.) are handled by
pydantic and raise `ValidationError`:

```python
from tenforty import evaluate_return

# Raises ValidationError with helpful message about valid states
evaluate_return(state="ZZ", w2_income=50000)
```

A count of people cannot be negative: `num_dependents`, `num_ctc_dependents`
and `num_eitc_children` below 0 raise `ValidationError` on every entry point
(`evaluate_return`, `evaluate_returns`, `marginal_rate`, `marginal_rates`,
`solve_for_income`), on both backends and in every year, whatever `on_error`
says. A batch with one such row is refused whole. The state fact counts in
`tenforty.state_facts` (such as `IN(additional_exemption_children=...)` and
`NY(spouse_dependents=...)`) are refused below 0 the same way. 0 is accepted.

W-2 wages cannot be negative either: `w2_income` below 0 (W-2 box 1, Form
1040 line 1a) raises the same `ValidationError` on every entry point. 0 and
-0.0 are accepted. A loss belongs in `self_employment_income`,
`rental_income`, `schedule_1_income` or the capital gain inputs, which stay
signed. `solve_for_income` searches wages within [0, ...] as it always has:
a target only a negative wage would reach is reported as no solution
(`GraphSolverError` with code `no_bracket`, or `no_progress` on the float
solver), never as a negative wage.

```python
evaluate_return(num_dependents=-1, w2_income=50000)
# ValidationError: 1 validation error for TaxReturnInput
# num_dependents
#   Input should be greater than or equal to 0
#   [type=greater_than_equal, input_value=-1, input_type=int]
```
