# Backends: which engine computes your return

tenforty has two calculation engines, called backends:

- **OTS**, [Open Tax Solver](https://opentaxsolver.sourceforge.net/), a
  long-running open-source tax program. tenforty wraps its C++ code. It covers
  federal returns for 2018–2023 and a set of states.
- **Graph**, tenforty's own engine. Tax forms are written in a Haskell DSL
  ([`tenforty-spec/`](../tenforty-spec/)), compiled to JSON graphs, and
  evaluated by a Rust runtime exposed to Python. It is the only engine for
  2024–2026. The [2026 estimate](guides/federal-2026.md) is provisional.
  Each result lists the draft sources it uses in `assumptions`.
  Because the whole return is one differentiable graph, it can report
  planning sensitivities (`marginal_rate`, `marginal_rates`) and solve for an
  input (`solve_for_income`), which OTS can't. It is included in the
  published wheels.

The tax year picks the engine: OTS computes 2018–2023 and the graph backend
computes 2024 and later. The `backend` argument is `"auto"` (the default),
`"graph"` or `"ots"`; `"ots"` for 2024 or later is
[refused](#tax-years-2024-and-later-are-graph-only).

## Which backend computes your return

**The default is `backend="auto"`.** The tax year determines which returns
you can compute.

- **2026.** The graph estimates federal tax alone or with AK, FL, NV, SD,
  TN, TX, WA or WY. For any other state or DC, the default and
  `backend="graph"` raise `UnsupportedReturnError` with code
  `state_year_unavailable`, even with `allow_unvalidated=True`.
- **2024 and 2025.** The graph computes federal returns and states in graph
  scope. For a state outside that scope, the default raises
  `UnsupportedReturnError`. You can opt in with `backend="graph"` and
  `allow_unvalidated=True`.
- **2018–2023.** The default uses OTS. On Windows and graph-only builds,
  OTS is unavailable and the call raises `BackendUnavailableError`.

**`backend="ots"` computes on OTS** for 2018–2023: federal returns, and the
states in [States before 2024](#states-before-2024). Any other state raises
`UnsupportedReturnError` before computing. OTS also refuses what it would
compute wrongly: the
[state inputs its maps do not yet deliver](migrating-to-graph-default.md#ots-refuses-state-inputs-its-maps-do-not-deliver).
[Migrating to the graph default](migrating-to-graph-default.md) lists where the
graph's 2024 and 2025 figures differ from OTS's.

### Tax years 2024 and later are graph-only

From 2024 the graph backend is the only engine tenforty runs. An explicit
`backend="ots"` for 2024 or later raises `tenforty.UnsupportedReturnError` (a
`ValueError`) with `code == "graph_only_year"` and
`details["tax_year"]` set to the requested year, before anything is evaluated and whatever
`on_error` says. In a 2026 batch, `details["row_index"]` also gives the zero-based position of the first affected row. For a federal-only return or a state in graph scope the
message is:

> Tax year 2024 is graph-only: from 2024 the graph backend is the only engine
> tenforty runs, so backend='ots' cannot compute it. Omit backend, or pass
> backend='auto' or backend='graph'. OTS computes tax years 2018-2023. See
> docs/backends.md.

For a 2024 or 2025 state outside graph scope, the message explains how to
opt in. For 2026, choosing a different backend cannot extend state coverage.

The refusal applies on every public entry point:

- `evaluate_return`, and `evaluate_returns`, where one 2024-or-later row
  refuses the whole batch;
- `tenforty.backends.get_backend("ots", year)`. Its default year is 2024, so
  `get_backend("ots")` with no year refuses too; pass a year from 2018 to
  2023;
- `OTSBackend.evaluate`, `tenforty.core.evaluate_form` and
  `tenforty.core.evaluate_natural_input_form`, whose message says OTS cannot
  compute the year and that `tenforty.evaluate_return` computes it on the graph
  backend.

To compute a 2024 or later return, omit `backend` (or pass `"auto"` or
`"graph"`). [Migrating to the graph default](migrating-to-graph-default.md)
lists where the graph's figures differ from OTS's, including the returns for
which the graph asks for a state fact OTS assumed. California itemized
deductions are `state_facts.CA(itemized_deductions=...)`; the graph refuses a
nonzero `state_adjustment` for California with `UnsupportedInputError`.

Code that sorts refusals can test the code:

``` python
import tenforty

try:
    tenforty.evaluate_return(year=2025, w2_income=100_000, backend="ots")
except tenforty.UnsupportedReturnError as error:
    assert error.code == "graph_only_year"
    assert error.details == {"tax_year": 2025}
```

`tenforty.OTSBackendDeprecationWarning` remains importable, so a warning filter
that names it keeps working, but tenforty never emits it.

### States before 2024

Returns before 2024 are computed only on OTS, which has these states:

| Tax years | States |
|---|---|
| 2018–2022 | CA, MA, NY |
| 2023 | CA, MA, NC, NJ, NY, OH, PA, VA |

OTS also reports zero state income tax for AK, FL, NV, SD, TN, TX, WA and WY.
Any other state raises `UnsupportedReturnError`.

### State tax exclusions

For 2018–2020, the Tennessee estimate excludes the
[Hall income tax](https://www.tn.gov/revenue/tax-resources/legal-resources/archived-resources/improve-act.html)
on certain interest and dividends. Tennessee repealed it starting in 2021.

Washington has a separate excise tax on certain long-term capital gains
starting in 2022. Both backends and the browser calculator exclude it from
`state_total_tax` and `total_tax`. A Washington return with positive
`long_term_capital_gains` from 2022 onward reports
`wa.capital_gains_excise_tax_not_included`. The federal gain alone does not
establish Washington liability, which depends on state allocation,
exemptions and deductions.
[Washington Department of Revenue](https://dor.wa.gov/taxes-rates/other-taxes/capital-gains-tax)

### Graph scope

For 2024 and 2025, graph requests outside scope need `allow_unvalidated=True`.
For 2026, see the [provisional federal estimate](guides/federal-2026.md).

| Return | Default (`backend="auto"`) | `backend="graph"` |
|---|---|---|
| Tax years 2018–2023 | OTS, for the states OTS has that year; any other state raises | Raises `UnsupportedReturnError` |
| 2024–2025, federal only (`state=None`) | Graph | Graph |
| 2024–2025 in AZ, CA, IL, IN, MA, ME, MI, MS, NC, NJ, NY, OH, OR, PA or VA, or a state without an income tax (AK, FL, NV, SD, TN, TX, WA, WY) | Graph | Graph |
| 2024 in MD | Raises: the local income tax is not a public input | Raises, naming the reason, unless `allow_unvalidated=True` |
| 2025 in MD | Raises: Form 502CG is pending and the local income tax is not a public input | Raises, naming the reasons, unless `allow_unvalidated=True` |
| 2024–2025 in AL, AR, CO, CT, DC, DE, GA, HI, IA, ID, KS, KY, LA, MN, MO, MT, ND, NE, NH, NM, OK, RI, SC, UT, VT, WI or WV | Raises, naming the reasons | Raises, naming the reasons, unless `allow_unvalidated=True` |
| 2026, federal only or AK, FL, NV, SD, TN, TX, WA, WY | Provisional graph estimate | Provisional graph estimate |
| 2026, any other state or DC | Raises `state_year_unavailable` | Raises even with `allow_unvalidated=True` |

- <a id="graph-coverage"></a>**Graph coverage.** For 2024 and 2025, graph has forms for every
  state and DC, but a 2024–2025 state is validated, and in graph scope, only
  when its known graph-side defects are closed and official values support it.
  The other states stay out for a named reason: an open defect, missing
  evidence, or a decision.
  [Graph state scope](error-handling.md#graph-state-scope-under-auto) has the
  reasons. AZ, CA, MD, ME, NC, NY and VA take
  [prepared state itemized amounts](state-facts.md#prepared-state-itemized-deductions)
  when federal itemized expenses are present, as Mississippi does (below);
  New Jersey takes its own two deductions as facts instead.
  Some graph returns need a [state fact](state-facts.md) that has no default
  before they compute, even with only wages: every Indiana return needs
  `state_facts.IN(county_code=...)`; Married/Joint returns in Ohio
  (`state_facts.OH(spouses_both_have_qualifying_income=...)`), Virginia
  (`state_facts.VA(spouse_virginia_adjusted_gross_income=...)`) and Mississippi
  (`state_facts.MS(taxpayer_adjusted_gross_income=..., spouse_adjusted_gross_income=...)`)
  need theirs; a North Carolina Married/Sep return needs
  `state_facts.NC(spouse_claims_itemized_deductions=...)`; and a Mississippi
  Widow(er) return needs `state_facts.MS(head_of_family_eligible=...)`.
  Mississippi, which OTS doesn't cover, requires its facts instead of being
  unavailable.
- **State pages.** A state page says which form line each result is, which
  facts are required and when, which assumptions are reported, and how graph
  differs from OTS: [Arizona](states/AZ.md), [California](states/CA.md),
  [Illinois](states/IL.md), [Indiana](states/IN.md), [Maine](states/ME.md),
  [Massachusetts](states/MA.md), [Michigan](states/MI.md),
  [Mississippi](states/MS.md), [New Jersey](states/NJ.md),
  [New York](states/NY.md), [North Carolina](states/NC.md),
  [Ohio](states/OH.md), [Oregon](states/OR.md),
  [Pennsylvania](states/PA.md) and [Virginia](states/VA.md).
- **Opting in outside graph scope is limited to 2024 and 2025.** The graph
  explains why the state is outside scope. Its figures may be wrong.
  To proceed, pass `backend="graph"` and `allow_unvalidated=True`.
  The same scope applies to `evaluate_returns` (one refused row stops the
  batch), `marginal_rate`, `marginal_rates` and `solve_for_income`.
- **Mississippi needs facts.** MS is in graph scope, conditional on
  [state facts](state-facts.md) with no default. A Married/Joint return
  needs both spouses' actual Mississippi AGIs,
  `state_facts.MS(taxpayer_adjusted_gross_income=..., spouse_adjusted_gross_income=...)`;
  a Widow(er) return needs `MS(head_of_family_eligible=...)` (Head_of_House
  defaults to the documented resident-dependent baseline). A nonzero
  `schedule_1_income` needs `MS(taxable_other_income=...)`, a nonzero
  `tax_exempt_interest` needs `MS(taxable_exempt_interest=...)`, and a nonzero
  `itemized_deductions`, `federal_itemized` or `state_and_local_taxes` needs
  the Mississippi itemized amount, `MS(itemized_deductions=...)`. Without a
  required fact the call raises `UnsupportedInputError` before computing. A
  nonzero `state_adjustment` or `dependent_exemptions` is refused, since
  Mississippi has no line for them. MS Married/Joint state and total-tax
  derivatives and solves over household income are unsupported.
  [Mississippi](states/MS.md) has the details.
- **The earned income credit needs facts.** `eitc_eligible=False` gives a
  determined 0, with no child count needed. `eitc_eligible=True` with
  `num_eitc_children` computes the credit. Otherwise it is `None` (not
  determined), and graph Missouri returns raise; `eitc_eligible=False` is
  accepted there. OTS always reports `None`.
- **Under `"auto"`, OTS is chosen by year, not as a retry.** A return goes to
  OTS because its year is 2018–2023. A return that fails on the graph backend
  is not rerun on OTS.
- **An explicit backend is never reinterpreted.** `backend="ots"` computes on
  OTS and `backend="graph"` on graph, or the call raises before computing:
  `backend="ots"` for 2024 or later
  [raises](#tax-years-2024-and-later-are-graph-only) rather than running the
  graph. See [Migrating to the graph default](migrating-to-graph-default.md)
  for the deduction election, frame schema and error behavior both backends
  share.
- **The OTS-only package** (`TENFORTY_WITHOUT_GRAPH=1`) has no graph backend,
  so it computes 2018–2023 only: a request routed to graph raises
  `BackendUnavailableError` there. `backend="ots"` for 2024 or later is refused
  as graph-only, with `UnsupportedReturnError`, as on every install.

## Choosing a backend explicitly

Use `backend="graph"` for federal returns and states in graph scope.
For 2024 and 2025 only, add `allow_unvalidated=True` to include states
outside that scope.
[Migrating to the graph default](migrating-to-graph-default.md) lists where the
graph's 2024 and 2025 figures differ from OTS's:

``` python
from tenforty import evaluate_return

evaluate_return(year=2025, state="IL", w2_income=100_000, backend="graph")
evaluate_return(
    year=2025, state="CO", w2_income=100_000, backend="graph", allow_unvalidated=True
)
```

and, on an install with OTS, for 2018–2023
([2024 and later are graph-only](#tax-years-2024-and-later-are-graph-only)):

``` python
evaluate_return(year=2023, w2_income=100_000, backend="ots")
```

The graph backend covers three tax years.

- **2026** offers provisional federal estimates and zero state income tax
  for AK, FL, NV, SD, TN, TX, WA and WY. Washington's separate capital gains
  excise tax is excluded.
- **2024 and 2025** cover federal estimates and validated state returns
  for AZ, CA, IL, IN, MA, ME, MI, MS, NC, NJ, NY, OH, OR, PA and VA, plus the
  eight states listed above. The other states and DC require explicit opt-in.

The graph refuses inputs it cannot represent. For example, only certain
2024 and 2025 states accept nonzero `dependent_exemptions` (state exemption
dollars). OTS and the 2026 estimate refuse a nonzero amount.

Only the graph provides `marginal_rate`, `marginal_rates` and
`solve_for_income`. These calls follow the same state limits as
`evaluate_return`.
The [API reference](api-reference.md#marginal-rates-and-solving-for-an-input)
describes both.
