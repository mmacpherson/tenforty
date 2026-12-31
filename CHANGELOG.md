## [Unreleased]

## [2026.1] - 2026-12-30

**Pass `year=2026` for the return you’re about to file.** The default is
still 2025. **Every 2026 figure is provisional.** Some IRS instructions
are still drafts. Check `result.assumptions` for the sources your estimate uses.

- For 2024 and later, `backend="ots"` now raises `UnsupportedReturnError`.
  Omit `backend` to use the graph engine.
- If you’re a high-income business owner, a 2024 or 2025 estimate may now
  ask for `qbi_is_sstb`. Pass `True` if the business is a specified service
  trade or business and `False` otherwise.

### Check coverage and inputs before estimating

Print `tf.guide()` to choose a year and state. Run `tf.check(...)` with
your return inputs to see problems together or review the assumptions
behind a successful estimate. A successful check means the return can be
computed. Read `omissions` on the check or the result for what could change
the estimate. Use `guide.field(name)` for one input and `guide.full()` for
the complete checklist. Check the installed version with `tf.__version__`.

Above the highest applicable income limit, the graph reports zero federal
earned income credit even without eligibility answers. New notices explain
excluded rental and care deductions or credits. Retirement and Indiana
interest notices now reflect the inputs and year selected.

### Added — provisional 2026 estimates and marginal rates in Python

- Pass `year=2026` for a federal estimate. State estimates are available
  for AK, FL, NV, SD, TN, TX, WA and WY. Washington's capital gains excise
  tax is excluded. Other states raise `state_year_unavailable`, even with
  `allow_unvalidated=True`. The browser calculator excludes 2026.
- `solve_for_income(year=2026, ...)` searches whole cents and checks the
  answer through public evaluation. Refused probes leave gaps. The search
  checks each admissible side within 128 evaluations including replay. Pass `with_assumptions=True` for the
  provisional sources and search details instead of a `ProvisionalSolveWarning`.
- Every estimate depends on draft IRS instructions. Check `result.assumptions`
  or each batch row's assumptions for the sources affecting that return.
  See `tenforty.guide(year=2026)` and the [federal guide](docs/guides/federal-2026.md)
  for coverage and limits.
- A 2026 marginal rate call emits one `ProvisionalRateWarning`. Pass
  `with_assumptions=True` to get `MarginalRateResult.rate` or
  `MarginalRatesResult.rates` together with `.assumptions` and no warning.
  This option also returns the existing conventions for 2024 and 2025.
- For a 2026 federal refusal, check `UnsupportedReturnError.code`.
  `federal_missing_fact` names the argument to supply in `identifier`.
  `federal_pending_guidance` and `federal_out_of_scope` identify limits
  that additional facts cannot resolve. A refused batch returns no rows.
  Its error lists all refusing positions in `details["refusals"]`.

### Breaking change for callers who select OpenTaxSolver

**Remove `backend="ots"` for 2024 and later.** For example, use
`tenforty.evaluate_return(year=2025, w2_income=60000)`. The default uses
the graph engine, as do `backend="auto"` and `backend="graph"`.
An explicit OTS request now raises `UnsupportedReturnError` with code
`graph_only_year`, including in a batch and with any `on_error` policy.

- The package ships OTS only for 2018–2023. An OTS-only installation
  covers those years. Pass the year to `get_backend("ots", year)` because
  its default year is 2024.
- For California in 2024 and 2025, replace `state_adjustment` with
  `state_facts.CA(itemized_deductions=...)` for state itemized deductions.
  Check the [migration guide](docs/migrating-to-graph-default.md) for your state.

### Other changes

- For opt-in 2025 Iowa returns, the deduction added back for the income
  tests is limited to federal AGI, with no add-back for negative AGI.
  Use `cap_deduction=False` to restore the full amount. For opt-in Georgia
  returns, count age 62 or 65 on the day before a January 1 birthday.
  The Georgia page explains how to compare the birthday reading.

- On a flat output such as a tax bracket, income solving now searches for
  the lower edge on the branch it found. Credits can create other solutions.
- For 2024 through 2026, check the assumptions for missing earned income
  credit answers, a potential refundable child credit outside total tax,
  and Schedule K-1 income without a business deduction. Detailed gross
  IRA and pension rates name the taxable amounts to vary instead.
- For 2026, row errors include a code and original batch position. Amounts
  that differ from whole cents only by floating-point noise are accepted.

- **Illinois 2024 and 2025.** A reminder to check the refundable state
  earned income credit can now appear even when the federal credit is
  zero or unknown. Illinois allows ITINs and covers childless filers
  age 18 or older. The reminder also flags the related child tax credit
  for families with dependents. Tax figures are unchanged.

- **Social Security in 2024 and 2025.** Arizona, California, Illinois,
  Indiana, Maine, North Carolina, Ohio, Oregon and Virginia now subtract
  the benefits included on federal Form 1040 line 6b. This can lower state
  tax and change income-tested deductions or credits. Enter benefits once
  with `social_security_benefits`. Virginia also uses the subtraction in
  its age deduction test. Pension and IRA limits remain separate.
  With positive benefits and California `income_subtractions`, exclude the
  benefits from that amount and set `income_subtractions_exclude_social_security=True`
  in `state_facts.CA`. With positive benefits, use `social_security_benefits`
  for rates and solves in place of the raw state benefit lines in Arizona,
  Illinois, Maine, Oregon and Virginia.

- **2024 and 2025 disclosures.** Check `assumptions` for filing status
  conditions, allowed losses, missing business and dividend details,
  retirement and investment tax treatment, and credit eligibility. Returns
  also flag potential local taxes or credits outside the state total in
  Indiana, Massachusetts, New Jersey, New York, Ohio, Oregon and Pennsylvania.
  These notices leave the figures unchanged.

- **Federal estimates for 2024 and 2025.** If qualified business income is
  positive and taxable income before the deduction exceeds the Form 8995
  limit, pass `qbi_is_sstb=True` for a specified service trade or business
  or `False` otherwise. The estimate now refuses losses that may require
  Form 461 and negative incentive stock option adjustments. For 2025,
  qualified tips and overtime together cannot exceed W-2 wages. These
  checks also apply to batches, marginal rates and income solves.

- **Oregon 2024 and 2025.** Separate filers now see the spouse eligibility
  conditions when Oregon uses the standard deduction increase for the
  spouse’s age. Tax figures are unchanged.

- **Federal assumption records for 2024 and 2025.** Separate filers see
  the eligibility conditions when a spouse's age or blindness increases
  the standard deduction. A net qualified business loss now flags the
  untracked carryforward on every filing status. Tax figures are unchanged.

- **Iowa 2025, opt-in graph.** Separate filers may now need both
  `partner_income` and `partner_taxable` to compute their exemption and
  alternate tax. The estimate records when it assumes no spouse loss.
  With `senior_dec31=True` it no longer asks for the spouse's age.

- **Earned income credit for separated parents, 2024 and 2025.** On the
  graph backend a married separate filer with an EIC child can qualify
  through separate homes or an agreement or decree. With
  `eitc_eligible=True` and a positive child count but no separation answers,
  the former zero becomes `None` when a credit is possible. Missouri opt-in
  then refuses and names the missing fact. Income above the credit limit
  still gives zero without further questions. See
  [the questions and state effects](docs/evidence-summary.md#separated-parents).

- **State earned income credits, 2024 and 2025.** Graph results for CA,
  IL, MA, MI, NJ, NY and OR flag refundable credits outside the reported
  tax. Returns with dependents can also flag a possible credit while the
  federal amount is undetermined, including in Iowa and Maine. Tax figures
  stay the same.

- **Iowa 2025, opt-in graph.** Supply December 31 county and school district
  in `state_facts.IA`. Iowa now preserves negative taxable income, applies
  exemption credits and low-income worksheets, and includes the local surtax.
  See the [Iowa guide](docs/states/IA.md) for additional facts and rounding.
- **Georgia, 2025, opt-in graph.** The full-year estimate now applies the
  retirement exclusion, removes taxable Social Security and uses whole-dollar
  tax and the itemizer credit. Earnings alone can carry a recorded age and
  disability assumption. Other income can require eligibility and ownership
  facts. See [Georgia](docs/states/GA.md).

- **Separate returns in AZ, CA, MS, NC, NY and OR, 2024 and 2025.** When
  you say your spouse itemizes and omit your own state itemized amount, the
  result now reports the zero deduction used in the estimate. Tax figures
  stay the same.

- **Virginia, 2024 and 2025.** If you force itemizing with zero federal
  expenses and omit the Virginia amount, the result now records the zero
  deduction on Virginia Schedule A line 19. Tax figures stay the same.

## [2025.16] - 2026-12-29

### Changes that can affect an existing calculation

- **Virginia joint returns, 2024 and 2025.** When both spouses claim the
  income-based age deduction, the graph rounds each half to whole dollars
  on Form 760 line 4. An odd allowance gives one more dollar of deduction
  and can reduce tax by $1.
- **Federal credits for older filers, 2024 and 2025.** The graph now figures
  the Schedule R credit for taxpayers 65 or older. This can lower tax even
  with no new inputs, for example for a single filer with $17,000 of wages
  in 2024. A married filer filing separately must give `lived_with_spouse`
  if it affects the credit. The child tax credit and credit for other
  dependents now use only the tax left after higher-priority Schedule 3
  credits, including Schedule R.
- **Python marginal rates, 2024 and 2025.** `marginal_rate` and
  `marginal_rates` use the same exact arithmetic as the return. This can
  correct the rate at a threshold, especially when ordinary income exactly
  fills the 0% capital gains band. It can also change the rate for moving
  the first dollar of a long-term gain into a special rate category. With
  $265,750 of wages and $50,000 of long-term gains (2025 Single), the
  [Schedule D Tax Worksheet, lines 30–43](https://www.irs.gov/pub/irs-prior/i1040sd--2025.pdf)
  moves that dollar from 15% to 28% for collectibles or 25% for unrecaptured
  section 1250 gain. That adds 13 or 10 cents of tax, respectively.
  The [planning conventions](docs/api-reference.md#marginal-rates-for-every-input)
  for table midpoints, rounding and credit cliffs still apply. The browser
  calculator still uses floating point for rates.
- **Unavailable rates.** With a short-term capital loss, asking for the rate
  on `collectibles_gain` or `unrecaptured_section_1250_gain` raises
  `UnsupportedInputError` with code `special_rate_gain_with_loss`.
  If the exact calculation cannot determine a direction, the single-rate
  call raises `GraphDirectionalError`. In either case `marginal_rates` gives
  `None` for the affected entries. Inputs far below a cent can exhaust the
  work limit for every direction even when the return has a value.
- **Negative inputs.** Negative `num_dependents` or `w2_income` now raise
  a validation error (`ValueError`) even with `on_error="ignore"`. Zero
  remains valid. Other person counts already rejected negative values.
- **Maine blindness.** The 2024 and 2025 graph counts each new blind box
  in the Maine standard deduction. For a single filer with $40,000 of wages
  in 2025, checking the box lowers Maine tax from $1,151 to $1,035.
- **State facts.** Scalar and batch calls preserve the distinction between
  an omitted fact and an explicit zero or `False`. This changes no tax figure.
- **Independent OTS calls.** A raw form run with
  `tenforty.core.evaluate_form` could affect later OTS returns in the same
  process, or pick up values from an earlier return. Each call now gives
  the result it would give alone in a fresh process. If you mixed raw and
  typed calls, rerun saved calculations, especially those with capital gains.

### Deprecated — explicit `backend="ots"` for 2024 and later

**The first release supporting tax year 2026 will remove OTS for tax years
2024 and later.** For those years, omit `backend` to use the default
(`"auto"`) or pass `backend="graph"`. OTS remains available for 2018–2023.

In 2025.16, explicitly requesting OTS for 2024 or 2025 still works and emits
`tenforty.OTSBackendDeprecationWarning` (a `FutureWarning`) once per call
or batch. For California itemized deductions, replace `state_adjustment`
with `state_facts.CA(itemized_deductions=...)`. See the
[migration guide](docs/migrating-to-graph-default.md).

### New inputs

The following keywords are available on `evaluate_return`, `evaluate_returns`,
`marginal_rate`, `marginal_rates` and `solve_for_income`.

- **Blindness.** `filer_blind` and `spouse_blind` add a federal standard
  deduction box each for 2018–2025. Blindness alone does not qualify for
  the 2025 senior deduction. The spouse flag applies only to joint and
  married-separate returns. Outside Maine, check
  [state blindness disclosures](docs/state-facts.md#blindness) for provisions
  the estimate leaves out.
- **Claimable filers.** `filer_claimable_as_dependent` and
  `spouse_claimable_as_dependent` apply the standard deduction worksheet
  for dependents on the 2024 and 2025 graph. The spouse flag requires a
  joint return. The filer flag is unavailable for a surviving spouse.
  A claimable filer cannot claim dependents or a childless earned income
  credit. OTS refuses a return where the worksheet would reduce the
  deduction. [Form 8615 and state limitations](docs/state-facts.md#dependent-filers)
  appear in the assumptions.
- **Retirement and unemployment, 2024 and 2025.** Supply
  `social_security_benefits` (SSA-1099 box 5), `ira_distributions` and
  `taxable_ira_distributions`, `pensions` and `taxable_pensions`, and
  `unemployment_compensation`. A positive gross distribution requires its
  taxable amount, even if zero. Married-separate filers with benefits must
  give `lived_with_spouse`. Check the assumptions for additional distribution
  taxes and state limits. New Jersey refuses positive taxable IRA and
  pension amounts, and Mississippi refuses unemployment compensation.
- **Joint self-employment, 2024 and 2025 graph.** Pass
  `filer_self_employment_income` and `spouse_self_employment_income` together
  (zero allowed) for separate Schedules SE. With wages, also supply
  `filer_social_security_wages` and `spouse_social_security_wages` (W-2
  boxes 3 plus 7). Two businesses above the Form 8995 limit are unsupported.
  Pennsylvania keeps one spouse's business loss from offsetting the other's
  profit. Massachusetts applies its $2,000 contribution deduction limit
  separately to each spouse.
- **Special-rate gains, 2024 and 2025 graph.** Give `collectibles_gain`
  and `unrecaptured_section_1250_gain` as the final Schedule D lines 18 and
  19 included in `long_term_capital_gains`. Their sum cannot exceed that
  total. Positive amounts require nonnegative short-term gains. The graph
  applies the Schedule D Tax Worksheet and Form 6251 Part III.

### Assumptions, errors and guides

- Check `result.assumptions` or the batch assumptions JSON. Joint returns
  using household self-employment income explain the single Schedule SE
  convention. For 2018–2023, OTS records applicable gaps in dependent
  credits, itemizing elections, net investment income tax and Additional
  Medicare Tax. [State facts](docs/state-facts.md) also explains the
  conventions for W-2 Medicare wages, qualifying children, city taxes,
  New York retirement contributions, Michigan interest and Pennsylvania wages.
- A state field inapplicable to the requested filing statuses or unavailable
  in a requested year now gives `UnsupportedInputError` with
  `code="unsupported_input"` and the field path in `identifier`.
- `print(tenforty.guide(year=2025))` shows the offline federal checklist.
  Add `state="IN"` for Indiana. Both guides cover 2024 and 2025 and explain
  residency, inputs, omissions and examples. A year of the wrong type now
  appears in the guide error message.

## [2025.15] - 2026-12-23

### Breaking change — the default backend is now `"auto"`

**If you omit `backend`, your 2024 and 2025 results may change.**
`evaluate_return`, `evaluate_returns` and `tenforty.backends.get_backend`
now use the same routing rules on every installation.

- For 2024 and 2025, tenforty uses the graph engine for federal-only returns
  and for AK, AZ, CA, FL, IL, IN, MA, ME, MI, MS, NC, NJ, NV, NY, OH, OR,
  PA, SD, TN, TX, VA, WA and WY. Other states and DC raise
  `UnsupportedReturnError`.
- For 2018–2023, supported returns still use Open Tax Solver (OTS).
- **To continue using OTS**, pass `backend="ots"` where supported. This
  selects the previous default on a full install. Fixes to the OTS
  integration can also change results compared with 2025.14.
- **Check the [migration guide](docs/migrating-to-graph-default.md) for your
  state.** The graph engine can give different figures for deductions,
  credits, brackets and rounding. It may also ask for a fact that OTS
  assumed. For example, joint filers in Ohio and Virginia and separate
  filers in North Carolina must supply additional state facts.
- **Check `result.assumptions`.** New notices cover the qualifying-child
  count when you omit `num_ctc_dependents` with dependents, Washington's
  separate capital gains excise tax on certain gains, and the use of W-2
  box 1 as Medicare wages for positive-wage 2024–2025 returns.
- On an OTS-only install (`TENFORTY_WITHOUT_GRAPH=1`), calls routed to
  graph raise `BackendUnavailableError`. The error names the affected
  returns and suggests `backend="ots"` when OTS can compute them.
- Graph required-fact errors spell the remedy as the caller writes it,
  `state_facts=tenforty.state_facts.AZ(itemized_deductions=...)`, instead of
  the dotted path `state_facts.AZ.itemized_deductions`. The error's
  `identifier` is unchanged.
- The `backend` parameter's default is the literal `"auto"` in every
  signature, replacing the install-dependent `<default backend>` marker.
  Installed-artifact smoke checks and the OTS-only CI check exercise the
  default.

### Changed — state and combined marginal rates can be unavailable

When raising an input from zero directly requires a missing state fact,
`marginal_rate` raises `UnsupportedInputError` with code `required_fact`.
`marginal_rates` returns `None` for that input and keeps the other rates.
For example, to get a combined rate on Schedule 1 income in California,
supply `state_facts.CA(taxable_other_income=...)`. Federal-only rates
remain available. See the [API reference](docs/api-reference.md).

### Documentation (a shorter README)

- The README is now a short introduction: install, a first return, the common
  next steps and what is covered. The detail it carried moved to new pages
  under docs/: [API reference](docs/api-reference.md),
  [Backends](docs/backends.md), [Installation](docs/installation.md),
  [Examples](docs/examples.md), [Previewing your own return with a coding
  agent](docs/coding-agent.md) and [Related projects](docs/related-projects.md).

### Changed (graph evaluation is faster; results unchanged)

- The graph backend computes the same results, bit for bit, in less time
  (tenforty-s48h.136.1). On a release build, one core: `evaluate_returns`
  rises from about 3,160 to 3,720 returns per second on a wages-only batch
  and from 1,670 to 1,870 on a heavier federal batch; `evaluate_return`
  takes about 0.21 ms instead of 0.28; `marginal_rate` about 0.33 ms instead
  of 0.60; `solve_for_income` about 1.8 ms instead of 3.5. Node lookup by
  name is now constant-time, node-id maps use a cheap hasher, and exact
  sums, differences and products of whole numbers skip a redundant gcd.

### Changed (exact `solve_for_income`)

- `solve_for_income` and `GraphBackend.solve` solve exactly on a natural
  amount axis (tenforty-s48h.79): they search outward from the input's value
  for two inputs whose exact outputs straddle the target, bisect between
  them, and return an input whose exact output is within the new
  `tenforty.SOLVE_TOLERANCE` (an exact `Fraction`) of the target, compared
  inclusively; the old float solver compared strictly. Every answer is
  replayed through public evaluation first. Targets on a stepped output (the
  Tax Table, whole-dollar state rounding) that used to fail now solve onto
  their step, and 2024 Oregon Married/Joint `total_tax` round-trips.
- Failures carry new `GraphSolverError` codes: `no_bracket`,
  `bracket_exhausted` (with both endpoint inputs and their exact residuals in
  `details`, e.g. $545 between the $543 and $548 rows of the 2024 Tax
  Table), `iteration_limit`, and `replay_mismatch` at stage `"replay"`.
  `no_progress` now comes only from the float solver.
- Solving for self-employment income alongside wages re-derives the Schedule
  SE wage carrier on every candidate, so it no longer reports a point that is
  not a root (tenforty-gxk).
- **`target_tax` is now in the output's public units.** For
  `output="federal_tax_bracket"` or `"state_tax_bracket"` it is the
  percentage `evaluate_return` reports (24.0), where the solver used to read
  the rate (0.24). `federal_tax_bracket` used to be refused as an unknown
  node. Effective tax rates and `federal_income_tax` are refused with
  `GraphInputError` code `invalid_config`.
- State-only dollar inputs (`dependent_exemptions`, `state_adjustment`) solve
  exactly where the state's form reads them, and raise `invalid_axis`
  elsewhere; counts raise `invalid_axis`.
- An infinite or NaN `target_tax` raises `GraphInputError` `nonfinite_input`;
  an unknown `output` raises `unknown_output` and an unknown `for_input`
  `unknown_input`, each naming the value and what is accepted.
- After the starting input is checked exactly, the float solver proposes a
  candidate (at most 25 Newton iterations); the exact check is the only
  authority. A candidate is accepted only through the
  same exact trial and replays as any input; otherwise the exact search runs
  from the original input with its full budget, and a failure's `details`
  record how the candidate ended (`proposal`). Which of several acceptable
  inputs comes back is not promised. Most solves take tens of milliseconds;
  one that falls back to the search takes roughly 0.1 to 0.3 s.
- `SOLVE_TOLERANCE` is one millionth of a dollar, exact and inclusive. At very
  large magnitudes the float result and the float target can differ by
  slightly more, while the exact values are within it.
- MS and VA Married/Joint: a state-dependent output still raises
  `planning_needs_owner`. A federal-only output now solves exactly where the
  form's consistency rules allow it: VA solves; MS's joint AGI facts are held
  fixed, and when the solve reaches an income at which they no longer
  satisfy Mississippi's consistency rule it raises `UnsupportedInputError`
  `invariant_failed` and returns no income (before, both used the float
  solver, and MS could return an income `evaluate_return` refuses).
- The search never goes below zero, as before. A line alias or raw graph
  node as `for_input`, and a state outside graph scope with no manifest
  declaration, keep the float solver, as does the browser calculator's
  `solve` for this release.

### Changed (graph evaluation is exact)

- `evaluate_return(backend="graph")`, `evaluate_returns(backend="graph")`,
  `"auto"` when it routes to the graph, `tenforty.graphlib.ResolvedRuntime`
  and the browser calculator now compute every line on the exact engine: each
  amount is read as its shortest decimal (`0.1` is 1/10) and every line is an
  exact rational, returned as the nearest float. See "What is exact" in
  [docs/exact-solver-runtime.md](docs/exact-solver-runtime.md).
- Lines the graph leaves unrounded lose float residue: 2024 Single with
  $15,049.99 of wages has taxable income `449.99`, not `449.9899999999998`.
- **A Tax Table row reached through cents that cancel is now the right row.**
  2024 Single with $20,000.00 of interest and a $0.01 long-term gain owes
  $543 (Tax Table row 5,400-5,450; worksheet line 5 = 20,000.01 - 14,600 -
  0.01 = 5,400.00), not $538: floating point read line 5 as 5,399.999... and
  took the row below. Such a change needs amounts whose cents cancel exactly
  at a row edge; Oregon follows it through its federal tax subtraction. Over
  625,616 returns (wages on a $250 grid with row-edge offsets, every whole
  dollar from $20,000 to $24,000, cents-valued income mixes, and a grid built
  to put cents-cancelling gains on Tax Table edges), that is the only class of
  rounded figure that changed: 34,194 returns of the edge grid, by $2 to $11.
- `federal_itemized`'s AMT difference is the difference of the two decimals,
  computed in Rust whatever the Python `decimal` context.
- `total_tax`, `federal_income_tax`, the effective tax rates and the bracket
  percents are computed on the exact values and converted once, on every
  path: 2025 Single with $400,000.01 of wages has `federal_income_tax`
  104034.7535, not 104034.75349999999.
- State assumption amounts use the engine's reading of the input:
  `tax_exempt_interest=nextafter(0.5, 0)` is $0, not $1, in the Illinois
  net-of-entered disclosure.
- The browser runtime keeps its two engines in step after `solve`, reports
  exact failures with structured `code`, `category`, `stage` and `node`, and
  adds `Runtime.evalDerived`.
- `marginal_rate(s)` and gradients still run on the float engine; at a
  cents-cancelling edge a marginal rate can describe the neighbouring row.
- The browser's WASM module grows from 547 KB to 833 KB.

### Changed (OTS separate returns in CA, AZ and NY; federal separate filers)

- OTS Married/Sep returns in California, Arizona and New York (every year
  OTS covers) now report that OTS does not know the spouse's deduction
  choice, which each form binds to this return:
  `ca.ots.form_540.line_18.separate_spouse_not_known` (OTS takes the larger),
  `az.ots.form_140.line_43.separate_spouse_not_known` (OTS takes the standard
  deduction, as tenforty maps it) and
  `ny.ots.it201.line_34.separate_spouse_not_known` (OTS takes the larger).
  Numbers are unchanged. For 2018-2023 OTS is the default backend.
- Docs: a married-filing-separately filer whose spouse itemizes on the
  federal return must pass `standard_or_itemized="Itemized"` (IRC
  63(c)(6)(A)); "Auto" cannot know and takes the larger. Stated in the
  README input table, the field description and the deduction-choice
  contract. Nothing reports it on a result yet.

### Changed (married filing separately: the spouse's state deduction election)

- CA, AZ, NY, OR and MS graph returns take a new optional fact on Married/Sep
  returns, `state_facts.<ST>(spouse_claims_itemized_deductions=...)`, for the
  rule each form states that separate filers both itemize or both take the
  standard deduction (CA booklet line 18; AZ Form 140 instructions p. 5;
  NY IT-201 instructions line 34; OR-40 Table 5; MS Form 80-100 instructions)
  (tenforty-s48h.131). True makes the return itemize even below the standard
  deduction; False makes it take the standard deduction even when itemizing
  is larger. Absent, the larger is taken, as before, and
  `<st>.itemized_deductions.separate_spouse_consistent` is reported. It is
  the spouse's state election, not the federal `standard_or_itemized`. No
  return that computes today refuses, and no result changes without the
  fact. Example, CA 2025 Married/Sep, wages $60,000, nothing itemized:
  state taxable income is $54,294; with the spouse itemizing it is $60,000
  (standard deduction $5,706 removed).
- New: the record now also appears on NY, OR and MS Married/Sep graph
  returns, which had none (NY and MS documented the rule as a known gap).

### Changed (North Carolina married filing separately computes on the graph)

- **NC Married/Sep graph returns (2024-2025) now compute** with one required
  fact, `state_facts.NC(spouse_claims_itemized_deductions=...)`: True if the
  spouse itemizes on the N.C. or the federal return, which makes the N.C.
  standard deduction 0 (D-401 p. 14 chart; federal ineligibility, IRC
  63(c)(6)(A)); False is valid (tenforty-nbkr). Without it the return still
  refuses, now with `UnsupportedInputError` naming the fact instead of
  `UnsupportedReturnError`, and the message no longer suggests
  `backend="ots"`. Example, 2025, wages $60,000: False gives line 14 $47,250
  and tax $2,008; True with no N.C. itemized deductions gives $60,000 and
  $2,550.
- OTS NC Married/Sep returns (every year) now report
  `nc.d400.line_11.ots_separate_standard_deduction`: OTS always takes the
  standard deduction, which is wrong when the spouse itemizes. Drafted as
  upstream report 27; the numbers are unchanged.

### Changed (state notices fire only where they can apply; New Jersey cents)

- **New Jersey rate-schedule tax is rounded to the cent** (graph, 2024-2025,
  line 42 of $100,000 or more). It used to carry sub-cent floats: Single,
  `w2_income=137_777`, `state_total_tax` was 6586.4449 and is now 6586.44;
  `w2_income=250_000` was 13735.050000000001 and is now 13735.05. A half-cent
  tie rounds up (line 42 $100,050: 4,246.935 is $4,246.94); the arithmetic is
  exact (tenforty-s48h.110). OTS already rounded to the cent; the two now
  agree.
- `va.itemized_deductions.federal_optimum` is reported only on an Auto return
  with federal itemized expenses; it used to appear on every Virginia return
  (tenforty-s48h.112).
- `ca.schedule_p.alternative_minimum_tax_not_computed` is reported only when
  `state_facts.CA.itemized_deductions` exceeds the California standard
  deduction, so line 18 itemizes; a smaller amount no longer reports it
  (tenforty-s48h.109).
- `pa.schedule_sp.dependents_are_children` is reported only where the
  dependents raise Tax Forgiveness above what no dependent children would
  give; Single, $75,000 wages, two dependents no longer reports it.
- `oh.schedule_of_credits.retirement_income_credit.not_claimed` additionally
  needs at least $501 of `state_facts.OH.taxable_other_income`, the only input
  that can carry retirement income into Ohio AGI; a wages-only return of
  someone 65 or older no longer reports it.
- New records: `az.itemized_deductions.separate_spouse_consistent` on every
  Arizona married-filing-separately graph return (both spouses itemize or
  neither does, Form 140 instructions p. 5; tenforty-s48h.107), and
  `ny.it201.line_28.us_obligation_interest_taxed`,
  `nj.nj_1040.line_16a.us_obligation_interest_taxed` and
  `pa.pa_40.line_2.us_obligation_interest_taxed` on graph returns with
  interest or dividends and tax, as the other states report (tenforty-s48h.91).
  The California separate-return record keeps firing on every separate return
  and now says what to pass when the spouse takes the standard deduction.
- Messages: the North Carolina married-filing-separately refusal now gives the
  next step (tenforty-s48h.116), and the Mississippi Head of Family refusal
  names `state_facts.MS(head_of_family_eligible=False)`. The README links every
  state page and names every fact a plain return needs (tenforty-s48h.115).

### Changed (typed solver errors; exact runtime in the extension)

- `solve_for_income` and `GraphBackend.solve` now raise
  `tenforty.GraphSolverError` (a `ValueError`) when the graph solver does not
  reach its target, with `code` `iteration_limit` or `no_progress` and
  `stage` `"solve"`. They used to raise a bare
  `RuntimeError("Graph backend solver did not converge")`, or a bare
  `ValueError`, and `GraphBackend.solve` returned `None` for some failures; it
  now returns `None` only when the graph backend is unavailable. The message
  says a rounded or table-priced output may put the target between two
  steps. An evaluation failure met while solving raises its own graph error
  class. The raw
  `Runtime.solve`, `solve_multi` and `solve_multi_output` raise the same
  classes. No computed figure changes. Stepped targets can still fail to
  converge (`tenforty-s48h.79`). See
  [docs/error-handling.md](docs/error-handling.md#graphsolvererror).
- The Python extension now always includes the exact runtime and structured
  graph errors, which used to build only for QA (the `natural-solve-qa` and
  `structured-error-qa` Cargo features now just select `python`). Nothing
  public uses the exact runtime yet; the `_qa_*` functions the extension now
  exports are unsupported internal test seams. The stripped Linux release library
  grows from about 1.4 MB to 5.3 MB.

### Changed (Mississippi 2025 back in graph scope)

- `backend="auto"` computes Mississippi 2025 again; it used to raise
  `UnsupportedReturnError` (tenforty-s48h.77). Form 80-105 line 17 now rounds
  an exact product (balance x rate in thousandths / 1,000), so every
  half-dollar tie rounds up as the form says. Explicit `backend="graph"` 2025
  results change by +$1 on those ties: single, $21,175 of wages, $127 (was
  $126). 2024 results are unchanged.
- When a graph return is missing more than one required state fact, the
  error now names all of them, and its code snippet passes all of them. Only
  a Mississippi Married/Joint return has two (`taxpayer_adjusted_gross_income`
  and `spouse_adjusted_gross_income`).

### Changed (OTS backend: California tax over $1,000,000 is higher)

- **Every California return on the OTS backend with taxable income over
  $1,000,000 now includes Form 540 line 62**, the 1% Mental Health Services
  Tax (Behavioral Health Services Tax from 2025) on the excess over $1,000,000,
  so `state_total_tax` rises by that amount. OTS is the default backend for
  tax years before 2024, so this changes default results for 2018-2023; for
  2024-2025 it changes `backend="ots"` results. OTS reads line 62 as an entered
  amount and tenforty never passed it, so these returns were understated by 1%
  of the excess. Example, 2023, Single, `w2_income=1_205_363` (line 19
  $1,200,000): `state_total_tax` was 129,589 and is now 131,589, the Form 540
  figure (tenforty-s48h.108).

### Fixed (OTS backend: filing statuses and New York)

- **Pennsylvania** on OTS (2023-2025) accepts `filing_status="Head_of_House"`
  and files it as Single (S), as PA-40 requires of an unmarried filer; it used
  to fail with a bare `OTSError` ("non-zero exit code: 1"). `Widow(er)` also
  files as Single, as before. OTS's PA tax does not depend on the status:
  2024, `w2_income=80_000` gives 2,456.
- **Virginia** on OTS (2023-2025) accepts `Head_of_House` and `Widow(er)` and
  files them as Filing Status 1, as the Form 760 instructions and
  tax.virginia.gov/filing-status require; they used to raise `ValueError`.
  2024, `w2_income=80_000`: taxable income 70,570, tax 3,800.28 for all three.
- **Massachusetts** `Widow(er)` on OTS is still refused, now with
  `UnsupportedInputError` (a `ValueError`) that says to pass Single or
  Head_of_House as Massachusetts rules give the filer; the graph refuses it
  for the same reason.
- **New York on OTS no longer ends the Python process.** A 2021-2025 Single or
  Married/Sep return with New York taxable income over $5,000,000 used to exit
  the interpreter with status 1 and no traceback; one over $25,000,000 of New
  York AGI came out at a tenth of the tax. Both now raise
  `UnsupportedInputError` before OTS runs its New York program, naming
  `backend="graph"` where the graph computes the year (2024-2025). Example,
  2024, Single, `w2_income=6_000_000`: the process exited; now the call raises.
  For 2021 the same refusal covers three more worksheets where OTS departs from
  IT-201-I: joint and surviving-spouse returns with New York AGI over
  $2,205,350 and under $5,049,998 (2021, `w2_income=4_000_000` gave 2,550,603,
  the form gives 384,451), head-of-household returns with taxable income over
  $1,616,450 (taxed at 1.09%), and single or separate returns with AGI from
  $1,127,500 to $1,127,547. No backend computes those 2021 returns
  (tenforty-s48h.94).
- Ohio 2025 returns on OTS whose income inputs reach $750,000 report
  `oh.ots.exemption.allowed_at_750000`: OTS still allows the $1,900 exemption
  at Ohio MAGI of $750,000 or more, which the 2025 IT 1040 does not
  (upstream report 25).

### Changed (Oregon no-surprises pass)

- Oregon 2024–2025 graph returns now require
  `state_facts.OR(taxable_other_income=...)` when `schedule_1_income` is
  nonzero (Oregon subtracts Social Security, an Oregon refund and railroad
  benefits; OR-40 lines 11-13) and `state_facts.OR(taxable_exempt_interest=...)`
  when `tax_exempt_interest` is nonzero (other states' bond interest,
  Schedule OR-ASC code 158). Both returns used to compute silently.
- `filer_65_or_older` and `spouse_65_or_older` now add the OR-40 line 17
  amounts ($1,200 single or head of household, $1,000 otherwise, per box);
  they were ignored. 2025 single, wages $60,000, 65 or older: $4,076 before,
  $3,971 now.
- For 2025, Oregon subtracts the federal tips, overtime and car loan interest
  deductions (Schedule OR-ASC codes 390-392). 2025 single, wages $60,000,
  `qualified_tips=5000`: $4,044 before, $3,603 now. OTS refuses those inputs
  for Oregon.
- The OTS Oregon map now passes `num_dependents` (line 6c) and the age boxes
  (lines 17a, 17c), so OTS claims the dependent exemption credits it dropped
  (tenforty-3nvf) and agrees with graph.
- Oregon now requires `state_facts.OR(itemized_deductions=...)`, Schedule
  OR-A line 23, when `federal_itemized`, `itemized_deductions` or
  `state_and_local_taxes` is nonzero, unless `standard_or_itemized="Standard"`.
  Those returns used to take the Oregon standard deduction silently.
- New Oregon assumptions: U.S. obligation interest taxed, Portland-area
  (Metro and Multnomah County) income taxes not included above their
  $125,000 / $200,000 thresholds, Schedule OR-A not supplied on a
  forced-standard return above line 17, and the OTS
  readings. See [docs/states/OR.md](docs/states/OR.md).
### Changed (Mississippi no-surprises pass)

- Mississippi Form 80-105 (2024 and 2025) now computes
  returns with `schedule_1_income` and with federal itemized amounts, which it
  used to refuse outright. Nonzero `schedule_1_income` requires
  `state_facts.MS(taxable_other_income=...)`, the whole-dollar part lines 45
  to 48 tax (Social Security and retirement income are exempt in total);
  nonzero `itemized_deductions`, `federal_itemized` or `state_and_local_taxes`
  requires `state_facts.MS(itemized_deductions=...)` (Form 80-108 Schedule A
  line 8, without state income tax).
- **New refusal:** nonzero `tax_exempt_interest` requires
  `state_facts.MS(taxable_exempt_interest=...)`, added to line 43. It used to
  compute with other states' bond interest left out (reported only as
  `state.tax_exempt_interest.not_added`): single, $50,000 of wages and $2,000
  of Alabama bond interest owed $1,490 for 2024 instead of the form's $1,584.
- New optional `state_facts.MS(state_wages=...)` (W-2 box 16, line 38). New
  Mississippi assumptions: `ms.form_80105.line_38.federal_wages` on a return
  with wages and no `state_wages`, and
  `ms.form_80108.part_ii.us_obligation_interest_taxed` on a return with
  interest or dividends and tax above the zero band. The refusal of
  `dependent_exemptions` and `state_adjustment` now says what to pass. See
  [docs/states/MS.md](docs/states/MS.md).

### Changed (Illinois no-surprises pass)

- Illinois 2024–2025 graph returns now add back `tax_exempt_interest` on
  IL-1040 line 2, as the form does: Illinois taxes all federally tax-exempt
  interest, its own bonds included, except the obligations Schedule M lists
  as exempt. A nonzero `tax_exempt_interest` now requires
  `state_facts.IL(taxable_exempt_interest=...)` (usually all of it); it used to
  be left out and reported as `state.tax_exempt_interest.not_added`.
- A nonzero `schedule_1_income` now requires
  `state_facts.IL(taxable_other_income=...)`; the exempt rest (taxable Social
  Security, qualified retirement income, state income tax refunds) is
  subtracted. It used to be taxed in full: married filing jointly, both 67,
  $25,000 of other income of which $3,000 is taxable, 2025 tax $3,727, down
  from $4,816.
- New optional facts: `other_subtractions` (IL-1040 line 7, net of what
  tenforty enters), `property_tax_paid` and `k12_education_expenses` (Schedule
  ICR). `state_total_tax` is now IL-1040 line 19, after the Schedule ICR
  credits; it equals the old line 12 unless those facts are supplied.
- New Illinois assumptions, each only where it can change the result:
  `il.schedule_icr.line_4.property_tax_credit_not_claimed`,
  `il.schedule_icr.line_7.education_expense_credit_not_claimed`,
  `il.schedule_m.line_22.us_obligation_interest_taxed` and
  `il.schedule_m.line_42.net_of_entered_amounts`. Raw IL payment nodes are
  renamed to the form's line numbers (25, 26, 31-33). See
  [docs/states/IL.md](docs/states/IL.md).
### Changed (Maine no-surprises pass)

- Maine 2024–2025 graph returns now read the age-65 flags: each box adds
  $1,950 or $1,550 (2024, the federal line 12 amounts) or $2,000 or $1,600
  (2025 Maine chart) to the standard deduction. Single, 66, $60,000 of wages
  now owes $2,348 (2024) and $2,300 (2025), down $135; both flags on a joint
  return at $90,000, $2,770 and $2,700, down $179 and $186.
- Maine now requires `state_facts.ME(taxable_exempt_interest=...)` when
  `tax_exempt_interest` is nonzero (Schedule 1A line 1: other states' bonds)
  and `state_facts.ME(taxable_other_income=...)` when `schedule_1_income` is
  nonzero; the exempt rest (state income tax refunds, Social Security and
  railroad benefits) is subtracted on Schedule 1S. Both returns used to
  compute silently. The browser calculator declines a Maine return with
  nonzero `schedule_1_income`.
- New optional `state_facts.ME(public_employee_414h_contributions=...)`,
  MainePERS contributions added on Schedule 1A line 3; absent on a return with
  wages, reported as `me.schedule_1a.line_3.no_mainepers_contributions`.
- New Maine assumptions, each only where it can matter:
  `me.schedule_1s.line_1.us_obligation_interest_taxed` (interest or dividends
  with tax due), `me.schedule_a.line_1.dependent_credit_refundable` (with
  `num_dependents`) and `me.schedule_a.line_4.earned_income_credit_refundable`
  (with `eitc_eligible=True`): both credits are refundable and not
  in `state_total_tax`. `me.itemized_deductions.federal_optimum` is now
  reported only when federal Schedule A has an amount, not on every Auto
  return. See [docs/states/ME.md](docs/states/ME.md).
### Changed (Indiana on the graph: county tax, now required)

- **Every Indiana 2024–2025 graph return now requires
  `state_facts.IN(county_code=...)`** and includes county tax (Form IT-40 line
  9, Schedule CT-40) in `state_total_tax`, which is now line 8 plus line 9
  (the maintainer's decision, 2026-12-18). The code is the county where the
  primary filer lived on January 1, by its number on the CT-40 chart (Allen
  2, Lake 45, Marion 49; docs/states/IN.md lists all 92); 0 means the filer
  lived outside Indiana that day and gives no county tax. Before, Indiana
  results left county tax out. Example, 2025, Single, `w2_income=60_000`:
  before, `evaluate_return(year=2025, state="IN", w2_income=60_000,
  backend="graph")` gave `state_total_tax` 1,770; that call is now refused,
  and `evaluate_return(..., state_facts=IN(county_code=49))` gives 2,962
  (1,770 state plus 1,192 Marion County tax). A code over 92 is refused.
  CT-40 line 3 is computed exactly at half-dollar ties. The browser
  calculator does not collect the county code yet, so it now declines
  Indiana returns, saying the Python library computes them.
- Indiana returns with nonzero `schedule_1_income` now require
  `state_facts.IN(taxable_other_income=...)`, and with nonzero
  `tax_exempt_interest` require `state_facts.IN(taxable_exempt_interest=...)`
  (0 allowed for each). Indiana deducts state tax refunds, Social Security,
  railroad retirement benefits and part of unemployment compensation (Schedule
  2), and adds back other states' bond interest acquired after 2011 (Schedule 1
  line 3). Before, `schedule_1_income` was taxed in full and tax-exempt
  interest was left out.
- New optional `state_facts.IN(rent_paid=..., property_tax_paid=...)` take the
  renter's deduction (up to $3,000) and homeowner's property tax deduction (up
  to $2,500), halved for married filing separately. Absent both, the return
  reports `in.schedule_2.lines_1_2.housing_deductions_not_claimed`. A return
  with `taxable_interest` reports
  `in.schedule_2.line_4.us_obligation_interest_taxed`.
- The raw graph inputs `in_it40_L2_in_add_backs` and `in_it40_L4_in_deductions`
  now carry only the add-backs and deductions the facts above do not, and the
  raw `in_it40_L9_county_tax` input is replaced by the computed line.
  docs/states/IN.md describes every Indiana result, fact, assumption and gap.

### Changed (Michigan no-surprises pass)

- Michigan 2024–2025 graph returns add back the federal deduction for one-half
  of self-employment tax (MI Schedule 1 line 2; book p. 13 both years). A
  return with `self_employment_income` now owes more: single, $60,000 of
  profit, $2,312 (2024) and $2,304 (2025), up $180.
- Michigan now requires `state_facts.MI(taxable_exempt_interest=...)` when
  `tax_exempt_interest` is nonzero (Schedule 1 line 1), and
  `state_facts.MI(taxable_other_income=...)` when `schedule_1_income` is
  nonzero; the exempt rest (taxable Social Security, Michigan refunds,
  retirement benefits) is subtracted on line 13. Both returns used to compute
  silently.
- `state_facts.MI(subtractions=...)` is now Schedule 1 line 31 less the exempt
  part of `schedule_1_income` tenforty subtracts itself. A caller who passed
  the full line 31 total with `schedule_1_income` must take that part out;
  `mi.schedule_1.line_31.net_of_entered_amounts` reports the overlap with its
  dollar amount.
- New Michigan assumptions: `mi.city_income_tax_not_included` on every graph
  return (Detroit and other city income taxes are a separate return and are not
  in `state_total_tax`), and `mi.schedule_1.line_10.us_obligation_interest_taxed`
  on a return with interest or dividends and no `subtractions`. See
  [docs/states/MI.md](docs/states/MI.md).

### Changed (North Carolina 2023: dependents on OTS are now refused)

- North Carolina 2023 returns (OTS, the default for 2023) and any
  `backend="ots"` North Carolina return now raise `UnsupportedInputError` when
  a dependent is a child-tax-credit child (`num_ctc_dependents`, or
  `num_dependents` when that is unset). Before, the OTS map never passed D-400
  line 10a, so the child deduction (up to $3,000 per child) was silently
  dropped and North Carolina tax was overstated, by up to $142.50 per child for
  2023. Pass `num_ctc_dependents=0` if no dependent is a qualifying child;
  2024 and 2025 returns on `auto` or `graph` compute the deduction
  (tenforty-r91.12).

### Changed (North Carolina on the graph)

- North Carolina 2024–2025 graph returns read `tax_exempt_interest` and
  `schedule_1_income` with `state_facts.NC(taxable_exempt_interest=...)` and
  `taxable_other_income=...`, each required when its federal amount is
  nonzero (0 allowed). Schedule S line 1 adds other states' bond interest;
  lines 17 and 19 deduct state and local income tax refunds and taxable
  Social Security and railroad retirement benefits. Before, all of
  `schedule_1_income` was taxed and tax-exempt interest was left out.
- North Carolina returns on both engines report
  `nc.schedule_s.line_18.us_obligation_interest_taxed` when the return has
  interest or dividends, and OTS returns report
  `nc.schedule_s.part_b.ots_other_income_taxed` when `schedule_1_income` is
  nonzero. The `itemized_deductions` refusal now says what North Carolina
  Schedule A includes and that 0 means the standard deduction.
  docs/states/NC.md lists every North Carolina fact, assumption and gap.

### Changed (Ohio: no surprises)

- Ohio 2024–2025 graph returns read `schedule_1_income` and
  `tax_exempt_interest` with the shared facts
  `state_facts.OH(taxable_other_income=...)` and `taxable_exempt_interest=...`,
  each required when its federal amount is nonzero (0 allowed). Ohio deducts
  state and local tax refunds, Social Security and railroad benefits
  (Schedule of Adjustments lines 15 to 17) and adds interest on other states'
  bonds (line 1). Such returns used to keep all of `schedule_1_income` and add
  no bond interest, silently.
- `state_total_tax` for Ohio now subtracts the Ohio earned income credit,
  30% of the federal credit (Schedule of Credits line 13), and the retirement
  income credit from the new optional `state_facts.OH(retirement_income=...)`
  (line 2, Table 2, up to $200). An undetermined federal credit counts as 0
  and is reported as
  `oh.schedule_of_credits.earned_income_credit.federal_eic_not_determined`;
  derivatives and solves of Ohio tax now need `eitc_eligible`, as for
  Virginia.
- Ohio returns report `oh.schedule_of_adjustments.us_obligation_interest_taxed`
  and `oh.schedule_of_credits.retirement_income_credit.not_claimed` where they
  can change the tax. OTS Ohio returns report what OTS leaves out
  (`oh.ots.*`: the Schedule 1 deductions, business income deduction, joint
  filing, senior citizen and earned income credits).
- docs/states/OH.md says what `state_total_tax` leaves out: school district
  (SD 100) and city income taxes, which are separate returns.

### Added (California income adjustments)

- `state_facts.CA(income_subtractions=..., income_additions=...)` takes the rest
  of the Schedule CA (540) Part I line 27 column B and column C totals for
  2024–2025 graph returns: the totals less the other-state bond interest in
  `taxable_exempt_interest`, the exempt part of `schedule_1_income` and the
  `state_wages` difference, which tenforty already enters. A negative total
  moves to the other Form 540 line as the instructions direct. These replace the
  income use of the deprecated `state_adjustment` (tenforty-s48h.84).

### Changed (California on the graph)

- California 2024–2025 Form 540 follows the form on the graph backend. Line 31
  is the published Tax Table row at $100,000 or less, and above that the Tax
  Rate Schedules with their Step 4 rounding. Line 32 adds the line 10
  dependent credits and the line 9 senior credits, and phases each group out
  separately on the AGI Limitation Worksheet. Money lines are whole dollars.
  Schedule CA no longer adds the federal QBI deduction back to income: federal
  AGI never subtracted it.
- California itemizing takes `state_facts.CA(itemized_deductions=...)` (Schedule
  CA (540) Part II line 29, before the comparison with the standard deduction). It is required when federal itemized expenses are
  present, under either federal election. Married/RDP filing separately returns
  report `ca.itemized_deductions.separate_spouse_consistent`, and refuse
  `spouse_65_or_older=True`.
- California's own alternative minimum tax (Schedule P) is not computed yet:
  graph California takes Form 540 line 61 as
  `state_facts.CA(alternative_minimum_tax=...)`, required with
  `incentive_stock_option_gains` (tenforty-s48h.86).
- California graph returns read `tax_exempt_interest` and `schedule_1_income`
  with the shared facts `state_facts.CA(taxable_exempt_interest=...)` and
  `taxable_other_income=...`, each required when its federal amount is nonzero
  (0 allowed): California taxes other states' bond interest and exempts state
  tax refunds, unemployment, California lottery winnings and Social Security.
  `state_facts.CA(state_wages=...)`
  (W-2 box 16) adds California-taxed health savings account contributions.
- California returns report `ca.schedule_ca.line_1.federal_wages`,
  `ca.schedule_ca.line_2.us_obligation_interest_taxed` and
  `ca.form_540.line_46.renters_credit_not_claimed` (OTS and graph), and
  `ca.schedule_p.alternative_minimum_tax_not_computed` for a California
  itemizer without line 61 (graph). [docs/states/CA.md](docs/states/CA.md)
  lists every California fact, assumption and gap.
### Changed (Arizona)

- Arizona 2024-2025 use the graph backend under `auto`. Entries and tax are
  whole dollars.
- Graph computes the age-65 exemption, the dependent tax credit (box 10a is
  the CTC qualifying-child count), the family income tax credit and, for 2025,
  the federal Schedule 1-A deductions Arizona allows.
- A federal qualifying surviving spouse now takes the head-of-household
  standard deduction, as Form 140 box 5 directs.
- A return with federal itemized expenses requires
  `state_facts.AZ(itemized_deductions=...)`.
- `state_facts.AZ(post_2011_long_term_capital_gains=...)` takes the 25%
  line 24 subtraction; the value is the amount from line 5 of the Form 140
  worksheet, taken as given. Without it, long-term gains are treated as acquired
  before 2012 and the return reports
  `az.long_term_gain.acquired_before_2012`.
- Arizona box 10a uses `num_ctc_dependents`, so a child under 17 without an SSN
  gets the $25 credit rather than $100.
- Not computed from natural inputs: the blind (line 39), other (line 40) and
  qualifying parent or grandparent (line 41) exemptions, and the increased
  standard deduction for charitable contributions (line 44; tenforty-s48h.88).
- Arizona graph returns read `tax_exempt_interest`: a nonzero amount requires
  `state_facts.AZ(taxable_exempt_interest=...)`, the part from other states'
  municipal bonds, which Form 140 line 15 adds (0 allowed, at most
  `tax_exempt_interest`).
- Arizona graph returns no longer tax all of `schedule_1_income`: a nonzero
  amount requires `state_facts.AZ(taxable_other_income=...)`, the
  Arizona-taxable part (0 allowed, at most a positive `schedule_1_income`); the
  rest, such as taxable Social Security (line 30), is subtracted. Form 140 has
  no subtraction for state income tax refunds. See
  [Arizona](docs/states/AZ.md).
- Arizona 2024-2025 returns with `taxable_interest` or `ordinary_dividends`,
  on OTS and graph, report `az.form_140.line_28.us_obligation_interest_taxed`:
  interest on U.S. obligations, which line 28 subtracts, is taxed because no
  input separates it (tenforty-s48h.91).

### Changed (New York on the graph)

- New York 2024–2025 IT-201 follows the form on the graph backend: line 39 is
  the published NYS tax table below $65,000 (New York AGI of $107,650 or less),
  the rate schedule with its printed bases above it, and the tax computation
  worksheets 1-16 above $107,650 of New York AGI. Line 36 takes $1,000 for each
  of `num_dependents`. Money lines are whole dollars. New York 2024 and 2025
  join graph scope.
- New York itemizing takes `state_facts.NY(itemized_deductions=...)` (Form
  IT-196 line 49), required when federal itemized expenses are present, under
  either federal election.
- New York married filing separately computes on the graph: the household
  credit takes `state_facts.NY(spouse_federal_agi=..., spouse_dependents=...)`,
  and without them claims none and reports
  `ny.household_credit.separate_spouse_not_supplied`.
- New York graph returns read `tax_exempt_interest`: a nonzero amount requires
  `state_facts.NY(taxable_exempt_interest=...)`, the part from other states'
  bonds, which IT-201 line 20 adds (0 allowed, at most `tax_exempt_interest`).
  It was ignored before.
- New York graph returns no longer tax all of `schedule_1_income`: a nonzero
  amount requires `state_facts.NY(taxable_other_income=...)`, the New
  York-taxable part (0 allowed, at most a positive `schedule_1_income`); the
  rest, such as taxable Social Security or a state tax refund, is subtracted
  on IT-201 line 31.
- `state_facts.NY(public_employee_414h_contributions=...)` adds W-2 414(h)
  contributions on IT-201 line 21. A NY return with wages and no such fact
  reports `ny.it201.line_21.no_414h_contributions`, on OTS as well.
- Every NY return, on both backends, reports
  `ny.it201.city_resident_tax_not_included`: `state_total_tax` is New York
  State tax only. See [New York](docs/states/NY.md).

### Changed (New Jersey on graph)

- New Jersey 2024–2025 uses the graph backend under `auto`. NJ-1040 gross
  income is built by category (wages, interest, dividends, business, Schedule
  NJ-DOP gains, rents), so a loss offsets nothing outside its category and
  federal adjustments no longer reduce it. Line 43 is the published Tax Table
  below $100,000 and the rate schedules above. `num_dependents` and the age
  boxes add the line 7, 10 and 11 exemptions.
- `state_facts.NJ(property_tax_deduction=..., medical_expense_deduction=...)`
  carry NJ-1040 lines 41 and 31; both are required when federal itemized
  expenses are present. Without them, graph returns report
  `nj.nj_1040.line_41.property_tax_deduction_not_claimed`.
- Nonzero `tax_exempt_interest` requires
  `state_facts.NJ(taxable_exempt_interest=...)`, the other-state part, on line
  16a; nonzero `schedule_1_income` requires `taxable_other_income`, the
  NJ-taxable part, on line 26. `property_tax_deduction` above $15,000 and a
  nonzero `state_adjustment` are refused.
- Optional `state_facts.NJ(state_wages=...)`, W-2 box 16, replaces
  `w2_income` on line 15. OTS and graph NJ returns report
  `nj.nj_1040.line_15.federal_wages` (box 1 used) and
  `nj.nj_1040.line_19.federal_gains` (no capital loss carryover adjustment).
  See [docs/states/NJ.md](docs/states/NJ.md).

### Changed (Ohio)

- Ohio 2024-2025 use the graph backend under `auto`. Married/Joint returns
  require `state_facts.OH(spouses_both_have_qualifying_income=...)`.
- Ohio's Business Income Deduction is computed from `self_employment_income`
  (the first $250,000, $125,000 married filing separately; 3% above), with
  modified AGI setting the exemption and credit limits.
- New `state_facts.OH(other_business_income=...)`: business income other than
  Schedule C. Required, 0 allowed, with `rental_income`.
- The $50 senior citizen credit is computed from the age-65 flags.
- `state_taxable_income` is IT 1040 line 5, the income tax base.
- Raw graph callers set `oh_it1040_SpousesBothQualify` (0 or 1, required on
  joint returns) instead of `oh_it1040_FilerQualifyingIncome` and
  `oh_it1040_SpouseQualifyingIncome`, which are removed.

### Added (tax-exempt interest)

- A state return with an income tax and nonzero `tax_exempt_interest` reports
  `state.tax_exempt_interest.not_added` in `assumptions`: the interest is not
  added to state income. No computed figure changes.

### Changed (Indiana)

- Indiana 2024-2025 use the graph backend under `auto`.
- IT-40 entries and tax are rounded half-up to whole dollars.
- `filer_65_or_older` and `spouse_65_or_older` (joint returns) add the Schedule 3
  age exemptions, including the $500 senior amount under the income limit.
- `num_dependents` adds $1,000 per dependent. Returns with dependents require
  `state_facts.IN(additional_exemption_children=...,
  first_time_additional_exemption_children=...)`. Passing `num_dependents`
  together with `dependent_exemptions` is refused.
- Indiana blind and adopted-child exemptions are not computed. A filer with
  either passes the full Schedule 3 line 7 total as `dependent_exemptions`
  instead of `num_dependents`.

### Changed (Pennsylvania graph)

- Pennsylvania 2024–2025 use the graph backend under `auto`. The graph PA-40
  now enters `self_employment_income` on line 4, both capital-gain terms on
  line 5 and `rental_income` on line 6, with losses kept within their class,
  and rounds each entry and line 12 to whole dollars, half up (PA-40 IN p. 4).
- A nonzero `tax_exempt_interest` requires
  `state_facts.PA(taxable_exempt_interest=...)`, the part from other states'
  obligations that PA taxes (added to line 2), and a nonzero
  `schedule_1_income` requires `state_facts.PA(taxable_other_income=...)`, its
  PA-taxable part (added to line 8). `incentive_stock_option_gains` is PA
  compensation at exercise (line 1a); a negative value is refused.
- The graph computes Schedule SP Tax Forgiveness, and `state_total_tax` is PA-40
  line 12 less the line 21 credit; `num_dependents` is the line 19b count. OTS
  still reports line 12.
- Married filing separately: `state_facts.PA(spouse_eligibility_income=...)` is
  required where the filer's own income allows forgiveness, and
  `state_facts.PA(separated_from_spouse=True)` selects the unmarried table;
  absent, the married table is used and reported as
  `pa.schedule_sp.married_table`.
- `state_facts.PA(state_wages=...)`, W-2 box 16, replaces `w2_income` on
  line 1a, so 401(k) and 403(b) deferrals are taxed. PA returns on both
  backends report `pa.pa_40.line_1a.federal_wages` when wages are nonzero and
  box 16 is not given, and `pa.pa_40.line_5.federal_gains` when a capital gain
  or loss is nonzero.
- Line 29 (overpayment) also subtracts line 27 (penalties and interest).
- PA joint returns with a business, gain or rental amount report
  `pa.pa_40.joint_class_household_totals` on the graph as on OTS.
- [docs/states/PA.md](docs/states/PA.md) is the first state page.

### Changed (Michigan)

- Michigan 2024-2025 use the graph backend under `auto`; OTS Michigan stays
  refused.
- MI-1040 line 9a exemptions are computed for the filer, the joint-return
  spouse and `num_dependents`; entries and tax are whole dollars.
- `filer_65_or_older` or `spouse_65_or_older` requires
  `state_facts.MI(subtractions=...)`, the MI-1040 line 13 total.

### Changed (Virginia)

- Virginia 2024–2025 uses the graph backend under `auto`. The Form 760 graph
  now follows the official lines: whole-dollar rate-schedule tax, the age
  deduction (income-based, or $12,000 flat with
  `state_facts.VA(filer_born_on_or_before_january_1_1939=True)` and its spouse
  counterpart), $800 age exemptions, $930 per `num_dependents`, the federal
  itemizing election, and the Spouse Tax Adjustment.
- **Virginia joint returns on graph require**
  `state_facts.VA(spouse_virginia_adjusted_gross_income=...)`, with no default;
  pass `0` for a one-earner couple. Under `auto` a VA Married/Joint call
  without it now raises. OTS never computes the adjustment.
- Itemizing signals on Virginia require `state_facts.VA(itemized_deductions=...)`
  (Virginia Schedule A line 19) unless the federal election is `Standard`.
  Virginia married filing separately with a 65-or-older box is refused unless
  that person was born on or before January 1, 1939: the income-based age
  deduction needs both spouses' income.
- Virginia `state_total_tax` is Form 760 line 18 less the nonrefundable line 23
  credit: the Credit for Low-Income Individuals or, for 2024, the
  nonrefundable earned income credit, whichever option is worth more. A
  refundable Virginia earned income credit is reported, not subtracted.
- A nonzero `schedule_1_income` requires
  `state_facts.VA(taxable_other_income=...)`, and a nonzero
  `tax_exempt_interest` requires `state_facts.VA(taxable_exempt_interest=...)`;
  optional `taxable_social_security` feeds line 5 and the age-deduction income
  test. [docs/states/VA.md](docs/states/VA.md) lists every Virginia fact,
  assumption and refusal.

### Changed (state itemized deductions)

- North Carolina and Maine 2024–2025 use the graph backend under `auto`.
  North Carolina married-filing-separately returns are refused until the spouse
  election is supplied by a supported contract. Itemizing signals require
  `state_facts.NC(itemized_deductions=...)` or
  `state_facts.ME(itemized_deductions=...)`; North Carolina requires its prepared
  amount even with the federal `Standard` election.
- Maine `Auto` reports `me.itemized_deductions.federal_optimum` in assumptions:
  its deduction follows the federal-only choice. Compare explicit `Standard`
  and `Itemized` returns when choosing the combined federal/Maine election.
- Maryland remains outside validated graph scope while its public total lacks
  a required local-tax input (`tenforty-scvq`).

### Added (graph form obligations)

- Mississippi's Graph bindings, state facts, refusal rules and planning ownership
  now come from the tax spec. The Python and browser calculator loaders verify
  each packaged graph against its generated manifest.
- Python's resolved raw runtime validates Mississippi's discrete inputs before
  conversion. The wrapper refuses negative or fractional counts, counts at
  or above `2**53`, Boolean inputs for numeric facts, and Boolean fact values
  outside 0 and 1. Planning requests cannot vary the migrated form's discrete
  nodes or its compatibility controls.

### Changed (graph runtime)

- Schema 3 gives Mississippi fact inputs runtime-owned presence, typed setters
  and explicit unset. Older v2 graphs remain readable. Use actual AGI and Head
  of Family fact inputs in place of the former `UseAGIFacts` and
  `UseHeadOfFamilyFact` controls. The prepared AGI and allocation controls
  continue to accept 0 and 1. Use `PreparedSpouseAGI` for a fractional raw
  prepared spouse column and `SpouseAGI` for the actual whole-dollar fact.
- Raw schema 3 setters refuse computed nodes, negative and fractional counts,
  Boolean values supplied to numeric facts, and counts or whole-dollar amounts
  outside their safe integer range. A negative Mississippi dependent count now
  raises `UnsupportedInputError` with `fact_value_domain`. Zero dependents still
  fails the Head of Family rule when eligibility applies.

### Fixed
- **OTS Massachusetts 2024 and 2025 now carries interest, dividends,
  self-employment income and rental income** (tenforty-r91.14). The MA_1 map
  passed only wages, so these inputs were dropped. They now reach Form 1 lines
  20, 6a and 7, and for 2024 and 2025 self-employment tax joins the line 11
  deduction (whole dollars). Values are pinned to the blind Massachusetts
  derivation (cases H, L, M). Short- and long-term capital gains stay refused:
  OTS has no Schedule D, and its No Tax Status test omits gains, so a low-wage
  return with large gains would owe nothing. OTS returns it would misprice are
  also refused: interest or dividends when line 19 plus Schedule B income passes
  the 4% surtax threshold, and for Single, Head of Household or joint returns
  whose exemptions exceed ordinary income. Filer/spouse 65 or older stays
  refused.
- **OTS Ohio 2024 and 2025 now read the exemption count** (tenforty-r91.11).
  The natural `OH_IT1040` maps left `Exemptions` empty, so OTS used 0 and
  dropped the per-MAGI personal exemption and the $20 exemption credit. The
  count is now the taxpayer, plus the spouse on a joint return, plus
  `num_dependents` (IT 1040 line 4). OTS taxable income now equals the archived
  official figure on every case it can express; its tax is the unrounded form
  of the printed whole-dollar tax and is pinned as a bounded strict departure
  in `tests/ots_oh_official_values_test.py`. Filing status stays unmapped
  (tenforty-r91.10).
- **OTS 2018 now reads `self_employment_income` and `rental_income`**
  (tenforty-s2gx). They were mapped to Schedule 1 lines 3 and 5, which the 2018
  template lacks (2018 numbers business income line 12 and rental real estate
  line 17), so the values were dropped; the 2018 map now sends them to `S1_12`
  and `S1_17` and the refusal added by tenforty-48hh no longer applies to them.
  A 2018 rental return matches the blind derivation
  (`docs/validation/derivations/federal-2018-se-rental.md`) only because OTS
  2018 computes no QBI deduction, so it lands on the outcome where the rental
  is not a qualified trade or business. 2018 Schedule C income still omits
  Schedule SE tax, its deduction and the QBI deduction, as 2019-2023 do; see
  Changed.

### Changed
- **OTS refuses nonzero `self_employment_income` for 2018-2023**
  (tenforty-nt4h). Schedule SE and Form 8995 are orchestrated only for 2024 and
  2025, so earlier years returned AGI, tax and total tax without self-employment
  tax, its deductible half or the QBI deduction (a $50,000 Schedule C return
  missed about $7,065 of tax). Calls that used to return a wrong figure now
  raise `UnsupportedInputError` under every `on_error` policy, on
  `backend="ots"` and `"auto"`; `backend="graph"` covers 2024-2025 only. Zero
  is unchanged. The record's values stay pinned as strict xfails with the
  refusal lifted. OTS before 2024 also computes no QBI deduction for rental
  income, which the 2018 rental test accepts as S2a or S2b because the section
  199A qualification is a fact no input carries. A nonzero `rental_income` on
  OTS 2018-2023 now records the assumption
  `federal.qbi.rental_not_qualified_ots_pre_2024` on the result (scalar and
  batch, `backend="ots"` and `"auto"`): OTS computes no QBI deduction before
  2024, so the computation excludes rental income from QBI and a rental that
  qualifies under section 199A may change the deduction and the tax (the 2018
  record case differs by $2,400 of tax). 2024-2025 do not include rental income
  in QBI either (tenforty-iprv). 2019-2023 accept `rental_income` too and are covered. The
  refusal message now says this integration cannot determine the Schedule SE
  and QBI amounts before 2024.

### Added (validation)
- **Official-value fixtures for 23 more graph states, 2024 and 2025**
  (tenforty-b72.12): AL, AR, AZ, CA, CT, DC, DE, IA, ID, KY, MI, MN, MT, ND,
  NE, NM, NY, OK, PA, RI, SC, UT and WV. 440 returns are pinned to blind
  derivations from each state's own forms, instructions and tax tables
  (`docs/validation/derivations/`), committed before any comparison with
  tenforty; 16 more are recorded as not expressible with public inputs. A
  second blind derivation of 56 of these returns (NY, CA, MN, CT, AL, IA, MT)
  agreed on every tax value.
- Each pinned quantity's graph departure is a bounded strict signature naming
  its bead, and the return stays out of `backend="auto"` scope while the bead
  is open. No state enters scope with this change.
- Limits: Kentucky's `state_total_tax` is mapped to Form 740 line 12, before
  credits, so its fixtures pin line 12 and cannot see the missing family size
  and age credits (tenforty-b72.68, tenforty-b72.69). Departures in quantities
  the fixtures do not pin, such as credits after the pinned line, are filed as
  beads without a signature. 32 new defects are filed (tenforty-b72.56 to
  b72.87), among them stale or copied tables (AR 2025 repeats 2024; SC 2024
  brackets; MN 2024 head-of-household standard deduction; OK joint brackets),
  missing exemptions and credits (MI, UT, OK, RI, AZ, NE, DE, KY), and DC's
  2025 standard deduction, which follows federal law where DC does not.
- The official-value judge accepts a permitted alternative only as an exact
  match, measures each signature from the outcome it names (the primary unless
  stated), and fails a return that matches a permitted outcome while a
  signature remains on it.
- Every income-tax state the graph covers now has official fixtures for 2024
  and 2025 except NH and LA 2025.

### Fixed
- **DC 2025 standard deduction keeps the DC amounts** (tenforty-b72.63): 15,000 / 30,000 / 22,500 per the 2025 D-40 booklet (pp. 4 and 13), not the federal OBBBA amounts 15,750 / 31,500 / 23,625, which DC does not adopt.
- **Oklahoma MFJ/HoH brackets match the Form 511 packet table** (tenforty-b72.79). The 3.75% bracket of the joint schedule ended at 12,200 (from a third-party site); the 2024 and 2025 packet Tax Tables and the p. 38 worksheet ($4,373 at $100,000) require 14,400. Joint and head-of-household tax was too high above 12,200, by $22 at $100,000.
- **Minnesota 2024 head-of-household standard deduction is 21,900** (tenforty-b72.70), as the 2024 Form M1 instructions print (p. 12), not 1.5 x 14,575 = 21,862.50.
- **South Carolina 2024 graph brackets use the SC1040TT thresholds** (tenforty-b72.80, still open). The 3% band ran 3,560 to 17,830 (schedule constant 677.36); the 2024 SC1040TT prices it from 3,460 to 17,330. The brackets imply a constant of 658.36 against the printed $659, so tax at and above $100,000 is $0.64 high before rounding; that remains, with the published $101,000 example pinned as a signature.
- **Arkansas 2025 graph tables carry the 2025 values** (tenforty-b72.56). `TablesAR2025.hs` repeated 2024: standard deduction 2,410 / 4,820 and bracket thresholds 5,499 / 10,899 / 15,599 / 25,699 (minus adjustments 409.86 and 281.37). It now uses the 2025 Indexed Tax Brackets sheet (5,599 / 11,199 / 15,999 / 26,399; 419.96 and 287.97) and the 2025 AR1000F instructions' standard deduction of 2,470 (Single, HoH, MFS, surviving spouse) and 4,940 (MFJ). Taxable income was $60 (Single, HoH) or $120 (MFJ) too high on every 2025 Arkansas return.
- **OTS NJ now taxes business profits and capital gains** (tenforty-r91.15).
  `self_employment_income` goes to NJ-1040 line 18 (net profits from business),
  and `short_term_capital_gains` with `long_term_capital_gains` go to line 19
  (net gains from disposition of property), for 2023-2025. NJ nets every sale on
  Schedule NJ-DOP with no short/long-term split, and a net loss in either line
  is no entry and offsets nothing else; OTS does both. Before, OTS NJ computed
  the return from wages, interest and dividends only, so these returns were
  under-taxed; 2025.14 refused a nonzero value of these inputs on OTS NJ, and
  that refusal is removed. The expected figures in
  `tests/ots_nj_gains_business_test.py` are an independent derivation from the
  NJ-1040 forms and instructions
  (`docs/validation/derivations/nj-gains-business-2023-2025.md`).
  - Limits: `self_employment_income` is taken as federal Schedule C net profit
    and entered unchanged. NJ-BUS-1 adjustments, the NJ-BUS-2 alternative
    business calculation and loss carryforwards are not modeled, nor are NJ-DOP
    basis or taxability differences from the federal gains.
  - Found while deriving them: OTS appears to price NJ taxable income that falls
    exactly on a tax-table row's lower edge as the row below. That was checked
    at $29,000, $53,000, $68,500 and $69,000 in 2023-2025, where the result is
    $1-$3 under the table. Upstream report 22, recorded as a strict signature;
    not patched.
- **OTS PA now taxes rental income** (tenforty-r91.21). `rental_income` goes
  to PA-40 line 6 (net income or loss from rents, royalties, patents or
  copyrights), 2023-2025. PA adds only a positive line 6 to total taxable
  income: a loss is reported and offsets no other class, and OTS does the same.
  Before, OTS PA computed the return without it, and 2025.14 refused a nonzero
  value on OTS PA; that refusal is removed. The expected figures in
  `tests/ots_pa_rental_test.py` are a blind derivation from the PA-40 and
  PA-40 E instructions for 2024 and 2025
  (`docs/validation/derivations/pa-rental-2024-2025.md`); 2023 maps the same
  line but has no independent figures.
  - Limits: the amount is the household total, so on a joint return where one
    spouse has a rental loss and the other income, OTS nets them, which PA does
    not allow. Such a return reports `pa.pa_40.joint_class_household_totals`
    in `result.assumptions`, as for business income and gains.
- **OTS NJ now takes dependents, the 65-or-older exemption and rental income**
  (tenforty-r91.20), 2023-2025. NJ-1040 lines 10 and 11 ($1,500 each) are fed
  from the same split as the federal child tax credit: `num_ctc_dependents`
  (every dependent when unset) to line 10, the other dependents to line 11. The
  two lines carry the same $1,500, so only the total count changes the tax; a
  child 17 or older who is not a CTC child counts on line 11. `filer_65_or_older`
  and, on a joint return, `spouse_65_or_older` give the $1,000 line 7 exemption
  each. `rental_income` goes to line 23; a net loss is no entry and reduces no
  other income, as the form says. 2025.14 refused a nonzero value of these
  inputs on OTS NJ, and that refusal is removed. 2024 and 2025 expected figures
  in `tests/ots_nj_exemptions_rental_test.py` are an independent derivation
  (`docs/validation/derivations/nj-exemptions-rental-2024-2025.md`); 2023 has no
  such record, so its tests assert only direction.
  - Reported assumption `nj.nj_1040.age_65_from_federal_flag` (OTS NJ,
    2023-2025, when an age flag reaches line 7): the federal flag is taken as
    NJ age 65 by December 31, so a filer or spouse born January 1 of 1959, 1960
    or 1961 (2023, 2024, 2025) qualifies federally but not for NJ line 7, and
    the exemption is $1,000 too high for that person. Not refused, since the
    flag carries no birth date.
  - Limits: the line 12 college-student exemption, the line 8 blind/disabled
    and line 9 veteran exemptions, and NJ-BUS-1 Part IV adjustments to rental
    income are not modeled. Every scenario in the derivation lands exactly on a
    tax-table row edge, so its tax is a strict NJ-OTS-TABLE-ROW-EDGE signature
    (upstream report 22) rather than an exact match; taxable income matches
    exactly.
- **OTS PA now taxes business income and capital gains** (tenforty-s48h.46).
  `self_employment_income` goes to PA-40 line 4 (net income from the operation
  of a business), and `short_term_capital_gains` with
  `long_term_capital_gains` go to line 5 (net gain from the sale of property),
  for 2023-2025. PA nets gains and losses within the class with no
  short/long-term split, and a class loss reduces no other class; OTS does
  both. Before, OTS PA computed the return from compensation, interest and
  dividends only, so these returns were under-taxed; 2025.14 refused a nonzero
  value of these inputs on OTS PA, and that refusal is removed. The expected
  figures in `tests/ots_pa_business_gains_test.py` are an independent
  derivation from the PA-40 instructions
  (`docs/validation/derivations/pa-business-gains-2023-2025.md`).
  - Limits: `self_employment_income` is taken as federal Schedule C net profit
    and the gains as federal gains, unchanged; PA Schedule C and basis
    differences are not modeled. The inputs are household totals, so on a joint
    return where one spouse has a business or gain loss and the other a profit,
    OTS nets them, which PA does not allow (each spouse's loss is ignored
    against the other's income).
  - Such a joint return now reports that reading in `result.assumptions` as
    `pa.pa_40.joint_class_household_totals`: on OTS, for PA Married/Joint
    2023-2025 returns with a nonzero `self_employment_income`,
    `short_term_capital_gains` or `long_term_capital_gains`. It is not refused,
    because household totals cannot show the spouses' split. Per-spouse PA
    class inputs are tenforty-s48h.75.

### Changed (graph JSON schema version 2: exact literals)
- **Graph values are exact rationals from the spec** (tenforty-yxun.3). In the
  Haskell spec, every literal, rate, bracket threshold and rate, phase-out and
  tax-table parameter is a `Rational`, so a source literal `0.044` is exactly
  `11/250` and never passes through a binary float. `percent p` is exactly
  `p/100`, the same value as `rate (p/100)`. Under Double they disagreed:
  `percent 4.4` was not the double nearest 0.044.
- The graph JSON carries each value as `{"n": "<integer>", "d": "<positive
  integer>"}` in lowest terms. `meta.schema_version` is 2. An unbounded top
  bracket is an explicit `null` threshold (spec: `TopBracket`), replacing the
  `1e12` sentinel.
- The Rust loader converts each exact value to the nearest f64 (ties to even)
  at load, so the runtime still computes in f64 at this stage. It rejects the
  old numeric format, a missing or older schema version, malformed integers,
  zero or negative denominators, and an unbounded bracket that is not last.
  Graph JSON from earlier releases must be regenerated.
- No computed figure changes for incomes up to $1,000,000,000,000. Every one
  of the 19,896 exact scalars in the shipped graphs converts to the same
  double as before; the only scalars removed are Oregon's 20 `1e12` cap
  literals, from a `min(midpoint, 1e12)` its tax-table branch (taxable
  income under $50,000) never reaches. A before/after evaluation of 1.38M
  named-node values found no difference.
- Above $1e12 a bracket table's top band is now one product,
  `(income - last threshold) * rate`, where the sentinel version stopped at
  1e12 and added an extension at the same rate. Exactly the two are equal. In
  f64 they differ by rounding: on the 2025 Single federal table, by -$8 at
  $1e17 and +$64 at $1e18. Both stay within one ulp of the exact tax, and
  neither is reliably closer. The exact runtime (tenforty-yxun.4) removes the
  difference.
- `Graph.to_json` writes the exact value of each loaded double, not the spec's
  source literal (`11/250` saves as its binary fraction), and saves `-0.0`
  as `0`. Use the spec compiler, not load-and-save, to produce graphs.

### Added (Windows)
- **Windows wheels, graph backend only.** `pip install tenforty` on Windows
  x86_64 (CPython 3.10–3.15) now installs a prebuilt wheel with the graph
  backend and without OTS, which still crashes when built for Windows
  ([Windows build research](docs/windows-build-research.md)).
  - With no backend argument, Windows calls follow `backend="auto"`:
    supported 2024–2025 federal-only returns and in-scope state returns compute
    on graph. Graph scope, input restrictions and required facts still apply.
  - Supported calls that need OTS, including 2018–2023 returns, explicit
    `backend="ots"` and `evaluate_form`, raise `BackendUnavailableError`
    before computing. Routing refusals come first. For example, asking
    OTS for Illinois raises `UnsupportedReturnError`.
  - The README's Installation section says which of its examples need OTS.
  - CI runs the graph-only suite on Windows (Python 3.10 and 3.15), tests an
    installed wheel and a wheel built from the sdist, and smoke-checks every
    Windows wheel it builds.

### Fixed (testing)
- The tests and the OTS binding generator (`ots/amalgamate.py`) open every
  text file as UTF-8, so they read the same on Windows, where Python before
  3.15 defaults to the locale's code page. The generated binding is unchanged.

### Fixed (graph state slopes)
- **Graph `marginal_rate`, `marginal_rates` and `solve_for_income` answer
  state-dependent outputs again**: the state outputs, `total_tax` on a state
  return, and raw state node names, on the public functions and the
  `GraphBackend` gradient, gradients and solve methods (tenforty-s48h.76).
  Whole-dollar rounding (`roundE`) compiled to `floor(x + 0.5)`, whose slope is
  zero, so every wage path to IL, MS and OR tax, and to ME, NC and OH tax,
  read a zero state slope. It now compiles to the whole-dollar quantize, which
  rounds half up exactly as before and passes the underlying rate through.
  2024 and 2025 Single wages of $120,000 now give IL 4.95%, MS 4.7% (2024) and
  4.4% (2025, with `allow_unvalidated=True`), and OR 8.75%. No computed tax value changes.
- Known limit: a planning slope through a stepwise phase-out (`floorE`:
  California's exemption credit and FTB 3506, federal Forms 2441 and 8812,
  Schedule 1-A) still reads zero (tenforty-s48h.78).
- Known limit: `solve_for_income` uses Newton steps, and on a whole-dollar
  stepped total it can cycle across a step without landing
  (tenforty-s48h.79). That weakness predates this change, which shifts where
  it bites. Solving from $50,000 for the value at $120,000.50 now works for
  every state-only and raw state node output (impossible before, with a zero
  slope) and for 2025 OR Married/Joint `total_tax`. It no longer converges for
  2024 OR Married/Joint `total_tax`, which converged before.
- The MS Married/Joint spouse-ownership refusal for income derivatives and
  solves is unchanged.
- The browser calculator shows state and combined next-dollar slopes on state
  returns (`state_slopes.available` is true); the `state-slopes` limitation is
  gone.

### Removed
- Graph schema: removed the unused `abs` and `clamp` operations from Rust and
  the Haskell compiler. Loading graph JSON containing either now fails with an
  `unknown variant` error naming the operation. No shipped graph uses them;
  computed figures for shipped forms are unchanged.
- Contributor tooling: removed the unused graph JIT and Makefile targets
  `graph-build-jit`, `graph-test-jit`, `graph-bench`, and `graph-throughput`.

## [2025.14] - 2026-11-07
### Changed (default backend)
- **The default backend is `"ots"` again**, in `evaluate_return`,
  `evaluate_returns` and `tenforty.backends.get_backend`, reverting 2025.13's
  `"auto"` default. A call that names no backend computes on OTS in every
  year: federal returns for 2018–2025, and for 2024–2025 AZ, CA, MA, MI, NC, NJ,
  NY, OH, OR, PA, VA and the states without an income tax; any other state
  raises.
  - The graph backend is opt-in (`backend="graph"` or `backend="auto"`). It is
    incomplete: so far validated for 2024 and 2025 federal-only returns and for
    IL, MS and OR plus the eight states without an income tax (AK, FL, NV, SD,
    TN, TX, WA, WY). Other states refuse unless `allow_unvalidated=True`,
    because they aren't validated yet (tenforty-s48h).
  - **To keep 2025.13's results, pass `backend="auto"`.** It routes exactly as
    the 2025.13 default did; `"auto"`, its graph scope and its refusals are
    unchanged.
  - A 2024–2025 return in a state OTS lacks (IL, MS, CO and others) now raises
    `UnsupportedReturnError` under the default, naming the graph remedy:
    `backend="graph"` for a state in graph scope (IL, MS), and
    `backend="graph"` with `allow_unvalidated=True` for one outside it (CO).
  - On a graph-only install (`TENFORTY_GRAPH_ONLY=1`), every call on the
    default raises `BackendUnavailableError`; pass `backend="auto"` or
    `backend="graph"` there.
  - See [Migrating between backends](docs/migrating-to-graph-default.md).

### Changed (explicit graph refuses unvalidated states)
- **`backend="graph"` refuses a state return outside graph scope** with
  `UnsupportedReturnError`, before computing and under every `on_error`, naming
  the exclusion reasons, unless the caller passes the new keyword-only
  `allow_unvalidated=True`. It used to compute any state silently: a 2025
  California Married/Joint return with $100,000 of wages and two dependents
  gave $2,079.06 of state tax on graph against OTS's $1,130, because graph
  California does not yet apply the dependent exemption credit
  (tenforty-b72.54).
  - The rule covers `evaluate_return`, `evaluate_returns` (one such row refuses
    the whole batch before any row runs), `marginal_rate`, `marginal_rates`,
    `solve_for_income` and `get_backend`. Federal-only returns and states in
    graph scope (IL, MS, OR and the states without an income tax) need no
    opt-in. `allow_unvalidated` has no effect on `"ots"` or `"auto"`.
  - Refusal messages that point to graph for a state outside graph scope now
    name the opt-in (`backend='graph' with allow_unvalidated=True`).

### Changed (OTS refuses what it would compute wrongly)
- **Every Michigan return is refused on OTS**, 2024 and 2025, with
  `UnsupportedReturnError`, under the default and `backend="auto"`, before
  computing. tenforty's MI_1040 map passes no exemption count, so OTS Michigan
  applied no MI-1040 line 9a exemption to anyone (tenforty-s48h.45,
  tenforty-r91.10). Graph Michigan has the same defect and is not validated;
  `backend="graph"` refuses it unless `allow_unvalidated=True`.
- **OTS refuses state inputs its maps do not deliver** with
  `UnsupportedInputError`, before computing and for the whole batch, where it
  used to compute the state tax without them. Zero passes; an input the state
  does not use is never refused. The full table, with each form line and bead,
  is in [Migrating between backends](docs/migrating-to-graph-default.md#ots-refuses-state-inputs-its-maps-do-not-deliver):
  - MA_1: short- and long-term capital gains and filer/spouse 65 or older, and
    the other income inputs for 2018 to 2023 (tenforty-r91.14);
  - NJ_1040: self-employment income and capital gains (tenforty-r91.15),
    `num_dependents`, filer/spouse 65 or older and rental income
    (tenforty-r91.20);
  - PA_40: self-employment income and capital gains (tenforty-s48h.46); rental
    income (tenforty-r91.21) was refused too until its map landed;
  - VA_760: filer/spouse 65 or older and itemizing (tenforty-r91.16), and
    `num_dependents` (tenforty-r91.22);
  - NC_D400: itemizing (tenforty-r91.17);
  - AZ_140: `num_dependents` and filer/spouse 65 or older (tenforty-s48h.51).
  - On VA and NC, the itemizing inputs (`federal_itemized`,
    `itemized_deductions`, `state_and_local_taxes`) pass with
    `standard_or_itemized="Standard"`.

### Changed (graph planning refuses state-dependent outputs)
- **`marginal_rate`, `marginal_rates` and `solve_for_income` refuse any output
  that depends on the state return**, with `UnsupportedReturnError`, for every
  state: the state outputs, `total_tax` on a state return, and raw state node
  names. Graph state derivatives read zero for IL, MS and OR although their
  state tax moves with income (tenforty-s48h.76); for 2025 Single wages of
  $85,000 the IL total-tax rate came out at the federal 0.22. Federal outputs
  keep working, with or without a state. `allow_unvalidated` does not lift
  this refusal. The `GraphBackend` gradient, gradients and solve methods apply
  it too.

### Changed (every public entry point applies the refusals)
- `GraphBackend` and the object `get_backend("graph")` returns apply the scope
  rule in `evaluate`, `evaluate_batch`, `gradient`, `gradients` and `solve`,
  each taking `allow_unvalidated`. `OTSBackend.evaluate`,
  `get_backend("ots").evaluate` and `core.evaluate_natural_input_form` apply
  the Michigan refusal and the undelivered-input refusals. Before, these
  objects computed what `evaluate_return` refused.
- **`allow_unvalidated` must be `True` or `False`**: any other value, the
  string `"False"` included, raises `TypeError` instead of opting in.
- Graph Michigan's refusal names its known defect (tenforty-s48h.45).

### Changed (browser calculator)
- The calculator offers federal-only returns and the validated states only
  (IL, MS, OR and the eight states without an income tax), 2024 and 2025; a
  shared link to another jurisdiction is refused, and `BrowserTaxRuntime`
  computes one only with `allowUnvalidated: true`. The tagline says "so far,
  validated for" instead of "Federal + all 50 states + DC".
- State and combined next-dollar slopes are withheld on state returns until
  tenforty-s48h.76 is fixed; federal slopes and the tax curve remain.

### Changed (documentation)
- The README, the Colab demo, the evidence summary, error handling, state facts
  and the migration guide (now "Migrating between backends") describe the OTS
  default and the graph opt-in. The README's `marginal_rates` example and the
  autodiff planning example (`examples/autodiff_planning.py`,
  `docs/autodiff-applications.md`) use a federal-only return instead of an
  unvalidated California one; their figures and benchmark timings were
  regenerated, and the example's test now checks structure and signs only.
- Known: graph `marginal_rate(s)` report a zero state slope for IL, MS and OR,
  although their state tax moves with income (tenforty-s48h.76).
- `scripts/smoke_installed.py` smoke-checks graph on Illinois, which is in graph
  scope, and OTS on California.

## [2025.13] - 2026-11-06
### Changed (default backend)
- **The default backend is now `"auto"`**, in `evaluate_return`,
  `evaluate_returns` and `tenforty.backends.get_backend`. A call that does not
  pass `backend` computes 2024 and 2025 returns on the graph backend when the
  return is federal-only or its state is in graph scope, and on OTS otherwise
  (OTS for every 2018-2023 return). An out-of-scope state OTS does not compute
  raises `UnsupportedReturnError` naming the reason, where the old default
  raised for any state OTS does not compute. See
  [Choosing a backend](docs/error-handling.md#choosing-a-backend), and
  [Migrating to the graph default](docs/migrating-to-graph-default.md) for
  every difference you can expect between `"ots"` and `"auto"` and how to
  check your own workload.
  - **Rollback:** pass `backend="ots"` to compute on OTS, as the old default
    did. It rolls back the engine, not every earlier contract: the deduction
    election, the frame schema and the error behavior changed for both
    backends. An explicit `"ots"` or `"graph"` is never reinterpreted.
  - Results for 2024-2025 calls that relied on the default can change, because
    graph and OTS do not compute every return identically.
  - The OTS-only package (`TENFORTY_WITHOUT_GRAPH=1`) has no graph backend, so
    under the new default a 2024-2025 return that `"auto"` routes to graph
    raises `BackendUnavailableError` there instead of falling back to OTS.
    Pass `backend="ots"` with that package.
  - `marginal_rate`, `marginal_rates` and `solve_for_income` take no `backend`
    argument; they run on the graph backend, as before.
  - The README opens with a routing table of which backend computes each
    return, and its examples are run by `tests/readme_examples_test.py`, so
    the outputs it shows cannot drift. The AMT example no longer counts the
    AMT twice. [Evidence summary](docs/evidence-summary.md) replaces the IRS
    Validation page as the account of what is independently checked.

### Added
- **The federal earned income credit** (graph backend, 2024-2025):
  `federal_earned_income_credit`, Form 1040 line 27 (2025: line 27a). It is
  read from the EIC Table, as the worksheets direct, and every row of the
  published 2024 and 2025 tables is checked at $0. Refundable, so it is a
  payment and not part of `federal_total_tax`; `None` on OTS.
  - New keyword-only inputs: `num_eitc_children` (EIC qualifying children),
    `eitc_eligible` (the filer meets the EIC conditions the inputs cannot
    show: valid SSNs, not another taxpayer's qualifying child, and the rest
    of Pub 596 Rules 2, 4, 5 and 10; with no qualifying child, also all of
    Rule 11, where one person, the filer or a joint spouse, is at least 25
    and under 65 by Rule 11's own birth-date bounds, and Rules 12-14) and
    `tax_exempt_interest` (Form 1040 line 2a, investment
    income for the EIC limit). Nullable batch columns, except
    `tax_exempt_interest`, which is a float.
  - **No default guesses the credit.** `eitc_eligible=False` gives 0;
    `eitc_eligible=True` with `num_eitc_children` computes it; otherwise
    `federal_earned_income_credit` is `None`, "not determined", while
    `federal_total_tax`, which the credit never enters, is computed as usual.
    The EIC child count is never inferred from `num_dependents` or the child
    tax credit count: a noncustodial parent claiming the child tax credit
    under Form 8332 cannot claim that child for the EIC.
  - `filer_65_or_older` and `spouse_65_or_older` never affect the EIC. They
    follow the standard deduction's birthday convention (a January 1 birthday
    counts as 65), and they cannot say whether one spouse meets both of Rule
    11's age bounds.
  - `marginal_rate(s)` and `solve_for_income` raise `UnsupportedInputError`
    for an output that reads an undetermined credit (found from the resolved
    graph, so raw node names are covered too), rather than treating it as 0.
    `federal_total_tax` is unaffected.
  - Earned income is computed (wages, the line 1i combat pay election, and net
    self-employment earnings less the deductible half of SE tax) and now also
    feeds Schedule 8812 line 18a, which was an unset input.
  - Married filing separately gets 0: the separated-spouse exception (Pub 596
    Rule 3) is not modeled.
  - **Missouri graph returns now need the EIC facts.** MO-1040 line 9
    subtracts the computed EIC, so a graph MO return without `eitc_eligible`
    (or with `eitc_eligible=True` but no `num_eitc_children`) raises
    `UnsupportedInputError` before evaluation, under every `on_error` and for
    the whole batch. Pass `eitc_eligible=False` for a filer who cannot claim
    the credit.
- **`federal_itemized`: itemized deductions with an explicit AMT amount
  (tenforty-nuc6).** `evaluate_return`, `evaluate_returns`, `marginal_rate(s)`
  and `solve_for_income` take
  `federal_itemized=tenforty.FederalItemized(regular_tax=..., amt=...)`. Both
  amounts are prepared, net of every federal limit, and exclude the taxes
  `state_and_local_taxes` carries. `regular_tax - amt` enters AMTI only when
  the return itemizes. Both are required: there is no assumed AMT treatment.
  Both backends honour it, which resolves ledger entry F12 for this input; the
  two engines' other known differences remain. Blind derivations from IRS
  sources witness every OTS year (2018–2025) and both graph years. See
  [Itemized deductions](docs/itemized-deductions.md).
  - **Batch frames** gain `federal_itemized_regular_tax` and
    `federal_itemized_amt` input echo columns at the parameter's signature
    position. They are null when the model is not supplied.
  - **OTS limits.** OTS refuses, before evaluation:
    - `amt` above `regular_tax`;
    - any nonzero model for Arizona, California and New York, whose OTS
      programs read the federal Schedule A by line.
- **`state_facts`: explicit state-specific facts, and reported assumptions.**
  `evaluate_return`, `evaluate_returns`, `marginal_rate(s)` and
  `solve_for_income` take `state_facts=`, typed per-state models from
  `tenforty.state_facts` (first: `OH(spouses_both_have_qualifying_income=...)`).
  `tenforty.state_facts.available(state, year)` lists the facts for a return.
  See [State facts](docs/state-facts.md).
  - **Required facts.** Where a default would guess between two common
    situations with a material effect, there is none: graph Ohio
    Married/Joint returns now raise `UnsupportedInputError` naming the fact
    and how to pass it, where they used to compute with no joint filing
    credit. Both values compute: `False` gives no joint filing credit, and
    `True` applies the credit's percentage, cap and 2025 MAGI limit. OH is
    kept outside `backend="auto"` scope by design, so default callers never
    meet the requirement.
  - **`assumptions` output.** `InterpretedTaxReturn.assumptions` lists the
    recorded conventions a computation used because no input supplied them;
    `None` on a failed return. `evaluate_returns` frames gain a `state_facts`
    input echo column (canonical JSON, or null) and an `assumptions` column
    (a list of each record's canonical JSON, `[]` if none, null on failure)
    after the numeric outputs.
  - **Massachusetts joint returns now report the one-earner convention**
    (`ma.form_1.line_11.one_earner`) on both backends: Form 1 line 11 is capped
    at one person's $2,000 because `w2_income` is a household total. No
    computed value changes; the convention was silent before.
- **[Migrating to the graph default](docs/migrating-to-graph-default.md):** every
  caller-visible change on the way to `backend="auto"` as the default, the
  rollback (`backend="ots"`), and each known OTS/auto difference. A
  compatibility corpus (`tests/graph_default_compat_test.py`) runs the same
  public calls both ways and requires every difference to be one of them.
- **Graph state scope for `backend="auto"`.** A state return goes to graph only
  when its known graph-side defects are closed and official-value fixtures
  support it: for 2024-2025, Illinois, Mississippi, Oregon and the eight states
  without an income tax. Maryland, Maine and North Carolina stay outside it
  pending the itemized-deduction contract (tenforty-nuc6). Ohio stays outside
  by design: its graph Married/Joint return requires the explicit
  `state_facts` joint-credit fact, so admitting it would make `"auto"` raise
  for those callers, and admitting it is a separate decision. Other states
  route to OTS where OTS computes them, and otherwise
  raise `UnsupportedReturnError` naming the open defect or the missing
  evidence. `backend="graph"` ignores scope. See
  [graph state scope](docs/error-handling.md#graph-state-scope-under-auto).
- `backend="auto"` selects the backend by tax year: graph for 2024-2025 (within
  graph state scope), OTS for 2018-2023. An explicit `"ots"` or `"graph"` is
  never reinterpreted. `evaluate_return`,
  `evaluate_returns` and `get_backend` share one selector; a mixed-year batch
  is split by year and keeps its row order.

### Added (testing)
- A `requires_ots` test marker, and `pytest --graph-only`, which deselects
  those tests on a graph-only install. A case parametrized with
  `backend="ots"` or `engine="ots"` is marked automatically; `without_ots`
  overrides that for a test that is refused or routed before evaluating. CI runs the suite
  on a graph-only install, and builds and smoke-checks a graph-only wheel from
  the sdist (`scripts/smoke_installed.py --expect-backends graph`).

### Deprecated
- **`itemized_deductions`.** A nonzero value emits
  `LegacyItemizedDeductionsWarning` (a `DeprecationWarning`), once per call.
  - **Numbers.** Each backend keeps its shipped numbers (OTS adds the amount
    back for the AMT; graph allows it). Mike approved this as a compatibility
    exception, not an AMT default.
  - **Reporting.** Every return whose Form 1040 itemizes reports the
    convention in `assumptions` as `federal.itemized_deductions.legacy_amt`.
  - **Conflicts.** Combining it with `federal_itemized` raises `ValueError`.
  - **Derivatives.** It cannot be a derivative or solve axis of a call that
    passes `federal_itemized`.
  - **Removal.** It goes in the first release after the North Carolina,
    Maryland and Maine itemized slices and the OTS Arizona/California/New York
    follow-ups. Each backend's old number can be reproduced with the labelled
    recipes in the docs.
### Changed (both backends)
- **`standard_or_itemized` gains `"Auto"`, now the default, and `"Standard"`
  forces the standard deduction.** `"Auto"` takes the larger of the standard
  deduction and Schedule A, which is what `"Standard"` used to mean.
  `"Standard"` now takes the standard deduction even when Schedule A is larger
  (IRC 63(e)); `"Itemized"` still forces Schedule A. The choice also sets Form
  6251 line 2a and the Form 8995 taxable-income cap.
  - **Migration:** callers who use the default see no number change. Callers
    who pass `"Standard"` explicitly and give a Schedule A larger than the
    standard deduction now get the standard deduction; pass `"Auto"` for the
    old result.
  - On OTS, a forced `"Standard"` with nonzero `itemized_deductions` or
    `state_and_local_taxes` raises `UnsupportedInputError` for Arizona,
    California and New York, whose OTS programs build their own itemized
    deduction from the federal Schedule A.
  - The browser contract's choice input gains `"Auto"` (encoded 0, the
    default); `"Standard"` is encoded -1. The graph input
    `us_1040_ForceItemized` is renamed `us_1040_DeductionChoice`.
  - See [the deduction-choice contract](docs/deduction-choice-contract.md).
- **`state_adjustment` is deprecated.** Its meaning depends on the state and the
  backend (OTS CA: a Schedule CA Part II itemized addition; graph CA: a Part I
  income addition; graph AL: the standard deduction amount; ignored or refused
  elsewhere), so a nonzero value now emits a `DeprecationWarning`. No mapping
  changed. AL stays out of `backend="auto"` graph scope until it is resolved
  (tenforty-yu51); CA stays out until it and CA's other open graph defects
  (tenforty-b72.54, tenforty-tj2.20) are resolved.
- **`evaluate_returns` frames now have one declared schema.** Columns are the
  inputs in signature order, then the `InterpretedTaxReturn` fields, with
  declared dtypes, for both backends, both modes, and empty, failed and
  mixed-engine batches. See [the frame](docs/api-reference.md#the-evaluate_returns-frame).
  - **Float inputs passed as whole numbers are now Float64, not Int64.** For
    example `w2_income=[50000, 60000]` used to give an Int64 `w2_income`
    column on OTS. Values are unchanged; code that relied on an integer dtype
    must cast.
  - Graph frames (opt-in) change more: they now match OTS. The derived
    `schedule_se_ss_wages` column is gone; `dependent_exemptions`,
    `state_adjustment` and the Schedule 1-A inputs are always present;
    `qbi_is_sstb`, `filer_65_or_older` and `spouse_65_or_older` are Boolean,
    not Float64; the column order is fixed; cross rows follow signature order
    (filing status before income), as OTS's do; and inputs echo the request
    rather than normalized values (`ordinary_dividends` is no longer lifted to
    `qualified_dividends` in the frame).
  - An empty input list gives an empty frame with the full schema.
- **A failed computation under `on_error="warn"` or `"ignore"` now returns NaN
  in every output field, never zeros.** The graph backend used to return an
  all-zero return, indistinguishable from a real $0 return. A failed row in
  `evaluate_returns` keeps its place and input columns, with NaN outputs. See
  [Failures and on_error](docs/error-handling.md#failures-and-on_error).
- On OTS under warn/ignore, a non-zero OTS exit and a failed required
  subordinate form (Schedule SE, Forms 8812, 8959, 8960, 8995, 6781) now fail
  the return. Before, OTS's output after a non-zero exit was used, and a failed
  subordinate form was skipped, giving a wrong nonzero return.
- Requests no backend can serve raise before evaluation under every
  `on_error` policy: `backend="graph"` for 2018-2023 raises
  `UnsupportedReturnError` (a `ValueError`) instead of `FileNotFoundError`, and
  a graph refusal of a nonzero input raises `UnsupportedInputError` (still a
  `NotImplementedError`) instead of returning zeros under warn/ignore. A batch
  is checked whole before any row runs.
- A backend that is not installed raises `BackendUnavailableError` (an
  `ImportError`, still a `RuntimeError`).
- An unknown `on_error` value raises `ValueError` instead of behaving like
  `"ignore"`.
- **The four rate fields are now `float | None`.** `federal_tax_bracket`,
  `federal_effective_tax_rate`, `state_tax_bracket` and
  `state_effective_tax_rate` are `None` when the rate is not defined, where they
  used to be `0.0`. That covers a return with no state, a state bracket that
  is not reported (OTS prints one only for CA, NJ, NY, OH, OR and VA, and the
  graph reports the same six), and an effective rate whose taxable income is
  zero or negative. A real 0% stays `0.0`. `NaN` still means a failed return.
  In `evaluate_returns` these columns are `Float64` with nulls.
- An effective rate is the returned tax as a percent of **taxable income**
  (federal Form 1040 line 15, or the state's taxable-income line), on both
  backends. On OTS it is now computed from the returned fields rather than
  taken from OTS's printed line, which used pre-credit state tax rounded to
  0.1% (OR at $85,000: 8.3% printed, 8.0062% of the tax actually returned), so
  every OTS state with a taxable income now has one. The README called it a
  percentage of AGI, which was wrong.

### Fixed (graph backend)
- The graph resolver follows an import of a line that itself imports another
  form's line. It used to stop at the first hop and leave a dangling operand.
  Each year's graph has two such chains: Missouri line 9 reads Form 1040 line
  27 (the EIC), and the EIC's investment income reads Form 1040 line 7
  (Schedule D line 21). A cycle of imports is a compile error.
- `federal_tax_bracket` is the rate-schedule bracket that holds taxable income.
  It used to be hard-coded to 0. Income exactly at a threshold stays in the
  lower bracket, as the schedules' "over X but not over Y" wording requires.
  The rate comes from the same bracket table that computes the tax. It is the
  statutory bracket, not `marginal_rate()`, which is the derivative of the
  computed tax.
- `federal_effective_tax_rate` divides by taxable income, as OTS does. It used
  to divide by AGI.
- `state_effective_tax_rate` is computed for graph states. It used to be 0.
- `marginal_rate()` and the gradients no longer report 10-12% on qualified
  dividends or capital gains that fall inside the 0% band when the Qualified
  Dividends and Capital Gain Tax Worksheet's line 23 equals line 24 (taxable
  income and line 5 in the same Tax Table row); they report 0, the right-hand
  rate. Computed as printed, lines 9-21 left a floating-point residue that put
  line 23 a few ulps above line 24. The spec now computes those lines in an
  algebraically equal form whose tie is exact. Tax values are unchanged beyond
  floating-point rounding (at most 6e-11 dollars across 20,000 sampled returns).
- Massachusetts Form 1 line 10 is built from the federal income lines instead
  of federal AGI, so interest, dividends and capital gains go through Schedules
  B and D (short-term gains at 8.5%, Massachusetts loss netting, excess
  exemptions) and federal-only adjustments no longer reduce Massachusetts
  income. Line 11 (up to $2,000) is derived. `state_adjusted_gross_income` for
  MA is now line 10, as on OTS.
- Maryland Form 502 line 21 now uses the mandatory Maryland Tax Table below
  $100,000 of taxable income (Instruction 17), as published, instead of the
  unrounded rate schedule; Worksheet 17A still applies to the cent at
  $100,000 and above. Every one of the table's 2,001 rows is checked
  (tenforty-tj2.20). Maryland stays outside `backend="auto"` scope pending the
  itemized-deduction contract (tenforty-nuc6).
- Maine Form 1040ME line 20 uses the published Maine Income Tax Table below
  $100,000 of taxable income and the printed rate schedule (whole-dollar
  bracket bases), in whole dollars, at and above it, instead of the unrounded
  bracket integral. The line 17 and line 18 phase-out worksheets enter line 5
  to four places, rounded half up, with whole-dollar lines 7 and 8, and every
  Form 1040ME money entry (including federal AGI on line 14) is rounded to
  whole dollars before the worksheets and the table lookup. Every
  table row is checked. Maine stays outside the graph scope for
  `backend="auto"` until the itemized-deductions contract lands, because its
  graph takes `itemized_deductions` directly as its own itemized line.

### Changed (OTS build)
- **The `do_all_caps` reset moved out of the vendored OTS source into the
  Cython binding.** NC, OH and PA programs set their year's `do_all_caps` so
  the text lines they read come out upper-cased, and nothing clears it. A
  fresh OTS process starts at 0, but tenforty runs every program in one
  process. Without a reset, an NC, OH or PA call would upper-case later calls'
  names. It would also break OR-40 and Form 8995, which read the federal
  return's path as text: a later 2024 or 2025 Oregon return failed, and a
  2024 QBI return lost its Form 8995 deduction.
  - `amalgamate.py` used to insert `do_all_caps = 0;` at the top of every
    program's `main` (OTS-P4, 140 insertions). That patch is removed, and
    `ots_amalgamation.cpp` loses only those 140 lines.
  - Instead, `_restore_fresh_process_state` clears every year's flag before
    each native call. That covers federal, state, subordinate and raw-form
    calls alike. No computed figure changes.
  - New tests interleave NC, OH and PA with later 1040, OR-40 and Form 8995
    calls in one process, under a mixed-case temp path, for every year
    2018-2025. Each step is compared with the same step in a fresh process.
    Without the reset, 12 of these tests fail.
- Every change `ots/amalgamate.py` makes to vendored OpenTaxSolver is now
  registered in `ots/ots_patches.py`, rendered in
  [docs/ots-patches.md](docs/ots-patches.md).
  - Each entry is portability or memory-safety, with its scope, exact match
    counts, effect on figures, status, upstream report and a source witness.
    OTS-P4, the `do_all_caps` state reset, was neither; it is retired, and
    the Cython binding now does the reset (below).
  - The source witness finds the defect in the unpatched tarball source, and
    fails with "retire OTS-Pn" once a release fixes it.
  - Regeneration stops if a patch matches other than its entry says.
- The registry's first pass retired three patches. The regenerated
  `ots_amalgamation.cpp` differs by two lines. No computed tax amount or
  mapped tax result changes:
  - `patch_restrict_keyword` matched nothing in any tracked release.
  - `patch_import_status_init` duplicated an initialisation that
    OpenTaxSolver2025_23.06 already makes.
  - `patch_sched1a_line29_label` relabelled a printed output line, which is
    neither portability nor memory safety. Removing it changes one raw OTS
    diagnostic key: 2025 federal raw output, and `evaluate_form`'s raw key
    dictionary, no longer have `S1A_29`. Upstream prints line 20 again
    under `S1A_20` there instead. No mapped tax result reads either key.

### Changed (installation)
- **Building from source requires Rust.** The graph backend is no longer an
  optional part of a source build: without setuptools-rust or a Rust toolchain
  the build fails with an explanation, where it used to install silently
  without the graph backend. This is an intermediate measure; the long-term
  answer is prebuilt wheels for every platform, leaving the source build as the
  fallback for platforms without one. `TENFORTY_WITHOUT_GRAPH=1` builds the
  legacy OTS-only package, with no graph backend.

### Fixed (installation)
- Wheels are now built and tested for Linux aarch64 and Intel macOS, so those
  platforms no longer need Rust to install.
- The sdist now ships the Rust graph crate. It previously omitted it, so every
  install from the sdist (any platform without a prebuilt wheel) lacked the
  graph backend.
- CI tests every shipped wheel, and installs from the sdist with Rust, without
  Rust, and in OTS-only mode.

### Fixed (installs without OTS)
- A graph-only install (`TENFORTY_GRAPH_ONLY=1`, and every future Windows
  wheel) now has a clear contract:
  - `import tenforty` never imports the OTS extension, so it works without it.
  - `available_backends()` reports `["graph"]`. It used to report `"ots"` as
    well, because the `otslib` source directory imports as an empty namespace
    package when the compiled extension is absent. Availability now checks for
    the compiled extension itself.
  - Every route into OTS raises `BackendUnavailableError` before evaluating
    anything, whatever `on_error` says: `evaluate_return` and
    `evaluate_returns` (a batch with any OTS row is refused whole),
    `core.evaluate_form`, `get_backend("ots")` and `OTSBackend.evaluate`. The
    message names the reason, the returns that need OTS, and the
    `backend="graph"` remedy where one exists. Before, a 2018-2023 return
    raised `AttributeError`, or returned an all-NaN row under
    `on_error="warn"` or `"ignore"`.
- `TENFORTY_GRAPH_ONLY=1` builds really leave OTS out. A static
  `ext-modules` entry in `pyproject.toml` added the OTS extension back; it is
  gone, and `setup.py` alone declares the extensions. Graph-only wheels also
  ship no OTS file at all, neither the sources nor a compiled extension, even
  when the tree still holds an earlier full build's output.
- Windows builds are always graph-only, since OpenTaxSolver does not run
  reliably there ([docs/windows-build-research.md](docs/windows-build-research.md)).
- The graph JSON is read as UTF-8 on every platform.

### Fixed (OTS backend)
- **OTS now refuses a nonzero `dependent_exemptions` instead of ignoring it.**
  No OTS program in any year maps the input, federal or state, so a nonzero
  value was dropped and the return computed without it. Every OTS return
  (2018-2025, every state and federal-only) now raises
  `UnsupportedInputError` naming the input, state and year, under every
  `on_error` policy and before any return in an `evaluate_returns` batch is
  computed. `backend="auto"` returns routed to OTS refuse identically.
  **This breaks callers that pass a nonzero `dependent_exemptions` on OTS**
  (`backend="ots"`, the previous default), which previously got a number that
  ignored it. Pass `0` (or omit it) where no state exemption amount is
  intended, pass a dependent count as `num_dependents` (dollars are not
  converted to a count), or use an explicit `backend="graph"` for a 2024-2025
  state whose graph maps it (GA, HI, IN, KS, LA 2024, MD, ME, NJ, VA, VT, WV).
  Zero is unchanged.
- **OTS 2018 and 2019 now refuse a nonzero `incentive_stock_option_gains`.**
  It is mapped to Form 6251 line AMTws3 every year, but the 2018 and 2019 OTS
  federal programs parse that line and never store it, so the ISO adjustment
  was dropped: a 2018 return with $150,000 wages and a $200,000 ISO spread
  reported no AMT. Those years now raise `UnsupportedInputError` under every
  `on_error` policy, from the same whole-batch preflight, on `backend="ots"`
  and `backend="auto"` alike. No backend computes 2018 or 2019 with the
  adjustment. 2020-2025 and a zero value are unchanged (tenforty-bmem).
- **Massachusetts OTS returns now take the Form 1 line 11 deduction.** The
  MA_1 input map set only wages, so OTS never received line 11 (Social
  Security and Medicare paid, up to $2,000 per person) and over-taxed every
  W-2 return by up to $100 ($180 once the 4% surtax applies), in every year
  2018-2025. Line 11a is now 7.65% of `w2_income`, capped at $2,000; a joint
  return takes the one-earner reading because `w2_income` is a household
  total, so a two-earner couple can still be up to $100 high ($180 with the
  surtax). **This changes OTS MA results,** which `"auto"` also uses for
  Massachusetts. OTS MA still maps only wages: interest, dividends, capital
  gains and self-employment income are not reflected there.
- **OTS 2018-2020 California no longer writes past the end of a heap
  buffer.** CA-540 shortens the filer's and spouse's names for its printed
  output by writing a terminator at a fixed position. The name is a copy
  sized to the text and its terminator, and tenforty passes no names, so every
  2018-2020 CA return wrote 10 to 14 bytes past a 1-byte allocation.
  A valgrind sweep of every OTS year and state form (one Single and one
  joint return each) found no other memory error. On a musllinux wheel the
  overrun could later crash the interpreter at exit.
  - OTS-P12 cuts a name only when it is longer than the cut, which prevents
    every overrun and leaves each name as before. The names are only
    printed, so no figure changes.
  - It is a memory-safety entry in the registry, staged upstream as
    report 21.
- **A bad raw value passed to `tenforty.core.evaluate_form` no longer kills the
  Python interpreter.** OTS parses its input file with helpers that call
  `exit(1)` on a value they cannot read, outside the `main()` that tenforty
  patches to return, so `evaluate_form(2024, federal_form_values={"L1a":
  "not-a-number"})` ended the process under every `on_error` policy.
  `evaluate_form` now checks every federal and state value before any native
  call and raises `OTSInputError` (a `ValueError`) naming the year, form and
  field: a key must be a line of the form's OTS template, an amount line takes
  finite ASCII numbers, a yes/no line takes Y/N (yes/no, true/false, 1/0, any
  case, written to OTS as `Y` or `N`), and
  a text line one line of text of at most 500 UTF-8 bytes. Each template line
  now records the kind its OTS program reads, extracted from the vendored C
  source by `ots/amalgamate.py`. A line whose reader is not identified (such as
  Schedule D's `D6` and capital-gain entries) fails closed: `evaluate_form`
  accepts only its template default there, except `Status`, which takes
  tenforty's filing-status names. A line's exact template default is always
  accepted. Numbers on amount lines are written to OTS in one canonical
  fixed-point spelling (`-.5` is sent as `-0.5`, `1e3` as `1000.0`), which
  parses back to the same value (tenforty-48hh).
- **OTS now refuses three inputs it was silently dropping.** tenforty mapped
  `self_employment_income` and `rental_income` on 2018 returns, and
  `state_adjustment` on CA 2018 and 2019 returns, to lines those years' OTS
  templates do not have, so the values never reached OTS: a 2018 return with
  $60,000 wages reported the same AGI with or without $50,000 of
  self-employment or rental income. A nonzero value there now raises
  `UnsupportedInputError` naming the input, state and year, under every
  `on_error` policy and from the whole-batch preflight, on `backend="ots"` and
  `backend="auto"` alike. Zero, explicit or omitted, is unchanged. The
  mappings themselves are tracked as tenforty-s2gx and tenforty-8tlh.
- **OTS 2024 and 2025 Oregon no longer read uninitialised memory into
  Schedule OR-A line 9.** OTS sums line 8 into line 9, but nothing ever sets
  line 8, so the Oregon itemized deduction depended on the stack. On Linux
  the stray value was 0. On an Intel macOS wheel, a 2024 Single $420,000
  return deducted $10,000 instead of the $2,745 standard deduction.
  - OTS-P10 zero-initialises the array. Line 8 is "Reserved" on both years'
    Schedule OR-A, so 0 is the form's own value. Figures on Linux do not change.
  - OTS-P11 bounds a 2024 import routine's trailing-space trim, which read
    before its buffer on an empty text field. It handles text only, so no
    figure changes.
  - Both are memory-safety entries in the registry, staged upstream as
    report 20.
  - A clang `-ftrivial-auto-var-init=pattern` against `=zero` build test
    witnesses the Oregon defect and the fix. It skips without clang.

## [2025.12] - 2026-10-22
### Fixed (OTS backend, the default)
- **Filing status now reaches OTS for Massachusetts, New Jersey and Virginia.**
  Their OTS input maps never set the template's Status field, so every MA and
  NJ return was computed as Single and every VA return as Married/Joint,
  whatever `filing_status` the caller passed. Statuses those state programs
  cannot compute now raise instead of silently miscomputing: MA Widow(er), and
  VA Head of Household and Widow(er).
- The OTS path now applies the Form 8995-A QBI limits (W-2 wages, UBIA, and
  specified-service phase-ins) that OpenTaxSolver omits, by running Form 1040
  and Form 8995 once, applying the limits in tenforty, and rerunning. The QBI
  deduction is now part of the public return output on both backends. (#339)

### Fixed (both backends)
- NaN or infinite inputs raise `ValueError`. Previously NaN produced an AGI of
  `nan` and $0 of tax on the graph backend, and crashed the process on OTS.
  (#361)

### Fixed (graph backend: opt-in, experimental)
- State exemptions are derived from the return instead of a fixed baseline:
  Hawaii (N-11 personal exemption, with dependents through the exemption
  total), Indiana (IT-40 Schedule 3 base, and the line 8/9 order), Kansas
  (K-40 base; federal qualifying surviving spouse files as KS head of
  household), Maine (1040ME exemption and its phase-out), Maryland (Form 502
  base tiered by federal AGI), Vermont (IN-111 line 5), New Jersey, Virginia
  and Louisiana (baseline exemptions and filing thresholds), and Massachusetts
  (No Tax Status for W-2 returns).
- Missouri computes the MO-1040 line 13 federal income tax deduction, and has
  its 0% bracket for 2024 and 2025.
- Corrected tables: California's TY2024 rate schedules and phase-out
  thresholds (#363), Vermont's 2025 brackets and standard deduction,
  Mississippi's head-of-family standard deduction ($3,400), and Wisconsin's
  sliding-scale standard deduction and exemptions.
- Louisiana inputs are lowered per year, with the 2024 exemption arithmetic
  corrected.
- Indiana and Louisiana returned 0 for state taxable income (and Louisiana
  AGI); they now report the forms' values. (#359)
- `num_dependents` raises when nonzero, since the federal graph doesn't use it
  and dependents' credits were silently left out. Previously the check passed
  because CA and WI map the count to their own lines.
- Batch evaluation raises `ValueError("batch row N: ...")` for a failing row,
  as the single-return path does, instead of filling it with 0. (#360)
- Forced itemization is honored. (#347)
- AMT: the high-income Married/Separate increase is applied (#341), and 2025
  MFS shares the AMT gain ceiling (#343).
- Derivatives at kinks: marginal rates use the right derivative of bracket tax
  at zero income (#362) and of composed functions at active kinks (#330), and
  follow the qualified-dividend worksheet's validation (#329).
- Form specifications that use not-yet-supported phase-out parameters or
  table lookups are rejected, instead of compiling to graphs that silently
  evaluate to 0. No shipped form used them. (#358)

### Added
- Graph backend (experimental): federal tax below $100,000 comes from the IRS Tax Table, as
  the 1040 instructions require, with the Tax Computation Worksheet above it.
  Every published 2024 and 2025 row is checked against the IRS tables.
- Graph backend (experimental): Form 8995-A limits, with W-2 wage, UBIA, and specified-service
  inputs. (#338)
- `marginal_rates(...)`: the marginal rate with respect to every continuous
  input at once, from one reverse-mode pass (graph backend) (#334), and
  autodiff planning examples (#335).
- A real-time tax calculator that runs in the browser (WebAssembly), built on
  the graph backend, with automatic differentiation for marginal rates at its
  center. (#348)
- Wheels for Python 3.15.

### Removed
- Graph backend (experimental): the runtime linker. `GraphSet`, `UnresolvedImport`, and `LinkError`
  are gone from `tenforty.graphlib` and the WASM bindings, along with
  `form_resolution.py`. Cross-form imports are now resolved at spec-build time by
  the Haskell `resolveForms` pass, which emits one import-free graph per year
  (`us_tax_graph_<year>.json`). Migration for direct `graphlib` consumers: load
  the resolved per-year graph with `Graph.from_json(...)` and evaluate it
  directly, instead of building a `GraphSet`, adding per-form graphs, and calling
  `.link()`. The `tenforty` public tax API (`evaluate_return[s]`) is unaffected.

### Changed
- **`marginal_rate` and `solve_for_income` now read `total_tax` as federal plus the
  selected state's tax**, matching what `evaluate_return(...).total_tax` has always
  returned. Both previously resolved the default `output="total_tax"` to the federal
  1040 line alone, so with a state selected they answered a different question than
  the one the field name names: for 2024 CA Single at $100,000 of wages,
  `marginal_rate` returned `0.22` where the derivative of the public total is `0.313`,
  and `solve_for_income(target_tax=20_000)` returned an income producing $27,792 of
  total tax. Callers who calibrated against the old federal-only number will see it
  move; pass `output="federal_total_tax"` to keep the previous meaning. `output` also
  now accepts `federal_total_tax` and `state_total_tax`, which previously raised
  `ValueError: Node not found`. Evaluation is unchanged. (#328)
- Graph backend (experimental): an unset graph input now reads as `0.0` instead of raising.
  The resolved per-year graph carries every state's inputs (~800); a given return
  sets only the handful it uses. Mapping typos are still rejected at `set()` (an
  unknown input *name* errors), and the new `graph_continuity_test` asserts every
  mapped input is wired to an output. (#314)

## [2025.11] - 2026-07-21
### Fixed
- Schedule SE line 8a now receives the filer's own W-2 social security wages
  for single-person filing statuses (Single, Head of Household,
  Married/Separate, Widow(er)), so the 12.4% OASDI portion of self-employment
  tax correctly respects the wage base already consumed by W-2 wages.
  Previously SE tax was invariant to W-2 income: a Single filer with $168,600
  of wages and $60,000 of Schedule C profit was overcharged $6,870.84.
  Corrected figures verified independently against OpenTaxSolver driven
  directly and against PSL Tax-Calculator. Married/Joint behavior is
  intentionally unchanged pending per-spouse wage attribution, since
  `w2_income` is a household aggregate and Schedule SE is a per-person form.
  (thanks @bg002h, #278, #279)

## [2025.10] - 2026-05-03
### Changed
- Accelerated `parse_ots_return` for faster bulk estimate calculation
  (thanks @zacswider, #257)

### Fixed
- Pre-commit update workflow: replaced removed `--skip` flag, bumped typos
  to v1.46.0, dropped redundant `--force-exclude` arg (#258, #259, #260, #261)

## [2025.9] - 2026-03-23
### Changed
- Updated OTS 2025 tax year release from 23.05 to 23.06
  - Schedule A charity deduction AGI limits: cash/check (A11) capped at 60% of
    AGI, non-cash (A12) capped at 30% of AGI
  - VA_760: fixed line 34 sum to include line 33
  - OR_40: fixed federal tax liability worksheet variable reference
  - f8995 QBI: L13b now shown in import information display
- Added `patch_mystrndup_cpp_compat` to amalgamate.py for v23.06 C++ compat

## [2025.8] - 2026-03-02
### Changed
- Updated OTS 2025 tax year release from 23.04 to 23.05
  - Fixed MI_1040 line number shift: owe/refund amounts were on wrong output
    lines (L35/L38 instead of L36/L39)
  - Added Form 6781 (Section 1256 Contracts and Straddles)
  - f8995 QBI: L13b now subtracted in Line 11 calculation
  - f8606: negative fractional rounding fix
  - US_1040: expanded Schedule D trigger conditions; removed QCD output line

## [2025.7] - 2026-02-23
### Changed
- Updated OTS 2025 tax year release from 23.03 to 23.04
  - Fixed OR_40 federal tax liability subtraction: Line 10 now uses the lesser
    of computed federal tax and the table limit, instead of always using the limit

## [2025.6] - 2026-02-15
### Added
- New `federal_income_tax` field on `InterpretedTaxReturn`: income tax + AMT only,
  excluding SE tax, NIIT, and Additional Medicare Tax (the pre-v2025.5 semantics)
- Decomposition invariant: `federal_income_tax + federal_se_tax + federal_niit +
  federal_additional_medicare_tax == federal_total_tax`

### Fixed
- Form 8959 now includes SE income on Line 8 (net SE earnings * 0.9235), fixing
  Additional Medicare Tax under-computation for self-employed filers

## [2025.5] - 2026-02-14
### Added
- OTS subordinate form orchestration: Schedule SE, Form 8959 (Additional Medicare Tax),
  and Form 8960 (NIIT) evaluated in dependency order with results injected into 1040
- New output fields: `federal_se_tax`, `federal_additional_medicare_tax`, `federal_niit`

### Fixed
- Widow(er) Additional Medicare Tax threshold: $250K → $200K (was incorrectly using MFJ threshold)

## [2025.4] - 2026-02-14
### Added
- OTS state support for 6 states in tax year 2024 (NC, NJ, PA, VA, OH, MI)
- OTS state support for 5 states in tax year 2023 (NC, NJ, PA, VA, OH)
- OTS AZ_140 (Arizona) amalgamation support
- OTS OR_40 (Oregon) amalgamation support with amalgamation safety patches
- Force-itemize via `standard_or_itemized="Itemized"` (maps to OTS A18)
- `evaluate_returns(mode="zip")` for element-wise multi-return evaluation

### Changed
- Updated OTS 2025 tax year release from 23.02 to 23.03
  - Fixed MFS Schedule 1-A: Parts II-V deductions now properly excluded
  - Fixed CA 540 SALT cap: raised from $10K/$5K to $40K/$20K (non-MFS/MFS)

## [2025.3] - 2026-02-08
### Added
- OTS 2025 state support for AZ, MI, NC, NJ, OH, PA, VA
- Property-based parity tests for new OTS states
- Enumerated supported states in README

### Changed
- Refactored CA/NY/MA parity tests to xfail paradigm
- Removed unreleased graph backend section from README

## [2025.2] - 2026-02-07
### Changed
- Updated OTS 2025 tax year release from 23.01 to 23.02

## [2025.1] - 2026-01-31
### Added
- OTS 2025 tax year support (v23.01)
- 2025 form mappings for US_1040, CA_540, MA_1, NY_IT201
- Cython bindings for all OTS 2025 forms
- Polars DataFrame output (replaced pandas)
- Configurable error handling (`on_error` parameter)

### Changed
- Default tax year updated to 2025
- Federal 1040 AGI output key changed from L11 to L11b for 2025+
- `federal_1040_output_fields` converted to year-aware factory function
- Removed dead `_FED_L9`/`_FED_L11` keys from MA_1 input maps
- Removed PA_40 natural form config (OTS backend segfaults)

## [2024.6] - 2026-01-25
### Added
- Python 3.14 support for CI and wheel builds
- Configurable error handling and parsing robustness
- State tax regression tests
- Phase 2 testing improvements with IRS validation
- Refactored OTS lookup from if-elif chain to dictionary
- Consolidated documentation under docs/
- CONTRIBUTING.md
- Windows build limitation docs
- Infrastructure modernization with UV best practices

## [2024.5] - 2025-04-12
### Added
- Fix typo in `evaluate_returns()` call. Thanks @ericsheier for the report.
- Updated OTS 2024 tax-year release from 22.05 to 22.06

## [2024.4] - 2025-03-08
### Added
- Fix and add test coverage for qualified dividends bug. Thanks @nanoticity for the report.

## [2024.3] - 2025-03-08
### Added
- Updated OTS 2024 tax-year release from 22.01 to 22.05

## [2024.2] - 2025-02-05
### Added
- Update README to refer to 2024 tax year

## [2024.1] - 2025-02-05
### Added
- Added OTS 2024 22.01 release

## [2023.6] - 2025-01-04
### Added
- Updated from OTS2023 release 21.03 to 21.06

## [2023.5] - 2025-01-04
### Added
- Included `macos-15` wheel
- Switched from pyenv to uv dev setup

## [2023.4] - 2025-01-04
### Added
- Included 3.13 build. Updated ubuntu builder.

## [2023.3] - 2024-03-01
### Added
- Picked up changes from OTS 2023 21.03 release.

## [2023.2] - 2024-02-19
### Added
- Fix issue where short-term capital gains weren't included.
- Add tests that would have caught this.

## [2023.1] - 2024-02-15
### Added
- Added OTS 2023.02 release.
- Added Colab notebook.

## [2022.4] - 2024-02-14
### Added
- Fix so StrEnum works in 3.10.
- Add test action.

## [2022.3] - 2024-02-13
### Added
- Fix example images in README.

## [2022.2] - 2024-02-13
### Added
- Add docs for main functions to README.

## [2022.1] - 2024-02-12
### Added
- Initial release of the project.
