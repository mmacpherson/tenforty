# Migrating to the graph default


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

## What changed

**The default backend is now `"auto"` on every install.** This affects
`evaluate_return`, `evaluate_returns` and `tenforty.backends.get_backend`.
In 2025.14 a full install used Open Tax Solver (OTS) by default.
Graph-only installs already used `"auto"`.

- **2024 and 2025:** graph handles federal-only returns and these 23 states
  (AK, AZ, CA, FL, IL, IN, MA, ME, MI, MS, NC, NJ, NV, NY, OH, OR, PA,
  SD, TN, TX, VA, WA and WY).
  That includes every state OTS covered for those years. Other states and DC
  raise `UnsupportedReturnError`. See [Graph scope](backends.md#graph-scope).
  The graph backend is the only engine for 2024 and later: `backend="ots"`
  for those years raises
  ([graph-only years](backends.md#tax-years-2024-and-later-are-graph-only)).
- **2018–2023:** supported returns still use OTS.
- **The OTS-only package** (`TENFORTY_WITHOUT_GRAPH=1`) computes 2018–2023
  only. It raises `BackendUnavailableError` for a call routed to graph,
  including every 2024 and 2025 return.
- **Illinois, Indiana, Maine, Michigan and Mississippi** no longer need
  `backend="auto"`. OTS has no program for Illinois, Indiana, Maine and
  Mississippi, and refuses Michigan; the default computes all five.

## What to do

1. **Omit `backend` for 2024 and later.** `backend="ots"` computes 2018–2023
   only; for 2024 and later it raises `UnsupportedReturnError` with code
   `"graph_only_year"`
   ([graph-only years](backends.md#tax-years-2024-and-later-are-graph-only)).
   For 2018–2023, `backend="ots"` and the default compute the same return on
   OTS. This release includes
   [corrections to the OTS integration](../CHANGELOG.md), so even OTS results
   can differ from 2025.14. To reproduce a saved calculation, use the original
   tenforty version, backend and inputs.
2. **Check your 2024 and 2025 figures against the table below,** which lists
   where the graph default differs from what OTS computed. Please report
   discrepancies it does not cover.
3. **Pass California itemized deductions as
   `state_facts.CA(itemized_deductions=...)`.** The graph refuses a nonzero
   `state_adjustment` for California.
4. **If a call now raises `UnsupportedInputError` naming a state fact, pass
   that fact** (see [Returns that now ask for a fact](#returns-that-now-ask-for-a-fact)).
   Each such error names the fact and how to pass it. OTS computed these
   returns by silently assuming the answer.
5. **Read new entries in `result.assumptions`.** The graph engine reports more
   of what it had to assume, state by state.

## What changes, state by state

For a caller who passes no backend, comparing 2024 and 2025 graph results with
what OTS computes for the same returns. Measured on a grid of common returns (wages from $15,000 to
$400,000 in every filing status, dependents, interest and dividends, capital
gains and losses, self-employment, rental income, age 65, itemizing,
incentive stock options, Schedule 1 income and tax-exempt interest). "Graph
right" means the graph follows the cited form instruction or published table
where OTS does not; the state pages have the detail.

| Return | Figures that change | Which is right | Now raises where OTS computed | New or changed `assumptions` |
|---|---|---|---|---|
| Federal only (every state too) | 2024 Head of Household with taxable income above $191,150: up to $64 less federal tax. A few cents elsewhere (below) | Graph: OTS starts the 2024 Head of Household 32% bracket at $191,150, not $191,950 ([upstream report 1](upstream-ots-reports.md#1-2024-head-of-household-32-bracket-floor-is-191150-should-be-191950)) | Nothing | None |
| [Arizona](states/AZ.md) | Up to 50 cents: graph rounds the tax to whole dollars | Graph (Form 140 instructions p. 4) | `state_and_local_taxes` or the deprecated `itemized_deductions` without `AZ(itemized_deductions=...)` (OTS already refused `federal_itemized` for Arizona); nonzero `schedule_1_income` or `tax_exempt_interest` without the Arizona fact | Married/Sep: `az.itemized_deductions.separate_spouse_consistent` replaces `az.ots.form_140.line_43.separate_spouse_not_known`; long-term gains report `az.long_term_gain.acquired_before_2012` |
| [California](states/CA.md) | Filers 65 or older save up to $149 (2024) or $153 (2025) each, falling to $75 each at $536,105 of joint federal AGI in 2025 | Graph: the senior exemption credit (Form 540 line 9), which OTS ignores | `state_and_local_taxes` or the deprecated `itemized_deductions` without `CA(itemized_deductions=...)` (OTS already refused `federal_itemized` for California); nonzero `schedule_1_income` or `tax_exempt_interest` without the California fact; nonzero `incentive_stock_option_gains` without `CA(alternative_minimum_tax=...)` (OTS returned no California AMT) | Married/Sep: `ca.itemized_deductions.separate_spouse_consistent` replaces `ca.ots.form_540.line_18.separate_spouse_not_known` |
| [Massachusetts](states/MA.md) | Low incomes: the Limited Income Credit, up to about $300 less tax (a $15,000 head of household pays $60, not $354). Around $30,000: $2 less, from the printed tax table | Graph: Form 1 line 29, which the OTS map does not fill, and the printed table row, which OTS prices at income plus $25 ([upstream report 23](upstream-ots-reports.md)) | Nonzero `schedule_1_income` or `tax_exempt_interest` without the Massachusetts fact. `Widow(er)` is refused on both, but now as `UnsupportedReturnError`, not `UnsupportedInputError` (below) | None. `state_taxable_income` is Form 1 line 19 on graph and line 21 on OTS, so it leaves out interest and dividends; compare the tax |
| [Michigan](states/MI.md) | Computes; OTS refused every Michigan return | Graph: OTS applies no MI-1040 line 9a exemption | An age-65 flag without `MI(subtractions=...)` (OTS refused these too) | Not comparable: OTS refused |
| [North Carolina](states/NC.md) | Low incomes: tax 0 where OTS reported a negative tax (as low as −$472.50); `state_taxable_income` 0, not negative. Elsewhere up to 50 cents of rounding | Graph: D-400 line 15 "If zero or less, enter a zero" ([upstream report 6](upstream-ots-reports.md#6-nc-d-400-line-15-can-go-negative-finding-nc-ots-negative-tax)) | Every Married/Sep return without `NC(spouse_claims_itemized_deductions=...)`; nonzero `schedule_1_income` or `tax_exempt_interest` without the North Carolina fact. Federal itemized expenses (any of the three inputs) need `NC(itemized_deductions=...)`; OTS refused them too, unless `standard_or_itemized="Standard"` | None |
| [New Jersey](states/NJ.md) | Retirees 62 or older with $3,000 or less of earned income and line 27 of $150,000 or less: the retirement exclusions (NJ-1040 lines 28a to 28c), up to $75,000 ($100,000 joint) excluded — for example, a 2025 single filer 65 or older with $55,000 of interest and dividends pays $0, not $1,434. Elsewhere $1 to $4 more tax on many returns | Graph: lines 28a to 28c (Worksheet D), which OTS does not compute, and the Tax Table row "at least / but less than", where OTS prices the row below ([upstream report 22](upstream-ots-reports.md)) | Returns where age 62 can change New Jersey tax without `NJ(filer_62_or_older=...)` (or `NJ(spouse_62_or_older=...)` on a joint return, when the 65 flags do not settle it), and joint returns with one spouse 62 or older without `NJ(eligible_spouse_income=...)`; federal itemized expenses without `NJ(medical_expense_deduction=..., property_tax_deduction=...)`; nonzero `schedule_1_income` or `tax_exempt_interest` without the New Jersey fact | `nj.nj_1040.line_41.property_tax_deduction_not_claimed` on most returns; `nj.nj_1040.line_16a.us_obligation_interest_taxed` with interest; `nj.nj_1040.line_29.retirement_facts_assumed` when absent 62 / `eligible_spouse_income` facts do not change tax but can change line 29 / taxable income / bracket |
| [New York](states/NY.md) | Dependents: $1,000 less New York taxable income each (about $55 of tax). Household credit at federal AGI up to $32,000: $5 to $15 less tax per household member on joint, head of household and surviving-spouse returns. Married/Sep with low income: up to $22 more tax (below). Taxable income of $65,000 or more: about $2 either way | Graph: line 36 dependent exemptions and the published household credit tables, which our OTS map does not feed; the rate schedule above $65,000 ([upstream report 8](upstream-ots-reports.md#8-ny-it-201-line-39-keeps-the-tax-table-above-65000-of-taxable-income-finding-ny-ots-table-above-65k)) | `state_and_local_taxes` or the deprecated `itemized_deductions` without `NY(itemized_deductions=...)` (OTS already refused `federal_itemized` for New York); nonzero `schedule_1_income` or `tax_exempt_interest` without the New York fact | Married/Sep: `ny.household_credit.separate_spouse_not_supplied` (no household credit without `NY(spouse_federal_agi=..., spouse_dependents=...)`; OTS gave a credit from the filer's own AGI) and `ny.itemized_deductions.separate_spouse_consistent` |
| [Ohio](states/OH.md) | Self-employment: the Business Income Deduction, often hundreds of dollars less (a $60,000 Schedule C pays $0, not about $1,100). 65 or older: $50 less. Elsewhere under $1 of rounding | Graph: the Schedule of Business Income and the senior citizen credit, which OTS leaves out (and reported as `oh.ots.*.not_taken`) | **Every Married/Joint return** without `OH(spouses_both_have_qualifying_income=...)`; rental income without `OH(other_business_income=...)`; nonzero `schedule_1_income` or `tax_exempt_interest` without the Ohio fact | `oh.schedule_of_credits.earned_income_credit.federal_eic_not_determined` on low incomes, until you pass `eitc_eligible` |
| [Oregon](states/OR.md) | Up to about $1, occasionally up to $5.88, from tax table pricing | Graph: the published table row | Federal itemized expenses without `OR(itemized_deductions=...)`; nonzero `schedule_1_income` or `tax_exempt_interest` without the Oregon fact | `or.local_income_tax_not_included` at higher incomes; `or.itemized_deductions.separate_spouse_consistent` on Married/Sep |
| [Pennsylvania](states/PA.md) | Low incomes: Schedule SP Tax Forgiveness (a $15,000 joint return pays $369, not $460.50). Incentive stock options: taxed (3.07% of the spread). Up to 50 cents of rounding | Graph: PA-40 line 21 and line 1a, which OTS leaves out | Low-income Married/Sep without `PA(spouse_eligibility_income=...)`; nonzero `schedule_1_income` or `tax_exempt_interest` without the Pennsylvania fact | `pa.pa_40.line_2.us_obligation_interest_taxed` with interest |
| [Virginia](states/VA.md) | Low incomes: the Credit for Low-Income Individuals (a $15,000 single filer pays $0, not $148.50). Up to 50 cents of rounding. Forced itemizing with zero expenses raises Virginia taxable income by up to the standard deduction | Graph follows the federal election on lines 10–11 and computes line 23 credits | **Every Married/Joint return** without `VA(spouse_virginia_adjusted_gross_income=...)`; nonzero `schedule_1_income` or `tax_exempt_interest` without the Virginia fact. Federal itemized expenses (any of the three inputs) need `VA(itemized_deductions=...)`; OTS refused them too, unless `standard_or_itemized="Standard"` | `va.credit.federal_eic_not_determined` on low incomes, until you pass `eitc_eligible` |

Two rows are worth a second look:

- **New York married filing separately at low income.** The household credit
  (IT-201 line 40, Table 3) depends on both spouses' federal AGI and on the
  dependents on both returns. Without them the graph claims no credit and
  says so in `assumptions`; OTS claimed a credit from the filer's own AGI,
  which is not the Table 3 amount for any spouse income. The graph's figure is
  right when the spouses' combined federal AGI is over $32,000, where no credit
  is allowed. Otherwise, pass both facts:
  `state_facts=tenforty.state_facts.NY(spouse_federal_agi=..., spouse_dependents=...)`.
  For example, 2025, wages $15,000: 281 without the facts (OTS: 259); 243
  with a spouse who has no income and no dependents (Table 3 counts both
  spouses: credit $38); 281 with a spouse earning $40,000.
- **Ohio and Virginia joint returns raise without their fact.** OTS computed
  them by assuming the answer: Ohio's joint filing credit was never taken, and
  Virginia's Spouse Tax Adjustment never applied, which overstates a
  two-earner couple's tax by up to $259. Pass the fact the error names.

### Returns that now ask for a fact

A fact without a default raises `UnsupportedInputError` before anything is
computed, naming the fact; in `evaluate_returns` one such row refuses the
whole batch. [State facts](state-facts.md) lists every fact. The ones a common
return meets:

| Fact | Needed when |
|---|---|
| `OH(spouses_both_have_qualifying_income=...)` | Every Ohio Married/Joint return |
| `VA(spouse_virginia_adjusted_gross_income=...)` | Every Virginia Married/Joint return |
| `NC(spouse_claims_itemized_deductions=...)` | Every North Carolina Married/Sep return |
| `IN(county_code=...)` | Every Indiana return (OTS never computed Indiana) |
| `<state>(taxable_other_income=...)` | A nonzero `schedule_1_income`, in AZ, CA, MA, NC, NJ, NY, OH, OR, PA and VA |
| `<state>(taxable_exempt_interest=...)` | A nonzero `tax_exempt_interest`, in the same states |
| The state's own itemized amount | Federal itemized expenses in AZ, CA, NC, NJ, NY, OR and VA ([prepared state itemized deductions](state-facts.md#prepared-state-itemized-deductions)); OTS already refused them in NC and VA, and refused `federal_itemized` in AZ, CA and NY |
| `OH(other_business_income=...)` | Ohio with `rental_income` |
| `PA(spouse_eligibility_income=...)` | Pennsylvania Married/Sep at low income |
| `CA(alternative_minimum_tax=...)` | California with `incentive_stock_option_gains` |
| `NJ(filer_62_or_older=...)`, `NJ(spouse_62_or_older=...)`, `NJ(eligible_spouse_income=...)` | New Jersey returns with $3,000 or less of earned income and line 27 of $150,000 or less where age 62 (or one 62-or-older spouse's own income on a joint return) can change New Jersey tax and the 65 flags do not settle it |

### Result fields

- **Whole dollars.** AZ, CA, MA, NC, NY, OH, OR, PA and VA report state AGI,
  taxable income and tax in whole dollars, as the forms do. New Jersey
  reports its tax in whole dollars but keeps cents in state AGI and taxable
  income (wages of $60,000.49 give $60,000.49 and $59,000.49). OTS kept cents.
- **Federal cents.** Federal-only figures can differ by a few cents in two
  ways. With self-employment income, OTS passes the Schedule SE and Form 8995
  amounts between its programs rounded to cents, while the graph carries them
  exactly, so AGI, the QBI deduction, taxable income, SE tax and the tax can
  move by a cent or so. Where the Tax Computation Worksheet applies (taxable
  income of $100,000 or more), the graph's tax is the worksheet's exact
  figure and OTS's own arithmetic can differ by cents: 2024 Married/Joint,
  wages $1,500,000, taxable income $1,470,800 gives `federal_income_tax`
  $470,321.50 (37% of $1,470,800 less $73,874.50) against OTS's $470,321.48,
  and `federal_total_tax` $481,571.50 against OTS's $481,571.48.
- **Brackets at full precision.** `state_tax_bracket` reads 1.75, 5.525 or
  6.85 where OTS printed 1.8, 5.5 or 6.9.
- **`None` where a rate is undefined.** A state effective rate is `None` when
  state taxable income is 0, which the graph reaches more often (for example
  an Ohio self-employed return after the Business Income Deduction), where
  OTS reported a number.
- **Massachusetts `state_taxable_income`** is Form 1 line 19 on graph, line
  21 on OTS (above).
- **The earned income credit** (`federal_earned_income_credit`) is computed
  once you pass `eitc_eligible` and `num_eitc_children`; OTS always reports
  `None`.

### Exception classes

A few 2024 and 2025 returns that both engines refuse raise a different
exception class on the default than on OTS. Both classes are `ValueError`
subclasses, so `except ValueError` catches either:

| Return | OTS | Default |
|---|---|---|
| Massachusetts `Widow(er)` (Form 1 has no such status) | `UnsupportedInputError` | `UnsupportedReturnError` |
| Michigan with an age-65 flag, `schedule_1_income` or `tax_exempt_interest` and without the fact | `UnsupportedReturnError` (OTS refuses every Michigan return) | `UnsupportedInputError` naming the fact |

### Still the same

Federal-only returns agree apart from the federal row above and the less
common cases under
[Known differences](#known-differences-between-ots-and-the-default). The frame
schema, `on_error` and the refusal of a state outside graph scope do not depend
on which engine computes.

## Known differences between OTS and the default

`tests/graph_default_compat_test.py` runs the same public calls both ways over
2024–2025, all five filing statuses, and income profiles covering wages,
interest, dividends, capital gains and losses, self-employment, QBI (in the
phase-in, wage- and property-limited, and specified service businesses inside
and above the phase-out), Schedule 1 other income (positive and negative),
rental income, itemized deductions, dependents (including the
child/other-dependent split), ISO/AMT and the 2025 OBBBA inputs. It covers federal-only returns, OR,
the no-income-tax states, routing for every other OTS state, and scalar and
batch calls in both modes. Every difference must be one of these; each bound
comes from the cited mechanism, not from observed output. Every output field
is either compared or checked by its defining identity on both backends, and
every entry below is necessary: removing any one of them leaves some
difference in the corpus unexplained.

The other states the default now sends to graph differ from OTS as the
[state-by-state table](#what-changes-state-by-state) says; each state page
has a "Differences from OTS" section with the full list.

| Entry | Kind | Where | What you see by default |
|---|---|---|---|
| F11 (OTS upstream report 1) | OTS defect | 2024 head of household, taxable income above $191,150 | Up to $64 less federal tax: OTS starts the 32% bracket $800 early |
| F12 | Contract | The deprecated `itemized_deductions` with itemizing | Less or no AMT. The aggregate does not say how much of it the AMT allows, so each backend applies its shipped convention: OTS treats it as Schedule A "other taxes", added back in full; graph treats it as "other itemized deductions", allowed in full. Either can be wrong for a given return, in opposite directions, so auto can be less accurate than OTS here (and the reverse). The exact input is `federal_itemized=FederalItemized(regular_tax=..., amt=...)`, which states the AMT amount and which both backends honour (OTS refuses an `amt` above `regular_tax`, and any nonzero amount for AZ, CA and NY); see [Itemized deductions](itemized-deductions.md). Keeping each backend's shipped number for the legacy scalar is a bounded transition exception Mike approved, not an AMT default: a nonzero value raises `LegacyItemizedDeductionsWarning`, every itemizing return reports `federal.itemized_deductions.legacy_amt` in `assumptions`, and the scalar is removed in the first release after the North Carolina, Maryland and Maine itemized slices and the OTS Arizona/California/New York follow-ups |
| F31 (OTS upstream report 11) | OTS defect | 2025 MFS, SALT, MAGI between $250,000 and $500,000 | Smaller SALT deduction: graph applies the MFS phase-down OTS skips |
| OTS-6251-8Z (OTS upstream report 17) | OTS defect | Negative `schedule_1_income` | Less or no AMT. OTS reads Schedule 1 line 8z into Form 6251 lines 2b and 2e, so a negative 8z adds twice its size to AMTI. Example: 2024 MFS, wages $80,000, `schedule_1_income=-15000`: OTS AMT $1,224, auto $0 |
| OR rate chart | Precision | OR | Up to $5.88 of OR tax below $50,000 of OR taxable income (OTS prices the tax table's $100 rows differently), up to $2 (2024) or $3.50 (2025) above it (OTS rounds each rate-chart increment) |
| OTS bracket print | Precision | Brackets | Full-precision brackets where OTS prints 0.1% |
| OTS cent import | Precision | Self-employment returns | A few cents: OTS passes Schedule SE and Form 8995 amounts between programs at cents. Inside the QBI phase-in the rounding is amplified, so taxable income can differ by a few cents more |

**New York 2024–2025** routes to graph under auto. The graph follows Form
IT-201 and its instructions; these are the differences from OTS, each with its
cause. [New York](states/NY.md) has the full list of facts, assumptions and gaps.

| Entry | Kind | Where | What you see by default |
|---|---|---|---|
| NY-OTS-TABLE-ABOVE-65K (OTS upstream report 8) | OTS defect | Taxable income $65,000 or more, New York AGI $107,650 or less | Up to about $2 of NY tax either way: the form sends these returns to the rate schedule, while OTS keeps pricing $50 table rows at their midpoint |
| NY worksheet 11 | OTS defect | Single and married filing separately, New York AGI over $25,000,000 | Ten times OTS's NY tax: OTS applies 1.09% instead of 10.9% (Single, $30,000,000 wages: OTS 326,912.80, graph 3,269,128) |
| NY over $5M | OTS defect | Single and married filing separately, taxable income over $5,000,000 with New York AGI of $25,000,000 or less | A result: on OTS the computation ends the Python process |
| NY-OTS-HOUSEHOLD-CREDIT-BOUNDARY (OTS upstream report 28) | OTS defect | Federal AGI exactly on a household credit row ceiling ($5,000, $6,000, $7,000, $20,000, $22,000, $25,000, $28,000, $32,000) | Less NY tax by at most the step to the next row's credit, which depends on the table and household size, and by nothing when both credits cover the remaining tax: the tables read "over ... but not over", so the ceiling takes that row; OTS gives the next row's credit (Single, $20,000 of wages: OTS $461, graph $456). Separate from the NY-OTS-HOUSEHOLD-CREDIT-TABLE-3 and MAP-NY-DEPENDENTS rows |
| NY-OTS-HOUSEHOLD-CREDIT-TABLE-3 (OTS upstream report 29) | OTS defect | Married filing separately with the spouse facts | The printed whole-dollar table 3 cell from both spouses' AGI and dependents. OTS adds $8, $5 or $3 a person to column 1 and keeps $37.50 and $32.50, so its credit is higher in most cells outside the $20,000-$25,000 rows, by an amount that depends on the cell (five people at $13,000: $62 against $60); NY tax is lower by that difference, or unchanged when both credits cover the remaining tax. OTS also uses only the filer's own AGI. Separate from report 28 and MAP-NY-DEPENDENTS |
| NY whole dollars | Precision | Every NY return | Line 39 and the money lines in whole dollars, as the form requires; OTS keeps cents |
| NY Schedule 1 income | Our OTS mapping | NY with `schedule_1_income` | Less NY tax when part of it is exempt (Social Security, a state tax refund): graph subtracts the part outside `state_facts.NY(taxable_other_income=...)`; OTS taxes it all |
| MAP-NY-DEPENDENTS | Our OTS mapping | NY with `num_dependents` | $1,000 less NY taxable income per dependent (line 36), and a household credit that counts dependents. Our OTS map passes neither. In 2025 two exemptions at $223,793 of separate-filer NY AGI switch worksheet 8 to 7 and cut tax by [$430](states/NY.md#differences-from-ots) |
| VA-EMPTY-ITEMIZED | OTS input limitation | Forced `"Itemized"` with zero expenses | OTS takes the standard deduction. Graph follows the federal election, raising taxable income by up to $8,500 (2024) or $8,750 (2025), double for joint filers. [Pass Virginia Schedule A line 19 explicitly](states/VA.md#forced-itemizing-with-zero-expenses) or graph uses zero and reports `va.itemized_deductions.zero_assumed` |

**Outside auto today: `state_adjustment`.** It is deprecated:
a nonzero value emits a `DeprecationWarning`, and we recommend against new use.
Its meaning depends on the state and the backend:

| Backend and state | What `state_adjustment` does |
|---|---|
| OTS, CA | Schedule CA Part II addition to itemized deductions (`CA540_P2_Add_6`); no effect with the standard deduction |
| Graph, CA | Refused when nonzero; pass California itemized deductions as `state_facts.CA(itemized_deductions=...)`, and the other Schedule CA (540) Part I income adjustments as `state_facts.CA(income_subtractions=..., income_additions=...)`, which leave out what tenforty enters from `taxable_exempt_interest`, `taxable_other_income` and `state_wages` ([California](states/CA.md)) |
| Graph, AL | The Form 40 standard deduction amount (`al_40_L12_std`) |
| Everywhere else | OTS ignores it; the graph refuses a nonzero value |

In CA the same value moves taxable income in opposite directions on the two
backends. AL stays out of graph scope under auto until this is resolved; graph
CA refuses a nonzero value.
Named single-meaning inputs will replace it.

## Earlier releases

The sections below record what releases 2025.13 and 2025.14 changed, when the
default was, in turn, `"auto"` and then `"ots"`. They describe those releases,
not the current one, and some of their statements have since changed: Windows
now has graph-only wheels ([Installation](installation.md#windows)), 2018
`self_employment_income` and `rental_income` now compute on OTS,
Mississippi now takes `schedule_1_income`, tax-exempt interest and itemized
amounts with its state facts ([Mississippi](states/MS.md)), and `backend="ots"`
computes 2018–2023 only
([graph-only years](backends.md#tax-years-2024-and-later-are-graph-only)). For the current
contract, read the sections above, [Backends](backends.md) and
[State facts](state-facts.md).

### 2025.14: the OTS default is back

- **The default is `backend="ots"` again.** 2025.13 made `"auto"` the default;
  2025.14 restores `"ots"` for `evaluate_return`, `evaluate_returns` and
  `get_backend`. A call that names no backend computes on OTS, in every year.
  The graph backend is opt-in (`backend="graph"` or `backend="auto"`). It is
  incomplete: so far validated for 2024 and 2025 federal-only returns and for
  IL, IN, MA, ME, NC, OR and VA, MS in 2024, and the eight states without an income tax (AK, FL,
  NV, SD, TN, TX, WA and WY). MS 2025 is out of scope until its whole-dollar
  tax rounds every half-dollar tie up. Other states refuse unless `allow_unvalidated=True`,
  because they aren't validated yet; work to validate every 2024–2025
  state continues.
- **What the OTS default covers:** federal returns for 2018–2025, and for
  2024–2025 the states AZ, CA, MA, MI, NC, NJ, NY, OH, OR, PA and VA plus the
  states without an income tax. Any other state raises
  `UnsupportedReturnError`. In 2025.14 OTS also refuses every Michigan return
  and the state inputs its maps do not deliver (below).
- **To opt into auto, pass `backend="auto"`.** It routes exactly as the 2025.13
  default did: graph for 2024–2025 federal-only returns and the states in graph
  scope, OTS otherwise. Everything below about `"auto"` still holds when you ask
  for it.
- **Explicit `backend="graph"` now refuses a state outside graph scope.** It
  raises `UnsupportedReturnError` before computing, naming the reasons, unless
  you pass `allow_unvalidated=True`. In 2025.13 it computed any state silently,
  including states whose graph figure was not yet validated. The same rule covers `evaluate_returns` (one such row
  refuses the whole batch), `marginal_rate`, `marginal_rates`,
  `solve_for_income` and `get_backend`. A federal-only return, or a state in
  graph scope, needs no opt-in.
- **What you should do:**
  1. If you relied on the 2025.13 default, pass `backend="auto"` to keep its
     results, or do nothing to get OTS's.
  2. If you call `backend="graph"`, `marginal_rate(s)` or `solve_for_income`
     for a state outside graph scope, decide whether you accept an unvalidated
     figure. If you do, pass `allow_unvalidated=True`.

#### Graph planning answers state-dependent outputs again

2025.14 refused derivatives and solves of any output that depended on the state
return, because graph state derivatives read zero for IL, MS and OR. That is fixed: `marginal_rate`, `marginal_rates` and
`solve_for_income` (and the `GraphBackend` gradient, gradients and solve
methods) answer the state outputs, `total_tax` on a state return, and raw state
node names. The MS Married/Joint spouse-ownership refusal for income
derivatives and solves is separate and still applies. Code that passed
`output="federal_total_tax"` to work around the refusal keeps its federal-only
meaning.

#### Every public entry point applies the refusals

`GraphBackend`, the objects `get_backend` returns, and
`core.evaluate_natural_input_form` apply the same refusals as
`evaluate_return`; their graph methods take `allow_unvalidated`, which must be
`True` or `False` (the string `"False"` raises `TypeError`). The browser
calculator offers only the validated jurisdictions and withholds state slopes.

#### OTS refuses every Michigan return

tenforty's MI_1040 map passes no exemption count, so OTS Michigan applies no
MI-1040 line 9a exemption (for the filer, the spouse and each dependent) to any
return: Single and Married/Joint returns at the same income owe the same tax.
2025.14 refuses every 2024 and 2025 Michigan return on OTS with
`UnsupportedReturnError`, under the OTS default and `backend="ots"`, before
computing. Graph Michigan computes the exemptions and is in
graph scope, so `backend="graph"` and `backend="auto"` compute these returns.

#### OTS refuses state inputs its maps do not deliver

For these state forms the federal 1040 reads the input, but tenforty's map
never passes it to the state program, which would compute the state tax as if
it were zero although the state form uses it. 2025.14 refuses a nonzero value
with `UnsupportedInputError` before computing, on every route into OTS (the
default, `backend="ots"`, and `backend="auto"` where it routes to OTS), for a
single return and for a whole batch. Zero passes, and an input the state does
not use is never refused. Each refusal names the input, the state and year,
and the form line. Lines marked as
OTS template labels were taken from OTS's own templates; the rest are from
the official 2024 and 2025 forms.

| State form | Years | Refused when nonzero | Where the state form uses it |
|---|---|---|---|
| MA_1 | 2018–2023 | `taxable_interest`, `ordinary_dividends` | MA Form 1 line 20, interest and dividends from Schedule B (label from the OTS 2024 and 2025 MA_1 templates) |
| MA_1 | 2018–2025 | `short_term_capital_gains` | MA Form 1 line 23a, 8.5% income from Schedule B (label from the OTS 2024 and 2025 MA_1 templates). OTS has no Schedule D, and its No Tax Status test omits gains |
| MA_1 | 2018–2025 | `long_term_capital_gains` | MA Form 1 line 24, long-term capital gains from Schedule D (label from the OTS 2024 and 2025 MA_1 templates). OTS has no Schedule D, and its No Tax Status test omits gains |
| MA_1 | 2018–2025 | `filer_65_or_older`, `spouse_65_or_older` | MA Form 1 line 2c, the age 65 or over exemption ($700 per person; label from the OTS 2024 and 2025 MA_1 templates) |
| MA_1 | 2019–2023 | `self_employment_income` | MA Form 1 line 6a, business income from Schedule C (label from the OTS 2024 and 2025 MA_1 templates) |
| MA_1 | 2019–2023 | `rental_income` | MA Form 1 line 7, rental, royalty and REMIC income (label from the OTS 2024 and 2025 MA_1 templates) |
| MA_1 | 2024–2025 | `taxable_interest`, `ordinary_dividends`, when Form 1 line 19 plus the interest and dividends exceeds the 4% surtax threshold ($1,053,750 for 2024, $1,083,150 for 2025) | The 4% surtax base includes Schedule B income; OTS measures it on line 19 alone |
| MA_1 | 2024–2025 | `taxable_interest`, `ordinary_dividends`, for Single, Head of Household or joint returns whose exemptions exceed ordinary income less line 11 | Schedule B line 36: excess exemptions apply against interest and dividends; OTS does not. Married/Sep cannot transfer, so it is not refused |
| VA_760 | 2023–2025 | `filer_65_or_older`, `spouse_65_or_older` | Form 760 line 12, the $800 exemption per 65-or-over box, and line 4, the age deduction |
| VA_760 | 2023–2025 | `federal_itemized`, `itemized_deductions`, `state_and_local_taxes` (unless `standard_or_itemized="Standard"`) | Form 760 line 10, itemized deductions, which Virginia requires when the federal return itemizes |
| VA_760 | 2023–2025 | `num_dependents` | Form 760 line 12, the $930 exemption per dependent |
| NC_D400 | 2023–2025 | `federal_itemized`, `itemized_deductions`, `state_and_local_taxes` (unless `standard_or_itemized="Standard"`) | D-400 line 11, N.C. itemized deductions (Form D-400 Schedule A) |
| AZ_140 | 2024–2025 | `num_dependents` | AZ Form 140 lines 10a and 10b, dependents, for the dependent tax credit (label from the OTS AZ_140 template) |
| AZ_140 | 2024–2025 | `filer_65_or_older`, `spouse_65_or_older` | AZ Form 140 line 8, filers age 65 or over, for the age exemption (label from the OTS AZ_140 template) |

`qualified_dividends` is refused on MA through `ordinary_dividends`, which
includes it. On VA and NC a filer who takes the standard deduction passes
`standard_or_itemized="Standard"` and the state computes with its standard
deduction; North Carolina lets a filer itemize on its return even with the
federal standard deduction, which this does not yet model.

### 2025.13: what `"auto"` changes

The rest of this note describes `backend="auto"` as it shipped as the 2025.13
default; read "the default" there as `backend="auto"`.

- **`backend="auto"`** computes a 2024 or 2025 return on the graph backend when
  it is in graph scope, and on OTS otherwise.
- **Graph scope (2024–2025):** federal-only returns; the eight states without
  an income tax (AK, FL, NV, SD, TN, TX, WA, WY); CA, IL, IN, ME, NC, NY and OR; and MS 2024. Other
  states use OTS where covered, or raise `UnsupportedReturnError`. Years
  2018–2023 stay on OTS. `src/tenforty/graph_scope.py`
  is the list, and each excluded state names the open defect, missing evidence
  or policy decision that keeps it out.
- **An explicit backend is never reinterpreted.** `backend="ots"` computes on
  OTS, as the default does, and `backend="graph"` computes on graph (since
  2025.14, refusing a state outside graph scope unless
  `allow_unvalidated=True`).
  `backend="ots"` is a rollback of the computation engine, not of every earlier
  contract: the deduction election (`standard_or_itemized="Auto"`), the frame
  schema and the error behavior changed for both backends, and OTS now refuses
  a nonzero `dependent_exemptions` it used to ignore, a nonzero
  `incentive_stock_option_gains` on 2018 and 2019 returns, a nonzero
  `self_employment_income` or `rental_income` on 2018 returns, and a nonzero
  `state_adjustment` on CA 2018 and 2019 returns (see
  [Inputs refused](#inputs-refused-where-they-do-not-apply)).
- **What you should do:**
  1. Run your workload on `backend="auto"` and compare it with
     `backend="ots"`. The differences you can expect are listed under
     [Known differences](#known-differences-between-ots-and-the-default); anything else
     is a bug we want to hear about.
  2. Treat a `None` rate as "not defined" and a `NaN` field as "this return
     failed". Neither is ever a real zero.
  3. Stop passing `state_adjustment` or `dependent_exemptions` where they do not
     apply. Auto refuses them on graph-routed returns where OTS silently
     ignored them, and OTS itself now refuses a nonzero `dependent_exemptions`
     on every return. `state_adjustment` is deprecated everywhere (see the
     table under Known differences).
  4. If you cast `evaluate_returns` columns, note that whole-number float inputs
     are now `Float64`, not `Int64`.
  5. If you install from source, you now need a Rust toolchain, or
     `TENFORTY_WITHOUT_GRAPH=1` for an OTS-only build.

### What changed for callers in 2025.13

These are the caller-visible changes from #416 to #431, then the flip itself.
The CHANGELOG has the full wording.

#### Routing

- `backend="auto"` picks the backend by year and state scope. `evaluate_return`,
  `evaluate_returns` and `get_backend` share one selector. A mixed batch is split
  by engine and keeps its row order.
- Auto computes IL and MS, which OTS cannot: under `backend="ots"` they raise
  `UnsupportedReturnError`.
- OH is in auto graph scope. Its graph Married/Joint return requires the
  `state_facts` joint-credit fact, so such calls without it now raise under
  `backend="auto"`.
- ME, NC, NJ and VA 2024–2025 are in auto graph scope with their
  [prepared state itemized amounts](state-facts.md#prepared-state-itemized-deductions).
  MD is out of auto scope: its local income tax is not a public input
 , and for 2025 Form 502CG is also pending.
- VA joint (Married/Joint) graph returns require
  `state_facts.VA(spouse_virginia_adjusted_gross_income=...)`, the spouse's VAGI
  for the Spouse Tax Adjustment; there is no default, so under auto a VA joint
  call without it raises. OTS never computes the adjustment, which overstates a
  two-earner couple's tax by up to $259. NC auto selects graph; a married-filing-separately return requires
  `state_facts.NC(spouse_claims_itemized_deductions=...)`.
  OTS gives every such return the N.C. standard deduction, which is wrong when
  the spouse itemizes, and reports that.
- A request no backend can serve raises `UnsupportedReturnError` before
  evaluation, under every `on_error` policy. `backend="graph"` for 2018–2023
  used to raise `FileNotFoundError`. A batch is checked whole before any row
  runs.

#### Inputs refused where they do not apply

The graph backend refuses a nonzero input it cannot apply, with
`UnsupportedInputError` (a `NotImplementedError` and a `ValueError`), instead of
dropping it. On the returns auto sends to graph that matters for these inputs:

| Input | OTS today | Auto (graph-routed) |
|---|---|---|
| `dependent_exemptions` | No OTS form maps it; refused everywhere (it used to be silently ignored) | Accepted under auto for IN, ME, NJ and VA 2024–2025. Explicit unvalidated graph also accepts it for GA, HI, KS, LA 2024, MD 2024–2025, VT and WV. |
| `state_adjustment` | Mapped only for CA, and refused on CA 2018 and 2019 (see below); silently ignored elsewhere | Refused: no state in auto's graph scope maps it (graph maps it only for AL, outside auto scope; graph CA refuses it) |
| `incentive_stock_option_gains` | 2018 and 2019: refused (those programs never use it); 2020–2025: used | Used |
| `self_employment_income`, `rental_income` | 2018: refused (mapped to lines the 2018 template lacks); 2019–2025: used | Used |
| `schedule_1_income`, `itemized_deductions`, `state_and_local_taxes`, and a nonzero `federal_itemized` regular-tax amount | Used | Used, except refused for MS, where the aggregates cannot identify a Mississippi amount ([State facts](state-facts.md)) |

No OTS-covered return that auto sends to graph uses `dependent_exemptions` or
`state_adjustment` on OTS, so
refusing them loses nothing that was computed before. Checked empirically for
every OTS-covered state and year.

OTS refuses a nonzero `dependent_exemptions` too, on every return in every
year, with `UnsupportedInputError` naming the input, state and year. That
holds for `backend="ots"` and for the returns auto sends to OTS alike, under
every `on_error` policy, and an `evaluate_returns` batch is refused before any
return in it is computed. A caller who broadcasts one nonzero exemption amount
across states therefore gets an error where it used to get a number that
ignored the amount. Pass `0` (or omit it) where no exemption amount is
intended; pass a dependent count as `num_dependents`, since tenforty does not
convert exemption dollars to a count; or use `backend="graph"` for a state
listed above. Zero is unchanged everywhere.

The same rule covers `incentive_stock_option_gains` on 2018 and 2019 OTS
returns. It is mapped to the Form 6251 line OTS calls AMTws3, but those two
years' federal programs parse that line and never store it, so the ISO
adjustment was dropped and the AMT computed without it. A nonzero value there
now raises `UnsupportedInputError`; no backend computes those years with the
adjustment. 2020 onward read the line and are unchanged.

It also covers an input tenforty mapped to a line a year's OTS template does
not have, so it never reached OTS: `state_adjustment` on CA 2018 and 2019
returns. A nonzero value there now raises `UnsupportedInputError`; no other
backend computes those years. The mapping is being corrected.
Zero is unchanged. `self_employment_income` and `rental_income` on 2018 returns
had the same defect and are now mapped to Schedule 1 lines 12 and 17.

#### Deduction choice

`standard_or_itemized` now defaults to `"Auto"`, the larger of the standard
deduction and Schedule A. `"Auto"` is what the old default `"Standard"` meant,
so default callers see no change. An explicit `"Standard"` now forces the
standard deduction even when Schedule A is larger, and `"Itemized"` still
forces Schedule A. Pass `"Auto"` to keep an old explicit-`"Standard"` result.
On both backends the election also sets Form 6251 line 2a. OTS refuses a forced
`"Standard"` with Schedule A inputs for AZ, CA and NY, whose OTS programs build
state itemizing from the federal Schedule A. See
[the deduction-choice contract](deduction-choice-contract.md).

#### Results

- **Failures are NaN, never zero.** Under `on_error="warn"` or `"ignore"`, a
  failed return has NaN in every numeric output field and `assumptions` is
  `None`. The graph backend used to return all zeros. A failed batch row keeps its place and input columns.
- **Rates can be `None`.** `federal_tax_bracket`, `federal_effective_tax_rate`,
  `state_tax_bracket` and `state_effective_tax_rate` are `float | None`. `None`
  means the rate is not defined: no state, a state whose bracket is not reported
  (both backends report brackets only for CA, NJ, NY, OH, OR and VA), or a
  non-positive taxable income. They used to be `0.0`.
- **Effective rates divide by taxable income** (Form 1040 line 15, or the
  state's taxable-income line), on both backends, using the tax actually
  returned. The README used to say AGI. On OTS the state rate used to be OTS's
  printed pre-credit rate.
- **Brackets are the rate-schedule bracket**, at full precision on graph. OTS
  prints them to 0.1%, so NY's 6.85% reads 6.9 there.
- **Errors:** a backend that is not installed raises `BackendUnavailableError`
  (an `ImportError` and a `RuntimeError`). An unknown `on_error` raises
  `ValueError`. On OTS, a non-zero OTS exit or a failed required subordinate
  form now fails the return instead of producing a wrong one.

#### State facts and assumptions

- `state_facts=` takes explicit state-specific facts ([State facts](state-facts.md)).
  A graph Ohio Married/Joint return now **requires**
  `state_facts=tenforty.state_facts.OH(spouses_both_have_qualifying_income=...)`
  and raises `UnsupportedInputError` without it, where it used to compute with
  no joint filing credit. OH is in graph scope, so `backend="auto"` and
  `backend="graph"` callers see this; so does any OH return with
  `rental_income`, which needs `OH(other_business_income=...)`.
- MS remained in auto scope in that release. MS MFJ requires both actual rounded line-13 AGIs
  through `state_facts.MS(taxpayer_adjusted_gross_income=..., spouse_adjusted_gross_income=...)`.
  Federal QSS requires `MS(head_of_family_eligible=...)`; HoH has the documented
  resident-dependent baseline True and an optional False override. Missing or inconsistent
  facts refuse the whole request. State/total-tax MS MFJ household-income
  derivatives and solves are unsupported; explicit federal-only outputs remain
  available. A nonzero `schedule_1_income`, `state_adjustment`,
  `dependent_exemptions`, `itemized_deductions`, `state_and_local_taxes` or
  `federal_itemized` regular-tax amount is refused for MS; switching from
  `itemized_deductions` to `federal_itemized` does not make MS itemizing
  supported. See [State facts](state-facts.md) for the validity bound and
  limits.
- Results gain `assumptions`: recorded conventions used because no input
  supplied them (`()` if none, `None` on failure). Massachusetts joint returns
  now report the one-earner line 11 convention on both backends; no value
  changes.
- Frames gain a `state_facts` echo column (`String`, in signature order) and
  an `assumptions` column (`List(String)`, after the numeric outputs). Code
  that iterates every output column as a float must skip `assumptions`.

#### Batch frames

- One declared schema for every `evaluate_returns` frame, on both backends, in
  both modes, including empty, failed and mixed-engine batches.
- Whole-number float inputs are `Float64`, not `Int64`. Values are unchanged.
- The four rate columns are `Float64` with nulls where a rate is not defined.
- Graph frames, which auto now produces for graph-routed rows, change more
  than OTS frames, because they now match OTS:
  - the derived `schedule_se_ss_wages` column is gone;
  - `dependent_exemptions`, `state_adjustment` and the Schedule 1-A inputs are
    always present;
  - `qbi_is_sstb`, `filer_65_or_older` and `spouse_65_or_older` are Boolean,
    not `Float64`;
  - the column order is fixed, and cross-mode rows follow signature order
    (filing status before income), as OTS's do;
  - input columns echo the request rather than normalized values. In
    particular `ordinary_dividends` is no longer raised to
    `qualified_dividends` in the frame (the computation still does that).

#### New inputs and outputs

- `num_ctc_dependents` (default: every dependent) says how many of
  `num_dependents` are qualifying children for the child tax credit; the rest
  get the $500 credit for other dependents. It must not exceed
  `num_dependents`.
- `federal_child_tax_credit` is the new output: the two credits together after
  the phase-out and the tax-liability limit (Form 1040 line 19), on both
  backends. Not modeled: the refundable additional child tax credit.
- `federal_earned_income_credit` is a new graph-only output: the earned income
  credit (Form 1040 line 27), read from the EIC Table. It is a payment, not part
  of `federal_total_tax`. OTS reports `None`, so a return that moves from OTS to
  `backend="auto"` gains the value once its facts are given. Its inputs are
  the keyword-only `eitc_eligible`, `num_eitc_children` and
  `tax_exempt_interest`. Neither fact has a default. `eitc_eligible=False`
  gives a determined 0 with no child count; `eitc_eligible=True` with
  `num_eitc_children` computes the credit; otherwise it is `None` (not
  determined). `federal_total_tax` is unaffected either way. All three are
  ignored on OTS, which always reports `None`.
- Missouri: MO-1040 line 9 subtracts the federal EIC before the federal tax
  deduction, so a graph Missouri return whose EIC is not determined raises
  `UnsupportedInputError`. `eitc_eligible=False` (a determined 0, no child
  count) is accepted, for a filer who cannot claim the credit.

#### Installation

- **Source builds need Rust.** Without setuptools-rust and a Rust toolchain the
  build stops with an explanation. `TENFORTY_WITHOUT_GRAPH=1` builds the legacy
  OTS-only package; in it, anything routed to graph, including auto for a
  graph-scope return, raises `BackendUnavailableError`. This is interim: the
  goal is a prebuilt wheel for every platform.
- Wheels ship for CPython 3.10–3.15 on Linux x86_64 and aarch64 (glibc 2.28+
  and musl) and macOS arm64 and x86_64. Every wheel is smoke-tested on both
  backends before release.
- **Windows is not supported.** No Windows wheels are built while graph runtime
  crashes there are root-caused.

#### Rollback

Pass `backend="ots"`. It is never reinterpreted, and it gives the OTS results
described above. Nothing about the flip changes what `"ots"` computes.
