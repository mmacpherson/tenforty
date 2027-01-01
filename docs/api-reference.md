# API reference

The two functions `evaluate_return` and `evaluate_returns` are the main
interface to `tenforty`. They take exactly the same arguments, except that any
of the arguments to `evaluate_returns` may either be a single value, or a list
of values. `evaluate_return` evaluates one single return, and
`evaluate_returns` evaluates all combinations of inputs subtended by the
provided values and collects the results into a dataframe.

The inputs to either function are validated, and if for example a filing status
is misspelled, you'll get an informative error message along with a list of the
valid options. [Error Handling](error-handling.md) describes the
`on_error` policies and exception types.

An item with no input below is left out of the result, not refused.
[What tenforty computes and what it leaves out](coverage.md) lists those
items and their effect on the estimate.

## Preparation guides

Before you enter figures, ask what you need for that year. The installed
package can show the checklist offline. Opening an official source link
requires a connection.

```python
import tenforty as tf

print(tf.guide())
print(tf.guide(year=2025))
indiana = tf.guide(year=2025, state="IN")
print(indiana.required_inputs)  # ('county_code',)
print(indiana.county_code("Tippecanoe County"))  # 79
```

| Tax year | Federal checklist | Additional state facts |
| --- | --- | --- |
| 2026 | [Provisional federal estimate](guides/federal-2026.md) | AK, FL, NV, SD, TN, TX, WA and WY only |
| 2025 | [Federal](guides/federal-2025.md) | [Indiana](guides/indiana-2025.md) |
| 2024 | [Federal](guides/federal-2024.md) | [Indiana](guides/indiana-2024.md) |

Print `tf.guide()` to list every year and the states it covers, including
the opt-in states. Ask for `tf.guide(year=2025, state="OH")` or substitute
any listed combination. Earlier years (2018–2023) require OpenTaxSolver.
A state alone does not select a year. An unavailable combination raises
`UnsupportedReturnError`. See [coverage](backends.md) for backend limits.

With a year, `guide` returns a `TaxGuide`. Print it for a summary.
Use `print(indiana.field("county_code"))` for one question with its sources
or `print(indiana.full())` for the full state checklist. Prefix a field
with `federal.` to select the federal question when names overlap.
 Use `questions` to pair each `prompt` with its
`inputs`. A question with no `inputs` checks scope, such as the federal
guide's first question, on residency. Federal names go to `evaluate_return`.
Indiana names go inside `state_facts.IN(...)`. The lists `required_inputs`, `conditional_inputs` and
`optional_inputs` classify the checklist fields for the default backend.
An optional field can still change the estimate. For precise conditions see
`tf.state_facts.available("IN", year)`.

Check `assumptions` and `limitations` before trying the `example`. The guide
highlights common defaults. Read `result.assumptions` for choices made on your
return. Each entry in `sources` pairs a title with its official URL.
`dataclasses.asdict(indiana)` gives an assistant the same information without
parsing Markdown.

For Indiana, `county_codes` lists the 92 name and code pairs from CT-40.
`county_code(name)` accepts either case and an optional “County” suffix.
An unknown name raises `ValueError`. Confirm the January 1 county for each
spouse and check the full-year residency limit before estimating.

### Check a return

Pass the same arguments to `check` and `evaluate_return`. A successful
check means the inputs are computable. Even a blocked check can report
omissions that follow from the facts already supplied. Check again after
fixing blockers to get the complete set for the estimate. Read `review.blockers` (also called
`problems`), `review.omissions` and `review.other_assumptions`. The last two
partition the complete `assumptions` tuple on both the check and the result.
Each entry gives a `code`, `input`, `message`, `affected_total` and `how_to_fix`.
An assumption's `code` is its stable `id`. Print the result to see material
omissions before the figures. If blocked, review
each problem and check again. Some requirements only become clear after
you answer earlier questions.

```python
import tenforty as tf

inputs = dict(year=2025, state="IN", w2_income=50_000, num_dependents=1)
review = tf.check(**inputs)
for problem in review.problems:
    print(problem.input, problem.code, problem.message, problem.how_to_fix)
if review.ok:
    print(review.assumptions)
```

### Using an assistant

Start with `help(tenforty)` in Python. The package also ships a short
[Agent Skill](https://agentskills.io/) for interviewing a household and
checking two estimates. It points to the installed guides for tax details.
Installing the package leaves your assistant settings alone.

Look for `.agents/skills/tenforty/SKILL.md` inside the installed `tenforty`
package. If your client needs a separate discovery step, the optional
[Library Skills tool](https://library-skills.io/) can find that file and link
it into your project. The Python guides work offline without any extra tools.

## Arguments

| Argument                     | Type                     | Default             | Notes                              |
|------------------------------|--------------------------|---------------------|------------------------------------|
| `year`                       | int                      | 2025                | 2018–2026 inclusive. OTS covers 2018–2023 and the graph covers 2024–2026. Every 2026 result is provisional and names its draft sources in assumptions. |
| `state`                      | str \| None               | None                | Two-letter state code, or None for a federal-only return. In 2026 only the eight states above are available, even with `allow_unvalidated=True`. For 2018-2023, OTS computes CA, MA, NC, NJ, NY, OH, PA, VA and the no-income-tax states, for the years it has them ([States before 2024](backends.md#states-before-2024)). The graph backend has every state and DC for 2024-2025, and computes those outside graph scope only with `allow_unvalidated=True`: [Which backend computes your return](backends.md#which-backend-computes-your-return). Every state return is for a full-year resident; part-year resident and nonresident state returns are not computed: [Residency](coverage.md#residency) |
| `filing_status`              | str                      | Single              | "Single", "Married/Joint", "Head_of_House", "Married/Sep", "Widow(er)". Every status computes Form 1040 for a filer who was a US citizen or resident alien all year and, on Married/Joint, a spouse who was too (or a couple who chose to be treated as residents for the entire year). Form 1040-NR and dual-status returns are not computed and not refused: [Residency](coverage.md#residency) |
| `num_dependents`             | int                      | 0                   | `>= 0`. Total dependents (qualifying children and qualifying relatives). Each gets the child tax credit or the $500 credit for other dependents; see `num_ctc_dependents`. Applied for 2023 on OTS and 2024-2026 on the graph backend; OTS 2018-2022 applies neither, and records `federal.schedule_8812.credits_not_applied_ots_pre_2023` in `result.assumptions` when this is above 0 ([coverage](coverage.md#earlier-years-20182023)). The refundable ACTC and dependent care are not modeled; the EITC is `federal_earned_income_credit` (see `num_eitc_children`). |
| `num_ctc_dependents`         | int \| None              | None                | Keyword-only. `>= 0`. How many of `num_dependents` are child tax credit qualifying children (under 17, valid SSN; Schedule 8812 line 4). Unset means all of them, and for 2023–2026 with `num_dependents > 0` records an assumption in `result.assumptions` (even where no credit is payable, such as at zero tax or above the phase-out). Set it lower for dependents who only get the $500 other-dependent credit: children 17+, dependents without an SSN, qualifying relatives. The AZ graph takes this count as Form 140 box 10a, so a child under 17 without an SSN gets Arizona's $25 credit rather than $100. Must not exceed `num_dependents` |
| `dependent_exemptions`       | float                    | 0.0                 | State exemption dollars (not a count). A nonzero value is refused in 2026 and on OTS. Auto accepts it for IN, ME, NJ and VA 2024–2025. Explicit graph with `allow_unvalidated=True` also accepts it for GA, HI, KS, LA 2024, MD 2024–2025, VT and WV. See its docstring in `TaxReturnInput` for the per-state rules |
| `num_eitc_children`          | int \| None              | None                | Keyword-only. `>= 0`. Earned income credit qualifying children (Schedule EIC; at most 3 count): under 19, a student under 24, or disabled, with a valid SSN, living with you over half the year, and not claimed for the EIC by anyone else. Never inferred from `num_dependents` or the child tax credit count (a noncustodial parent with a Form 8332 release gets the CTC, not the EIC). Graph only |
| `eitc_eligible`              | bool \| None             | None                | Keyword-only. You meet the EIC conditions the inputs cannot show: valid SSNs, citizen or resident alien all year, no Form 2555, not another taxpayer's qualifying child, not barred after a disallowance; with no qualifying child also all of Pub 596 Rule 11 (one person, you or a joint spouse, at least 25 and under 65 at year end, by Rule 11's birth-date bounds), nobody's dependent or qualifying child, U.S. home over half the year. `filer_65_or_older`/`spouse_65_or_older` never affect the EIC. `False`: the credit is 0. `True` with `num_eitc_children`: computed. Otherwise `federal_earned_income_credit` is `None` (not determined). Graph Missouri returns, derivatives of an output that reads the EIC, and solves whose answer depends on it require these facts. Graph only |
| `standard_or_itemized`       | str                      | Auto                | Federal deduction election: "Auto" takes the larger; "Standard" or "Itemized" forces that choice ([contract](deduction-choice-contract.md)); for 2018-2019 "Itemized" has no effect: the larger is taken, and a return that took the standard deduction records `federal.schedule_a.line_18.election_not_applied_ots_pre_2020` in `result.assumptions`. Married/Sep whose spouse itemizes on the federal return: pass "Itemized", since the standard deduction is not allowed (IRC 63(c)(6)(A)); "Auto" cannot know and takes the larger |
| `w2_income`                  | float                    | 0.0                 | `>= 0`. W-2 box 1 wages (Form 1040 line 1a). For 2024–2026 positive-wage returns, tenforty assumes W-2 box 5 Medicare wages equal box 1 for Form 8959 Additional Medicare Tax and reports `federal.form_8959.line_1.w2_box_1_used_as_box_5` in `result.assumptions`. Pre-tax elective deferrals (such as traditional 401(k), 403(b) or 457(b) contributions) reduce box 1 without reducing box 5—unlike additional income—so when box 5 exceeds box 1 near or above the Form 8959 threshold ($200,000 Single/Head of Household, $250,000 Married/Joint, $125,000 Married/Sep), Additional Medicare Tax can be understated. Keep `w2_income` at box 1. |
| `taxable_interest`           | float                    | 0.0                 |                                    |
| `tax_exempt_interest`        | float                    | 0.0                 | Keyword-only. Form 1040 line 2a. Not taxed federally; counts toward the EIC investment income limit. Graph only. MA requires `state_facts.MA(taxable_exempt_interest=...)` when nonzero ([Massachusetts](states/MA.md)), and IN `state_facts.IN(taxable_exempt_interest=...)` ([Indiana](states/IN.md)) |
| `qualified_dividends`        | float                    | 0.0                 |                                    |
| `ordinary_dividends`         | float                    | 0.0                 | Total ordinary dividends, including qualified |
| `short_term_capital_gains`   | float                    | 0.0                 |                                    |
| `long_term_capital_gains`    | float                    | 0.0                 |                                    |
| `collectibles_gain`          | float                    | 0.0                 | Keyword-only. 28% rate gain, Schedule D line 18 (collectibles), the part of `long_term_capital_gains` taxed at up to 28%: never added to it. Non-negative; with `unrecaptured_section_1250_gain` it may not exceed `long_term_capital_gains` (`ValueError`). Taxed through the Schedule D Tax Worksheet and Form 6251 Part III (graph, 2024 and later). OTS refuses a positive amount in every year (code `ots_special_rate_gain`); any backend refuses it with a negative `short_term_capital_gains` (code `special_rate_gain_with_loss`) |
| `unrecaptured_section_1250_gain` | float                | 0.0                 | Keyword-only. Schedule D line 19, the part of `long_term_capital_gains` taxed at up to 25%; otherwise as `collectibles_gain` |
| `self_employment_income`     | float                    | 0.0                 | Schedule C profit used by Schedule SE and QBI. On a Married/Joint return it is a household total: Schedule SE is figured once, as one spouse's, with all `w2_income` taken as the other spouse's wages, and `federal.schedule_se.joint_one_schedule_se` is recorded in `result.assumptions` from $400 of net earnings ([coverage](coverage.md#situations)). For 2024–2026 joint returns, pass the per-spouse pair below instead |
| `filer_self_employment_income`, `spouse_self_employment_income` | float \| None | None | Keyword-only. Married/Joint, 2024–2026, graph engine. Each spouse's own Schedule C profit or loss, passed together (zero allowed): each spouse with $400 of net earnings gets their own Schedule SE (own $400 floor, own wage base), and the two taxes add on Schedule 2 line 4. Their sum is the household `self_employment_income` every other line reads; passing a nonzero `self_employment_income` too is refused. Form 8995 lists each business separately; above the Form 8995 limit ($383,900 for 2024, $394,600 for 2025) a return with a business for each spouse is refused, because Form 8995-A needs each business's own wages and property. OTS refuses them. In an `evaluate_returns` frame the `self_employment_income` input column echoes the aggregate as passed, which is 0.0 on a split row (its default), not the computed household sum |
| `filer_social_security_wages`, `spouse_social_security_wages` | float \| None | None | Keyword-only, with the pair above. Each spouse's own W-2 box 3 plus box 7 (Social Security wages and tips), which use up that spouse's Social Security wage base before their self-employment earnings (Schedule SE line 8a). Never inferred from `w2_income`: when `w2_income` is nonzero both are required (zero allowed), else `UnsupportedInputError` with code `required_fact`; with no wages an omitted one is 0. `w2_income` stays the household's box 1 |
| `qbi_w2_wages`               | float                    | 0.0                 | W-2 wages paid by the QBI business or aggregation |
| `qbi_ubia`                   | float                    | 0.0                 | UBIA of qualified property for that business or aggregation |
| `qbi_is_sstb`                | bool or None             | None                | Required for positive QBI above the Form 8995 threshold in 2024 through 2026. Pass False for a business that is not a specified service trade or business. |
| `rental_income`              | float                    | 0.0                 |                                    |
| `schedule_1_income`          | float                    | 0.0                 |                                    |
| `itemized_deductions`        | float                    | 0.0                 | **Deprecated; use `federal_itemized`.** An aggregate whose AMT treatment it does not state, so each backend applies its shipped convention (reported in `assumptions`); see [Itemized deductions](itemized-deductions.md) |
| `state_adjustment`           | float                    | 0.0                 | **Deprecated; avoid.** Meaning depends on state and backend; see [`state_adjustment`](#state_adjustment-deprecated) |
| `incentive_stock_option_gains` | float                  | 0.0                 |                                    |
| `state_and_local_taxes`      | float                    | 0.0                 | Schedule A line 5d (entered on 5a), capped on line 5e: $10,000 ($5,000 MFS) through 2024. For 2025, $40,000 less 30% of AGI over $500,000 ($250,000 MFS), not below $10,000; MFS then halves that result (equivalently $20,000 less 15% of AGI over $250,000, not below $5,000) |
| `qualified_tips`             | float                    | 0.0                 | 2025 and 2026. W-2 box 7 tips already in `w2_income`; Schedule 1-A Part II, Form 1040 line 13b |
| `qualified_overtime`         | float                    | 0.0                 | 2025 and 2026. FLSA overtime premium already in `w2_income`; Schedule 1-A Part III |
| `vehicle_loan_interest`      | float                    | 0.0                 | 2025 and 2026. Qualified passenger vehicle loan interest; Schedule 1-A Part IV |
| `filer_65_or_older`          | bool                     | False               | Additional standard deduction; for 2025 also the Schedule 1-A senior deduction |
| `spouse_65_or_older`         | bool                     | False               | As above for the spouse; Married/Joint or Married/Sep only (MFS: standard deduction box only) |
| `filer_blind`                | bool                     | False               | Keyword-only. The filer was blind at year end (totally blind, no better than 20/200 in the better eye with correction, or a field of vision of 20 degrees or less). Adds one box of the additional standard deduction, the same amount as an age-65 box; never the 2025 senior deduction. Maine counts the box in its own standard deduction (Form 1040ME line 17); any other state's own blindness exemption, deduction or credit is not applied. Where tenforty knows the state has one, `assumptions` records it as not applied; where the state-year was not researched, it records `state.blindness.provision_not_researched` instead. In HI, IN, MD, NJ and, for 2024, LA a `dependent_exemptions` total that includes the exemption applies it (for HI the final N-11 line 25 total, for LA 2024 the full exemption dollar total; see `dependent_exemptions`) ([State facts](state-facts.md#blindness)) |
| `spouse_blind`               | bool                     | False               | Keyword-only. As above for the spouse; Married/Joint or Married/Sep only (MFS: the IRS counts the box when the spouse had no income, is not filing and cannot be claimed as a dependent); any other status raises `ValueError`. On a Maine MFS return the spouse's box also needs `dependent_exemptions` (10,000 for 2024, 10,300 for 2025) for the spouse's exemption; until then `assumptions` reports `me.form_1040me.line_13.spouse_exemption_not_included` ([Maine](states/ME.md#inputs-refused-or-not-read)) |
| `filer_claimable_as_dependent` | bool                   | False               | Keyword-only. Someone can claim the filer as a dependent. The basic standard deduction is the Standard Deduction Worksheet for Dependents: the larger of earned income plus $450 and $1,300 (2024; $450 and $1,350 for 2025), at most the basic amount, plus the age and blind boxes. Earned income is wages plus self-employment income less the deductible half of SE tax. `"Auto"` itemizes when Schedule A beats the limited amount. A positive `num_dependents`, or `eitc_eligible=True` with `num_eitc_children=0`, raises `ValueError` (a claimable filer cannot claim dependents, nor the EIC without a child); Widow(er) raises `ValueError` (the worksheet has no amount for it). OTS (2018-2023) has no worksheet: it raises `UnsupportedInputError` where the worksheet lowers the deduction and computes the return where it gives the full amount. `assumptions` records `federal.form_8615.not_applied` when the unearned-income inputs are over the year's Form 8615 threshold (not with `filer_65_or_older=True`), `federal.dependent_filer.joint_return_with_tax` on a joint return with tax, and a state record on every taxing state return ([State facts](state-facts.md#dependent-filers)) |
| `spouse_claimable_as_dependent` | bool                  | False               | Keyword-only. Married/Joint only: someone can claim the spouse as a dependent, which applies the same worksheet to the joint return. Any other status raises `ValueError`: the worksheet applies "if someone can claim you, or your spouse if filing jointly" |
| `social_security_benefits`   | float                    | 0.0                 | Keyword-only. Box 5 (net benefits) of all Forms SSA-1099 and RRB-1099, Form 1040 line 6a; at least 0. The taxable part (line 6b) comes from the Social Security Benefits Worksheet, line by line and unrounded. 2024–2026; OTS years refuse a positive amount |
| `ira_distributions`          | float                    | 0.0                 | Keyword-only. Form 1040 line 4a, gross IRA distributions (Form 1099-R box 1); at least 0. A positive amount requires `taxable_ira_distributions` |
| `taxable_ira_distributions`  | float \| None            | None                | Keyword-only. Form 1040 line 4b: box 2a or the amount you worked out (Form 8606 basis, Roth, rollover, conversion, qualified charitable distribution); 0 if none is taxable. Required when `ira_distributions` is positive, refused without it, at most it. Never assumed fully taxable. A positive amount records `federal.retirement_distributions.no_additional_tax` |
| `pensions`                   | float                    | 0.0                 | Keyword-only. Form 1040 line 5a, gross pension and annuity distributions (Form 1099-R box 1); at least 0. A positive amount requires `taxable_pensions` |
| `taxable_pensions`           | float \| None            | None                | Keyword-only. Form 1040 line 5b, by the same rules as `taxable_ira_distributions` (box 2a, or as worked out, for example by the Simplified Method) |
| `unemployment_compensation`  | float                    | 0.0                 | Keyword-only. Schedule 1 line 7 (Form 1099-G box 1, less any repaid in the same year); at least 0. OTS years refuse a positive amount |
| `lived_with_spouse`          | bool \| None             | None                | Keyword-only. Married/Sep only: True if the filer lived with the spouse at any time during the year. Required, with no default, on a Married/Sep return with `social_security_benefits` (worksheet base amount $0 or $25,000), and where a Married/Sep filer 65 or older would have a credit for the elderly if they lived apart (for `marginal_rate(s)`, a positive Schedule R line 20); any other status raises `ValueError` |
| `federal_itemized`           | `FederalItemized` \| None | None                | Keyword-only. Itemized deductions other than taxes, net of federal limits, as allowed for the regular tax and for the AMT: `FederalItemized(regular_tax=..., amt=...)`; see [Itemized deductions](itemized-deductions.md) |
| `state_facts`                | model or tuple           | None                | Keyword-only. State-specific facts from `tenforty.state_facts`, e.g. `state_facts=tenforty.state_facts.OH(spouses_both_have_qualifying_income=False)`; one model, or a tuple for distinct states. `tenforty.state_facts.available(state, year)` lists them. Some are required where no default would be right: graph Indiana returns (`county_code`), Ohio, Virginia and Mississippi Married/Joint returns, North Carolina Married/Sep returns and Mississippi Widow(er) returns raise until the facts are given. See [State facts](state-facts.md) |
| `on_error`                   | str                      | raise               | "raise", "warn" or "ignore". Under warn/ignore a failed return has NaN in every numeric output and `assumptions` of None, never $0; see [Failures and on_error](error-handling.md#failures-and-on_error) |
| `backend`                    | str                      | "auto"              | "auto", "ots", or "graph". "auto" uses OTS for 2018-2023 and graph for 2024–2026 within graph scope. Only 2024–2025 allow other states via `allow_unvalidated=True`. See [Which backend computes your return](backends.md#which-backend-computes-your-return) and [Choosing a backend](error-handling.md#choosing-a-backend). **"ots" computes 2018-2023 only:** for 2024 or later it raises `UnsupportedReturnError` with code `"graph_only_year"`, whatever `on_error` says; omit `backend` instead. See [Tax years 2024 and later are graph-only](backends.md#tax-years-2024-and-later-are-graph-only) |
| `allow_unvalidated`          | bool                     | False               | Keyword-only. Let `backend="graph"` (and `marginal_rate(s)`, `solve_for_income`) compute a state return outside graph scope, which the graph is not yet validated for. No effect on "ots" or "auto" |

### `state_adjustment` (deprecated)

`state_adjustment` is a legacy escape hatch with no single meaning, and a
nonzero value emits a `DeprecationWarning`. We recommend against new use; named
single-meaning inputs will replace it (tenforty-tj2.1, tenforty-tj2.2). AL stays
out of `backend="auto"` graph scope while it means different things on the two
backends (tenforty-yu51).

| Backend and state | What `state_adjustment` does |
|---|---|
| OTS, CA 2020-2023 | Schedule CA Part II addition to itemized deductions (`CA540_P2_Add_6`); no effect with the standard deduction. Refused on 2018 and 2019, whose templates lack the line |
| Graph, CA | Refused when nonzero; pass California itemized deductions as `state_facts.CA(itemized_deductions=...)`, and the other Schedule CA (540) Part I income adjustments as `state_facts.CA(income_subtractions=..., income_additions=...)`, which leave out what tenforty enters from `taxable_exempt_interest`, `taxable_other_income` and `state_wages` ([California](states/CA.md)) |
| Graph, AL | The Form 40 standard deduction amount (`al_40_L12_std`) |
| Everywhere else | OTS ignores it; the graph refuses a nonzero value |

## The `evaluate_returns` frame

Every frame has the same columns, in the same order, with the same dtypes,
whichever backend computed it and whether the batch is empty, succeeded,
partly failed, or mixed engines under `backend="auto"`:

- the inputs, in the order of the `evaluate_returns` signature (`year`
  through `spouse_65_or_older`, then the keyword-only `filer_blind`,
  `spouse_blind`, `collectibles_gain`, `unrecaptured_section_1250_gain`,
  `filer_claimable_as_dependent`, `spouse_claimable_as_dependent`,
  `social_security_benefits`, `ira_distributions`,
  `taxable_ira_distributions`, `pensions`, `taxable_pensions`,
  `unemployment_compensation`, `lived_with_spouse`, `num_ctc_dependents`,
  `tax_exempt_interest`, `num_eitc_children`, `eitc_eligible`,
  `federal_itemized_regular_tax`, `federal_itemized_amt` and `state_facts`),
  then the return fields of `InterpretedTaxReturn`;
- `year`, `num_dependents` and `num_ctc_dependents` are Int64; `num_eitc_children`
  is a nullable Int64, `eitc_eligible` and `lived_with_spouse` nullable Booleans,
  `taxable_ira_distributions` and `taxable_pensions` nullable Float64, and the two
  `federal_itemized_*` echoes nullable Float64 (null when not supplied); `state`,
  `filing_status`, `standard_or_itemized` and `state_facts` are String (`state`
  is null for a federal-only return, `state_facts` the canonical JSON of the
  model for the row's state, or null); boolean inputs are Boolean; float inputs
  and every numeric output are Float64, even when you pass whole numbers;
  `assumptions` is List(String), each element one record's JSON;
- the four rate columns (`federal_tax_bracket`, `federal_effective_tax_rate`,
  `state_tax_bracket`, `state_effective_tax_rate`) are null where the rate is
  not defined. A failed row has NaN in every numeric output and a null
  `assumptions`.

The input columns echo **your request**, after broadcasting: they identify
which return a row answers, not the values the engine used. For example, an
`ordinary_dividends` below `qualified_dividends` is lifted before computing,
but the frame shows the value you passed.

In `mode="cross"` the rows are the Cartesian product of the inputs, taken in
signature order (the first argument varies slowest). In `mode="zip"` row *i*
answers the *i*-th element of each list.

The three `qbi_` inputs describe one trade or business, or businesses the
taxpayer has validly aggregated for section 199A. They are not totals across
unrelated businesses, because Form 8995-A applies its wage and UBIA limitation
per business or valid aggregation. Their defaults model a non-SSTB business
with no business W-2 wages or qualified property. The OTS backend uses OTS's
Form 8995 for the independent QBI base and taxable-income ceiling, then applies
the missing Form 8995-A wage, property, and SSTB limitation in tenforty's
orchestration layer before rerunning Form 1040.

## Outputs

| Output Field                    | Description                                           |
|---------------------------------|-------------------------------------------------------|
| total_tax                       | Combined federal and state tax liability              |
| federal_adjusted_gross_income   | Federal Adjusted Gross Income (Form 1040 Line 11)     |
| federal_effective_tax_rate      | Federal total tax as a percent of federal taxable income; None when taxable income is not positive |
| federal_tax_bracket             | Rate-schedule bracket (percent) holding federal taxable income; a threshold amount stays in the lower bracket |
| federal_taxable_income          | Income subject to federal tax after deductions        |
| federal_qbi_deduction           | Qualified business income deduction (Form 8995/8995-A) |
| federal_amt                     | Federal Alternative Minimum Tax                       |
| federal_income_tax              | Federal income tax + AMT (excludes SE tax, NIIT, Additional Medicare Tax) |
| federal_se_tax                  | Federal self-employment tax (Schedule 2 line 4: each spouse's Schedule SE together) |
| federal_niit                    | Net Investment Income Tax (Form 8960)                 |
| federal_additional_medicare_tax | Additional Medicare Tax (Form 8959)                   |
| federal_child_tax_credit        | Nonrefundable child tax credit + credit for other dependents (Schedule 8812 line 14, Form 1040 line 19); already subtracted in federal_total_tax. Excludes the refundable ACTC |
| federal_earned_income_credit    | Earned income credit (Form 1040 line 27; 2025 line 27a), read from the EIC Table. Refundable: a payment, not subtracted in federal_total_tax. Graph (2024–2026): 0 with `eitc_eligible=False`; computed with `eitc_eligible=True` and `num_eitc_children`; otherwise `None` (not determined). Always `None` on OTS. 0 is a determined zero |
| federal_total_tax               | Total federal tax (income tax + SE + NIIT + Additional Medicare) |
| state_adjusted_gross_income     | State-level Adjusted Gross Income                     |
| state_taxable_income            | Income subject to state tax after deductions          |
| state_total_tax                 | Total state tax liability                             |
| state_tax_bracket               | Rate-schedule bracket (percent) at the income subject to the schedule (Ohio uses taxable nonbusiness income). None when unavailable |
| state_effective_tax_rate        | State tax as a percent of state taxable income; None when not defined |
| assumptions                     | Recorded conventions this computation used because no input supplied them, as `Assumption` records (`()` if none were recorded; `None` on a failed return). Most are state conventions; Federal records have `state` null: `federal.itemized_deductions.legacy_amt` for the deprecated `itemized_deductions`, records where an OTS 2018-2023 return leaves out a credit, an election or a tax, `federal.schedule_se.joint_one_schedule_se` for a joint return's one Schedule SE, `federal.form_8995.qbi_loss_carryforward_not_tracked` for a qualified business net loss, `federal.form_1040.line_12e.spouse_eligibility` when a separate filer uses the spouse’s age or blindness for the standard deduction, and `federal.form_8615.not_applied` and `federal.dependent_filer.joint_return_with_tax` for a filer who can be claimed as a dependent (listed in [State facts](state-facts.md)). In `evaluate_returns`, a list of each record's JSON. See [State facts](state-facts.md) and [Itemized deductions](itemized-deductions.md) |

For 2024–2026, the federal bracket uses total taxable income on Form 1040
line 15. Long-term gains and qualified dividends can put that total above
the bracket for the next dollar of wages. For planning, use
[`marginal_rate()`](#marginal-rates-for-every-input). It reflects all taxes
in the selected output and the effects of phase-outs, so it can be above
or below the bracket. The graph reports state brackets for CA,
NJ, NY, OH, OR and VA at full precision; OTS prints its bracket to 0.1%, so
the two can differ in the last digit (NY 6.85% is 6.9 on OTS).


### Reading the 2024 and 2025 assumptions

Each record identifies a convention or an omission that can matter for
this household. In a batch the records are JSON strings in each row's
`assumptions` list. In particular:

- A positive childless earned income credit can coexist with the age-65
  standard deduction. When everyone who could pass the credit's age test
  has the age box checked, the result names the January 1 birth date that
  satisfies both tests. Check [2024 Publication 596](https://www.irs.gov/pub/irs-prior/p596--2024.pdf)
  or [2025 Publication 596](https://www.irs.gov/pub/irs-prior/p596--2025.pdf),
  Rule 11. Pass `eitc_eligible=False` if nobody meets the test.
- Enter Schedule D gains and losses after any applicable carryover. Include
  qualified dividends in ordinary dividends. The result flags an increase
  to the ordinary amount or an omitted breakdown that affects taxable dividends.
- Enter rental and other losses after applicable limits. A separate record
  explains how passive rent, active business income and qualified pensions
  enter the net investment income tax calculation when classification matters.
- Check the business's own wages and property basis when the Form 8995-A
  limitation reduces the deduction. Enter qualifying amounts with
  `qbi_w2_wages` and `qbi_ubia`. Explicit zeros settle those questions.

## Marginal rates and solving for an input

These functions use the [graph backend](backends.md) for 2024–2026.
For 2026, pass `with_assumptions=True` to see the draft sources used by
a rate or solve. Plain calls warn about provisional results.
Use `on_step="closer"` for [2026 income solving](guides/federal-2026.md#solving-for-income)
when the Tax Table skips your target. The default raises with both neighbours.
Only federal outputs are available for 2026 solving.

- `marginal_rates(...)` gives the planning sensitivity of an output to every
  continuous input at once; `marginal_rate(..., wrt=...)` does one input.
  Python computes the planning slope exactly and returns a float.
- `solve_for_income(target_tax, ..., for_input="w2_income")` finds a value of
  one input whose output is within `tenforty.SOLVE_TOLERANCE` (one millionth
  of a dollar, inclusive; at very large magnitudes the float views can differ
  by slightly more while the exact values are within it) of the target, on
  the exact engine, searching outward from the input's value. On a stepped
  output (Tax Table rows, whole-dollar state rounding) any input on the
  target's step can come back. When it cannot reach the target, it raises
  `GraphSolverError` (see [Error Handling](error-handling.md)),
  for example with the two adjacent inputs that straddle a target between two
  Tax Table rows.
  `on_step="closer"` returns the closer of the two with its miss instead ([details](exact-solver-runtime.md#when-the-output-steps-over-the-target)).
- A derivative or solve can need a state fact that `evaluate_return` only
  reports as an assumption: one that moves the requested output but not the
  tax, such as New Jersey's 62-or-older facts for every New Jersey output but
  tax ([New Jersey](states/NJ.md)). A solve checks it at every input it
  returns or reports, and raises `UnsupportedInputError` with code
  `required_fact`.
  [Exact evaluation and the exact solver](exact-solver-runtime.md)
  has the details.

### Marginal rates for every input

`marginal_rates` reports how a selected output responds to every continuous
public input at once:

``` python
from tenforty import marginal_rates

rates = marginal_rates(
    year=2024,
    filing_status="Single",
    w2_income=100_000,
)

rates["w2_income"]
```

The returned dictionary uses the same natural input names as
`evaluate_return`. It includes federal inputs and any continuous inputs mapped
by the selected state; discrete choices such as filing status and number of
dependents are omitted. The existing `marginal_rate(..., wrt="w2_income")`
function remains available for one input at a time.

When an input is zero, increasing it can make another fact required.
For state or combined outputs, `marginal_rate` raises `UnsupportedInputError`
with code `required_fact` when that change directly requires a missing state
fact. `marginal_rates` returns `None` for each affected input and keeps the other
rates. Ask for one of those inputs with `marginal_rate` to see which fact to
supply. Federal-only rates remain available.

For instance, before increasing `schedule_1_income` in California,
supply the amount California taxes in
`state_facts=tenforty.state_facts.CA(taxable_other_income=...)`.
Use zero only if you know none of the amount is taxable there. For a
comparison, evaluate both scenarios with the facts that apply to each.

**New qualified dividends.** While `qualified_dividends` is below
`ordinary_dividends`, increasing just the qualified part reclassifies
existing income. The total stays fixed and the rate is often negative.
At or above the total, both amounts rise together. To measure a new
qualified dividend, compare two `evaluate_return()` calls. Increase both
inputs by the dividend amount in the second call.

Both Python rate functions follow a small increase in the selected input.
At a continuous kink the rate uses the side reached by that increase.
For example, if two amounts tie and the worksheet takes their minimum,
the amount that grows more slowly sets the rate. Each input moves all the
lines it feeds together, including the federal and state lines for total tax.

The graph reads a float as its shortest round-trip decimal. The same exact
arithmetic now selects branches for estimates and rates, including when
cents cancel at a threshold. Python converts the final slope to a float
once. See [what is exact](exact-solver-runtime.md#what-is-exact).

**Use two return evaluations to measure a jump.** A planning rate excludes
the size of a sudden gain or loss of a credit. On a Tax Table line it uses
the bracket rate at the row midpoint. An extra dollar may leave the table
tax unchanged or move it by an entire row. A cliff can also change which
worksheet applies. The rate describes the side reached by increasing the
input, subject to those planning conventions.

If the exact engine cannot establish a direction, `marginal_rate` raises
`GraphDirectionalError` naming the input and output. `marginal_rates` gives
`None` for that direction and keeps the others. Errors applying to the whole
return still raise. The browser calculator computes slopes with floating-point
arithmetic and can select a different side of a tie.

With negative `short_term_capital_gains`, increasing `collectibles_gain`
or `unrecaptured_section_1250_gain` from zero would require loss netting
that the calculator does not support. Both entries are `None` in
`marginal_rates`. Requesting either through `marginal_rate` raises
`UnsupportedInputError` with code `special_rate_gain_with_loss`.

**State and total-tax slopes include the state.** Whole-dollar rounding of a
form line passes the underlying rate through, so on a 2025 Single IL return
with $120,000 of wages the state slope is the 4.95% flat rate. A stepwise
phase-out (a reduction per whole $1,000 or per interval, such as California's
exemption credit) contributes no slope. `output="federal_total_tax"` still asks for the federal
part alone.

The reproducible
[autodiff planning examples](autodiff-applications.md) show a full
next-dollar table, the interaction between wages and long-term-gain stacking,
and a bounded ordinary-income sizing exercise. They also measure where forward
simulation remains competitive and explain why derivatives alone cannot find
true tax cliffs.
