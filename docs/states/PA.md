# Pennsylvania (PA-40, 2024 and 2025)

Graph computes the Pennsylvania PA-40 and Schedule SP for full-year residents
in 2024 and 2025, and the default, `backend="auto"`, sends these returns to graph. OTS
computes 2023.

## Quick start

Use this for a full-year Pennsylvania resident. `state_total_tax` is PA-40 line
12 less Schedule SP Tax Forgiveness (line 21), before other-state and local
earned income taxes. Schedule O deductions (line 10, including 529
contributions and the 2025 student-loan interest deduction) are not public
inputs; see [What each result means](#what-each-result-means).

```python
from tenforty import evaluate_return

result = evaluate_return(
    year=2025,
    state="PA",
    filing_status="Single",
    w2_income=50_000,
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

If your W-2 box 16 state wages differ from federal box 1 (for example, 401(k)
or 403(b) deferrals, which Pennsylvania taxes), pass
`state_facts=state_facts.PA(state_wages=...)`; see [Required facts](#required-facts).

## What each result means

| Result field | PA-40 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 9, total PA taxable income: the positive income classes added, a loss in one class offsetting nothing | not a tax |
| `state_taxable_income` | Line 11: line 9 less Schedule O deductions (line 10, including 529 contributions and the 2025 student-loan interest deduction — not a public input, so equal to line 9) | not a tax |
| `state_total_tax` | Line 12 (line 11 × 3.07%) less line 21, the Schedule SP Tax Forgiveness Credit, never below 0 | After Tax Forgiveness only. Before the resident credit for tax paid to other states (line 22), other credits (line 23), withholding and payments, none of which is a public input |

Every entry and line 12 are whole dollars, 50 cents and over rounded up, as
the form requires (PA-40 IN p. 4). `num_dependents` is the Schedule SP count
of dependent children (line 19b).

## Retirement income

`social_security_benefits`, `taxable_ira_distributions`, `taxable_pensions`
and `unemployment_compensation` do not reach the PA-40, which builds income
from its own classes. Pennsylvania generally exempts eligible retirement
benefits. Early distributions above recovered contributions can be taxable
on line 1a. Check the [Pennsylvania compensation guide](https://www.pa.gov/agencies/revenue/forms-and-publications/pa-personal-income-tax-guide/gross-compensation).
A positive amount, or a gross distribution above its taxable amount, records
`state.retirement_income.not_applied` (value `not_included`): Pennsylvania
tax may be understated or overstated, and
Schedule SP eligibility income can be understated. The Pennsylvania figure is
provisional.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.PA(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | PA taxes interest and exempt-interest dividends from other states' bonds, not from Pennsylvania or U.S. bonds. The federal amount does not say which paid it. Give the other-state part; 0 is allowed, and it cannot exceed `tax_exempt_interest`. |
| `state_facts.PA(taxable_other_income=...)` | `schedule_1_income` is nonzero | PA taxes other income by its source: pay is compensation, prizes and gambling winnings are line 8, and some (alimony) is not taxed. Give the PA-taxable part; 0 is allowed, and it cannot exceed a positive `schedule_1_income`. It is added to line 8, which gives the same tax as the line the form names; the rest counts as Schedule SP eligibility income. |
| `state_facts.PA(spouse_eligibility_income=...)` | Married/Sep, when your own Schedule SP eligibility income is at most $15,250 plus $9,500 per dependent child and `separated_from_spouse` is not True | A married claimant filing separately uses both spouses' eligibility income with Table 2 (Schedule SP Columns B and C). Above that limit no forgiveness is possible, so it is not asked for. |

Two optional facts:

- `state_facts.PA(state_wages=...)`: your W-2 box 16 state wages, all W-2s
  added. It replaces `w2_income` (box 1) on line 1a. Box 16 includes 401(k)
  and 403(b) deferrals, which PA taxes and box 1 leaves out, and the spread on
  incentive stock options exercised in the year, which the employer must
  report as PA pay; `incentive_stock_option_gains` is then not added again.
- `state_facts.PA(separated_from_spouse=True)`: Married/Sep only. You are
  separated under a written agreement, or lived apart from your spouse for all
  of the last six months of the year. Schedule SP then uses Table 1 with your
  own income only.

## Assumptions reported

Each appears in `result.assumptions` when it applies.

- `pa.pa_40.line_1a.federal_wages` (OTS and graph): line 1a is `w2_income`,
  federal box 1, so elective deferrals PA taxes are missing. Reported when
  wages are nonzero and, on graph, `state_wages` is absent.
- `pa.pa_40.line_5.federal_gains` (OTS and graph): line 5 is the federal
  short- plus long-term gain as given. A federal capital loss carryover (PA
  allows none), capital gain distributions (PA dividends, line 3) and PA basis
  differences are not adjusted. Reported when either gain is nonzero.
- `pa.pa_40.joint_class_household_totals` (OTS and graph): on a joint return,
  lines 4, 5 and 6 take household totals, so one spouse's loss nets against
  the other's income in that class, which PA does not allow. Reported when a
  business, gain or rental amount is nonzero. With
  `filer_self_employment_income` and `spouse_self_employment_income` (graph,
  2024-2025), line 4 adds each spouse's positive business result (one
  spouse's loss never offsets the other's income; PA DFO-02, p.15), so the
  record then names lines 5 and 6 only and appears only with a nonzero gain
  or rental amount.
- `pa.schedule_sp.married_table` (graph): a Married/Sep return without
  `separated_from_spouse` uses the married Table 2. Reported when
  `spouse_eligibility_income` is supplied, which is required wherever your own
  income allows forgiveness.
- `pa.schedule_sp.dependents_are_children` (graph): `num_dependents` counts
  every federal dependent, but line 19b counts dependent children only (your
  children, grandchildren or foster children), so a dependent parent or other
  relative overstates forgiveness. Reported only where the reading can change
  the forgiveness: `num_dependents` is nonzero, line 12 less the resident
  credit is positive, and Schedule SP eligibility income gives a higher
  forgiveness percentage with these dependents as children than with no
  dependent children (review decision, 2026-12-18). Above that, forgiveness
  is the same whoever the dependents are: at $75,000 single wages with two
  dependents it is 0 either way (Table 1 ends at $6,500 + 2 x $9,500 + $2,250
  = $27,750). If the federal figures allow it, pass the number of dependent
  children only; that also changes the federal return, which drops the $500
  credit for other dependents for each one left out (and `num_ctc_dependents`
  may not exceed the new count).
- `pa.pa_40.line_2.us_obligation_interest_taxed` (graph): interest from
  direct obligations of the U.S. government is PA tax-exempt (PA-40
  instructions, Line 2. Interest Income), and so is the part of a fund's
  dividends from exempt federal obligations (PA Schedule B instructions). No
  input separates that income, so lines 2 and 3 take `taxable_interest` and
  `ordinary_dividends` whole. Reported when either is positive and tax after
  forgiveness is positive; tax is too high by up to 3.07% of any such income
  (tenforty-s48h.91). OTS does not report it.

## Inputs refused or not read

- Refused when nonzero: `state_adjustment` and `dependent_exemptions`. A negative `incentive_stock_option_gains` is
  refused; a positive one is line 1a compensation (the spread at exercise).
- `tax_exempt_interest` is refused without `taxable_exempt_interest`, and
  `schedule_1_income` without `taxable_other_income`.
- Not read for PA (they change only the federal return):
  `qualified_dividends` (already inside `ordinary_dividends`), itemized
  deductions and `state_and_local_taxes`, the federal tips, overtime and
  vehicle-loan deductions (tips and overtime are compensation inside
  `w2_income`), the age and blindness flags and the QBI inputs. PA has no
  standard deduction or personal exemption and no blindness allowance
  (2023-2025), so `filer_blind` and `spouse_blind` record nothing.
- Lines 1b, 7, 8, 10, 13 to 17, 22, 23, 25 and 27, and other Schedule SP
  eligibility income (Section III lines 3 to 10), are raw graph inputs only.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| `Head_of_House`, `Widow(er)` | Filed as Single (S); `Head_of_House` used to fail with a bare OTSError | Single | PA-40 IN, Filing Status: an unmarried filer files as single (tenforty-r91.9); OTS prices no line by status |
| `state_total_tax` | Line 12 | Line 12 less line 21 | Decision 1; OTS takes line 21 as an input and the map does not fill it |
| Line 12 | Cents | Whole dollars, half up | PA-40 IN p. 4 |
| `tax_exempt_interest` | Ignored | Read with the required fact | PA taxes other states' bond interest (PA-40 IN, line 2) |
| `incentive_stock_option_gains` | Ignored | Line 1a | PA taxes the spread at exercise (PA Personal Income Tax Guide, Gross Compensation) |
| `schedule_1_income` | Ignored | Read with the required fact | PA taxes some of it, by source |
| W-2 box 16, Schedule SP facts | Not accepted | `state_wages`, `spouse_eligibility_income`, `separated_from_spouse` | Graph-only state facts |

## Outside the state total in 2024 and 2025

With wages or business profits, check [local earned income tax](https://dced.pa.gov/local-government/local-income-tax-information/local-withholding-tax-faqs/)
where you work and live. The state total excludes it. For 2025 it also
excludes the [Working Pennsylvanians Tax Credit](https://www.pa.gov/agencies/revenue/resources/tax-types-and-information/personal-income-tax/working-pennsylvanians-tax-credit).
The department calculates 10% of the federal earned income credit after you
file both returns and claim the federal credit. A note flags a possible
credit even when a parent has left the federal eligibility questions open.

## Known gaps

- **Filer someone can claim as a dependent**: the state's own rule for
  such a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records `state.claimable_dependent.provision_not_researched`.
- **U.S. Treasury interest.** `taxable_interest` goes to line 2 whole. PA
  exempts interest on U.S. obligations, so a return with Treasury interest is
  taxed too much; graph reports `pa.pa_40.line_2.us_obligation_interest_taxed`.
  Tracked in tenforty-s48h.91.
- **Exempt-interest dividends** in `taxable_exempt_interest` are added to
  line 2, not line 3 (PA Schedule B line 7). Tax and line 9 are the same,
  because both lines are taxed alike; only the line 2 and line 3 amounts
  differ.
- **`num_dependents` counts all federal dependents**, but line 19b counts
  dependent children only (your children, grandchildren or foster children).
  A dependent parent would overstate forgiveness.
- **Married filing separately and the PIT Guide.** The Schedule SP form and
  instructions use Table 2 for married claimants "even if filing separately".
  The PA Personal Income Tax Guide, Tax Forgiveness, lists a married claimant
  filing separately as single. Graph follows the form
  (docs/validation/derivations/pa-mfs-deferrals-2024-2025.md).
- Per-spouse class amounts on joint returns (tenforty-s48h.75).

## Decisions

1. **`state_total_tax` is after Tax Forgiveness** (the maintainer, 2026-12-16). Line 12
   alone overstates what a forgiveness-eligible filer owes; PA-40 line 21 and
   Schedule SP Section IV lines 12 to 16. Official case PA-s9 (MFJ, $20,000,
   two children) changed from 614 to 0 with this decision.
2. **`num_dependents` feeds line 19b** (review decision, 2026-12-16). Schedule SP
   Section II line 2 counts dependent children claimed on the federal return.
3. **Spouse's income only where it can matter** (review decision, 2026-12-16). Schedule
   SP Section I oval 3b and Table 2; above Table 2's last column ($15,250 plus
   $9,500 per child) on your own income, forgiveness is 0 whatever the
   spouse's income.
4. **Separation defaults to married, reported** (review decision, 2026-12-16). Schedule
   SP Section I oval 2 needs a fact the inputs do not carry.
5. **W-2 box 16 is an optional fact, reported when absent** (review decision,
   2026-12-16; the same fact as New Jersey). People can read it
   off the form. PA-40 IN, Line 1a: "The contributions you make to your
   employer's sponsored retirement plan are PA-taxable compensation". Box 16
   already holds the option spread (PA Personal Income Tax Guide, Gross
   Compensation: stock options "are subject to withholding and reporting in
   the year that they are exercised").
6. **Federal gains are used as given, reported** (review decision, 2026-12-16). PA-40 IN,
   Line 5, and PA Schedule D.
7. **Line 29 overpayment is net of line 27 penalties** (2026-12-16). The form:
   line 24 "more than the total of Line 12, Line 25, and Line 27".
8. **Exempt-interest dividends are not split from line 2** (2026-12-16). PA
   Schedule B line 7; the tax is unchanged.
9. **Whole dollars, half up, on every entry and line 12** (2026-12-16). PA-40
   IN p. 4, "Rounding Numbers".
10. **Schedule 1 other income needs its PA-taxable part** (review decision,
    2026-12-16), rather than a refusal, so one call gives the federal and PA
    returns. PA classifies it by source (PA-40 IN, lines 1a and 8); line 8
    gives the same tax for every source with the public inputs.

Evidence: docs/validation/state-fixtures/PA-2024-2025.md and the PA records in
docs/validation/derivations/.
