# New Jersey (NJ-1040, 2024 and 2025)

Graph computes the New Jersey NJ-1040 for full-year residents in 2024 and
2025, and the default, `backend="auto"`, sends these returns to graph. OTS computes 2023.

## Quick start

Use this for a full-year New Jersey resident. `state_total_tax` is NJ-1040 line
43 before credits and payments — including the New Jersey Child Tax Credit
(line 65, up to $1,000 per qualifying child age 5 or younger at line 42 up to
$30,000), property tax credit, and EITC, which are not subtracted.

A wage-only return needs no extra facts; an investment-only return where the
retirement exclusion (lines 28a–28c) could change tax asks for
`filer_62_or_older` (`True` or `False`, age as of December 31):

```python
from tenforty import evaluate_return, state_facts

wages = evaluate_return(
    year=2025, state="NJ", filing_status="Single", w2_income=50_000
)
dividends = evaluate_return(
    year=2025,
    state="NJ",
    filing_status="Single",
    ordinary_dividends=25_000,
    state_facts=state_facts.NJ(filer_62_or_older=False),
)
print(wages.state_total_tax, dividends.state_total_tax)
```

See [Required facts](#required-facts) for joint age-62 returns, property tax
and medical deductions, and Schedule 1 or tax-exempt interest facts.

## What each result means

| Result field | NJ-1040 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 29, New Jersey gross income: lines 15 to 26 by category, a category with a net loss entering nothing, less the retirement exclusions (line 28c, below) | not a tax |
| `state_taxable_income` | Line 42: line 29 less exemptions and deductions (line 38) and the property tax deduction (line 41) | not a tax |
| `state_total_tax` | Line 54. With the public inputs this is line 43, the tax from the Tax Table (below $100,000) or the Tax Rate Schedules; no tax at gross income of $10,000 or less ($20,000 joint, head of household, widow(er)) | Before every credit: the credit for taxes paid to other jurisdictions (line 44), lines 46 to 48, and the property tax credit, earned income credit and child tax credit, which the form counts as payments (lines 56, 58, 65) |
| `state_tax_bracket` | The Tax Rate Schedule rate at line 42 | not a tax |

Rate-schedule tax is to the cent, half a cent up; whole-dollar rounding is
optional (NJ-1040 instructions p. 4; decision 8). `num_dependents` gives $1,500 each (lines 10 and 11);
`filer_65_or_older` and, on a joint return, `spouse_65_or_older` give $1,000
each (line 7). `dependent_exemptions` is the line 13 total, used when it is
higher than what the inputs establish, for the blind, disabled, veteran or
student exemptions. `filer_blind`, or `spouse_blind` on a joint return, does
not add the $1,000 blind exemption (line 8); the return records
`nj.nj_1040.line_8.blind_exemption_not_applied` (OTS years too).

## Earned income credit

`state_total_tax` stops before the refundable earned income credit on New Jersey NJ-1040
line 58 ([2024](https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/2024/1040.pdf) and [2025](https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/2025/1040.pdf)).
New Jersey can allow a credit even when the federal age test fails.

For married people filing separately, the NJ-1040 line 58 instructions
([2024](https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/2024/1040i.pdf#page=44)
and [2025](https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/2025/1040i.pdf#page=44))
require a qualifying child who lived with the filer for more than half the
year and spouses who lived apart for the last six months. A qualifying
separation document and separate households on December 31 can establish
[federal eligibility](../evidence-summary.md#separated-parents) even if the
spouses lived together in August. That household fails New Jersey's
six-month test.

The graph reports `nj.earned_income_credit.not_included`
for a positive federal credit unless the state screen rules it out. With
dependents and an unanswered federal credit question, it also reports a
possible credit if the federal income tests allow one. This check uses the
stated EIC child count, or the dependent count for the check alone. Supply
`eitc_eligible` and, if eligible, `num_eitc_children` for the federal calculation.
Separate filers may also need to answer the federal separation questions.
A state-only claim can go unreported. Check the state return separately.
With `eitc_eligible=True` and no child count, the graph checks all possible
EIC table columns even when you claim no dependents. It reports a possible
credit if any column passes the income and state screens.

## Retirement exclusions (lines 28a to 28c)

A filer, or on a joint return a spouse, who was 62 or older on December 31
excludes retirement income when line 27 total income is $150,000 or less
(NJ-1040 instructions, Lines 28a and 28b, p. 20; Worksheet D, p. 22; the same
text in 2024 and 2025, and in 2023):

| Line 27 | Joint | Single, head of household, widow(er) | Separate |
|---|---|---|---|
| $0 to $100,000 | $100,000 | $75,000 | $50,000 |
| $100,001 to $125,000 | 50% of line 27 | 37.5% of line 27 | 25% of line 27 |
| $125,001 to $150,000 | 25% of line 27 | 18.75% of line 27 | 12.5% of line 27 |
| Over $150,000 | none | none | none |

Line 28b, the Other Retirement Income Exclusion, is that maximum less line
28a, and applies only when lines 15, 18, 21 and 22 (wages, business,
partnership and S corporation income) total $3,000 or less (Worksheet D line
8). Line 29 is line 27 less line 28c, never below zero.

- **Age 62.** `filer_65_or_older` (and `spouse_65_or_older` on a joint return)
  establishes it. Otherwise give `filer_62_or_older` (and, joint,
  `spouse_62_or_older`) in `state_facts.NJ(...)`; see Required facts for when.
- **Joint return, one spouse 62 or older.** Only that spouse's income can be
  excluded (instructions p. 20 and the note under Worksheet D line 9), so line
  28b cannot exceed that spouse's income, `eligible_spouse_income` in
  `state_facts.NJ(...)`. Worksheet D itself has no line that applies the
  limit; tenforty applies it as the instruction says. Without it, line 28b
  would be the whole unused maximum. The booklet does not say how income from
  jointly held property splits between spouses; give the amount you would
  enter on the form.
- **Raw line 20a on a joint return with one spouse 62 or older is refused**
  (invariant `nj_joint_pension_owner`). Line 28a's line A is then that
  spouse's pension alone, and no input says whose pension line 20a is. A
  raw caller checks it with `check_invariants(["nj_joint_pension_owner"])`;
  `evaluate_return` checks it always, though no public input reaches line
  20a.
- **Federal retirement inputs.** A positive `taxable_ira_distributions` or
  `taxable_pensions` is refused: line 20a has no input that carries it, and
  the New Jersey taxable amount can differ from the federal one.
  `social_security_benefits` does not reach the return (New Jersey has no
  line for it), and `unemployment_compensation` does not either; the latter
  records `state.retirement_income.not_applied`.
- **Pensions (line 20a) and line 28a.** No public input carries pension,
  annuity or IRA income, so line 20a and line 28a are 0 and the whole maximum
  goes to line 28b. When Worksheet D's $3,000 test is met, this gives the same
  line 28c as splitting the exclusion between 28a and 28b. When it is not met,
  a pension that should have earned line 28a is missed; see Assumptions
  reported.
- **Percentages** of line 27 or line 20a are entered to the cent, half a cent
  up, like line 43 (decision 8). The instructions give no rule for fractions of
  a cent.
- **Bands in cents.** The chart prints whole-dollar bands ("$0–$100,000",
  "$100,001–$125,000"). tenforty puts line 27 above $100,000.00 in the second
  band and above $125,000.00 in the third, so $100,000.01 takes 37.5% (Single),
  not $75,000. A filer who rounds every entry to whole dollars (p. 4 allows it)
  would enter $100,000 and keep $75,000; pass whole-dollar amounts to get that
  reading.
- **Not modeled:** the blind or disabled route to line 28a (raw graph line 20a
  only); the Special Exclusion ($6,000 joint, head of household or widow(er),
  $3,000 single or separate) for filers who will never be eligible for Social
  Security or Railroad Retirement benefits; part-year Worksheet E.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.NJ(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | New Jersey taxes interest from other states' bonds (line 16a), not from New Jersey's or federal bonds (line 16b). The federal amount does not say which paid it. Give the other-state part; 0 is allowed, and it cannot exceed `tax_exempt_interest`. |
| `state_facts.NJ(taxable_other_income=...)` | `schedule_1_income` is nonzero | Some federal other income is not New Jersey income (unemployment compensation from the state), and the aggregate does not say how much. Give the New Jersey-taxable part; 0 is allowed, and it cannot exceed a positive `schedule_1_income`. It is added to line 26. |
| `state_facts.NJ(filer_62_or_older=...)` | `filer_65_or_older` is not set and the answer can change New Jersey tax: line 43 with the largest exclusion the missing facts could give (absent 62 facts as 62 or older, an absent `eligible_spouse_income` as no cap) is below line 43 as supplied (absent 62 facts as under 62, an absent `eligible_spouse_income` as 0) | The 62-or-older test decides lines 28a and 28b. True or False; False is refused when `filer_65_or_older` is set. |
| `state_facts.NJ(spouse_62_or_older=...)` | Joint return, `spouse_65_or_older` is not set, and the same tax test | The same, for the spouse. |
| `state_facts.NJ(eligible_spouse_income=...)` | Joint return with exactly one spouse 62 or older, and the same tax test | That spouse's own income in line 27. Only it can be excluded. Nonnegative. |
| `state_facts.NJ(property_tax_deduction=..., medical_expense_deduction=...)` | Any federal itemized expense is present (`state_and_local_taxes`, `itemized_deductions` or `federal_itemized`), under any federal election | New Jersey has no itemized deduction. Its own deductions are line 41 (Worksheet H) and line 31 (Worksheet F), which the federal amounts cannot give. 0 is allowed. |

The test compares line 43 tax, after exemptions, deductions and the filing
threshold, so a return whose tax is the same at any age, such as one below the
threshold or one whose deductions cover its income, is not asked. Absent
there, the filer is taken as under 62 (and an absent `eligible_spouse_income`
as 0): tax is right, but `state_adjusted_gross_income` (line 29),
`state_taxable_income` and `state_tax_bracket` can be overstated by up to the
exclusion. Where they would differ, the result reports
`nj.nj_1040.line_29.retirement_facts_assumed`; a wage earner, whose lines 28a
to 28c are 0 at any age, sees nothing.

Derivatives and solves (`marginal_rate`, `marginal_rates`, `solve_for_income`)
follow the output:

| Output | The facts are required when |
|---|---|
| Tax: `state_total_tax`, `total_tax` (lines 43, 54, 66 to 68) | Tax can change, as for `evaluate_return` |
| Any other New Jersey figure: `state_adjusted_gross_income`, `state_taxable_income`, `state_tax_bracket` and raw New Jersey lines | Lines 28a to 28c can change: at the point; for a solve also at every input it returns or reports (its answer, on a natural or raw axis, and both ends of a `bracket_exhausted` step) |
| Federal outputs | Never: they do not read the New Jersey return |

`evaluate_returns` batches never refuse for this; each row reports the
assumption instead. The browser calculator shows it beside the New Jersey
figures, as it shows every assumption the graph reports by a line. The
pension notice cannot arise there: the browser has no
`taxable_other_income`.

Optional facts:

- `state_facts.NJ(state_wages=...)`: the W-2 box 16 total, which replaces
  `w2_income` (box 1) on line 15. Box 16 includes contributions to
  retirement plans other than 401(k) plans, such as 403(b) and 457(b), which
  New Jersey taxes.
- `state_facts.NJ(property_tax_deduction=...)`: line 41, the Worksheet H
  result when the deduction beats the $50 credit. At most $15,000; spouses
  filing separately who share a main home are limited to $7,500, which you
  must apply yourself.
- `state_facts.NJ(medical_expense_deduction=...)`: line 31, medical expenses
  over 2% of New Jersey gross income (Worksheet F).

## Assumptions reported

Each appears in `result.assumptions` when it applies.

- `nj.nj_1040.line_15.federal_wages` (OTS and graph): line 15 is `w2_income`,
  federal box 1, so retirement contributions other than to a 401(k) and
  cafeteria plan amounts New Jersey taxes are missing. Reported when wages are
  nonzero and, on graph, `state_wages` is absent.
- `nj.nj_1040.line_19.federal_gains` (OTS and graph): line 19 is the federal
  short- plus long-term gain as given. New Jersey allows no capital loss
  carryover, but the federal figures include it, so a return with a
  carryover understates New Jersey tax. Reported when either gain is nonzero.
- `nj.nj_1040.line_41.property_tax_deduction_not_claimed` (graph): no input
  carries property taxes or rent, so without `property_tax_deduction` line 41
  is 0, as for a filer taking the $50 credit or not eligible.
- `nj.nj_1040.age_65_from_federal_flag` (OTS and graph): the federal age flag
  is taken as New Jersey age 65 by December 31; someone born on January 1 of
  the next year gets a $1,000 exemption too many.

- `nj.nj_1040.line_16a.us_obligation_interest_taxed` (graph): interest on
  direct federal obligations (U.S. Savings Bonds, Treasury bills, notes and
  bonds), and fund distributions attributable to it, are New Jersey exempt
  income (instructions, Exempt Income, p. 8 for 2025). No input separates them
  from `taxable_interest` or `ordinary_dividends`, so lines 16a and 17 take
  them whole. Reported when either is positive and line 43 tax is positive;
  tax is too high by up to 10.75% of any such income (tenforty-s48h.91).

- `nj.nj_1040.line_28a.pension_exclusion_not_applied` (graph): line 27 is
  at most $150,000, lines 15, 18, 21 and 22 total more than $3,000 (so line
  28b is ruled out and the 62 facts are never asked), `taxable_other_income`
  is positive and line 43 tax is positive. If anyone on the return is 62 or
  older and part of that income is their pension, annuity or IRA income, New
  Jersey lets that part be excluded on line 28a, which no input can express.
  Reported whether the age is known or not; silent once the 65 flags and
  `filer_62_or_older=False` (and `spouse_62_or_older=False` on a joint
  return) rule everyone out.
- `nj.nj_1040.line_28b.not_computed` (OTS): OTS reads lines 28a and 28b as
  prepared amounts and tenforty passes it none. Reported when wages and
  business income total $3,000 or less and the other income tests hold, since
  the age flags cannot rule out a filer 62 to 64. OTS computes New Jersey only
  for 2023 to 2025, whose booklets print the same $150,000 limit and chart.

Line 31 is not reported: absent `medical_expense_deduction`, it is a silent 0.

## Inputs refused or not read

- Refused: a nonzero `state_adjustment`; `tax_exempt_interest` without
  `taxable_exempt_interest`; `schedule_1_income` without
  `taxable_other_income`; `taxable_other_income` above a positive
  `schedule_1_income`, or nonzero when it is not positive;
  `property_tax_deduction` above $15,000; negative facts.
- Not read for New Jersey: `qualified_dividends` (already in
  `ordinary_dividends`), the itemized amounts (beyond requiring the two facts
  above), the federal tips, overtime and vehicle-loan deductions (tips and
  overtime are wages inside `w2_income`), `incentive_stock_option_gains` and
  the QBI inputs. Federal adjustments to income do not reduce line 29.
- Lines 20a (pensions), 21, 22, 24, 25, 26 (prepared amounts), 32 to 37,
  44, 49 and 51 to 65 are raw graph inputs only. Lines 28a to 28c are
  computed; line 28a reads only the raw line 20a.
- **Raw callers, migration.** Before 2026-12-20 line 28c was the raw input
  `nj_1040_L28c_retirement_exclusions`. It is now computed, and setting it
  raises `GraphInputError` ("not a writable input"). Give the inputs instead:
  the raw line 20a (`nj_1040_L20a_taxable_pensions`) and the age facts
  (`nj_1040_Filer62`, `nj_1040_Spouse62`, with `nj_1040_Filer62Given` /
  `nj_1040_Spouse62Given` set), and `nj_1040_EligibleSpouseIncome` on a joint
  return with one spouse 62 or older. Neither the Special Exclusion nor the
  blind or disabled route to line 28a has an input.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| Tax Table at a row's lower edge | Prices the row below, $1 to $4 low | The row "at least / but less than" | Upstream report 22 (NJ-OTS-TABLE-ROW-EDGE) |
| Gross income exactly at the filing threshold | Taxed | No tax | Upstream report 10 (NJ-OTS-THRESHOLD-BOUNDARY) |
| `state_tax_bracket`, joint, $500,000 to $1,000,000 | 10.75% | 8.97% | Upstream report 16 (NJ-OTS-MFJ-897); tax is unaffected |
| `tax_exempt_interest`, `schedule_1_income` | Not read: line 16a and line 26 get nothing | Read with the required facts | OTS has no New Jersey line for them |
| Box 16 wages, line 41, line 31 | Not accepted | `state_wages`, `property_tax_deduction`, `medical_expense_deduction` | Graph-only state facts |
| `dependent_exemptions` | Refused | Line 13 total | OTS takes no exemption total |
| Retirement exclusions (lines 28a, 28b) | Not computed; `nj.nj_1040.line_28b.not_computed` reported | Computed for 2024 and 2025 | OTS reads them as prepared lines; tenforty's OTS map passes none. Not an OTS defect |

The tests: `tests/ots_nj_gains_business_test.py` and
`tests/ots_nj_exemptions_rental_test.py` (report 22),
`tests/parity/backend_parity_test.py` (report 10), and
`tests/parity/nj_retirement_exclusion_parity_test.py` (retirement exclusions).

## Outside the state total in 2024 and 2025

With dependents and New Jersey taxable income of $80,000 or less, the
result flags the refundable credit for a child age five or younger unless you
file separately. See NJ-1040 line 65 in the [2024 instructions](https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/2024/1040i.pdf)
and [2025 instructions](https://www.nj.gov/treasury/taxation/pdf/current/1040i.pdf).

## Known gaps

- **Filer someone can claim as a dependent**: the state's own rule for
  such a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records `state.claimable_dependent.provision_not_researched`.
- **Credit for income taxes paid to other jurisdictions** (line 44, Schedule
  NJ-COJ) is not a public input, so a resident who works in New York or
  Pennsylvania, a very common case, sees New Jersey tax before that credit.
- **New Jersey earned income tax credit and child tax credit** (lines 58 and
  65) and the **$50 property tax credit** (line 56) are not computed;
  `state_total_tax` is before them.
- **U.S. Treasury interest.** `taxable_interest` goes to line 16a whole. New
  Jersey exempts interest on direct federal obligations, so a return with
  Treasury interest is taxed too much; graph reports
  `nj.nj_1040.line_16a.us_obligation_interest_taxed`, OTS (2023, or
  `backend="ots"`) does not. Tracked in tenforty-s48h.91.
- **Pensions** (line 20a) are a raw graph input only; see Retirement
  exclusions for what that means for line 28a.
- **Capital loss carryover and NJ basis** (line 19): reported, not adjusted.

## Decisions

1. **Line 15 is W-2 box 16 when given** (review decision, 2026-12-16).
   Instructions, Line 15 (p. 8 for 2024, p. 9 for 2025): "Take the amount from
   box 16 of your W-2"; contributions to retirement plans other than 401(k)
   plans are included in state wages. Without the fact, box 1 is used and
   reported.
2. **Federal gains are used as given, reported** (review decision, 2026-12-16). Instructions,
   Reporting Losses (p. 7): "No carryback or carryover of losses is allowed";
   Schedule NJ-DOP (p. 12).
3. **The other-state part of tax-exempt interest is a required fact**
   (review decision, 2026-12-16). Instructions, Lines 16a and 16b, and Exempt Income.
4. **The NJ-taxable part of Schedule 1 other income is a required fact, on
   line 26** (review decision, 2026-12-16). Instructions, Exempt Income (unemployment) and Line
   26 (prizes, other income). Gambling winnings belong on line 24 and alimony
   on line 25, but lines 15 to 26 enter line 27 alike, so line 26 gives the
   same tax.
5. **Line 41 above $15,000 is refused** (review decision, 2026-12-16). Worksheet H line 2.
6. **Line 41 defaults to 0, reported** (review decision, 2026-12-16,
   tenforty-b72.38). Owners and tenants who deduct and filers who take the
   credit are both common (instructions, lines 40a to 41).
7. **Line 31 defaults to 0, silently** (review decision, 2026-12-16). It is required whenever a
   federal itemized expense is present.
8. **Rate-schedule tax keeps cents, rounded half up to the cent** (review
   decision, 2026-12-16; cent rounding 2026-12-18, tenforty-s48h.110).
   Instructions p. 4, "Rounding": "Instead of making dollars-and-cents entries
   on your return, you can round and use whole dollar amounts", so whole
   dollars are optional and every entry is dollars and cents. The Tax Rate
   Schedules (p. 63) multiply line 42 by a rate of up to five decimals, which
   can give sub-cent amounts; the form gives no sub-cent rule, so line 43 is
   rounded to the cent half up, the direction p. 4 gives for whole dollars.
   It is computed in exact integer arithmetic (line 42 in cents times the rate
   in hundred-thousandths), so a half-cent tie rounds up: line 42 of $100,050
   gives 100,050 x 0.0637 = 6,373.185, less 2,126.25, = 4,246.935, entered as
   $4,246.94. OTS rounds to the cent too.

9. **Retirement exclusions computed; age 62 is a fact where it matters**
   (2026-12-20). Lines 28a to 28c and Worksheet D as above. The federal flags
   say only 65, and both "under 62" and "62 to 64" are common among filers
   living on investment income, so the 62 facts are required exactly where
   the answer changes line 43 tax (compared directly, review 2026-12-21). A joint return with one spouse 62 or older takes
   the instruction's cap on that spouse's income, which needs their income.

Evidence: docs/validation/derivations/nj-gains-business-2023-2025.md,
nj-exemptions-rental-2024-2025.md, nj-facts-2024-2025.md and
nj-retirement-exclusion-2024-2025.md.
