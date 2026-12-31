# California (Form 540, 2024 and 2025)

Graph computes California Form 540 for full-year residents in 2024 and 2025,
and the default, `backend="auto"`, sends these returns to graph. OTS computes earlier years.
Part-year residents and nonresidents (Form 540NR) are not covered.

## Social Security benefits

For `social_security_benefits`, the graph subtracts the amount included in
federal adjusted gross income (Form 1040 line 6b) on Schedule CA, Part I, section A, line 6, column B.
See the [2024 instructions](https://www.ftb.ca.gov/forms/2024/2024-540-ca-instructions.html)
and [2025 instructions](https://www.ftb.ca.gov/forms/2025/2025-540-ca-instructions.html).

When you pass both positive `social_security_benefits` and
`state_facts.CA(income_subtractions=...)`, remove any Social Security
from that total and set `income_subtractions_exclude_social_security=True`
in the same fact object. Confirm even a zero total, or omit it.
For example, enter only Treasury interest when that is the only other subtraction.

## Quick start

Use this for a full-year California resident who cannot be claimed as someone
else's dependent (a claimable dependent uses a reduced Form 540 line 18
standard deduction worksheet and gets no personal exemption credit, which
tenforty does not yet model; see [Known gaps](#known-gaps)). `state_total_tax`
is Form 540 line 64 (after exemption credits and including the 1% Mental Health
Services Tax over $1,000,000, before other credits).

```python
from tenforty import evaluate_return

result = evaluate_return(
    year=2025,
    state="CA",
    filing_status="Single",
    w2_income=60_000,
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

If you have HSA contributions or other W-2 box 16 differences, pass
`state_facts=state_facts.CA(state_wages=...)`; see [Required facts](#required-facts)
for itemized deductions, California AMT on ISOs, and Schedule 1 or tax-exempt
interest.

## What each result means

| Result field | Form 540 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 17, California AGI: federal AGI (line 13) less Schedule CA (540) column B subtractions (line 14) plus column C additions (line 16) | not a tax |
| `state_taxable_income` | Line 19: line 17 less the deduction on line 18. Separate filers follow the spouse’s election when supplied. Otherwise the larger deduction applies. | not a tax |
| `state_total_tax` | Line 64: line 48 plus line 61 (alternative minimum tax), line 62 (Mental Health Services Tax, renamed Behavioral Health Services Tax for 2025: 1% of taxable income over $1,000,000) and line 63 | After the exemption credits (line 32), the only nonrefundable credits the inputs determine. Before the special credits and renter's credit (lines 40-46), which are not inputs, and before withholding and the refundable credits (CalEITC, Young Child and Foster Youth tax credits), which are payments |

Line 31 is the published Tax Table row at $100,000 or less and the Tax Rate
Schedules above it. Line 32 is the personal, senior and dependent exemption
credits ($149 per personal or senior credit in 2024, $153 in 2025), each group
reduced on the AGI Limitation Worksheet, which keys on federal AGI (line 13).
Money lines are whole dollars.

The [2025 Form 540 booklet, line 32, p. 14](https://www.ftb.ca.gov/forms/2025/2025-540-booklet.pdf#page=14)
starts the reduction above $252,203 for single and separate filers, $378,310
for heads of household and $504,411 for joint filers and qualifying surviving
spouses. For a joint return with $536,105 of federal AGI, the $31,694 excess
takes 13 steps of $2,500 or part thereof. Each senior credit falls by
13 × $6, leaving $75 of the original $153.

## Earned income credit

`state_total_tax` stops before the refundable earned income credit on California Form 540
line 75 ([2024](https://www.ftb.ca.gov/forms/2024/2024-540.pdf) and [2025](https://www.ftb.ca.gov/forms/2025/2025-540.pdf)).
The screen checks federal AGI and investment income against the limits in Form 3514. California may allow an ITIN and uses its own earned income rules.

The graph reports `ca.earned_income_credit.not_included`
for a positive federal credit unless the state screen rules it out. With
dependents and an unanswered federal credit question, it also reports a
possible credit if the federal income tests allow one. This check uses the
stated EIC child count, or the dependent count for the check alone. Supply
`eitc_eligible` and, if eligible, `num_eitc_children` to determine the federal
amount. A state-only claim can go unreported. Check the state return separately.
With `eitc_eligible=True` and no child count, the graph checks all possible
EIC table columns even when you claim no dependents. It reports a possible
credit if any column passes the income and state screens.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.CA(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | California taxes interest on other states' and their cities' bonds, not on California bonds (Schedule CA (540) Part I line 2, column C). The federal amount does not say which paid it. Give the other-state part; 0 is allowed, and it cannot exceed `tax_exempt_interest`. |
| `state_facts.CA(taxable_other_income=...)` | `schedule_1_income` is nonzero | California does not tax a state income tax refund, unemployment compensation, Paid Family Leave, California lottery winnings or Social Security benefits (Schedule CA Part I Section B lines 1, 7 and 8b, Section A line 6); lottery winnings from other states are taxed. Give the part California taxes; 0 is allowed, and it cannot exceed a positive `schedule_1_income` (0 when that is not positive). The rest is subtracted in column B. |
| `state_facts.CA(itemized_deductions=...)` | Federal itemized expenses are present (`federal_itemized`, `itemized_deductions` or `state_and_local_taxes`), under either federal election | Schedule CA (540) Part II line 29. California allows real and personal property taxes without the federal cap and disallows state income tax, SDI and sales tax, which the federal `state_and_local_taxes` mixes. 0 is allowed. |
| `state_facts.CA(alternative_minimum_tax=...)` | `incentive_stock_option_gains` is nonzero | Form 540 line 61, Schedule P (540) line 26. California has its own alternative minimum tax, which tenforty does not compute (tenforty-s48h.86); the option spread is a Schedule P adjustment. Nonnegative; 0 is allowed. |

A missing one raises `UnsupportedInputError` naming the field, why it is
needed, and that 0 is valid.

Optional facts, 0 allowed:

| Fact | Schedule CA line | Absent |
|---|---|---|
| `state_facts.CA(state_wages=...)` | W-2 box 16, all W-2s added. Box 16 less `w2_income` is added on Part I line 1, column C (or a shortfall subtracted in column B): California taxes employer and pre-tax payroll health savings account contributions (box 12 code W), which box 1 leaves out | No wage adjustment, reported as `ca.schedule_ca.line_1.federal_wages` when wages are nonzero |
| `state_facts.CA(income_subtractions=...)` | The rest of Part I line 27, column B: the total **less** the column B amounts tenforty enters itself, which are federal line 6b, the exempt part of `schedule_1_income` (`schedule_1_income` less `taxable_other_income`) and any shortfall of `state_wages` below `w2_income`. Include, for example, interest on U.S. obligations inside `taxable_interest` (line 2). Not California lottery winnings: they are inside `schedule_1_income` (federal line 8b), so leave them out of `taxable_other_income` instead. Supplying it, 0 included, states that column B is complete. Signed | 0; with interest, reported as `ca.schedule_ca.line_2.us_obligation_interest_taxed` |
| `state_facts.CA(income_additions=...)` | The rest of Part I line 27, column C: the total **less** what tenforty enters itself, which is `taxable_exempt_interest` (line 2) and any excess of `state_wages` over `w2_income` (line 1). Include, for example, the federal foreign earned income and housing exclusion (line 8d). A section 529 rollover to a Roth IRA excluded federally also goes here (line 8z), but its 2 1/2% additional tax is not computed (see Known gaps). Signed | 0 |

Optional, married/RDP filing separately only:

- `state_facts.CA(spouse_claims_itemized_deductions=...)` (married filing
  separately only): True if your spouse itemizes on their California return, False
  if the spouse takes the standard deduction. Form 540 booklet, line 18: "you and your spouse/RDP must either both itemize your deductions (even if the itemized deductions of one spouse/RDP are less than the standard deduction) or both take the standard deduction." True makes this return
  itemize (`itemized_deductions`, 0 when absent) even below the standard
  deduction; False makes it take the standard deduction even when itemizing
  would be larger. Absent, the larger is taken and
  `ca.itemized_deductions.separate_spouse_consistent` is reported. It is the
  spouse's California election, not the federal one (`standard_or_itemized`)
  (review decision, 2026-12-19, tenforty-s48h.131).

A negative column total moves to the other Form 540 line as a positive amount
(Schedule CA instructions, line 27): line 14 is column B when positive plus
column C when negative, and line 16 the reverse. California AGI (line 17) can
be negative.

**Do not repeat amounts in the two totals.** If `income_subtractions` or
`income_additions` also includes the other-state bond interest, the exempt
Schedule 1 income or the box 16 wage difference, that amount is counted twice:
California AGI is off by it, and the tax by the marginal rate on it. tenforty
cannot detect this, because each fact is a single total, so it is not refused.
If you have the full line 27 totals from a prepared return, subtract those three
amounts first, or pass 0 for `taxable_exempt_interest` and
`taxable_other_income` equal to `schedule_1_income` and leave `state_wages` out,
so that tenforty enters none of them. Where a supplied total sits beside an
amount tenforty entered in the same column, the result reports
`ca.schedule_ca.line_27.net_of_entered_amounts` with that amount.

`alternative_minimum_tax` may be given without option gains, and should be
whenever Schedule P gives a tax.

## Assumptions reported

- `ca.itemized_deductions.zero_assumed` (graph, married filing separately).
  When the spouse itemizes on a separate California return
  (`spouse_claims_itemized_deductions=True`), the standard deduction is
  unavailable. If you omit your own itemized amount, the estimate uses zero
  on Form 540 line 18. Pass
  `state_facts.CA(spouse_claims_itemized_deductions=True, itemized_deductions=...)`
  with your amount. An explicit zero clears the record.

Each appears in `result.assumptions` only where it applies.

- `ca.schedule_ca.line_1.federal_wages` (OTS and graph): wages are federal box
  1 with no Schedule CA line 1 adjustment; tax is understated by the marginal
  rate (1% to 12.3%) on any health savings account contributions, about $280
  on a $3,000 family contribution at 9.3%. Reported on every return with wages
  while `state_wages` is absent (always on OTS).
- `ca.schedule_ca.line_2.us_obligation_interest_taxed` (OTS and graph): all
  of `taxable_interest` is taxed, though Schedule CA line 2 subtracts interest
  on U.S. savings bonds and Treasury bills, notes and bonds in column B; tax is
  overstated by the marginal rate on such interest (tenforty-s48h.91). Reported
  on returns with interest while `income_subtractions` is absent (always on
  OTS); on graph, include the interest in `income_subtractions`, which the
  record names as its `input_path`.
- `ca.schedule_ca.line_27.net_of_entered_amounts` (graph): a supplied
  `income_subtractions` or `income_additions` was read as the rest of its
  column, beside a nonzero amount tenforty entered itself there (the exempt
  part of `schedule_1_income` or a `state_wages` shortfall in column B;
  `taxable_exempt_interest` or a `state_wages` excess in column C). The record
  gives that amount; if the supplied total already included it, it was
  counted twice. This is the normal, correct combination, so it is reported,
  not refused.
- `ca.form_540.line_46.renters_credit_not_claimed` (OTS and graph): no
  renter's credit is claimed, because no input shows whether the filer rented
  a California principal residence for at least half the year. Reported when
  California AGI is within the credit's limit ($52,421 single or separate,
  $104,842 otherwise, for 2024; $53,994 and $107,988 for 2025) and there is
  tax for it to reduce; a qualifying renter owes $60 less (single, and
  usually separate) or $120 less (joint, head of household, qualifying
  surviving spouse).
- `ca.schedule_p.alternative_minimum_tax_not_computed` (graph): line 61 is
  taken as 0 on a return that itemizes on California without
  `alternative_minimum_tax`: the supplied `itemized_deductions` exceeds the
  standard deduction ($5,540 single or separate, $11,080 otherwise, for 2024;
  $5,706 and $11,412 for 2025; booklet line 18), so line 18 is the itemized
  amount. Schedule P adds back property and other itemized taxes, so a large
  itemized amount can produce California AMT without any option gains. A
  return on the standard deduction is not reported: Schedule P line 1 adds
  back the standard deduction, and with no other preference items 7% of
  AMTI less the exemption stays below the line 31 regular tax
  (docs/validation/derivations/ca-2024-2025.md, AMT check).
- `ca.itemized_deductions.separate_spouse_consistent` (graph): on a married
  filing separately return without `spouse_claims_itemized_deductions`, the
  larger of the prepared itemized amount and the standard deduction is taken,
  assuming the spouse made the same choice (booklet line 18). Reported on every such
  return, even with nothing itemized, because the spouse's election binds this
  one: if the spouse itemizes, this return must itemize even below the
  standard deduction ($5,540 (2024) or $5,706 (2025) too much deducted at most); if the spouse takes
  the standard deduction, so must this return. Pass
  `state_facts.CA(spouse_claims_itemized_deductions=...)` to compute the
  actual case; either value ends the record.
- `state.tax_exempt_interest.not_added` (OTS only): OTS takes no state facts,
  so it leaves other states' bond interest out of California income.
- `ca.ots.form_540.line_18.separate_spouse_not_known` (OTS only, every married-filing-separately return): line 18 takes the larger of California itemized deductions and the standard deduction (the larger-of in `CA_540`, every release),
  with no input for the spouse's choice. The form (booklet line 18) makes separate
  filers both itemize or both take the standard deduction, so where the
  spouse chose differently OTS's deduction is wrong, by up to the standard
  deduction. OTS cannot take the spouse's choice; on `backend="graph"`, pass
  `state_facts.CA(spouse_claims_itemized_deductions=...)` to compute it.

## Inputs refused or not read

- `state_adjustment` is refused when nonzero (decision 1). OTS reads it as a
  Schedule CA Part II addition to itemized deductions; on graph, pass the
  whole California itemized amount as `itemized_deductions`, and Part I income
  adjustments as `income_subtractions` and `income_additions`.
- `spouse_65_or_older=True` on a married/RDP filing separately return is
  refused: line 9 does not say whether a separate return claims the spouse's
  senior credit.
- `dependent_exemptions` is refused when nonzero; line 10 counts
  `num_dependents`.
- `incentive_stock_option_gains` without `alternative_minimum_tax`,
  `tax_exempt_interest` without `taxable_exempt_interest` and
  `schedule_1_income` without `taxable_other_income` are refused, as above.
- `marginal_rate`, `marginal_rates` and `solve_for_income` accept
  `state_facts=state_facts.CA(...)` (for example,
  `state_facts=state_facts.CA(taxable_other_income=0)` when
  `schedule_1_income` is nonzero) and refuse a California return that requires
  a fact when it is omitted. Any supplied fact is held fixed as the planning
  call evaluates sensitivities or varies its target input.
- Not read for California (they change only the federal return):
  `qualified_dividends` (already in AGI), the QBI inputs (the deduction is
  taken below federal AGI), and the 2025 federal tips, overtime and
  vehicle-loan deductions (also below AGI; California has none).

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| Line 62, 1% over $1,000,000 of taxable income | Computed from line 19 and entered on a second CA_540 run (tenforty-s48h.108; every OTS year, 2018-2025) | Computed | Before this, OTS returns over $1,000,000 were understated by 1% of the excess |
| Taxable income of exactly $100,000 | Rate schedule: $2-$3 more (2024 Single: 5,693) | Tax Table row (5,691) | Line 31 uses the table at $100,000 or less ([upstream report 24](../upstream-ots-reports.md#24-ca-540-uses-the-tax-rate-schedule-at-exactly-100000-of-taxable-income-finding-ca-ots-schedule-at-100k)) |
| Senior exemption credit | Not taken; the age boxes are ignored | $149 (2024) / $153 (2025) each before the AGI reduction | Form 540 lines 9 and 32 |
| Money lines | Cents | Whole dollars | AGI differs by at most $0.26 and tax by $1 |
| Itemized deductions | Built from the federal aggregates, applying line 29 itself and dropping `state_and_local_taxes` | The prepared Part II line 29 amount | The aggregates cannot separate property tax (allowed, uncapped) from state income tax (disallowed) |
| `state_adjustment` | Part II itemized addition | Refused | Decision 1 |
| `tax_exempt_interest` | Ignored, reported as `state.tax_exempt_interest.not_added` | Read with the required fact | Schedule CA line 2, column C |
| `schedule_1_income` | Taxed in full, without a record | Read with the required fact | California exempts refunds, unemployment and Social Security |
| `state_wages`, Schedule P, `income_subtractions`, `income_additions` | Not taken | Taken as facts | OTS has no map for them |

## Known gaps

Each is silent unless listed under assumptions above; sizes are rough.

- **Filer someone can claim as a dependent**: the state's own rule for
  such a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records `state.claimable_dependent.provision_not_researched`.
- **Alternative minimum tax** (Schedule P (540), tenforty-s48h.86): not
  computed. Required as a fact with option gains and reported for California
  itemizers; it can also arise from other Schedule P adjustments (passive
  activities, depletion, accelerated depreciation), where it is silent. In the
  bead's example, $300,000 of option gains on $150,000 of wages, it is $16,938.
- **Credit for tax paid to other states** (Schedule S, tenforty-s48h.93): not
  computed. A resident with income taxed elsewhere owes up to the California
  tax on that income less than reported.
- **U.S. obligation interest** (Schedule CA line 2, column B,
  tenforty-s48h.91): taxed unless included in `income_subtractions`, as
  reported above.
- **Other nonrefundable credits** (lines 40-45): the child and dependent care
  expenses credit (federal AGI of $100,000 or less, up to several hundred
  dollars), the senior head of household credit (up to $1,806 for 2024), the
  joint custody head of household and dependent parent credits (up to $592
  for 2024), and other special credits need facts no input carries. Not
  claimed and not reported. A filer who qualifies owes that much less.
- **Blindness**: `filer_blind` and `spouse_blind` give the federal
  additional standard deduction, but California's blind exemption credit
  (line 8) is not applied: a blind filer or spouse misses one personal credit
  each ($149 for 2024, $153 for 2025). The return records
  `ca.form_540.line_8.blind_exemption_credit_not_applied`, on OTS years
  too.
- **Schedule D (540) and California capital loss carryovers**: the federal
  gains are used as given. California taxes gains as ordinary income at the
  federal amount unless California and federal basis differ (Schedule CA line
  7 instructions), so this matters only with a basis difference or a
  carryover that differs from the federal one.
- **Other Schedule CA Part I adjustments** (pensions, IRA, business, NOLs and
  the rest) are not computed: pass their net as `income_subtractions` and
  `income_additions`. Absent, they are 0 and not reported, since most returns
  have none.
- **Section 529 rollover to a Roth IRA**: California taxes the rollover
  (Schedule CA line 8z, column C, through `income_additions`) and adds a
  2 1/2% tax on it (Form 540 line 63, form FTB 3805P), which tenforty does not
  compute: $250 on a $10,000 rollover.
- **Dependent filers**: a filer who can be claimed by someone else gets the
  full standard deduction and personal credit.

## Decisions

1. **Graph refuses a nonzero `state_adjustment`** (the maintainer,
   2026-12-16). It meant an itemized addition on OTS and an income addition
   on graph (tenforty-yu51).
2. **California itemizing takes the prepared Part II line 29 amount**
   (review decision, 2026-12-16), required when federal itemized expenses
   are present under either federal election, since California chooses its
   deduction independently (booklet line 18).
3. **Married/RDP filing separately takes the larger deduction and reports
   the spouse-consistency assumption** (review decision, 2026-12-16;
   tenforty-s48h.82 holds it open). North Carolina refuses instead.
4. **The spouse's senior box is refused on a separate return** (review
   decision, 2026-12-16; Form 540 line 9).
5. **Option gains require the California AMT as a fact** (review decision,
   2026-12-16; tenforty-s48h.86), and a California itemizer without it is
   told line 61 was taken as 0 (review decision, 2026-12-17).
6. **Line 31 uses the Tax Table at $100,000 or less, and money lines are
   whole dollars** (review decision, 2026-12-16; booklet line 31).
7. **Other income and tax-exempt interest need the California part**
   (review decision, 2026-12-17; Schedule CA Part I lines 1, 2, 6 and 7). The
   names and condition ids match the other states.
8. **W-2 box 16 is optional, reported when absent** (review decision,
   2026-12-17), as in Massachusetts, New Jersey and Pennsylvania.
9. **The renter's credit is not claimed, and reported** (review decision,
   2026-12-17): the inputs do not determine it.
10. **U.S. obligation interest is taxed and reported** (review decision,
    2026-12-17) until an input separates it (tenforty-s48h.91); a supplied
    `income_subtractions` settles it (review decision, 2026-12-18).
11. **The rest of Schedule CA Part I is two optional signed totals**, which
    replace the income use of `state_adjustment` (the maintainer approved
    the facts, 2026-12-16, tenforty-s48h.84). They leave out what tenforty
    enters itself, and an overlap cannot be detected, so it is documented
    rather than refused (review decision, 2026-12-18).
12. **Married/RDP filing separately computes the spouse's election from an
    optional fact, reported when absent** (review decision, 2026-12-19,
    tenforty-s48h.131; booklet line 18). The fact is the spouse's California
    election, separate from the federal `standard_or_itemized`, because
    California may be itemized whatever the federal return does. It is
    optional rather than required so that no separate return that computes
    today starts to refuse.

Evidence: [official cases](../validation/state-fixtures/CA-2024-2025.md),
[exemption credits](../validation/derivations/ca-2024-2025-exemption-credit.md),
[QBI, itemizing and the table boundary](../validation/derivations/ca-2024-2025-qbi-itemized-boundary.md),
[state facts](../validation/derivations/ca-2024-2025-state-facts.md),
[Schedule CA columns](../validation/derivations/ca-2024-2025-schedule-ca-columns.md),
[columns with the state facts](../validation/derivations/ca-2024-2025-schedule-ca-combined.md).
