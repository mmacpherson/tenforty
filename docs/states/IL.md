# Illinois (IL-1040, 2024 and 2025)

Graph computes Illinois Form IL-1040 for full-year residents in 2024 and 2025,
with Schedule M lines that the inputs reach and Schedule ICR Sections A and B.
The default, `backend="auto"`, sends these returns to graph. OTS has no
Illinois program in any year, so there is no OTS result to compare, and
`backend="ots"` refuses Illinois.

## Social Security benefits

For `social_security_benefits`, the graph subtracts the amount included in
federal adjusted gross income (Form 1040 line 6b) on Form IL-1040 line 5.
See the [2024 instructions](https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/2024/individual/il-1040-instr.pdf)
and [2025 instructions](https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040-instr.pdf).

## Quick start

This example estimates Illinois income tax (IL-1040 line 19) for a full-year
resident. If someone can claim you as a dependent, tenforty may give you
too large an exemption, even if they never claim you.

```python
from tenforty import evaluate_return

result = evaluate_return(
    year=2025,
    state="IL",
    filing_status="Single",
    w2_income=60_000,
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

Illinois has no local income tax. For a filer who can be claimed as a
dependent, IL-1040 Step 1, line C and the
[2025 Line 10a Exemption Allowance Chart](https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040-exemption-allowance-chart.pdf#page=1)
give a zero personal exemption when base income exceeds the exemption
amount. See [Known gaps](#known-gaps).

If you have federally tax-exempt interest (including Illinois municipal bonds),
pass `state_facts.IL(taxable_exempt_interest=...)`; see [Required facts](#required-facts).

## What each result means

| Result field | IL-1040 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 9, Illinois base income: federal AGI (line 1) plus federally tax-exempt interest and dividends (line 2) and other additions (line 3), less the subtractions (lines 5-7), not below 0 | not a tax |
| `state_taxable_income` | Line 11, net income: line 9 less the exemption allowance (line 10), not below 0 | not a tax |
| `state_total_tax` | Line 19, tax after nonrefundable credits: line 14 (line 12, 4.95% of line 11; line 13 recapture is 0) less line 18 | After the Schedule ICR property tax and K-12 education expense credits (line 16) when their facts are supplied. Before the credit for tax paid to other states (line 15) and Schedule 1299-C credits (line 17), which are not inputs. Before household employment tax, use tax and the surcharges (lines 20-22), so it is not line 23, total tax. Refundable credits (the Illinois earned income credit and child tax credit, lines 29-30) are payments and are not subtracted |

Every amount is whole dollars: under 50 cents is dropped, 50 cents and over
rounds up, and amounts added together are rounded only in total (instructions,
"Should I round?"). The rate is 4.95% in both years.

Illinois starts from federal adjusted gross income. Wages are therefore
federal W-2 box 1: there is no W-2 box 16 adjustment. A federal capital loss,
carryover included, is already in AGI and Illinois has no separate rule for it.
The 2025 federal Schedule 1-A deductions (tips, overtime, car loan interest,
seniors) come after AGI and do not change Illinois income.

**Illinois has no local income tax.** No city, county or school district in
Illinois levies one, so `state_total_tax` leaves nothing local out.

Line 10, the exemption allowance, is:

- line 10a: $2,775 (2024) or $2,850 (2025) for the filer, and for the spouse
  on a joint return;
- line 10b: $1,000 for each of `filer_65_or_older` and, on a joint return
  only, `spouse_65_or_older`;
- line 10d: $2,775 or $2,850 for each of `num_dependents`, the total
  dependents on the federal return (Schedule IL-E/EITC Step 2), not only the
  child tax credit children.

The whole of line 10 is 0 when federal AGI is greater than $250,000
($500,000 married filing jointly); exactly $250,000 or $500,000 keeps it
(instructions p. 8, Income Exceptions). The test uses federal AGI, not
Illinois base income. Line 10c (blindness) is not applied; see Known gaps.

Line 2 adds back **all** federally tax-exempt interest and dividends (federal
Form 1040 line 2a), including interest on Illinois's own state and local
bonds and exempt-interest dividends from municipal bond funds. This is the
reverse of most states. Schedule M subtracts only interest on the
obligations its instructions list as exempt (lines 34 and 35). tenforty
enters line 2 from `tax_exempt_interest` and subtracts the part that is not
`taxable_exempt_interest`.

## Earned income credit

`state_total_tax` stops before the refundable earned income credit on Illinois IL-1040
line 29 ([2024](https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/2024/individual/il-1040-instr.pdf) and [2025](https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040.pdf)).
Illinois can allow an ITIN for the filer, spouse or child. Without a qualifying
child, Illinois allows ages 18 and up, including 18 to 24 and 65 or older.
The other federal tests still apply, including the separated-spouse rule for
a separate filer with a qualifying child. A separate filer without one is
ineligible. A dependent child under 12 may also qualify the filer for the
refundable Illinois Child Tax Credit in Step 5. Both credits are outside
`state_total_tax`.

The graph reports `il.earned_income_credit.not_included` for a positive
federal credit and for a possible Illinois credit even when federal
eligibility is false or unanswered. It checks the stated EIC child count.
Without a child count, a federal Yes prompts a check of all possible
columns. For a No or an unanswered question, the estimate checks both
the no-child column and the column for the number of dependents claimed.
Separate filers need a qualifying child, so the no-child column never
applies to them. This is a reminder to check the schedule.
The estimate cannot determine Illinois eligibility from the federal answer.

Schedule IL-E/EITC page 1 and Step 4, Table 1, give these income limits.
Both earned income and adjusted gross income must be below the applicable
limit. The investment ceiling follows the instructions' page 5 worksheet
question 3, which excludes amounts above the limit.

| Year and filing status | No children | One | Two | Three or more | Investment ceiling |
|---|---:|---:|---:|---:|---:|
| [2024](https://taxarchive.illinois.gov/content/dam/soi/en/web/taxarchive/forms/income-tax/2024/individual/il-1040-schedule-il-e-eic.pdf) nonjoint | $18,591 | $49,084 | $55,768 | $59,899 | [$11,600](https://taxarchive.illinois.gov/content/dam/soi/en/web/taxarchive/forms/income-tax/2024/individual/il-1040-schedule-il-e-eic-instr.pdf#page=5) |
| 2024 joint | $25,511 | $56,004 | $62,688 | $66,819 | $11,600 |
| [2025](https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040-schedule-il-e-eic.pdf) nonjoint | $19,104 | $50,434 | $57,310 | $61,555 | [$11,950](https://tax.illinois.gov/content/dam/soi/en/web/tax/forms/incometax/documents/currentyear/individual/il-1040-schedule-il-e-eic-instr.pdf#page=5) |
| 2025 joint | $26,214 | $57,554 | $64,430 | $68,675 | $11,950 |

## Changes for existing callers (2026-12-18)

- **Tax-exempt interest is now taxed.** A return with `tax_exempt_interest`
  used to leave it out of Illinois income and report
  `state.tax_exempt_interest.not_added`. It now refuses without
  `taxable_exempt_interest`, and with it adds the amount. Single, $60,000 of
  wages and $5,000 of municipal bond fund dividends, `taxable_exempt_interest`
  of $5,000: line 9 goes from $60,000 to $65,000 and the tax from $2,829 to
  $3,076 (2025: $62,150 × 4.95% = $3,076.43), up $247.
- **`schedule_1_income` needs the Illinois-taxed part.** It used to be taxed in
  full, Social Security and retirement income included. Married filing
  jointly, both 67, $80,000 of wages and $25,000 of `schedule_1_income`
  ($12,000 taxable Social Security, $10,000 IRA distribution, $3,000
  unemployment), 2025: tenforty used to compute line 9 $105,000 and tax
  $4,816. With `taxable_other_income=3_000` it computes line 9 $83,000 and tax
  $3,727, the form's figure (derived case B).
- **`state_total_tax` is line 19, after the Schedule ICR credits.** It was line
  12. The two agree unless `property_tax_paid` or `k12_education_expenses` is
  supplied, and those facts are new, so no existing return changes.
- **New assumptions** where they can change the result:
  `il.schedule_icr.line_4.property_tax_credit_not_claimed`,
  `il.schedule_icr.line_7.education_expense_credit_not_claimed` and
  `il.schedule_m.line_22.us_obligation_interest_taxed` (below).
- **Raw graph inputs renamed.** The payment lines were mislabelled lines
  13-18 and are now the form's lines 25, 26 and 31-33
  (`il_1040_L25_il_tax_withheld`, `il_1040_L26_estimated_payments`,
  `il_1040_OtherPayments_other_payments`; outputs `il_1040_L31_total_payments`,
  `il_1040_L32_overpayment`, `il_1040_L33_tax_due`, computed from line 19).
  Line 2 is now computed from `tax_exempt_interest`, not a raw input.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.IL(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Line 2 adds back all of federal line 2a. Schedule M subtracts only interest on the listed exempt obligations: bonds of listed Illinois authorities, such as the Illinois Housing Development Authority and the Illinois Sports Facilities Authority, owned directly and not through a mutual fund (line 34), and bonds of Guam, Puerto Rico, the U.S. Virgin Islands, American Samoa and the Northern Mariana Islands, and mutual mortgage insurance fund bonds (line 35). Give the part Illinois taxes, which for most filers is all of `tax_exempt_interest`; 0 is allowed; it cannot exceed `tax_exempt_interest`. |
| `state_facts.IL(taxable_other_income=...)` | `schedule_1_income` is nonzero | Illinois subtracts federally taxed Social Security and railroad retirement benefits and qualified retirement income (IRAs, 401(k) and other employer plans, self-employed plans, government retirement and disability plans; line 5 and Publication 120), an Illinois income tax refund (line 6), other states' income tax refunds and other recoveries of prior-year itemized deductions (Schedule M line 25), and railroad sick pay and railroad unemployment compensation (Schedule M line 37). Unemployment compensation and gambling and lottery winnings are taxed. Give the part Illinois taxes; 0 is allowed; it cannot be negative or exceed a positive `schedule_1_income` (it must be 0 when that is not positive). The rest is subtracted. |

A missing fact raises `UnsupportedInputError` naming the field and why it is
needed, and saying that 0 is valid.

## Optional facts

All are nonnegative whole-dollar amounts; 0 is allowed; absent is 0.

- `state_facts.IL(other_subtractions=...)`: IL-1040 line 7 (Schedule M line
  42) **less** what tenforty subtracts itself, which is the part of
  `tax_exempt_interest` that is not `taxable_exempt_interest` and the part of
  a positive `schedule_1_income` that is not `taxable_other_income`. Leave
  those out, or they are subtracted twice. Include interest and dividends
  from U.S. Treasury and agency obligations inside `taxable_interest` or
  `ordinary_dividends` (Schedule M line 22), Bright Start and Bright
  Directions contributions (line 13), Illinois ABLE contributions (line 20),
  military pay (line 21), and any government retirement or disability pay
  that is in federal wages (a line 5 amount). Supplying it, 0 included, ends
  the `il.schedule_m.line_22.us_obligation_interest_taxed` record.
- `state_facts.IL(property_tax_paid=...)`: Illinois property tax paid during
  the year on the principal residence the filer owns, with adjoining lots
  (Schedule ICR line 4a), less any part deductible as a business expense
  (line 4e). The credit is 5% of it (line 4g), up to the tax. Pass 0 for a
  renter to end the report.
- `state_facts.IL(k12_education_expenses=...)`: tuition, book fees and lab
  fees paid for full-time K-12 students under 21 at Illinois schools or home
  schools (Schedule ICR line 7a). The credit is 25% of the amount over $250,
  at most $750 (line 7d), up to the tax left after the property tax credit.

Both Schedule ICR credits are 0 when federal AGI is greater than $250,000
($500,000 married filing jointly), the same limit as line 10 (instructions
p. 9).

## Assumptions reported

Each appears in `result.assumptions` only where it can change the result.

- `il.schedule_icr.line_4.property_tax_credit_not_claimed`: no
  `property_tax_paid`, federal AGI within the limit, and line 14 above 0. A
  homeowner owes 5% of the property tax paid less, up to the tax: $300 on
  $6,000 of property tax.
- `il.schedule_icr.line_7.education_expense_credit_not_claimed`: no
  `k12_education_expenses`, `num_dependents` above 0, federal AGI within the
  limit, and tax left after the property tax credit. A parent with qualifying
  expenses owes up to $750 less.
- `il.schedule_m.line_22.us_obligation_interest_taxed`: `taxable_interest` or
  `ordinary_dividends` and no `other_subtractions`. Interest from U.S.
  obligations is in federal AGI and Schedule M line 22 subtracts it; no input
  separates it, so it is taxed. Tax is too high by 4.95% of such income
  ($49.50 per $1,000; tenforty-s48h.91). Supply it inside
  `other_subtractions`.
- `il.schedule_m.line_42.net_of_entered_amounts`: `other_subtractions` and the
  exempt parts of `tax_exempt_interest` or `schedule_1_income` are both
  nonzero. The record names the dollar amount tenforty subtracted itself and
  says the fact was read as the rest. If that amount was counted twice,
  Illinois tax is too low by 4.95% of it.

## Inputs refused or not read

- `tax_exempt_interest` is refused without `taxable_exempt_interest`, and
  `schedule_1_income` without `taxable_other_income`. Each fact is refused if
  it exceeds its federal amount, and every fact if negative.
- `dependent_exemptions` and `state_adjustment` are refused when nonzero.
- `spouse_65_or_older` on a married filing separately return is not read:
  line 10b's spouse box is for a joint return only.
- Itemized deductions (`federal_itemized`, `itemized_deductions`,
  `state_and_local_taxes`) do not change Illinois tax: Illinois has no itemized
  or standard deduction.
- `num_ctc_dependents`, `num_eitc_children` and `eitc_eligible` do not change
  `state_total_tax`: they feed only the refundable credits.
- Raw graph inputs only: line 3 (other additions, Schedule M line 12), lines
  5 and 6 for amounts not in `schedule_1_income`, and the payments.

## Known gaps

Sizes are rough.

- **Filer someone can claim as a dependent**: the state's own rule for
  such a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records `state.claimable_dependent.provision_not_researched`.
- **Blindness** (line 10c): not applied. `filer_blind`, or `spouse_blind` on a
  joint return, records `il.il_1040.line_10c.blind_exemption_not_applied`; a
  blind filer or spouse misses $1,000 of exemption, about $50 of tax each.
- **A filer someone else can claim as a dependent** (Step 1 line C): the line
  10a amount depends on base income; not modelled (an unsupported regime).
- **Credit for tax paid to other states** (line 15, Schedule CR;
  tenforty-s48h.93): not computed; worth up to the Illinois tax on the income
  taxed elsewhere (4.95% of it).
- **U.S. obligation interest** (Schedule M line 22; tenforty-s48h.91):
  reported above, 4.95% of it.
- **Other Schedule M additions** (line 3): partnership and S corporation
  additions, nonqualified 529 and ABLE withdrawals, Illinois special
  depreciation, and the rest have no input; each is off by 4.95% of the
  amount.
- **Volunteer emergency worker credit** (Schedule ICR Section C, $500 per
  certificate) and **Schedule 1299-C credits** (line 17): not inputs.
- **Lines 20-22** (household employment tax, use tax, surcharges) are not in
  `state_total_tax`. Use tax is owed on untaxed out-of-state purchases at
  6.25% (1% on food and drugs).
- **Refundable credits**, not computed and not in `state_total_tax`:
  - the Illinois earned income credit, 20% of the federal credit (Schedule
    IL-E/EITC line 7), up to about $1,600 for three children in 2025;
  - the Illinois child tax credit for a filer with the earned income credit
    and a dependent child under 12: 20% of the Illinois earned income credit
    in 2024 and 40% in 2025 (Schedule IL-E/EITC line 12).

## Differences from OTS

OTS has no Illinois program for any year, so no OTS result exists to differ.
`backend="ots"` refuses every Illinois return.

## Decisions

1. **Whole dollars, half up, on every line** (review decision, 2026-11-04,
   b72.50; instructions p. 4).
2. **Line 10 counts total federal dependents and the age boxes, the spouse
   box on a joint return only, and is 0 above the federal AGI limit**
   (review decision, 2026-11-04, b72.50; instructions p. 8).
3. **Tax-exempt interest and Schedule 1 income need the Illinois-taxed part**
   (review decision, 2026-12-18; lines 2 and 5-7, Schedule M lines 25, 34,
   35 and 37). The names and condition ids match the other states. For
   Illinois, `taxable_exempt_interest` is usually all of
   `tax_exempt_interest`; a required fact is still asked for, because the
   listed exempt obligations are a real minority case and the federal amount
   cannot show them.
4. **`other_subtractions` is read as the rest of line 7** (review decision,
   2026-12-18), as Michigan and California read their totals, and an overlap
   is reported where it can occur.
5. **Schedule ICR credits are optional facts, reported when absent** (review
   decision, 2026-12-18), as New Jersey's property tax deduction and
   California's renter's credit: homeowners and renters, and parents with
   and without school costs, are both common.
6. **U.S. obligation interest is taxed and reported** (review decision,
   2026-12-18; Schedule M line 22) until `other_subtractions` is supplied or
   an input exists (tenforty-s48h.91).

Evidence: [official-value fixtures](../validation/state-fixtures/IL-2024-2025.md),
[facts, Schedule M and Schedule ICR derivation](../validation/derivations/il-no-surprises-2024-2025.md).
