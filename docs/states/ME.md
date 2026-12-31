# Maine (Form 1040ME, 2024 and 2025)

Graph computes Maine Form 1040ME for full-year residents in 2024 and 2025,
and the default, `backend="auto"`, sends these returns to graph. OTS has no Maine program
in any year, so every `backend="ots"` Maine return is refused and there is no
OTS result to compare.

## Social Security benefits

For `social_security_benefits`, the graph subtracts the amount included in
federal adjusted gross income (Form 1040 line 6b) on Schedule 1S line 3.
See the [2024 instructions](https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_Form%201040ME_Sch%201S_ff.pdf)
and [2025 instructions](https://www3.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_1040me_sch_1s_fillable.pdf).

## Quick start

This example estimates Maine income tax (1040ME line 24) for a full-year
resident. If someone can claim you as a dependent, tenforty may understate
your tax, even if they never claim you.

```python
from tenforty import evaluate_return

result = evaluate_return(
    year=2025,
    state="ME",
    filing_status="Single",
    w2_income=50_000,
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

A filer who can be claimed as a dependent enters zero exemptions on line 13.
See the [2024 Form 1040ME instructions, p. 4](https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_1040me_book_gen_instr.pdf#page=4)
and [2025 Form 1040ME instructions, p. 5](https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_1040me_gen_instr_w_cover_pg.pdf#page=5).
Tenforty also leaves out some credits, including the student loan repayment
credit on Schedule A line 5 that carries to line 25c. See
[Inputs refused or not read](#inputs-refused-or-not-read).

## What each result means

| Result field | Form 1040ME line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 16, Maine AGI: federal AGI (line 14) plus Schedule 1A additions (line 15a) less Schedule 1S subtractions (line 15b) | not a tax |
| `state_taxable_income` | Line 19: line 16 less the deduction (line 17) and the exemption (line 18), not below 0 | not a tax |
| `state_total_tax` | Line 24, net tax: line 20 income tax less the Schedule A nonrefundable credits (line 23) | The inputs determine no nonrefundable credit for a full-year resident, so this is line 20. It is before the credit for income tax paid to other jurisdictions (Schedule A line 14 in 2025, [2025 Form 1040ME instructions, p. 9](https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_1040me_gen_instr_w_cover_pg.pdf#page=10); Schedule A line 13 in 2024, [2024 Form 1040ME instructions](https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_1040me_book_gen_instr.pdf)), which is not an input. Refundable credits (Schedule A section 1 on line 25c: the dependent exemption tax credit, the child care credit up to $500, the earned income tax credit, the Schedule A line 5 student loan repayment tax credit; the property tax fairness credit, line 25d; the sales tax fairness credit, line 25e) are paid like payments and are not subtracted. Use tax (line 30) is not included |

Every entry is whole dollars, 50 cents and over rounded up (2024 booklet
printed p. 3; 2025 p. 3). Line 20 comes from the Maine Income Tax Table below
$100,000 of line 19 and from the printed rate schedule at $100,000 and over
(5.8%, 6.75% and 7.15%; see `MaineTax.hs` for the table's two fixed opening
rows). The line 17 and line 18 phase-out worksheets enter line 5 to four
places and line 7 in whole dollars.

**Maine has no local income tax.** No city, county or school district income
tax is filed with Form 1040ME, though `state_total_tax` still omits the
unmodeled state credits and other taxes listed above.

Maine starts from federal adjusted gross income. Wages are therefore federal
W-2 box 1, and a federal capital loss, carryover included, is already in AGI;
Maine has no separate wage or capital loss rule for a full-year resident.
The 2025 federal Schedule 1-A deductions (tips, overtime, car loan interest,
seniors) come after federal AGI and do not change Maine income.

### Deduction (line 17)

- **Standard deduction.** 2024: the federal standard deduction, "the amount
  from federal Form 1040, line 12" ($14,600 Single and married filing
  separately, $21,900 head of household, $29,200 joint and qualifying
  surviving spouse). 2025: the Maine Standard Deduction Chart ($15,000,
  $22,500, $30,000; not the federal 2025 amounts). Each box checked on lines
  12a-12d (65 or older, blind) adds $1,950 (Single, head of household) or
  $1,550 (married, qualifying surviving spouse) in 2024, and $2,000 or $1,600
  in 2025. `filer_65_or_older` and `filer_blind` check the filer's boxes;
  `spouse_65_or_older` and `spouse_blind` check the spouse's on a joint
  return, and on a separate return only when the spouse's exemption is
  claimed (the chart's note), as the federal chart reads those flags. On a
  separate return that exemption also makes line 13 two exemptions, which
  tenforty counts only when `dependent_exemptions` supplies them; see
  [Inputs refused or not read](#inputs-refused-or-not-read). This changes
  computed tax for existing callers; see below.
- **Itemized deductions.** Maine itemizes only when the federal return does
  (36 M.R.S. 5125(1)): the prepared Schedule 2 line 7 is used when it is
  larger than the Maine standard deduction. Schedule 2 removes the state and
  local income or sales taxes in federal Schedule A line 5e, adds back real
  estate and personal property taxes, and limits the rest to $35,250 (2024)
  or $36,300 (2025); medical and dental expenses are not limited.
- **Phase-out.** Above Maine AGI of $97,150 Single or married filing
  separately, $145,750 head of household and $194,300 joint (2024), or
  $100,000, $150,000 and $200,050 (2025), line 17 shrinks by the share of the
  excess over $75,000, $112,500 or $150,000, to 0. The same worksheet applies
  to itemized deductions.

### Exemption (line 18)

$5,000 (2024) or $5,150 (2025) for each line 13 exemption: one, or two on a
joint return. Dependents earn a credit, not an exemption. Above Maine AGI of
$323,900 Single, $356,300 head of household, $388,650 joint or qualifying
surviving spouse, or $194,325 separate (2024; $333,450, $366,750, $400,100
and $200,050 in 2025), line 18 shrinks by the share of the excess over
$125,000 ($62,500 separate), to 0.

### Additions and subtractions computed from the inputs

- Schedule 1A line 1 adds `state_facts.ME.taxable_exempt_interest`, the part
  of `tax_exempt_interest` from bonds of other states and their
  municipalities.
- Schedule 1A line 3 adds `state_facts.ME.public_employee_414h_contributions`,
  MainePERS contributions from a Maine state or municipal W-2.
- Schedule 1S lines 2 and 3 subtract the part of a positive
  `schedule_1_income` that is not `state_facts.ME.taxable_other_income`:
  state income tax refunds and Social Security or railroad retirement
  benefits.

The graph also flags a possible Maine earned income credit when dependents
are claimed and the federal amount is undetermined but could be positive.
It checks the stated EIC child count or, for this check alone, the dependent
count. Give `eitc_eligible` and, if eligible, `num_eitc_children` to settle
the federal amount. Stating eligibility always triggers the Maine
notice, even without a child count or dependents.

## Changes for existing callers

- **Blindness can lower Maine tax** (2026-12-24). `filer_blind` and
  `spouse_blind` now add their boxes to line 17, as the age boxes do, and the
  record `me.form_1040me.line_17.blind_standard_deduction_not_applied` is
  gone. Single, blind, $40,000 of wages: line 19 $18,450 and tax $1,070
  (2024), $17,850 and $1,035 (2025), where the blind box used to be left out
  ($20,400 and $1,186; $19,850 and $1,151). A joint return with all four
  boxes at $70,000 of wages is $180 (2024: $1,610 to $1,430) and $186 (2025:
  $1,540 to $1,354) lower. A return whose line 17 is fully phased out, which
  owes no tax either way, or which itemizes is unchanged.

Earlier (2026-12-18):


- **Age 65 lowers Maine tax.** `filer_65_or_older` and `spouse_65_or_older`
  were read federally but ignored by Maine, which took the base standard
  deduction. Single, 66, $60,000 of wages: line 19 $38,450 and tax $2,348
  (2024), $37,850 and $2,300 (2025). Before the change it was $40,400 and
  $2,483 (2024), $39,850 and $2,435 (2025), the tax table rows for those
  amounts: $135 too high in both years. A joint return with both boxes at
  $90,000 of wages is $179 (2024: $2,949 to $2,770) and $186 (2025: $2,886 to
  $2,700) lower.
- **New refusals:** a nonzero `tax_exempt_interest` without
  `taxable_exempt_interest`, and a nonzero `schedule_1_income` without
  `taxable_other_income`. Both used to compute silently: the first left
  other-state bond interest untaxed (and reported
  `state.tax_exempt_interest.not_added`), the second taxed Maine refunds and
  Social Security in full. The browser calculator, which has a
  `schedule_1_income` input and no Maine fact input, now declines a Maine
  return with nonzero `schedule_1_income`.
- **New reported readings:** `me.schedule_1a.line_3.no_mainepers_contributions`
  on every return with wages until the MainePERS fact is supplied, and the
  U.S. obligation, dependent credit and earned income credit records below.
  `me.itemized_deductions.federal_optimum` is now reported only when federal
  Schedule A has an amount; it used to appear on every Auto return.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.ME(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Schedule 1A line 1 adds interest from bonds of other states and their municipalities ("enter bond interest from City of New York but not Portland, Maine"). The federal amount does not say which bonds paid it. Give the other-state part; 0 is allowed; it cannot exceed `tax_exempt_interest`. |
| `state_facts.ME(taxable_other_income=...)` | `schedule_1_income` is nonzero | Schedule 1S subtracts state and local income tax refunds from any state (line 2) and taxable Social Security and railroad retirement benefits (line 3), and the pension income deduction (line 4) covers eligible pension or IRA income. It does not subtract ordinary unemployment or lottery winnings. Give the part Maine taxes; 0 is allowed; it cannot be negative or exceed a positive `schedule_1_income` (it must be 0 when that is not positive). The rest is subtracted on line 15b. |
| `state_facts.ME(itemized_deductions=...)` | federal itemized expenses are nonzero (`federal_itemized`, `itemized_deductions` or `state_and_local_taxes`), unless the standard deduction is elected | Maine Schedule 2 line 7 removes income or sales taxes from federal Schedule A, adds back property taxes and applies its limit; the federal amounts do not settle it. 0 is allowed. |

A missing fact raises `UnsupportedInputError` naming the field and why it is
needed, and saying that 0 is valid.

## Optional facts

- `state_facts.ME(public_employee_414h_contributions=...)`, nonnegative, 0
  allowed: Maine Public Employees Retirement System contributions from a
  Maine state or municipal W-2, added on Schedule 1A line 3. Supplying it, 0
  included, ends `me.schedule_1a.line_3.no_mainepers_contributions`. Absent,
  it is 0.

## Assumptions reported

Each appears in `result.assumptions` only where it can change the result.

- `me.schedule_1a.line_3.no_mainepers_contributions`, on a return with
  wages and no `public_employee_414h_contributions`: no MainePERS
  contributions are added back. A MainePERS member's tax is too low by 5.8%
  to 7.15% of them (about $310 on $4,590 of contributions, 7.65% of $60,000
  of salary).
- `me.schedule_1s.line_1.us_obligation_interest_taxed`, on a return with
  `taxable_interest` or `ordinary_dividends` and Maine tax due: Schedule 1S
  line 1 subtracts income from direct U.S. obligations (savings bonds,
  Treasury bills and notes). No input separates it, so it is taxed: $58 to
  $71.50 too much per $1,000 (tenforty-s48h.91).
- `me.itemized_deductions.federal_optimum`, on an Auto return with a federal
  Schedule A amount: the federal election decides whether Maine itemizes; the
  combined federal and Maine tax is not optimized.
- `me.form_1040me.line_13.spouse_exemption_not_included`, on a married
  filing separately return with `spouse_65_or_older` or `spouse_blind` and
  `dependent_exemptions` below the two-exemption total after rounding to
  whole dollars (as line 18 rounds it): the spouse's box enters the line 17
  standard deduction calculation, which the instructions allow only if you
  can claim an exemption for your spouse. With no `dependent_exemptions`, or
  one at or below one exemption, line 13 counts one exemption by default
  (value `one_exemption`): Maine taxable income can be too high by up to
  $5,000 (2024) or $5,150 (2025). A total between one and two exemptions is
  used as given and is incomplete (value `below_two_exemptions`). Pass
  `dependent_exemptions=10_000` (2024) or `10_300` (2025).
- `me.schedule_a.line_1.dependent_credit_refundable`, on a return with
  `num_dependents`: the dependent exemption tax credit ($300 each in 2024,
  less $7.50 per $1,000 of Maine AGI over $200,000 or $400,000 joint; $305
  each, $610 under age 6, in 2025, less $20 per $500 over $100,000 Single,
  $125,000 head of household, $150,000 joint, $75,000 separate) is refundable
  for residents, so `state_total_tax` leaves it out and it is not computed.
  The 2025 credit depends on each dependent's age, which is not an input.
- `me.schedule_a.line_4.earned_income_credit_refundable`, on a return with
  `eitc_eligible=True`: the Maine credit, 25% of the federal credit
  (50% with no qualifying child), is refundable, so `state_total_tax` leaves
  it out and it is not computed.

## Inputs refused or not read

- `tax_exempt_interest` is refused without `taxable_exempt_interest`, and
  `schedule_1_income` without `taxable_other_income`. Each fact is refused
  if it exceeds its federal amount.
- Federal itemized expenses are refused without `itemized_deductions`,
  unless `standard_or_itemized="Standard"`.
- `state_adjustment` is refused when nonzero.
- `spouse_65_or_older` is refused on a return without a spouse's box
  (Single, head of household, qualifying surviving spouse).
- `dependent_exemptions` is the line 18 total before the phase-out, including
  the one or two exemptions tenforty already counts; the larger of the two is
  used. Its only use is a separate return that claims the spouse's exemption
  (line 13 of 2), which needs `dependent_exemptions=10_000` (2024) or `10_300`
  (2025). A separate return with a spouse box (`spouse_65_or_older` or
  `spouse_blind`) and a total below it, after rounding to whole dollars,
  reports
  `me.form_1040me.line_13.spouse_exemption_not_included`.
- `num_dependents` changes no figure: it is read only for the dependent
  credit record above.
- A filer or spouse whom someone else can claim as a dependent is outside the
  supported domain (line 13 is then 0 or 1; tenforty-avr.3).
- These are raw graph inputs only: the other Schedule 1A and 1S lines, the
  nonrefundable credits, other taxes, payments and refundable credits.

## Known gaps

Sizes are rough.

- **Filer someone can claim as a dependent**: the state's own rule for such
  a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records
  `state.claimable_dependent.provision_not_researched`. On the graph the
  federal limit reaches this return only through whether the federal return
  itemizes.
- **Credit for income tax paid to other jurisdictions** (Schedule A line 14 in
  2025,
  [2025 Form 1040ME instructions, p. 9](https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/25_1040me_gen_instr_w_cover_pg.pdf#page=10);
  Schedule A line 13 in 2024,
  [2024 Form 1040ME instructions](https://www.maine.gov/revenue/sites/maine.gov.revenue/files/inline-files/24_1040me_book_gen_instr.pdf);
  tenforty-s48h.93). Not computed; worth up to the Maine tax on the income
  taxed elsewhere.
- **Pension income deduction** (Schedule 1S line 4; tenforty-s48h.124). The estimate
  taxes federal lines 4b and 5b without this deduction. The worksheet needs
  each person's eligible pension and total Social Security, taxable or not. Up to $45,864 (2024) or $48,216 (2025) per person, less Social
  Security received, worth up to about $3,280 or $3,450 of tax each; military
  retirement pay is fully deductible. A 2025 phase-out starts at federal AGI of
  $125,000 Single, $187,500 head of household, $250,000 joint.
- **529 contributions** (Schedule 1S line 8; tenforty-s48h.125): up to $1,000
  per beneficiary when federal AGI is at most $100,000 ($200,000 joint, head
  of household, qualifying surviving spouse), $58 to $71.50 of tax each.
- **U.S. obligation income** (Schedule 1S line 1; tenforty-s48h.91): reported
  above.
- **Refundable credits** (tenforty-s48h.126), none in `state_total_tax`:
  - the dependent exemption tax credit and the earned income tax credit,
    reported above;
  - the child care credit, 25% of the federal child and dependent care credit
    (50% for Step 4 or Star 5 care), refundable up to $500; the rest is
    nonrefundable and would reduce `state_total_tax`, but there is no input
    for the federal credit (at most $25 for regular care at the federal
    maximum credit of $2,100; more for Step 4 or Star 5 care);
  - the property tax fairness credit, up to $1,000 ($2,000 at 65 or older),
    for owners or renters under an income limit;
  - the sales tax fairness credit, up to $270 (2024) or $280 (2025), under an
    income limit.
- **Other Schedule 1A and 1S lines** (business decoupling such as bonus
  depreciation, NOL adjustments, military pay, MainePERS benefits, Maine bond
  interest in federal AGI, and the rest): raw only. A return with any of them
  is off by 5.8% to 7.15% of the net amount.
- **Use tax** (line 30) is not included; it is not income tax.

## Differences from OTS

OTS has no Maine program in any year (2018 to 2025), so every OTS Maine
return is refused and no reachable OTS result differs.

## Decisions

1. **Line 20 from the tax table below $100,000 and the printed rate schedule
   at and above it, whole dollars** (ruling on tenforty-tj2.20, 2026-11-03).
2. **Tax-exempt interest and Schedule 1 income need the Maine-taxed part**
   (review decision, 2026-12-18; Schedule 1A line 1, Schedule 1S lines 2 and
   3). The names and condition ids match the other states.
3. **The age-65 and blind boxes add the chart amount to the standard
   deduction** (review decision, 2026-12-18, for age; blindness added
   2026-12-24; 2024 booklet line 17, 2025 Maine Standard Deduction Chart). It
   is computed from the flags; it is not an assumption.
4. **MainePERS contributions are an optional fact, reported on wage returns
   while absent** (review decision, 2026-12-18), as New York reports its
   414(h) contributions. Making it required would refuse every Maine wage
   return that computes today; that is the maintainer's call.
5. **Refundable credits are reported, not subtracted** (review decision,
   2026-12-18): `state_total_tax` is line 24, net tax.
6. **U.S. obligation income is taxed and reported** (review decision,
   2026-12-18; Schedule 1S line 1) until an input exists (tenforty-s48h.91).
7. **The Auto election follows the federal return** (review decision,
   2026-12-18): Maine itemizes only when the federal return does, so the
   federal choice is applied and reported where Schedule A has an amount.

Evidence: [official-value fixtures](../validation/state-fixtures/ME-2024-2025.md),
[deduction, exemption and rate derivation](../validation/derivations/me-2024-2025.md),
[tax table derivation](../validation/derivations/me-tax-table-2024-2025.md),
[Schedule 1A, 1S and age-65 derivation](../validation/derivations/me-no-surprises-2024-2025.md),
[standard deduction with age and blind boxes](../../tests/fixtures/me-standard-deduction/evidence.md).
