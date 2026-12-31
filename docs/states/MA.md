# Massachusetts (Form 1, 2024 and 2025)

Graph computes Massachusetts Form 1 for full-year residents in 2024 and 2025,
and the default, `backend="auto"`, sends these returns to graph. OTS computes earlier years.

## Quick start

Use this for a full-year Massachusetts resident. `state_total_tax` is Form 1
line 28 less the Limited Income Credit (line 29), before refundable credits;
`state_taxable_income` is Form 1 line 19 (5.0% income, excluding Schedule B
interest/dividends and capital gains).

Massachusetts allows a charitable deduction (Schedule Y line 9c) even when you
take the federal standard deduction — pass it via `state_facts.MA`:

```python
from tenforty import evaluate_return, state_facts

result = evaluate_return(
    year=2025,
    state="MA",
    filing_status="Single",
    w2_income=50_000,
    state_facts=state_facts.MA(charitable_deduction=2_000),
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

Also see [Required facts](#required-facts) for rent (`rent_paid`), W-2 box 16
(`state_wages`), and Schedule 1 or tax-exempt interest.

## What each result means

| Result field | Form 1 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Massachusetts AGI: line 7 of the line 27 No Tax Status worksheet (line 10 plus Schedule B line 35 and Schedule D line 19) | not a tax |
| `state_taxable_income` | Line 19, 5.0% income after exemptions. It leaves out interest and dividends (line 20) and capital gains; OTS reports line 21, which adds line 20 | not a tax |
| `state_total_tax` | Line 28 less line 29, the Limited Income Credit | After the Limited Income Credit, the only nonrefundable credit the inputs determine. Before line 30 (tax paid to other states) and line 31 (other credits), which are not inputs. Refundable credits (the Earned Income Credit and the Child and Family credit, paid on lines 38-46) are not subtracted |

A return that qualifies for No Tax Status (line 27) owes 0. Line 22 uses the
printed 5.0% tax table when line 21 is $24,000 or less. Every line is in whole
dollars, rounded half up, as the form requires; income lines and the Schedule B
and D amounts are rounded before the No Tax Status and Limited Income Credit
tests, so wages of $8,000.40 for a single filer are $8,000 and qualify.

## Earned income credit

`state_total_tax` stops before the refundable earned income credit on Massachusetts Form 1
line 43 ([2024](https://www.mass.gov/doc/2024-form-1-massachusetts-resident-income-tax-return/download) and [2025](https://www.mass.gov/doc/2025-form-1-massachusetts-resident-income-tax-return/download)).
Massachusetts can allow the credit under its own rules even when federal eligibility differs.

The graph reports `ma.earned_income_credit.not_included`
for a positive federal credit unless the state screen rules it out. With
dependents and an unanswered federal credit question, it also reports a
possible credit if the federal income tests allow one. This check uses the
stated EIC child count, or the dependent count for the check alone. Supply
`eitc_eligible` and, if eligible, `num_eitc_children` to determine the federal
amount. A state-only claim can go unreported. Check the state return separately.
With `eitc_eligible=True` and no child count, the graph checks all possible
EIC table columns even when you claim no dependents. It reports a possible
credit if any column passes the income and state screens.

## Retirement income

Form 1 has no line for Social Security, so `social_security_benefits` does
not reach Massachusetts income, and No Tax Status and the limited income
credit leave it out. `taxable_pensions` enters Form 1 line 4,
`taxable_ira_distributions` Schedule X line 2 (so Form 1 line 9, outside the
`taxable_other_income` bound), and `unemployment_compensation` line 8a, each
at its federal taxable amount and rounded to whole dollars on its own line
(2024 instructions pp. 9 and 19, 2025 pp. 10 and 20). Massachusetts's own treatment (contributory and
Massachusetts public pensions, and a different taxable amount or basis) is
not applied, so Massachusetts tax may be overstated or understated; the
return records `state.retirement_income.not_applied`. The part of a gross
distribution that is not federally taxable does not reach Massachusetts
income, and is recorded the same way. The Massachusetts figure with them is provisional.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.MA(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Schedule B taxes interest on other states' bonds, but not on U.S. or Massachusetts bonds (line 6a). The federal amount does not say which bonds paid it. Give the other-state part; 0 is allowed, and it cannot exceed `tax_exempt_interest`. |
| `state_facts.MA(taxable_other_income=...)` | `schedule_1_income` is nonzero | Form 1 line 9 (Schedule X) taxes only some of federal Schedule 1 other income: Social Security is exempt, and a net operating loss or other negative amount is never entered (line 9 is not less than 0). Give the Massachusetts-taxable part; 0 is allowed, and it cannot exceed a positive `schedule_1_income` (0 when that is not positive). |

Optional facts, each nonnegative, 0 allowed:

| Fact | Form 1 line | Absent |
|---|---|---|
| `state_facts.MA(state_wages=...)` | Line 3, W-2 box 16. It includes a Massachusetts public employee's pension contributions, which box 1 leaves out. Line 11 is still estimated from `w2_income` | `w2_income`, reported as `ma.form_1.line_3.federal_wages` when wages are nonzero |
| `state_facts.MA(rent_paid=...)` | Line 14a; line 14 deducts half, not more than $4,000 ($2,000 married filing separately) | No rental deduction, reported as `ma.form_1.line_14.rental_deduction_not_claimed` |
| `state_facts.MA(charitable_deduction=...)` | Schedule Y line 9c: federal Schedule A line 14 without household goods or used clothing, allowed without itemizing | No deduction, reported as `ma.form_1.schedule_y_line_9c.not_claimed` when a federal itemized amount is nonzero |

Rent and charity lower line 17 and so the tax, but not Massachusetts AGI: the
line 27 worksheet subtracts only Schedule Y lines 2-9b and 10. A filer just
above the No Tax Status threshold therefore still fails it, and the Limited
Income Credit caps what they owe at 10% of the excess, deductions or not.

## Assumptions reported

- `ma.form_1.line_11.one_earner` (value `all_wages_to_filer`): on a joint
  return that does not split self-employment income by spouse, line 11
  (Social Security, Medicare and self-employment tax, capped at $2,000 per
  person) is figured on one line from `w2_income` (box 1) and the household's
  self-employment tax. Where both spouses paid, the deduction can be
  understated; box 1 can also differ from the covered wages the contributions
  are paid on. Both backends use this convention. A per-spouse wage input
  without self-employment income is tracked as tenforty-r6ap.
- With `filer_self_employment_income` and `spouse_self_employment_income`
  (graph, 2024-2025), each spouse's line (11a, 11b) is their own: 6.2% of
  their covered wages (`filer_social_security_wages`,
  `spouse_social_security_wages`, W-2 box 3 plus box 7) up to the wage base,
  1.45% Medicare and their own self-employment tax, each capped at $2,000 and
  rounded to whole dollars before they are added. `one_earner` is not
  recorded. No input carries W-2 box 5, so Medicare is taken on the covered
  wages; `ma.form_1.line_11.covered_wages_as_medicare_wages` reports it when
  the return has wages (`w2_income` or either covered-wage amount) and either
  line is under the cap, where a larger box 5 could raise the deduction.
- `ma.form_1.line_3.federal_wages`: line 3 is `w2_income` (box 1) while
  `state_wages` is absent; tax is understated by 5% of any public pension
  contributions. OTS reports it on every MA return with wages.
- `ma.form_1.line_14.rental_deduction_not_claimed`: no rental deduction while
  `rent_paid` is absent; a renter's tax is overstated by up to $200. OTS, which
  cannot take rent, reports it on every MA return.
- `ma.form_1.schedule_y_line_9c.not_claimed`: no charitable deduction while
  `charitable_deduction` is absent on a return with a federal itemized amount
  (`federal_itemized`, `itemized_deductions` or `state_and_local_taxes`); tax
  is overstated by 5% of the contributions. OTS reports it on those returns.
- `ma.schedule_b.line_6a.us_obligation_interest_taxed`: all of
  `taxable_interest` is taxed, though Schedule B line 6a excludes interest on
  U.S. obligations; tax is overstated by 5% of any such interest, which also
  counts toward No Tax Status and the credit limit (tenforty-s48h.91). There is
  no input yet. Both backends report it on 2024-2025 returns with interest.
- `ma.schedule_b.line_11.collectibles_not_separated` (graph): a positive
  `collectibles_gain` stays in the Schedule D long-term gain and is taxed at
  5%. The Form 1 instructions put long-term collectibles gain on Schedule B
  line 11, with its own deduction (line 27) and rate; that treatment is not
  computed, so Massachusetts tax can differ. There is no Massachusetts input
  yet.

## Inputs refused or not read

- `filing_status="Widow(er)"` is refused. Massachusetts has no qualifying
  surviving spouse status (OTS refuses it too).
- `dependent_exemptions` and `state_adjustment` are refused when nonzero.
  Line 2b counts $1,000 per dependent from `num_dependents`.
- Federal itemized deductions change Massachusetts tax in two places only:
  line 2e, medical and dental expenses (federal Schedule A line 4 when the
  federal return itemizes), and the Schedule Y line 9c charitable deduction,
  which is the `charitable_deduction` fact rather than a federal amount. The
  public itemized amounts (`federal_itemized`, `itemized_deductions`) enter
  Schedule A as "other" deductions, so medical expenses inside them are
  missed. Known gap: tenforty-xune.
- `incentive_stock_option_gains` affects only the federal AMT.
- Income the inputs cannot place exactly turns No Tax Status and the Limited
  Income Credit off rather than granting them. This covers Schedule D lines
  other than 1a and 8a, Form 4797 and federal adjustments. Turning
  them off means more tax, never less.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| `Widow(er)` | Refused, `UnsupportedInputError` | Refused | Form 1 has no such status; Single and Head_of_House price differently, so the caller says which (tenforty-r91.9) |
| `state_taxable_income` | Line 21 (line 19 plus interest and dividends) | Line 19 | Both are Form 1 lines; graph reports 5.0% income after exemptions, as other states report income after deductions and exemptions. Compare the tax, not this field |
| Tax table | 5% of (line 21 + $25) | The printed row | The table prices each $50 row at its midpoint (upstream report 23 (d)) |
| `state_total_tax` | Line 28 | Line 28 less line 29 | Decision 3 below; the OTS map does not fill line 29 (tenforty-we49) |
| Capital gains, age 65 | Refused | Computed | OTS has no Schedule D and omits gains from No Tax Status (tenforty-r91.14) |
| No Tax Status | Tests wages only | Full line 27 worksheet | The worksheet includes Schedule B and D income |
| `tax_exempt_interest` | Ignored, reported as `state.tax_exempt_interest.not_added` | Read with the required fact | Schedule B line 1 includes it |
| `schedule_1_income` | Ignored without a record | Line 9, with the required fact | The OTS MA_1 map does not pass it; Massachusetts tax is understated by 5% of any taxable other income |
| `state_wages`, `rent_paid`, `charitable_deduction` | Not taken; each gap reported | Taken | OTS has no map for them |
| Whole dollars | Cents carried | Each line rounded | The form's whole-dollar method |
| 4% surtax base | Line 19 | Lines 21 + 23a + 23b + 24 | Schedule 4% Surtax lines 1-4 |

## Outside the state total in 2024 and 2025

If you claim dependents and do not file separately, check the refundable
child and family credit for children under 13, dependents age 65 or older
and dependents with disabilities. See line 46 of [2024 Form 1](https://www.mass.gov/doc/2024-form-1-instructions/download)
and [2025 Form 1](https://www.mass.gov/doc/2025-form-1-massachusetts-resident-income-tax-return/download).

## Known gaps

Each is silent unless listed under assumptions above; sizes are rough.

- **Filer someone can claim as a dependent**: the state's own rule for such
  a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records
  `state.claimable_dependent.provision_not_researched`. On the graph the
  federal limit reaches this return only through whether the federal return
  itemizes.
- **Blindness exemption** (line 2d, $2,200 per blind filer or spouse): not
  applied. `filer_blind`, or `spouse_blind` on a joint return, records
  `ma.form_1.line_2d.blindness_exemption_not_applied` (OTS years too). A
  blind filer's tax is overstated by $110 per person.
- **Massachusetts capital loss carryovers** (Schedule B and D): no input; the
  federal net gain is used as given. A carryover would lower tax by 5% to
  8.5% of the loss it absorbs.
- **Interest on U.S. obligations** (Schedule B line 6a): taxed, as reported
  above (tenforty-s48h.91), 5% of such interest.
- **Credit for tax paid to other states** (line 30): no input
  (tenforty-s48h.93). A resident with income taxed elsewhere can owe much less
  than reported, up to the Massachusetts tax on that income.
- **Massachusetts bank interest** is treated as Schedule B interest, not line 5
  income. The rate is the same; only the exemption and deduction offsets can
  differ.
- **Refundable credits** (Earned Income Credit, 40% of the federal credit;
  Child and Family credit, $440 per eligible child or dependent in 2024 and
  2025) are not computed and not in `state_total_tax`.

## Decisions

1. **Age 65 exemption is $700 per person** (review decision, 2026-12-16).
   The 2024 and 2025 Form 1 line 2c prints "× $ 700". A text extraction reads
   it as $1,700, but the page image shows $700. The instructions and M.G.L.
   c.62 §3.B(b) ("seven hundred dollars") agree. The spouse box counts on
   joint returns only.
2. **Tax-exempt interest needs the other-state part** (review decision,
   2026-12-16). OTS accepts the input, so graph reads it rather than refusing
   it, and requires the part Massachusetts taxes (Schedule B lines 1 and 6a).
   New Jersey, New York and Pennsylvania use the same fact name,
   `taxable_exempt_interest`.
3. **`state_total_tax` is after the Limited Income Credit** (review decision,
   2026-12-16). It reports what the family owes after the nonrefundable credits
   the inputs determine. Without the credit, a single filer at $8,001 would owe
   $149 against $0 at $8,000. The credit follows the Form 1 line 29 worksheet
   (2024 instructions printed pp.13-14, 2025 pp.14-15): Single up to $14,000;
   head of household up to $25,200 and joint up to $28,700, each plus $1,750
   per dependent; married filing separately is not eligible.
4. **Medical expenses inside an itemized aggregate** are a documented gap
   (2026-12-16, tenforty-xune).
5. **Joint line 11 uses the one-earner convention** without the per-spouse
   split and reports it (accepted 2026-12-16; see above).
6. **Widow(er) is refused** (2026-12-16). Massachusetts has no such status,
   and OTS refuses it too.
7. **Other income, state wages, rent and charity** (review decision,
   2026-12-16). `taxable_other_income` is required, as in New Jersey, New York
   and Pennsylvania, because a guess between taxable and exempt other income
   moves tax either way. `state_wages`, `rent_paid` and
   `charitable_deduction` are optional with reported defaults, as New Jersey
   reports its property tax deduction: most filers have none, and the default
   never lowers tax below what the form gives.
8. **Interest on U.S. obligations is taxed and reported** (review decision,
   2026-12-17) until an input separates it (tenforty-s48h.91).

Evidence: [tax table, worksheet and state fact derivations](../validation/derivations/ma-2024-2025-worksheets.md),
[No Tax Status rules](../validation/state-fixtures/MA-2024-2025-NTS.md).
