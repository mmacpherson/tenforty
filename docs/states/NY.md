# New York (Form IT-201, 2024 and 2025)

Graph computes New York Form IT-201 for full-year residents in 2024 and 2025,
and the default, `backend="auto"`, sends these returns to graph. OTS computes earlier years.

## Quick start

For full-year New York State residents outside NYC and Yonkers who are not
claimed as dependents (see [Known gaps](#known-gaps)). `state_total_tax` is
IT-201 line 46 (state tax only; no NYC or Yonkers local tax).

```python
from tenforty import evaluate_return

result = evaluate_return(
    year=2025,
    state="NY",
    filing_status="Single",
    w2_income=50_000,
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

For low-income Married Filing Separately returns (combined spousal federal AGI
of $32,000 or less), pass `state_facts.NY(spouse_federal_agi=..., spouse_dependents=...)`
for the household credit; see [Facts](#facts).

## What each result means

| Result field | IT-201 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 33, New York AGI | not a tax |
| `state_taxable_income` | Line 37, New York taxable income | not a tax |
| `state_tax_bracket` | The rate-schedule bracket that holds line 38 | not a tax. It is the schedule's rate, not the marginal rate inside a worksheet phase-in, which can be higher |
| `state_total_tax` | Line 46, New York State tax | After the household credit (line 40). Before refundable credits (lines 63-69). New York City and Yonkers taxes are not included |

Line 39 is the published tax table when taxable income is under $65,000 and
New York AGI is $107,650 or less; the rate schedule for the rest of that AGI
range; and tax computation worksheets 1-16 above $107,650 of New York AGI.
Line 36 is $1,000 for each of `num_dependents`. Every line is in whole
dollars, rounded half up, as the form requires.

## Earned income credit

`state_total_tax` stops before the refundable earned income credit on New York IT-201
line 65 ([2024](https://www.tax.ny.gov/pdf/2024/inc/it201_2024_fill_in.pdf) and [2025](https://www.tax.ny.gov/pdf/2025/inc/it201_2025_fill_in.pdf)).
Form IT-215 reduces the tentative credit by the smaller of the household credit and tax after the Worksheet B offsets. The notice is silent if that leaves zero. The separate noncustodial parent credit on line 66 is outside this screen.

The graph reports `ny.earned_income_credit.not_included`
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

IT-201 line 27 subtracts the taxable Social Security benefits on Form 1040
line 6b, so `social_security_benefits` is applied. The pension and annuity
exclusion (line 29) is not applied to `taxable_ira_distributions` or
`taxable_pensions`; those and `unemployment_compensation` reach New York
income as federally taxed and record `state.retirement_income.not_applied`.
The estimate is too high when either exclusion reduces your tax. IT-201
line 26 exempts qualifying New York State, New York local government and
federal government pensions in full. Line 29 excludes up to $20,000 per
person of other qualifying pension and annuity income, including eligible
IRA distributions, received at or after age 59½. Check the
[2024 IT-201 instructions](https://www.tax.ny.gov/forms/html-instructions/2024/it/it201i-2024.htm)
or [2025 IT-201 instructions](https://www.tax.ny.gov/forms/html-instructions/2025/it/it201i-2025.htm)
for qualifying plans and beneficiary rules.

## Facts

Each is a field of `state_facts.NY(...)`.

| Fact | When | Why |
|---|---|---|
| `taxable_exempt_interest` | `tax_exempt_interest` is nonzero | Line 20 adds interest on other states' bonds, not on New York bonds. The federal amount does not say which bonds paid it. Give the other-state part; 0 is allowed, and it cannot exceed `tax_exempt_interest`. |
| `taxable_other_income` | `schedule_1_income` is nonzero | Federal AGI includes all of it, but New York subtracts some kinds: taxable Social Security (line 27), state income tax refunds (line 25) and the IT-225 subtractions (line 31). The federal amount does not say which. Give the New York-taxable part; 0 is allowed, and it cannot exceed a positive `schedule_1_income` (pass 0 when it is negative). The exempt rest is subtracted on line 31; every subtraction line gives the same New York AGI and tax, and the household credit still uses federal AGI. |
| `itemized_deductions` | Federal itemized expenses are present, under either federal election | Form IT-196 line 49, the New York itemized deduction. New York chooses between it and its standard deduction on its own. Recompute it whenever federal AGI changes, since IT-196 limits depend on AGI. |
| `spouse_federal_agi`, `spouse_dependents` | Optional, married filing separately only; both or neither | The household credit (Table 3) uses both spouses' federal AGI and dependents. The spouse's AGI may be zero or negative. |
| `spouse_claims_itemized_deductions` | Optional, married filing separately only | IT-201 instructions, line 34: separate filers "both ... must take the standard deduction unless both of you choose to itemize deductions on your New York returns." True makes this return itemize (`itemized_deductions`, 0 when absent) even below the standard deduction; False makes it take the standard deduction. Absent, the larger is taken and `ny.itemized_deductions.separate_spouse_consistent` is reported. It is the spouse's New York election, not the federal one. |
| `public_employee_414h_contributions` | Optional | Line 21 adds 414(h) retirement contributions from a New York public employee's Form W-2. |

## Assumptions reported

- `ny.itemized_deductions.zero_assumed` (graph, married filing separately).
  When the spouse itemizes on a separate New York return
  (`spouse_claims_itemized_deductions=True`), the standard deduction is
  unavailable. If you omit your own itemized amount, the estimate uses zero
  on Form IT-201 line 34. Pass
  `state_facts.NY(spouse_claims_itemized_deductions=True, itemized_deductions=...)`
  with your amount. An explicit zero clears the record.

- `ny.itemized_deductions.separate_spouse_consistent` (graph): on a married
  filing separately return without `spouse_claims_itemized_deductions`, the
  larger of the prepared itemized amount and the standard deduction is taken,
  assuming the spouse made the same choice (IT-201 instructions, line 34). Reported on every such
  return, even with nothing itemized, because the spouse's election binds this
  one: if the spouse itemizes, this return must itemize even below the
  standard deduction ($8,000 too much deducted at most); if the spouse takes
  the standard deduction, so must this return. Pass
  `state_facts.NY(spouse_claims_itemized_deductions=...)` to compute the
  actual case; either value ends the record.
- `ny.it201.city_resident_tax_not_included`, on every New York return, both
  backends: `state_total_tax` leaves out New York City resident tax (about
  3.1% to 3.9% of taxable income) and the Yonkers surcharge (16.75% of the
  State tax). Tracked in tenforty-s48h.96.
- `ny.it201.line_21.no_414h_contributions`, on a return with wages that does
  not supply the 414(h) fact: line 21 is 0. Each $1,000 of 414(h)
  contributions adds $40 to $109 of tax. OTS reports it too, and cannot take
  the amount.
- `state.tax_exempt_interest.not_added`, on an OTS New York return with
  nonzero `tax_exempt_interest`: OTS adds none of it on line 20. Graph adds
  the `taxable_exempt_interest` part and does not report this.
- `ny.it201.line_28.us_obligation_interest_taxed`, on a graph return with
  positive `taxable_interest` or `ordinary_dividends` and positive line 46
  tax: line 28 subtracts interest on U.S. government bonds and other U.S.
  obligations, and the qualifying part of dividends from a fund that invests
  in them and meets the 50% asset requirement each quarter (IT-201
  instructions, Line 28, p. 9 for 2025). No input separates that income, so
  none is subtracted and tax is too high by up to 10.9% of it
  (tenforty-s48h.91). OTS does not report it.
- `ny.household_credit.separate_spouse_not_supplied`, on a married filing
  separately return without the spouse facts: no household credit is
  claimed. The credit applies only when the spouses' combined federal AGI is
  $32,000 or less.
- `ny.ots.it201.line_34.separate_spouse_not_known` (OTS only, every married-filing-separately return): line 34 takes the larger of the IT-196 itemized deduction and the standard deduction (`NY_IT201`, every release),
  with no input for the spouse's choice. The form (IT-201 instructions, line 34) makes separate
  filers both itemize or both take the standard deduction, so where the
  spouse chose differently OTS's deduction is wrong, by up to the standard
  deduction. OTS cannot take the spouse's choice; on `backend="graph"`, pass
  `state_facts.NY(spouse_claims_itemized_deductions=...)` to compute it.

## Inputs refused

- A nonzero `tax_exempt_interest` without `taxable_exempt_interest`, or a
  `taxable_exempt_interest` above it.
- A nonzero `schedule_1_income` without `taxable_other_income`, or a
  `taxable_other_income` above a positive `schedule_1_income`.
- Federal itemized expenses without the IT-196 line 49 fact.
- One spouse fact without the other.
- A negative or non-finite amount for any fact.
- `dependent_exemptions` and `state_adjustment` when nonzero. Line 36 counts
  dependents from `num_dependents`.
- On OTS, the returns OTS's tax computation worksheets cannot
  compute (tenforty-s48h.94, upstream report 9): 2021-2023 Single or
  Married/Sep with New York AGI over $5,008,000 (taxable income over
  $5,000,000, where OTS used to end the Python process, or AGI over
  $25,000,000, where it gave a tenth of the tax), and the three 2021 ranges in
  the table below. The refusal finds AGI by running the federal return first;
  with cents in the inputs or self-employment income it widens by OTS's
  per-line rounding, at most a few dollars.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| Taxable income of $65,000 or more, AGI $107,650 or less | Tax table rows | Rate schedule | IT-201-I sends these to the schedule (upstream report 8) |
| Single and separate, AGI over $25M | Refused, `UnsupportedInputError` (OTS's worksheet 11 uses 1.09%: $30M of wages gave 326,912.80 against 3,269,128) | 10.9% | [Upstream report 9](../upstream-ots-reports.md); tenforty-s48h.94 |
| Single and separate, taxable income over $5M, AGI $25M or less | Refused, `UnsupportedInputError` (OTS's NY program used to end the Python process) | Computed | Upstream report 9; tenforty-s48h.94. Line 33 over $5,008,000 for wage returns |
| 2021 only: joint AGI over $2,205,352 and under $5,049,998; head-of-household taxable income over $1,616,450; single AGI $1,127,500 to $1,127,547 | Refused: OTS's 2021 worksheets 4, 5, 14-16 and 9 depart from IT-201-I | No 2021 graph | Upstream report 9; no backend computes these 2021 returns |
| Household credit when federal AGI is exactly a row ceiling ($5,000, $6,000, $7,000, $20,000, $22,000, $25,000, $28,000, $32,000) | The next row's credit, every OTS year 2018-2025. The difference is that row step, which depends on the table and household size (Single at $20,000: $40 against $45, so 2024-2025 Single with $20,000 of wages owes $461 against $456; joint household of three at $32,000: nothing against $30). The tax difference is at most the credit step and is zero when both credits cover the remaining tax. Separate from the Table 3 amounts and the dependents rows below | The published row | Tables read "over ... but not over" (IT-201-I p. 12). [Upstream report 28](../upstream-ots-reports.md); finding NY-OTS-HOUSEHOLD-CREDIT-BOUNDARY; tenforty-32q9 |
| Separate household credit amounts (table 3) | Column 1 plus $8, $5 or $3 a person, with $37.50 and $32.50 in the $5,000-$7,000 rows: more than the printed cell in 32 of the 48 cells a separate household reaches (columns 2-7) and in every over-7 cell outside the $20,000-$25,000 rows, by an amount that depends on the cell, tabulated in report 29 (three people up to $5,000: $61 against $60; five people at $13,000: $62 against $60, so 2024-2025 line 46 is $139 against $141). Same in every OTS year 2018-2025; the $20,000-$25,000 rows agree. NY tax is lower by the cell's difference, and unchanged when both credits cover the remaining tax. On `backend="ots"` our map passes no household count (row below), so OTS's typed result is not a table 3 cell at all | The printed whole-dollar cell | Table 3 and notes 3 and 5 (IT-201-I pp. 12-13). [Upstream report 29](../upstream-ots-reports.md); finding NY-OTS-HOUSEHOLD-CREDIT-TABLE-3; tenforty-nbxb |
| Separate household credit income | The filer's own federal AGI | Both spouses' federal AGI and dependents, from `spouse_federal_agi` and `spouse_dependents` | Note 4; OTS has no input for the spouse's AGI |
| Line 39 | Cents | Whole dollars | IT-201-I p. 2 |
| Line 36 and household size | Dependents not passed | From `num_dependents` | Our OTS map passes neither |
| `tax_exempt_interest` | Ignored, reported as `state.tax_exempt_interest.not_added` | Read with the required fact | Line 20 |
| `schedule_1_income` | Taxed in full | Exempt part subtracted, with the required fact | Lines 25, 27 and 31 |

Two exemptions can also change which tax worksheet applies. For a 2025
married separate filer with $223,793 of New York AGI and the $8,000 standard
deduction, see [IT-201-I, pp. 33 and 36](https://www.tax.ny.gov/pdf/2025/inc/it201i_2025.pdf#page=36).

- Without dependents, $215,793 on line 38 exceeds $215,400. Worksheet 8
  gives $12,383 of schedule tax ($12,356 plus 6.85% of $393), a $568 base
  and $307 more ($1,831 times 0.1679, the rounded ratio of $8,393 to
  $50,000). Line 39 is $13,258.
- With two dependents, line 36 takes off $2,000. Worksheet 7 gives 6% of
  $213,793 at this AGI, or $12,828. That is $430 less than the OTS mapping
  produces without the dependents.

## Outside the state total in 2024 and 2025

The result flags the refundable Empire State child credit when dependents
and income leave room for it. Check IT-201 line 63 and the qualifying child
and income rules in [2024 IT-213-I](https://www.tax.ny.gov/forms/html-instructions/2024/it/it213i-2024.htm)
and [2025 IT-213-I](https://www.tax.ny.gov/forms/html-instructions/2025/it/it213i-2025.htm).
The estimate does not know each child's age.

## Known gaps

- **Filer someone can claim as a dependent**: the state's own rule for
  such a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records `state.claimable_dependent.provision_not_researched`.
- **New York City and Yonkers tax** (lines 47-58), above. tenforty-s48h.96.
- **Pension exclusion and government pensions** (lines 26 and 29).
  See [Retirement income](#retirement-income) above.
- **U.S. Treasury interest** (line 28). `taxable_interest` is taxed whole;
  New York exempts interest on U.S. obligations, so tax is too high by the
  marginal rate (4% to 10.9%) on it; reported on graph as
  `ny.it201.line_28.us_obligation_interest_taxed`. tenforty-s48h.91.
- **Capital loss carryovers.** There is no carryover input, federal or New
  York. A carryover left out of the gain totals can overstate both; net it
  into `short_term_capital_gains` or `long_term_capital_gains`.
- **Credit for tax paid to other states** (line 41) is 0. A commuter who works
  in another state can owe much less. tenforty-s48h.93.
- **Dependent filers.** Nobody is taken to be claimable as a dependent. A
  dependent filer's standard deduction is $3,100, not $8,000, and gets no
  household credit.
- **Blindness.** New York has no blindness deduction or exemption: the
  line 34 standard deduction table is by filing status only (IT-201
  instructions 2018-2025). `filer_blind` and `spouse_blind` do not change New
  York tax, which starts from federal AGI, and record nothing.
- **Separate filers' deduction.** Separate filers both take the standard
  deduction unless both itemize (IT-201 instructions, line 34). Computed from
  `spouse_claims_itemized_deductions` when given; reported when absent.

## Decisions

All are review decisions, 2026-12-16.

1. **The published tax table decides each row.** The joint and qualifying
   surviving spouse 5.25% bracket follows the printed rows, priced from
   $976.25, where the schedule prints $976: 22 joint rows from $23,600 to
   $27,900 are $1 higher than the schedule gives. Returns priced from the
   rate schedule keep its printed bases. Source: NYS tax table pages and
   IT-201-I rate schedule; [derivation](../validation/derivations/ny-tax-table-2024-2025.md).
2. **Only the amount carried to line 39 is rounded.** The worksheets' one
   stated rule rounds the phase-in ratio to four places; IT-201-I p. 2 asks
   for whole dollars on what is submitted. Rounding every worksheet line is a
   permitted alternative and changes some returns by $1.
3. **New York itemizing takes the IT-196 amount** rather than building one
   from federal figures, because New York adjusts the federal deductions and
   chooses independently of the federal election (IT-201-I line 34).
4. **Married filing separately computes**, with the household credit from
   the spouse facts or not claimed and reported (IT-201-I p. 13, notes 2, 4
   and 5).
5. **Tax-exempt interest needs the other-state part** (IT-201-I p. 7). The
   name and the refusal match Massachusetts.
6. **Schedule 1 other income needs the New York-taxable part**, and the
   exempt rest goes on line 31 whatever its kind, since every subtraction
   line gives the same New York AGI (IT-201-I lines 25, 27 and 31; the
   household credit uses federal AGI, note 1). The name, condition and
   refusal match Pennsylvania.
7. **414(h) contributions are optional and reported when absent**, because
   most wage earners have none but the federal return cannot show them
   (IT-201-I p. 8).
8. **City tax is reported, not computed** until a residence fact exists.
9. **Married filing separately computes the spouse's election from an
   optional fact, reported when absent** (review decision, 2026-12-19,
   tenforty-s48h.131; IT-201 instructions, line 34). The fact is the spouse's state election,
   separate from the federal `standard_or_itemized`, because the state
   chooses its deduction on its own. It is optional rather than required so
   that no separate return that computes today starts to refuse.

Evidence: [line 39 cases](../validation/derivations/ny-2024-2025-line39-worksheets.md),
[lines 20 and 21 cases](../validation/derivations/ny-2024-2025-facts.md),
[tax table](../validation/derivations/ny-tax-table-2024-2025.md),
[official fixtures](../validation/state-fixtures/NY-2024-2025.md).
