# New Jersey (NJ-1040, 2024 and 2025)

Graph computes the New Jersey NJ-1040 for full-year residents in 2024 and
2025, and `backend="auto"` sends these returns to graph. OTS computes 2023.

## What each result means

| Result field | NJ-1040 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 29, New Jersey gross income: lines 15 to 26 by category, a category with a net loss entering nothing | not a tax |
| `state_taxable_income` | Line 42: line 29 less exemptions and deductions (line 38) and the property tax deduction (line 41) | not a tax |
| `state_total_tax` | Line 54. With the public inputs this is line 43, the tax from the Tax Table (below $100,000) or the Tax Rate Schedules; no tax at gross income of $10,000 or less ($20,000 joint, head of household, widow(er)) | Before every credit: the credit for taxes paid to other jurisdictions (line 44), lines 46 to 48, and the property tax credit, earned income credit and child tax credit, which the form counts as payments (lines 56, 58, 65) |
| `state_tax_bracket` | The Tax Rate Schedule rate at line 42 | not a tax |

Rate-schedule tax is to the cent, half a cent up; whole-dollar rounding is
optional (NJ-1040 instructions p. 4; decision 8). `num_dependents` gives $1,500 each (lines 10 and 11);
`filer_65_or_older` and, on a joint return, `spouse_65_or_older` give $1,000
each (line 7). `dependent_exemptions` is the line 13 total, used when it is
higher than what the inputs establish, for the blind, disabled, veteran or
student exemptions.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.NJ(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | New Jersey taxes interest from other states' bonds (line 16a), not from New Jersey's or federal bonds (line 16b). The federal amount does not say which paid it. Give the other-state part; 0 is allowed, and it cannot exceed `tax_exempt_interest`. |
| `state_facts.NJ(taxable_other_income=...)` | `schedule_1_income` is nonzero | Some federal other income is not New Jersey income (unemployment compensation from the state), and the aggregate does not say how much. Give the New Jersey-taxable part; 0 is allowed, and it cannot exceed a positive `schedule_1_income`. It is added to line 26. |
| `state_facts.NJ(property_tax_deduction=..., medical_expense_deduction=...)` | Any federal itemized expense is present (`state_and_local_taxes`, `itemized_deductions` or `federal_itemized`), under any federal election | New Jersey has no itemized deduction. Its own deductions are line 41 (Worksheet H) and line 31 (Worksheet F), which the federal amounts cannot give. 0 is allowed. |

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
- Lines 20a (pensions), 21, 22, 24, 25, 26 (prepared amounts), 28c
  (retirement exclusions), 32 to 37, 44, 49 and 51 to 65 are raw graph inputs
  only.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| Tax Table at a row's lower edge | Prices the row below, $1 to $4 low | The row "at least / but less than" | Upstream report 22 (NJ-OTS-TABLE-ROW-EDGE) |
| Gross income exactly at the filing threshold | Taxed | No tax | Upstream report 10 (NJ-OTS-THRESHOLD-BOUNDARY) |
| `state_tax_bracket`, joint, $500,000 to $1,000,000 | 10.75% | 8.97% | Upstream report 16 (NJ-OTS-MFJ-897); tax is unaffected |
| `tax_exempt_interest`, `schedule_1_income` | Not read: line 16a and line 26 get nothing | Read with the required facts | OTS has no New Jersey line for them |
| Box 16 wages, line 41, line 31 | Not accepted | `state_wages`, `property_tax_deduction`, `medical_expense_deduction` | Graph-only state facts |
| `dependent_exemptions` | Refused | Line 13 total | OTS takes no exemption total |

The tests: `tests/ots_nj_gains_business_test.py` and
`tests/ots_nj_exemptions_rental_test.py` (report 22),
`tests/parity/backend_parity_test.py` (report 10).

## Known gaps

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
- **Pensions and the retirement exclusions** (lines 20a and 28) are raw graph
  inputs only.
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

Evidence: docs/validation/derivations/nj-gains-business-2023-2025.md,
nj-exemptions-rental-2024-2025.md and nj-facts-2024-2025.md.
