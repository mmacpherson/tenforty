# Ohio (IT 1040, 2024 and 2025)

Graph computes the Ohio IT 1040, with the Schedule of Business Income and part
of the Schedule of Credits, for full-year residents in 2024 and 2025, and
`backend="auto"` sends these returns to graph. OTS computes earlier years.

## What each result means

| Result field | IT 1040 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 3, Ohio AGI: federal AGI less the Business Income Deduction (Schedule of Adjustments line 13) | not a tax |
| `state_taxable_income` | Line 5, the Ohio income tax base: line 3 less the line 4 exemptions | not a tax |
| `state_tax_bracket` | The rate-schedule bracket of line 7, taxable nonbusiness income | not a tax |
| `state_total_tax` | Line 10: line 8c (the bracket tax on line 7 plus 3% of line 6, taxable business income) less line 9 credits | After the $20 exemption credit, the $50 senior citizen credit and the joint filing credit. Before every other Schedule of Credits line, interest penalty (line 11), use tax (line 12), withholding and payments, none of which is a public input |

Every entry is in whole dollars. `num_dependents` counts every dependent
claimed on the federal return. `self_employment_income` is Schedule C profit
or loss: up to $250,000 of business income ($125,000 married filing
separately) is deducted, and the rest is taxed at 3%. Modified AGI, which sets
the exemption amount and the credit limits, adds the deduction back.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.OH(spouses_both_have_qualifying_income=...)` | Every Married/Joint return | The joint filing credit needs each spouse to have at least $500 of qualifying income: income in Ohio AGI other than interest, dividends, capital gains, rents and royalties. Wages count. The inputs hold household totals, so they cannot say whether both spouses have it. True or False; there is no default. |
| `state_facts.OH(other_business_income=...)` | `rental_income` is nonzero | Rent is Ohio business income only when renting is a trade or business (a managed rental is; renting out your home for two weeks is not). Give your business income other than Schedule C that is in federal AGI, signed: business rent, K-1 business income, business gains (Schedule of Business Income lines 1 and 3 to 9). 0 is allowed. |

`spouses_both_have_qualifying_income` has no default: it is required on every
Married/Joint return.

`other_business_income` may also be given without rental income, for example
for K-1 business income inside `schedule_1_income`. It is 0 when absent.

## Assumptions reported

- `oh.it_1040.other_business_income` (graph): when `schedule_1_income` is
  nonzero and `other_business_income` is absent, none of it is treated as Ohio
  business income, so it gets no Business Income Deduction. Pass the business
  part as `other_business_income` to change that.

## Inputs refused or not read

- Refused when nonzero: `dependent_exemptions` (use `num_dependents`) and
  `state_adjustment`.
- `rental_income` is refused without `other_business_income`.
- Not read for Ohio beyond federal AGI: `tax_exempt_interest`, itemized
  deductions, `state_and_local_taxes`, the federal tips, overtime and
  vehicle-loan deductions, and the QBI inputs.
- Schedule of Adjustments additions and deductions (lines 2a and 2b), other
  Schedule of Credits lines (retirement income, lump sum, child care, earned
  income and the rest), use tax, school district tax and payments are raw
  graph inputs only.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| Business Income Deduction | None: Schedule C profit taxed as nonbusiness income | Deducted up to the limit; the rest taxed at 3% | Schedule of Business Income; IT 1040 lines 6 and 8b (booklet pp. 26-27) |
| Joint filing credit | Not taken | Computed from the required fact | Schedule of Credits line 12; R.C. 5747.05(E) |
| Senior citizen credit | Not taken | $50 from the age-65 flags | Schedule of Credits line 4; R.C. 5747.055(F) |
| Amounts | Cents | Whole dollars | The form's entries are whole dollars |
| State facts | Not accepted | Both facts above | Graph-only state facts |

## Known gaps

- **Self-employment tax on joint returns.** A joint return does not say whose
  wages `w2_income` is, so Schedule SE line 8a stays 0 and half the SE tax can
  be too high, which lowers federal and Ohio AGI. Tracked in tenforty-bga3.
- **Out-of-state municipal interest.** Ohio adds back interest from other
  states' bonds (Schedule of Adjustments line 1). `tax_exempt_interest` is not
  added, so such a return is taxed too little. Tracked in tenforty-s48h.89.
- **U.S. Treasury interest.** Ohio deducts interest on U.S. obligations
  (Schedule of Adjustments line 10). `taxable_interest` is not split, so a
  return with Treasury interest is taxed too much. Tracked in tenforty-s48h.91.
- A filer who can be claimed as someone else's dependent gets the full
  exemption; that case is not modelled.

## Decisions

1. **The joint-credit fact is required, with no default** (Mike, 2026-11-04).
   The inputs cannot show the spouses' split, and guessing either way changes
   tax materially on common returns. R.C. 5747.05(E); Schedule of Credits
   line 12 (2024 booklet pp. 29-30, 2025 p. 29).
2. **Ohio is in auto graph scope** (review decision, 2026-11-08). Auto
   therefore needs the joint-credit fact on Married/Joint returns; OTS
   computes no joint filing credit or Business Income Deduction.
3. **Nonzero rental income requires `other_business_income`, and an explicit
   0 is accepted** (the maintainer, 2026-12-16). Only the owner knows whether
   renting is a business. R.C. 5747.01(B); IT 1040 booklet p. 11 and Schedule
   of Business Income.
4. **Schedule 1 income is nonbusiness unless stated, reported** (review
   decision, 2026-12-16). It may hold K-1 business income the inputs cannot
   separate; the assumption above says so. Schedule of Business Income lines
   4 to 9.
5. **`state_taxable_income` is line 5, the income tax base** (review decision,
   2026-12-16). Line 7, nonbusiness income, leaves out taxable business
   income, which is taxed too (IT 1040 lines 5 to 8c).
6. **The joint-credit fact decides the credit directly** (review decision,
   2026-12-16). It used to be written into two raw income nodes as $500 each;
   the form now declares it as a Boolean input, and raw callers set
   `oh_it1040_SpousesBothQualify`.

Evidence: [official fixtures](../validation/state-fixtures/OH-2024-2025.md),
[age-65 credit](../validation/derivations/oh-2024-2025-age-65.md),
[business income](../validation/derivations/oh-2024-2025-business-income.md),
[joint filing credit](../validation/derivations/oh-joint-filing-credit-2024-2025.md).
