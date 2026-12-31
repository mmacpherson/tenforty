# Georgia resident estimate for 2025

Georgia remains outside the validated set. To try the full-year resident calculation, pass `state="GA", year=2025, backend="graph", allow_unvalidated=True`. Use `tenforty.state_facts.available("GA", 2025)` to inspect the inputs and `tenforty.state_facts.GA(...)` for the answers. The estimate reports Form 500 lines 10, 15c and 23. It covers ordinary residents with the adjustments and credits described here.

## Age and income

[IT-511](https://dor.georgia.gov/document/document/2025-it-511-individual-income-tax-booklet/download), pages 21, 24 and 48, gives each eligible adult a retirement exclusion. Up to $5,000 of that person's earnings can qualify. On earned income alone, the estimate treats an adult without an eligibility answer as under 62 and without permanent disability. The tax effect per adult is at most $259.50 at 5.19% before rounding. When this matters, look for `ga.retirement.filer_earned` or `ga.retirement.spouse_earned` in `result.assumptions`.

- A true federal `filer_65_or_older` gives the $65,000 tier. For someone turning 65 on January 1, 2026, pass `filer_turns_65_january_1=True` to identify that birthday. Georgia counts age on the preceding day. For someone turning 62 that day, use `filer_turns_62_january_1=True`.
- For the $35,000 tier, give `filer_62_or_older=True` or, under 62, `filer_disabled=True` for permanent and total disability preventing any gainful work throughout the year. Under 62, earnings alongside disability trigger a record. The estimate applies the exclusion (DIS_WAGES_EXCLUDED). Set `disabled_wages_gainful=True` to treat those earnings as gainful work and deny that person the exclusion (DIS_WAGES_NOT_EXCLUDED). Supply the corresponding `spouse_` fields on joint returns.
- Pensions, IRA distributions, bank interest, dividends, gains and rent can use the larger exclusion. Give the age tier and, under 62, the disability answer. Supply direct federal interest in `treasury_interest`, and the Georgia-taxable part of federally exempt interest in `taxable_exempt_interest`. Taxable Social Security is subtracted separately.
- On joint returns assign earnings and eligible nonwage income with `filer_earned_income` and `filer_investment_income` when allocation affects the exclusion. Split jointly held items equally. Unused exclusion stays with its owner.

## Deductions and credit

Form 500 lines 11–12 follow federal itemizing. Separate standard filers must state `spouse_itemizes`. On itemized returns with taxes, `georgia_or_sales_only=True` states the income tax is Georgia's or the sales tax election applies, with no other adjustments. The estimate excludes other states' income tax adjustments and investment interest adjustments.

The estimate applies the $10,000 Georgia tax cap ($5,000 separate), rounds line 16 half dollars up and claims the maximum itemizer credit limited to tax ($300 per taxpayer). For the alternate readings supply `use_federal_salt=True`, `drop_half_dollar=True` or `one_itemizer_credit=True` for one joint credit. The [evidence page](../validation/state-fixtures/ga-2025.md) describes the comparisons. Other special credits remain outside this estimate. Do not use it for part-year or nonresident returns.

## Low-income credit

Under IT-511 pages 17 and 35, when federal AGI is below $20,000 an omitted claim leaves line 17 out and records `ga.low_income_credit.not_claimed` if tax remains. Set `low_income_credit=True` for a claim by December 31, 2026 by an eligible resident who is neither incarcerated nor claimable as someone else's dependent. With dependents, give `low_credit_children`, the number of natural or legally adopted dependent children. Exclude dependent parents. Separate claimants also supply `low_credit_joint_limit`, the credit available under the joint-return limit. Use `False` to decline the claim explicitly.

## Reading the result

- `ga.retirement.day_before` follows general Georgia law for a January 1 birthday. O.C.G.A. § 48-7-27 uses age during any part of the year. See *Thomas v. Couch*, 171 Ga. 602, 606 and *In re A.P.S.*, 304 Ga. App. 513. We found no tax ruling. To compare the birthday reading (`ga.retirement.anniversary`), use `use_anniversary=True` with the applicable January 1 flag for either age. On joint returns use `spouse_turns_62_january_1`, `spouse_turns_65_january_1`, `spouse_62_or_older` and `spouse_disabled` for the second adult.
- `ga.retirement.disabled_excluded` accepts the disability claim despite earnings. `ga.retirement.disabled_gainful` treats the earnings as gainful work.
- `ga.schedule_a.salt` reports the line 12b tax limit and `ga.itemizer_credit_claimed_in_full` the line 19 claim up to the tax limit.
- `ga.tax.half_dollar` identifies an exact half dollar on line 16.
