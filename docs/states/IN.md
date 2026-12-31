# Indiana (Form IT-40, 2024 and 2025)

Graph computes Indiana Form IT-40 for full-year residents in 2024 and 2025,
and the default, `backend="auto"`, sends these returns to graph. OTS has no Indiana return
in any year. The facts model is `tenforty.state_facts.IN`.

See the [2025 checklist](../guides/indiana-2025.md) or [2024 checklist](../guides/indiana-2024.md) before gathering figures.

## Social Security benefits

For `social_security_benefits`, the graph subtracts the amount included in
federal adjusted gross income (Form 1040 line 6b) on Schedule 2 line 5.
See the [2024 instructions](https://forms.in.gov/Download.aspx?id=16353)
and [2025 instructions](https://forms.in.gov/Download.aspx?id=16933).

## Quick start

For full-year Indiana residents. Every Indiana return requires `county_code`
(1–92 for your January 1 county of residence, or `0` if outside Indiana that
day); `state_total_tax` is IT-40 line 8 (state) plus line 9 (county, Schedule
CT-40).

```python
from tenforty import evaluate_return, state_facts

result = evaluate_return(
    year=2025,
    state="IN",
    filing_status="Single",
    w2_income=60_000,
    state_facts=state_facts.IN(county_code=49),  # Marion County
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

If you rented and owned an Indiana principal residence in the same year, pass
both `rent_paid` and `property_tax_paid`—supplying either one clears the
housing-deduction assumption. With `num_dependents > 0`, also pass the
additional-exemption child counts; see [Required facts](#required-facts).

## What each result means

| Result field | Form IT-40 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 7, Indiana adjusted gross income. The estimate reports zero for both income fields when exemptions exceed line 5, even though the signed difference is negative. | not a tax |
| `state_taxable_income` | Line 7 as well: the state and county rates apply to it, and Indiana has no other taxable-income line | not a tax |
| `state_total_tax` | Line 8 (state tax) plus line 9 (county tax, Schedule CT-40) | No credit reduces it. Indiana's nonrefundable credits are the Schedule 6 offset credits (line 13), none of which the inputs determine; the Schedule 5 credits (line 12) are refundable and are payments, not subtracted |

Line 8 is line 7 times 3.05% (2024) or 3% (2025). Line 9 is line 7 times the
rate of the county where the filer lived on January 1, from the chart on the
back of Schedule CT-40 (0.5% in Porter County to 3% in Randolph County), and
needs `state_facts.IN(county_code=...)`, which every Indiana return must pass.
Every amount is whole dollars, 50 cents up, as the
booklet requires. Line 10 (other taxes, Schedule 4: use tax, household
employment taxes, credit recapture) is not an input.

Line 4 (Schedule 2) holds the renter's and homeowner's deductions from the
facts below, the part of `schedule_1_income` that is not
`taxable_other_income`, and nothing else. Line 2 (Schedule 1) holds only the
`taxable_exempt_interest` add-back. Line 6 (Schedule 3) is computed from
filing status, `filer_65_or_older`, `spouse_65_or_older` (joint returns only),
`num_dependents` and the two child counts below; or it is
`dependent_exemptions`, the whole Schedule 3 line 7 total.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.IN(county_code=...)` | Every return | County tax (IT-40 line 9, Schedule CT-40) is part of `state_total_tax` and nearly every resident owes it, 0.5% to 3% of line 7. Pass the code, 1 to 92, of the county where the primary filer lived on January 1 ([list below](#county-codes)); 0 is valid and means the filer lived outside Indiana that day (code 00), so line 9 is 0. Codes 94-99 (states, for the county where you worked) and anything over 92 are refused. A spouse who lived in a different county is not supported (see Gaps). |
| `state_facts.IN(taxable_other_income=...)` | `schedule_1_income` is nonzero | Indiana deducts the state tax refund (Schedule 2 line 3), taxable Social Security and railroad retirement benefits (lines 5-6) and the nontaxable part of unemployment compensation (line 10). Give the part Indiana taxes; 0 is valid; it cannot be negative or exceed a positive `schedule_1_income`. |
| `state_facts.IN(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Indiana adds back interest on other states' and their localities' obligations acquired after 2011 (Schedule 1 line 3). Give that part; 0 is valid; it cannot exceed `tax_exempt_interest`. |
| `state_facts.IN(additional_exemption_children=..., first_time_additional_exemption_children=...)` | `num_dependents` is nonzero | Schedule 3 line 3 gives $1,500 for each dependent child who qualifies (Schedule IN-DEP Box E), doubled in the first year it is claimed (Box F). The federal dependent count does not say which dependents qualify. 0 is valid. |

A missing one raises `UnsupportedInputError` naming the field, why it is
needed, and that 0 is valid.

## Optional facts

- `rent_paid`: rent on an Indiana principal residence subject to Indiana
  property tax. Schedule 2 line 1 deducts the lesser of it and $3,000 ($1,500
  married filing separately).
- `property_tax_paid`: Indiana property tax paid on the principal residence,
  less any part deducted on federal Schedule C, E or F. Schedule 2 line 2
  deducts the lesser of it and $2,500 ($1,250 married filing separately).
  Leave it out when claiming the Lake County residential income tax credit,
  which bars the deduction.

Absent both `rent_paid` and `property_tax_paid`, neither deduction is taken,
reported as `in.schedule_2.lines_1_2.housing_deductions_not_claimed`. Either
one, 0 included, ends that record—so a filer who both rented and owned in the
same year must pass both facts to avoid silently omitting the other deduction.

## Assumptions reported

Each appears in `result.assumptions` only where it can change the result, on
scalar and batch evaluations alike.

- `in.schedule_2.lines_1_2.housing_deductions_not_claimed`: neither housing
  fact is given. A renter or homeowner pays up to about $90 more state tax,
  plus county tax at up to 3% of the same deduction.
- `in.schedule_2.line_4.us_obligation_interest_taxed`: Schedule 2 line 4,
  interest on U.S. government obligations (savings bonds, Treasury bills,
  notes and bonds), is taken as 0 on a return with `taxable_interest`; that
  interest is taxed at the state rate plus the county rate (see Gaps).
- `state.tax_exempt_interest.not_added` no longer appears on Indiana returns:
  `taxable_exempt_interest` is required instead.

## Inputs refused or not read

- A return without `county_code` is refused, and so is a code above 92.
- `dependent_exemptions` together with `num_dependents` is refused: the
  Schedule 3 total already counts the dependents.
- `additional_exemption_children` above `num_dependents`, or
  `first_time_additional_exemption_children` above
  `additional_exemption_children`, is refused.
- `spouse_65_or_older` is not read except on a joint return: Schedule 3 lines
  4 and 5 count the spouse only there.
- Not read for Indiana: `state_and_local_taxes`, itemized deductions and
  the federal deduction election. Indiana starts from federal AGI and has no
  itemized deduction, so they matter only through the federal return.

## Outside the state total in 2024 and 2025

The result flags the refundable Indiana earned income credit when the
federal credit is positive or a parent could still qualify. It is outside
the state and county tax total. See [2024 Schedule IN-EIC, section A](https://forms.in.gov/Download.aspx?id=16341)
and [2025 Schedule 5, line 6](https://forms.in.gov/Download.aspx?id=16939).

## Known gaps

- **Filer someone can claim as a dependent**: the state's own rule for
  such a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records `state.claimable_dependent.provision_not_researched`.
- Credit for tax paid to other states, Schedule 6 line 5
  (tenforty-s48h.93): not computed; for income taxed elsewhere, up to the
  Indiana state and county tax on it.
- U.S. government obligation interest, Schedule 2 line 4 (tenforty-s48h.91):
  taxed; overstates tax by 3.05% or 3% of it plus the county rate. Reported.
- A joint return whose spouses lived in different counties on January 1
  (Schedule CT-40 columns A and B): both are taxed at the filer's county
  rate. The error is the spouse's share of line 7 times the difference in the
  two rates, up to 2.5% of that share (tenforty-s48h.100).
- Perry County residents taxed by three Kentucky localities (CT-40 lines 5-6):
  the 1.4% offset is not taken (tenforty-s48h.101).
- Blind (Schedule 3 line 4) and adopted-child (line 6) exemptions: not
  applied; $1,000 or $1,500 to $3,000 of exemption, about $30 to $90 of state
  tax plus county tax. Pass the whole Schedule 3 total as
  `dependent_exemptions` to include them (tenforty-s48h.101). `filer_blind`,
  or `spouse_blind` on a joint return, records
  `in.it40.schedule_3_line_4.blind_exemption_not_applied`.
- Military pay (Schedule 2 line 7, the full active-duty pay in federal AGI),
  military retirement, civil service annuities and other Schedule 2 line 11
  deductions: no input; each overstates tax by the state plus county rate on
  the amount (tenforty-s48h.101).
- Refundable credits are not computed: the Indiana earned income credit (10%
  of the federal credit, Schedule 5 line 6), the unified tax credit for the
  elderly ($40 to $140, line 1 under $10,000, Schedule 5 line 5) and the Lake
  County residential income tax credit. None changes `state_total_tax`; each
  is money back to the filer (tenforty-s48h.101). The 2024 and 2025 Schedule CT-40 has no county
  credit for the elderly.
- Other Schedule 6 offset credits (local taxes paid outside Indiana, college
  credit, Indiana529 and others): no input.
- Line 10 other taxes (use tax, household employment taxes): no input.

## Differences from OTS

OTS has no Indiana return; `backend="ots"` refuses Indiana in every year and
names graph as the backend for 2024 and 2025.

## Upgrading

Every Indiana graph call now needs `state_facts.IN(county_code=...)`; without
it the call is refused with the message above. Before this release Indiana
results left county tax out: `state_total_tax` was line 8 alone. Pass the
county's code to get lines 8 plus 9, or `county_code=0` to keep the old
state-only figure for a filer who truly lived outside Indiana on January 1.
`marginal_rate`, `solve_for_income` and `evaluate_returns` take the fact the
same way (`state_facts=IN(county_code=...)`); the marginal rate then includes
the county rate (3% + 2.02% in Marion County for 2025). The browser
calculator does not collect a county code yet, so it now declines Indiana
returns and says the Python library computes them.

## County codes

The code is the row number on the "Indiana County Income Tax Rates and County
Codes" chart on the back of Schedule CT-40
([2024](https://forms.in.gov/Download.aspx?id=16337),
[2025](https://forms.in.gov/Download.aspx?id=16902)); the codes are the same
both years. Use the county where the primary filer lived on January 1.

| Code | County | 2024 rate | 2025 rate |
|---|---|---|---|
| 1 | Adams | 1.6% | 1.6% |
| 2 | Allen | 1.59% | 1.59% |
| 3 | Bartholomew | 1.75% | 1.75% |
| 4 | Benton | 1.79% | 1.79% |
| 5 | Blackford | 2.5% | 2.5% |
| 6 | Boone | 1.7% | 1.7% |
| 7 | Brown | 2.5234% | 2.5234% |
| 8 | Carroll | 2.2733% | 2.2733% |
| 9 | Cass | 2.95% | 2.95% |
| 10 | Clark | 2% | 2% |
| 11 | Clay | 2.35% | 2.35% |
| 12 | Clinton | 2.65% | 2.65% |
| 13 | Crawford | 1.65% | 1.65% |
| 14 | Daviess | 1.5% | 1.5% |
| 15 | Dearborn | 1.4% | 1.4% |
| 16 | Decatur | 2.4875% | 2.45% |
| 17 | DeKalb | 2.13% | 2.13% |
| 18 | Delaware | 1.5% | 1.5% |
| 19 | Dubois | 1.2% | 1.2% |
| 20 | Elkhart | 2% | 2% |
| 21 | Fayette | 2.6325% | 2.82% |
| 22 | Floyd | 1.39% | 1.89% |
| 23 | Fountain | 2.1% | 2.1% |
| 24 | Franklin | 1.7% | 1.7% |
| 25 | Fulton | 2.73% | 2.88% |
| 26 | Gibson | 0.9% | 1.3% |
| 27 | Grant | 2.55% | 2.55% |
| 28 | Greene | 2.15% | 2.15% |
| 29 | Hamilton | 1.1% | 1.1% |
| 30 | Hancock | 1.94% | 1.94% |
| 31 | Harrison | 1% | 1% |
| 32 | Hendricks | 1.7% | 1.7% |
| 33 | Henry | 1.855% | 2.02% |
| 34 | Howard | 1.95% | 1.95% |
| 35 | Huntington | 1.95% | 1.95% |
| 36 | Jackson | 2.1% | 2.1% |
| 37 | Jasper | 2.864% | 2.864% |
| 38 | Jay | 2.45% | 2.5% |
| 39 | Jefferson | 1.03% | 1.03% |
| 40 | Jennings | 2.5% | 2.5% |
| 41 | Johnson | 1.4% | 1.4% |
| 42 | Knox | 1.7% | 1.7% |
| 43 | Kosciusko | 1% | 1% |
| 44 | LaGrange | 1.65% | 1.65% |
| 45 | Lake | 1.5% | 1.5% |
| 46 | LaPorte | 1.45% | 1.45% |
| 47 | Lawrence | 1.75% | 1.75% |
| 48 | Madison | 2.25% | 2.25% |
| 49 | Marion | 2.02% | 2.02% |
| 50 | Marshall | 1.25% | 1.25% |
| 51 | Martin | 2.5% | 2.5% |
| 52 | Miami | 2.54% | 2.54% |
| 53 | Monroe | 2.035% | 2.14% |
| 54 | Montgomery | 2.65% | 2.65% |
| 55 | Morgan | 2.72% | 2.72% |
| 56 | Newton | 1% | 1% |
| 57 | Noble | 1.75% | 1.75% |
| 58 | Ohio | 2% | 2% |
| 59 | Orange | 1.75% | 1.75% |
| 60 | Owen | 2.5% | 2.5% |
| 61 | Parke | 2.65% | 2.65% |
| 62 | Perry | 1.4% | 1.4% |
| 63 | Pike | 1.2% | 1.2% |
| 64 | Porter | 0.5% | 0.5% |
| 65 | Posey | 1.45% | 1.45% |
| 66 | Pulaski | 2.85% | 2.85% |
| 67 | Putnam | 2.3% | 2.3% |
| 68 | Randolph | 3% | 3% |
| 69 | Ripley | 2.38% | 2.38% |
| 70 | Rush | 2.1% | 2.15% |
| 71 | St. joseph | 1.75% | 1.75% |
| 72 | Scott | 2.16% | 2.16% |
| 73 | Shelby | 1.6% | 1.6% |
| 74 | Spencer | 0.8% | 0.8% |
| 75 | Starke | 1.71% | 1.71% |
| 76 | Steuben | 1.99% | 1.99% |
| 77 | Sullivan | 1.7% | 1.7% |
| 78 | Switzerland | 1.25% | 1.45% |
| 79 | Tippecanoe | 1.28% | 1.28% |
| 80 | Tipton | 2.6% | 2.6% |
| 81 | Union | 2% | 2% |
| 82 | Vanderburgh | 1.25% | 1.25% |
| 83 | Vermillion | 1.5% | 1.5% |
| 84 | Vigo | 2% | 2% |
| 85 | Wabash | 2.9% | 2.9% |
| 86 | Warren | 2.12% | 2.12% |
| 87 | Warrick | 1% | 1% |
| 88 | Washington | 2% | 2% |
| 89 | Wayne | 1.25% | 1.25% |
| 90 | Wells | 2.1% | 2.1% |
| 91 | White | 2.32% | 2.32% |
| 92 | Whitley | 1.6829% | 1.6829% |

## Decisions

1. **County tax is computed from a required `county_code` and is part of
   `state_total_tax`** (the maintainer, 2026-12-18: "require county_code
   provided no surprises is observed"). Indiana collects it on the state
   return (IT-40 line 9) and nearly every resident owes it, so no default is
   right for most callers; 0 is kept for a filer who lived outside Indiana on
   January 1.
2. **The county rate comes from the published chart by county code**, not
   from a rate the caller types (review decision, 2026-12-18): the code is a
   fact the filer knows from the form itself, and tenforty owns the two years'
   charts. Line 3 is computed in millionths so the half-up rounding is exact
   at every half-dollar tie (tenforty-s48h.77).
3. **Schedule 1 income and tax-exempt interest need the Indiana-taxable part**
   (review decision, 2026-12-18; Schedule 2 lines 3, 5, 6 and 10; Schedule 1
   line 3). The names and condition ids match the other states.
4. **Rent and property tax are optional and reported when both are absent**
   (review decision, 2026-12-18), as Massachusetts treats rent: renters,
   homeowners and neither are all common, and the difference is under $100
   of state tax plus the county share.
5. **U.S. obligation interest is taxed and reported** (review decision,
   2026-12-18), as in the other states, until tenforty-s48h.91 adds an input.
6. **Dependents come from `num_dependents` with the two Indiana child counts**
   (PR #523; tenforty-s48h.74), which ended the silent omission of
   `num_dependents` on Indiana returns.

Evidence: [county tax and Schedules 1-2 derivation](../validation/derivations/in-it40-county-schedules-2024-2025.md),
[age-65 derivation](../validation/derivations/in-2024-2025-age-65.md),
[official fixtures](../validation/state-fixtures/IN-2024-2025.md).
