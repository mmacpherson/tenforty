# Indiana (Form IT-40, 2024 and 2025)

Graph computes Indiana Form IT-40 for full-year residents in 2024 and 2025,
and `backend="auto"` sends these returns to graph. OTS has no Indiana return
in any year. The facts model is `tenforty.state_facts.IN`.

## What each result means

| Result field | Form IT-40 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 7, Indiana adjusted gross income | not a tax |
| `state_taxable_income` | Line 7 as well: the state and county rates apply to it, and Indiana has no other taxable-income line | not a tax |
| `state_total_tax` | Line 8 (state tax) plus line 9 (county tax, Schedule CT-40) | No credit reduces it. Indiana's nonrefundable credits are the Schedule 6 offset credits (line 13), none of which the inputs determine; the Schedule 5 credits (line 12) are refundable and are payments, not subtracted |

Line 8 is line 7 times 3.05% (2024) or 3% (2025). Line 9 is line 7 times the
rate of the county where the filer lived on January 1, from the chart on the
back of Schedule CT-40 (0.5% in Porter County to 3% in Randolph County), and
needs `state_facts.IN(county_code=...)`. Without it line 9 is 0, and the
result says so (below). Every amount is whole dollars, 50 cents up, as the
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
| `state_facts.IN(taxable_other_income=...)` | `schedule_1_income` is nonzero | Indiana deducts the state tax refund (Schedule 2 line 3), taxable Social Security and railroad retirement benefits (lines 5-6) and the nontaxable part of unemployment compensation (line 10). Give the part Indiana taxes; 0 is valid; it cannot be negative or exceed a positive `schedule_1_income`. |
| `state_facts.IN(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Indiana adds back interest on other states' and their localities' obligations acquired after 2011 (Schedule 1 line 3). Give that part; 0 is valid; it cannot exceed `tax_exempt_interest`. |
| `state_facts.IN(additional_exemption_children=..., first_time_additional_exemption_children=...)` | `num_dependents` is nonzero | Schedule 3 line 3 gives $1,500 for each dependent child who qualifies (Schedule IN-DEP Box E), doubled in the first year it is claimed (Box F). The federal dependent count does not say which dependents qualify. 0 is valid. |

A missing one raises `UnsupportedInputError` naming the field, why it is
needed, and that 0 is valid.

## Optional facts

- `county_code`: the two-digit code of the county where the filer lived on
  January 1 (1 Adams to 92 Whitley; Marion is 49), from the chart on the
  back of Schedule CT-40, or 0 if the filer lived outside Indiana that day
  (code 00, for example military stationed elsewhere). It sets line 9. Absent,
  line 9 is 0, reported as `in.ct40.county_tax_not_included`. Codes 94-99 name
  states for the county where you worked and are refused, as is any code over
  92.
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
one, 0 included, ends that record.

## Assumptions reported

Each appears in `result.assumptions` only where it can change the result, on
scalar and batch evaluations alike.

- `in.ct40.county_tax_not_included`: `county_code` is absent, so line 9 is 0
  and `state_total_tax` is the state tax alone. Nearly every Indiana resident
  owes county tax: 0.5% to 3% of line 7, $300 to $1,800 on $60,000. Reported
  whenever line 7 is positive.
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

- `county_code` above 92 is refused, with the chart's range in the message.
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

## Known gaps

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
- Blind (Schedule 3 line 4) and adopted-child (line 6) exemptions: no input;
  $1,000 or $1,500 to $3,000 of exemption, about $30 to $90 of state tax plus
  county tax. Pass the whole Schedule 3 total as `dependent_exemptions` to
  include them (tenforty-s48h.101).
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

## Decisions

1. **County tax is computed from `county_code` and is part of
   `state_total_tax`; absent, it is 0 and reported** (review decision,
   2026-12-18). Indiana collects it on the state return (IT-40 line 9) and
   nearly every resident owes it. Whether to require the code on every
   Indiana return instead is open for the maintainer (see the pull request):
   requiring it would refuse every current Indiana call that does not pass it.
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
