# Ohio (IT 1040, 2024 and 2025)

Graph computes the Ohio IT 1040, with the Schedule of Business Income and part
of the Schedule of Credits, for full-year residents in 2024 and 2025, and
the default, `backend="auto"`, sends these returns to graph. OTS computes earlier years.

## Social Security benefits

For `social_security_benefits`, the graph subtracts the amount included in
federal adjusted gross income (Form 1040 line 6b) on Schedule of Adjustments line 16.
See the [2024 instructions](https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2024/it1040-booklet.pdf)
and [2025 instructions](https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2025/it1040-booklet.pdf).

## Quick start

Use this for a full-year Ohio resident who is not claimed as someone else's
dependent (see [Known gaps](#known-gaps) for dependent filers). `state_total_tax`
covers Ohio state income tax only; city and school district income taxes are
separate returns and are not included.

On a joint return, pass the couple's combined wages and say whether both spouses
have at least $500 of qualifying income for Ohio's joint filing credit:

```python
from tenforty import evaluate_return, state_facts

result = evaluate_return(
    year=2025,
    state="OH",
    filing_status="Married/Joint",
    w2_income=100_000,
    state_facts=state_facts.OH(spouses_both_have_qualifying_income=True),
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

Set `spouses_both_have_qualifying_income=False` if only one spouse meets the
$500 test; see [Required facts](#required-facts) for what counts as qualifying
income.

## What each result means

| Result field | IT 1040 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 3, Ohio AGI: federal AGI plus other states' bond interest (Schedule of Adjustments line 1), less the Business Income Deduction (line 13) and the part of `schedule_1_income` Ohio deducts (lines 15 to 17 and the rest) | not a tax |
| `state_taxable_income` | Line 5, the Ohio income tax base: line 3 less the line 4 exemptions | not a tax |
| `state_tax_bracket` | The rate-schedule bracket of line 7, taxable nonbusiness income | not a tax |
| `state_total_tax` | Line 10: line 8c (the bracket tax on line 7 plus 3% of line 6, taxable business income) less line 9 credits | After the Schedule of Credits lines the inputs determine: the retirement income credit (line 2, from `retirement_income`), the $50 senior citizen credit (line 4), the $20 exemption credit (line 9), the joint filing credit (line 12) and the Ohio earned income credit (line 13, 30% of the federal credit). Before every other Schedule of Credits line, interest penalty (line 11), use tax (line 12), withholding and payments, none of which is a public input |

`state_total_tax` is the state income tax only. It does not include school
district income tax (form SD 100, a separate return; 201 school districts
levied it for 2025, at 0.25% to 2% of earned income or of the Ohio income tax
base, 2025 booklet pp. 49-56) or
municipal income tax (filed with each city, such as Columbus at 2.5%, with
hundreds of rates and credits for tax paid to the work city). A resident of a
taxing school district or city owes those as well; tenforty computes neither.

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
| `state_facts.OH(taxable_other_income=...)` | `schedule_1_income` is nonzero | Ohio starts from federal AGI and deducts state and local income tax refunds (Schedule of Adjustments line 15), taxable Social Security and certain railroad benefits (lines 16 and 17) and other listed amounts. Give the part of `schedule_1_income` that stays in Ohio AGI (unemployment, gambling winnings, pensions or K-1 income carried there); 0 is valid; it cannot be negative or exceed a positive `schedule_1_income`. |
| `state_facts.OH(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Ohio adds interest on other states' bonds (Schedule of Adjustments line 1); Ohio bonds stay exempt. Give the other-state part; 0 is valid; it cannot exceed `tax_exempt_interest`. |

`spouses_both_have_qualifying_income` has no default: it is required on every
Married/Joint return. The missing-fact error and the fact's description both
state the test: each spouse separately has at least $500 of qualifying income
(exactly $500 qualifies, $499 does not), and amounts deducted on the Schedule
of Adjustments, such as Social Security, do not count. A missing fact raises
`UnsupportedInputError` naming the field, why it is needed and that 0 (or
False) is valid.

## Optional facts

- `other_business_income` may also be given without rental income, for
  example for K-1 business income inside `schedule_1_income` (then also part
  of `taxable_other_income`). It is 0 when absent.
- `retirement_income`: retirement income in Ohio AGI (pensions, annuities and
  IRA or 401(k) distributions received on account of retirement), both
  spouses together. It gives the retirement income credit from Table 2: $25
  for $501 to $1,500, up to $200 for $8,001 or more, when MAGI less exemptions
  is under $100,000. The income itself must be in federal AGI through another
  input. Absent means none, reported below where it matters.
- `eitc_eligible` and `num_eitc_children` (top-level inputs) determine the
  federal earned income credit, 30% of which is the Ohio credit. Absent, the
  Ohio credit is 0 and that is reported.

## Assumptions reported

Each appears in `result.assumptions` only where it can change the result.

- `oh.it_1040.other_business_income` (graph): when `schedule_1_income` is
  nonzero, part of it is in Ohio AGI (`taxable_other_income` above 0) and
  `other_business_income` is absent, none of it is treated as Ohio business
  income, so it gets no Business Income Deduction. Pass the business part as
  `other_business_income` to change that.
- `oh.schedule_of_adjustments.us_obligation_interest_taxed`: the deduction for
  interest and dividends on U.S. obligations (Schedule of Adjustments 2024
  line 25, 2025 line 26) is taken as 0 on a return with taxable interest or
  ordinary dividends and Ohio tax left after credits (see Known gaps).
- `oh.schedule_of_credits.earned_income_credit.federal_eic_not_determined`:
  the federal earned income credit is not determined (`eitc_eligible` unset,
  True without `num_eitc_children`, or a missing [separation fact](../evidence-summary.md#separated-parents)), so the Ohio earned income credit is 0.
  Reported when the return has dependents or files as head of household,
  federal AGI is under the federal credit's three-child limit ($59,899 Single,
  $66,819 joint for 2024; $61,555 and $68,675 for 2025) and Ohio tax remains
  after the joint filing credit.
- `oh.schedule_of_credits.retirement_income_credit.not_claimed`: no
  `retirement_income` was given, `taxable_other_income` plus
  `taxable_ira_distributions` and `taxable_pensions` (their sum rounded to
  whole dollars) is at least $501,
  MAGI less exemptions is under $100,000 and tax remains before the joint
  filing credit, so a retirement income credit of $25 to $200 per return may
  be missed. The credit is for income from a pension, profit-sharing or
  retirement plan (such as a traditional IRA or 401(k)) received on account
  of retirement and included in Ohio AGI, with no age requirement (IT 1040
  booklet, Schedule of Credits line 2, p. 28 for 2025; Table 2 starts at
  $501). Such income can come only from `taxable_ira_distributions`,
  `taxable_pensions` and the Ohio-taxed part of `schedule_1_income`, so a
  return without $501 of them, such as wages only, cannot have the credit and
  is not reported. That part of `schedule_1_income` may instead be
  unemployment compensation, gambling winnings or other income that earns no
  credit, and a distribution may not be on account of retirement, so the
  record says the credit applies only to retirement income;
  pass `state_facts.OH(retirement_income=...)` with that amount, or 0, to
  settle it (review decisions, 2026-12-18 and the maintainer, 2026-12-19).

On `backend="ots"` (2024 and 2025 when asked for, and earlier years by
default) Ohio reports what OTS leaves out, each where the inputs show it can
apply: `oh.ots.schedule_1_income.not_deducted` (nonzero
`schedule_1_income`), `oh.ots.business_income_deduction.not_taken`
(Schedule C or rental income), `oh.ots.joint_filing_credit.not_taken` (every
joint return), `oh.ots.senior_citizen_credit.not_taken` (a filer or joint
spouse 65 or older), `oh.ots.earned_income_credit.not_taken`
(`eitc_eligible=True`),
`oh.ots.exemption.allowed_at_750000` (2025, income inputs totalling
$750,000 or more) and
`oh.schedule_of_adjustments.us_obligation_interest_taxed` (interest or
dividends). Tax-exempt interest on OTS is reported as
`state.tax_exempt_interest.not_added`.

## Inputs refused or not read

- Refused when nonzero: `dependent_exemptions` (use `num_dependents`) and
  `state_adjustment`.
- `rental_income` is refused without `other_business_income`.
- `schedule_1_income` is refused without `taxable_other_income`, and
  `tax_exempt_interest` without `taxable_exempt_interest`.
- Not read for Ohio beyond federal AGI: itemized deductions,
  `state_and_local_taxes`, the federal tips, overtime and vehicle-loan
  deductions, and the QBI inputs. `filer_blind` and `spouse_blind` change
  Ohio tax only through federal AGI, which they do not change; Ohio has no
  blindness exemption or credit, so 2023-2025 returns record nothing.
- Other Schedule of Adjustments additions and deductions (lines 2a and 2b),
  other Schedule of Credits lines (lump sum, child care, displaced worker and
  the rest), use tax, school district tax and payments are raw graph inputs
  only.

## Outside the state total in 2024 and 2025

Wages, business profits or Ohio taxable income can also leave local tax
to pay. The result flags municipal and school district income taxes separately
from the state calculation. Check the [Ohio Finder](https://thefinder.tax.ohio.gov/)
for the addresses involved and the SD 100 filing rules on pages 56–57 of
the [2024 booklet](https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2024/it1040-booklet.pdf)
or [2025 booklet](https://dam.assets.ohio.gov/image/upload/tax.ohio.gov/forms/ohio_individual/individual/2025/it1040-booklet.pdf).

## Known gaps

- **Filer someone can claim as a dependent**: the state's own rule for
  such a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records `state.claimable_dependent.provision_not_researched`.
- **Self-employment tax on joint returns.** A joint return does not say whose
  wages `w2_income` is, so Schedule SE line 8a stays 0 and half the SE tax can
  be too high, which lowers federal and Ohio AGI. Tracked in tenforty-bga3.
- **U.S. Treasury interest.** Ohio deducts interest and dividends on U.S.
  obligations (Schedule of Adjustments 2024 line 25, 2025 line 26).
  `taxable_interest` is not split, so a return with Treasury or savings-bond
  interest is taxed too much, by up to the top rate (3.5% for 2024, 3.125%
  for 2025) of that interest. Reported as
  `oh.schedule_of_adjustments.us_obligation_interest_taxed`; tracked in
  tenforty-s48h.91.
- **City and school district income tax.** Not computed and not in
  `state_total_tax` (see above). For a Columbus resident earning $60,000 the
  city tax alone is about $1,500, more than the Ohio tax; a 1.75% school
  district tax on the same wages is about $1,050 (tenforty-s48h.102).
- **Credit for tax paid to other states** (resident credit, Schedule of
  Credits 2024 line 38, 2025 line 39, Ohio IT RC): no input (tenforty-s48h.93). A resident with
  income taxed elsewhere can owe much less than reported, up to the Ohio tax
  on that income.
- **Child and dependent care credit** (Schedule of Credits line 6): no input
  for federal Form 2441. Only filers with MAGI under $40,000 qualify, where
  Ohio tax is at most a few hundred dollars; the credit can remove it
  (tenforty-s48h.103).
- **Lump sum retirement and lump sum distribution credits** (lines 3 and 5)
  and the other certificate-based credits: raw inputs only. Rare.
- **Other Schedule of Adjustments deductions**: 529 plan contributions (up to
  $4,000 per beneficiary), unreimbursed medical and health insurance
  premiums, uniformed services retirement income, disability and survivorship
  benefits and the rest are raw inputs only; each lowers Ohio tax by up to the
  top rate of the amount. A pension of this kind inside `schedule_1_income`
  is handled by leaving it out of `taxable_other_income` (tenforty-s48h.104).
- **Dependent filers.** A filer who can be claimed as someone else's
  dependent gets the full line 4 personal exemption and Schedule of Credits
  line 9 exemption credit here; Ohio allows neither when the filer is claimed
  on another return (IT 1040 instructions, line 4). That omission can push
  taxable income across the $26,050 zero-tax threshold and understate tax by
  several hundred dollars.
- **Ohio earned income credit for a qualifying child who is not a
  dependent** on a non-head-of-household return: computed when
  `eitc_eligible` is given, but an undetermined credit is not reported for
  such a return.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| 2025 exemption at Ohio MAGI of $750,000 or more | $1,900 each; reported as `oh.ots.exemption.allowed_at_750000` | $0 | 2025 IT 1040 line 4 table ([upstream report 25](../upstream-ots-reports.md#25-2025-oh-it-1040-allows-the-1900-exemption-at-ohio-magi-of-750000-or-more-finding-oh-ots-2025-exemption-750k)) |
| Business Income Deduction | None: Schedule C profit taxed as nonbusiness income; reported | Deducted up to the limit; the rest taxed at 3% | Schedule of Business Income; IT 1040 lines 6 and 8b (booklet pp. 26-27) |
| Joint filing credit | Not taken, reported on joint returns | Computed from the required fact | Schedule of Credits line 12; R.C. 5747.05(E) |
| Senior citizen credit | Not taken, reported with a 65-or-older flag | $50 from the age-65 flags | Schedule of Credits line 4; R.C. 5747.055(F) |
| Amounts | Cents | Whole dollars | The form's entries are whole dollars |
| `schedule_1_income` | Kept in Ohio AGI, reported as `oh.ots.schedule_1_income.not_deducted` | Deducted except `taxable_other_income` | Schedule of Adjustments lines 15 to 17 |
| `tax_exempt_interest` | Not added, reported as `state.tax_exempt_interest.not_added` | Other states' part added | Schedule of Adjustments line 1 |
| Retirement income credit | Not taken | From `retirement_income` | Schedule of Credits line 2, Table 2 |
| Ohio earned income credit | Not taken, reported when `eitc_eligible=True` | 30% of the federal credit | Schedule of Credits line 13; R.C. 5747.71 |
| State facts | Not accepted | Every fact above | Graph-only state facts |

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
7. **Schedule 1 income and tax-exempt interest need the Ohio part**
   (review decision, 2026-12-18; Schedule of Adjustments lines 1 and 15 to
   17). The names and condition ids match the other states; 0 is valid.
8. **The Ohio earned income credit is computed, and an undetermined federal
   credit counts as 0 and is reported** (review decision, 2026-12-18;
   Schedule of Credits line 13), as for Virginia. Derivatives of Ohio tax
   refuse an undetermined credit: pass `eitc_eligible`. A solve counts it as
   0 and refuses only where the output at the input it returns or reports
   depends on the facts (proposed 2026-12-20, pending the maintainer's ruling;
   see [the exact solver doc](../exact-solver-runtime.md#the-earned-income-credit-on-ohio-and-virginia-solves)).
9. **The retirement income credit is an optional fact, reported when absent
   on a return with at least $501 of `taxable_other_income`, at any age**
   (review decision, 2026-12-18; age condition dropped by the maintainer,
   2026-12-19; Schedule of Credits line 2). The credit has no age
   requirement; `taxable_other_income` is the only input that can carry
   retirement income into Ohio AGI. The senior citizen credit (line 4) and
   the lump sum distribution credit (line 5) do require 65 or older; the
   lump sum retirement credit (line 3) does not, and is a raw input only.
10. **City and school district tax are documented, not reported** (review
    decision, 2026-12-18). They are separate returns and do not change
    `state_total_tax`, so an assumption record would say nothing about the
    result.
11. **OTS returns report what OTS leaves out** (review decision, 2026-12-18).
    OTS is still the default for Ohio before 2024 and its vendored logic is
    not changed; each record says graph computes the rule for 2024 and 2025.

Evidence: [official fixtures](../validation/state-fixtures/OH-2024-2025.md),
[age-65 credit](../validation/derivations/oh-2024-2025-age-65.md),
[business income](../validation/derivations/oh-2024-2025-business-income.md),
[joint filing credit](../validation/derivations/oh-joint-filing-credit-2024-2025.md),
[adjustments and credits](../validation/derivations/oh-no-surprises-2024-2025.md).
