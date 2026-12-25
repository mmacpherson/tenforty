# What tenforty computes and what it leaves out

tenforty estimates income tax for individuals filing Form 1040 as full-year
US residents. It is a calculator: you give it amounts you have already
totalled, such as wages, net business profit or net capital gains, and it
works out the return from there. It is not a return preparer: it does not
read source documents or ask about your situation. It accepts a federal
return that has an item tenforty has no input for and can leave that item
out of the result without a warning or a record in `result.assumptions`.
The federal result is total tax (`federal_total_tax`: Form 1040 line 24
from 2020, line 16 for 2019 and line 15 for 2018) plus the other fields in
the [API reference](api-reference.md#outputs). It is not your refund or
balance due.

**Before relying on a result, check the [list of items it does not
compute](#what-it-does-not-compute).** If one of them applies to you, the
estimate can be off by that item's effect, in the direction shown. An item
does not always move total tax: a return with no taxable income, or a
credit already limited by something else, can come out the same.

## What it computes

For 2024 and 2025, tenforty's own engine computes these federal forms from
the [inputs](api-reference.md#arguments):

- **Form 1040** through line 24 (total tax), with the standard deduction for
  your filing status and the additional amounts for age 65 or older and for
  blindness (`filer_blind`, `spouse_blind`).
- **Retirement income and unemployment** (Form 1040 lines 4a-6b, Schedule 1
  line 7): IRA distributions and pensions as the taxable amounts you give
  (`taxable_ira_distributions`, `taxable_pensions`), unemployment
  compensation, and taxable Social Security benefits from the Social Security
  Benefits Worksheet, worked line by line from box 5
  (`social_security_benefits`), the rest of the return, tax-exempt interest
  and the Schedule 1 adjustments the worksheet names. A married-filing-
  separately filer with benefits must say whether they lived with the spouse
  at any time in the year (`lived_with_spouse`).
- **Schedule R**: the credit for the elderly for a filer or spouse 65 or older
  (boxes 1, 3, 7 and 8), limited by the Credit Limit Worksheet, to Schedule 3
  line 6d.
- **Schedule 1**: the business, rental and other income you supply, and the
  deductible half of self-employment tax.
- **Schedule 1-A** (2025): tips, overtime, car loan interest and the senior
  deduction.
- **Schedule A**: the state and local tax cap. Your other itemized deductions
  are a total you supply.
- **Schedule D**: netting of your short- and long-term totals, the $3,000
  ($1,500 married filing separately) loss limit, and the qualified dividends
  and capital gain tax worksheet.
- **Schedule SE**: self-employment tax for one person.
- **Form 8995 or 8995-A**: the qualified business income deduction for one
  business, or one aggregation of businesses.
- **Schedule 8812**: the child tax credit and the credit for other
  dependents, as far as they reduce tax (the nonrefundable part).
- **Form 6251**: the alternative minimum tax.
- **Forms 8959 and 8960**: Additional Medicare Tax and the net investment
  income tax.
- **Earned income credit**: reported separately as
  `federal_earned_income_credit` when you supply the eligibility facts. It is
  a payment, so it is not subtracted from total tax.

Returns for 2018–2023 are computed by [Open Tax Solver](backends.md) (OTS),
which covers less; see [Earlier years](#earlier-years-20182023). States are
listed in the [README](../README.md#what-is-covered) and
[Backends](backends.md).

## What you total yourself

These inputs are totals. tenforty uses each as given and does not check how
you arrived at it.

- **Business income** (`self_employment_income`): Schedule C net profit or
  loss, after expenses and depreciation. It is the only income treated as
  qualified business income.
- **Rental income** (`rental_income`): net rental and royalty income or loss
  as it goes on Schedule 1 line 5, after passive loss limits and
  depreciation. It counts as net investment
  income. It is never treated as qualified business income, so a rental that
  qualifies under section 199A gets no deduction for it.
- **Capital gains** (`short_term_capital_gains`, `long_term_capital_gains`):
  net totals by holding period. There is no separate input for a capital
  loss carryover; net it into the matching total. Federally that gives the
  same Schedule D result for the gain categories tenforty has. New Jersey
  and Pennsylvania allow no carryover and take the federal totals as given,
  so a netted carryover can understate their tax where it offsets gains
  they would tax; their pages report this.
- **Other income** (`schedule_1_income`): Schedule 1 line 8z. In the
  2024–2025 federal return it adds to adjusted gross income and nothing
  else: it is not earned income, investment income or business income.
- **Itemized deductions** (`federal_itemized`): deductions other than taxes,
  after their federal limits, such as the medical expense floor and the
  charitable contribution limits. See
  [Itemized deductions](itemized-deductions.md).

## What it does not compute

tenforty has no input for these items. A return that has one is computed
without it.

### Retirement income: what is not computed

Social Security, IRA, pension and unemployment income is computed for
2024 and 2025 (see [What it computes](#what-it-computes)); 2018-2023 refuse
these inputs. These parts of it are not computed:

- **The 10% additional tax on early distributions** (Form 5329), the excise
  tax on a missed required minimum distribution, and Form 4972 lump-sum
  averaging. A positive taxable IRA or pension amount records
  `federal.retirement_distributions.no_additional_tax`.
  **Effect:** total tax is understated by the tax.
- **How much of a distribution is taxable.** Form 8606 basis, the Simplified
  Method, Roth distributions, conversions, rollovers and qualified charitable
  distributions all change the taxable amount; give the amount you worked
  out. tenforty never takes a distribution as fully taxable.
- **Social Security cases that change the worksheet:** a lump-sum payment for
  an earlier year (the Pub. 915 election), repayments larger than the year's
  benefits (box 5 below zero is refused), and returns filing Form 2555, 4563
  or 8815 or excluding employer adoption benefits or Puerto Rico income.
  **Effect:** taxable benefits can be overstated.
- **A traditional IRA deduction while covered by a workplace plan** (Pub.
  590-A): there is no IRA deduction input, and the deduction and the
  Social Security worksheet depend on each other.
- **Schedule R:** the under-65 disability route (boxes 2, 4, 5, 6 and 9);
  line 13b, nontaxable veterans' and other non-Code pensions, which is taken
  as 0 and can only lower the credit; and a filer someone can claim as a
  dependent, whose smaller standard deduction can make the credit usable.
  **Effect:** total tax can be overstated for the disability route.
- **State retirement provisions.** State returns take this income as
  federally taxed: no state's own Social Security, pension, IRA or
  unemployment exclusion, subtraction or credit is applied, except that New
  York subtracts the federally taxable benefits (IT-201 line 27) and
  Massachusetts and Mississippi build income without them. Each served
  state with an income tax records `state.retirement_income.not_applied`,
  and **state figures with retirement income are provisional**. New Jersey
  refuses positive taxable IRA or pension amounts, and Mississippi refuses
  unemployment compensation, which their returns would otherwise leave out.
  [State facts](state-facts.md) has the table.
- **Do not also put this income in `schedule_1_income`:** it would count
  twice.

### Adjustments to income

Every adjustment except the deductible half of self-employment tax: IRA
contributions, student loan interest, health savings account contributions,
self-employed health insurance, self-employed retirement plans (SEP, SIMPLE),
educator expenses, alimony paid and the rest of Schedule 1 Part II.

- **Effect:** adjusted gross income is overstated, and tax can be. Credits
  and deductions that phase out with income can be understated.
- **Workaround:** none exact.

### Credits

The child and dependent care credit, education credits, the saver's credit,
the foreign tax credit, energy and clean vehicle credits, and the other
credits on Schedule 3. The premium tax credit, and the repayment of excess
advance payments of it. The refundable part of the child tax credit.

- **Effect:** total tax can be overstated. Only the nonrefundable credits
  in Schedule 3 Part I reduce line 24, and only as far as you could use
  them: they share the tax left after other credits. A repayment of excess
  advance premium tax credit is part of line 24, so leaving it out
  understates total tax. The refundable credits and payments in Schedule 3
  Part II (including the net premium tax credit) go to Form 1040 line 31,
  and the additional child tax credit to line 28, both outside total tax.
- **Workaround:** none exact.

### Other taxes on Schedule 2

The 10% additional tax on retirement accounts (Form 5329), household
employment taxes (Schedule H), Social Security and Medicare tax on
unreported tips or wages (Forms 4137 and 8919), and the other additional
taxes on Schedule 2.

- **Effect:** total tax is understated by the amount of the tax.

### Situations

- **Blind filer or spouse: state provisions.** `filer_blind` and
  `spouse_blind` give the federal additional standard deduction for
  blindness, in every year 2018-2025. A state's own blindness exemption,
  deduction or credit is not applied, so state tax can be overstated. Where
  tenforty knows the state has such a provision, the return records it in
  `result.assumptions` as not applied. Where the state's provisions for that
  year were not researched (some states in 2024-2025, and NY, NC, OH and PA
  on OTS years), it records `state.blindness.provision_not_researched`
  instead, which says only that nothing was checked. In IN, MD and NJ a
  `dependent_exemptions` total that includes the blind exemption applies it.
  See [State facts](state-facts.md#blindness).
- **Someone can claim you as a dependent.** There is no input for it. The
  full standard deduction is given instead of the limited one, and the tax on
  a child's unearned income (Form 8615) is not computed. Tax can be
  understated.
- **Nonresident or dual-status alien.** The return is computed as a full-year
  resident's Form 1040. Out of scope.
- **Married filing jointly with self-employment income.** `w2_income` and
  `self_employment_income` are household totals, and Schedule SE is computed
  once, for one person, with none of the household's wages counted toward
  the Social Security wage base. Self-employment tax can be overstated when
  the self-employed spouse's own wages and self-employment earnings together
  exceed the wage base, and understated when both spouses were self-employed
  and their combined earnings exceed one wage base. It can also be
  overstated when one spouse's net earnings are positive but under $400 (no
  tax on them),
  and understated when one spouse's business had a loss, which does not
  reduce the other spouse's earnings. Every joint return whose net earnings
  (92.35% of `self_employment_income`) reach $400 records
  `federal.schedule_se.joint_one_schedule_se` in `result.assumptions`; the
  record names the wage-base cases only where the inputs make them possible.
  Below that point (a household total under $433.14, zero or negative) no
  record appears, but a loss in one spouse's business can still hide the
  other spouse's profit, whose self-employment tax is then left out, so tax
  can be understated with no record. There are no per-spouse inputs yet. See [State facts](state-facts.md) for
  the exact trigger.
- **W-2 boxes 3 and 5.** `w2_income` is box 1. On a return that is not
  joint, Schedule SE takes it as the Social Security wages (box 3) that
  count toward the wage base. Form 8959 takes it as Medicare wages (box 5)
  and reports that in `result.assumptions`. Either can be off when
  retirement deferrals or other pre-tax amounts make the boxes differ.
- **28%-rate gain and unrecaptured section 1250 gain.** There is no input for
  either. All net long-term gain is taxed at the 0%, 15% and 20% rates, so
  tax can be understated.
- **Other qualified business income.** Section 199A REIT dividends,
  publicly traded partnership income, a second unaggregated business and a
  prior-year qualified business loss carryforward have no input.
- **Alternative minimum tax adjustments** other than incentive stock options
  and itemized deductions, such as private activity bond interest or
  depreciation, have no input. The AMT can be understated.
- **Foreign earned income exclusion** (Form 2555). No input. Out of scope.

### Payments and balance due

Withholding, estimated tax payments, refundable credits other than the
earned income credit, the estimated tax penalty, and the refund or amount
owed. None of these changes total tax. Subtract your own payments and credits
to estimate a balance due.

## Earlier years (2018–2023)

Every year before 2024 is computed by Open Tax Solver. Everything listed in
[What it does not compute](#what-it-does-not-compute) is also missing there,
and in addition:

- **Self-employment income is refused.** A nonzero `self_employment_income`
  raises `UnsupportedInputError`, because self-employment tax and the
  qualified business income deduction would be left out.
- **Retirement income and unemployment are refused.** A positive
  `social_security_benefits`, `ira_distributions`, `pensions` or
  `unemployment_compensation` raises `UnsupportedInputError` naming the year
  and engine. The credit for the elderly (Schedule R) is not computed.
- **2018–2022: dependents get no credit.** `num_dependents` is accepted, but
  neither the child tax credit nor the credit for other dependents is
  applied, and `federal_child_tax_credit` is 0. A return with
  `num_dependents > 0` records
  `federal.schedule_8812.credits_not_applied_ots_pre_2023`. For 2021 the
  child tax credit is refundable, a payment outside `federal_total_tax`, so
  there only the $500 credit for other dependents is missing for most filers.
  2023 applies them.
- **2018–2019: `standard_or_itemized="Itemized"` has no effect.** The larger
  of the standard and itemized deductions is taken. A return where that was
  the standard deduction records
  `federal.schedule_a.line_18.election_not_applied_ots_pre_2020`.
  `"Standard"` still forces the standard deduction.
- **2018–2019: incentive stock option gains are refused.** A nonzero
  `incentive_stock_option_gains` raises `UnsupportedInputError`; it is
  accepted from 2020.
- **No net investment income tax or Additional Medicare Tax.** Both are
  reported as zero. A return where either can apply records
  `federal.form_8960.niit_not_computed_ots_pre_2024` or
  `federal.form_8959.additional_medicare_not_computed_ots_pre_2024`: the
  first when an investment input is positive and the positive income inputs
  add up to more than the filing status's threshold, the second when
  `w2_income` is over its threshold. The triggers read inputs only, so a
  record can appear where the tax is zero. See
  [State facts](state-facts.md) for the exact triggers.
- **No earned income credit.** `federal_earned_income_credit` is always
  `None`.
- **Rental income is not qualified business income.** Reported in
  `result.assumptions` as `federal.qbi.rental_not_qualified_ots_pre_2024`.
- **Fewer states.** See [States before 2024](backends.md#states-before-2024).
