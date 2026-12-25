# What tenforty computes and what it leaves out

tenforty estimates income tax on Form 1040 for individuals who were US
citizens or resident aliens for the whole year, and state income tax for
full-year residents of the state. It does not compute Form 1040-NR, a
dual-status return, or a part-year resident or nonresident state return:
see [Residency](#residency). It is a calculator: you give it amounts you have already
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

## Residency

tenforty computes resident returns only. There is no input for residency,
so a return outside this scope is not refused: it is computed as a resident
return, which is the wrong return. Check residency before anything else;
the [federal guide](api-reference.md#preparation-guides) asks it first.

- **Federal.** Every return is a Form 1040 for a filer who was a US citizen
  or resident alien for the whole year and, on a joint return, a spouse who
  was too. A resident alien meets the green card test or the substantial
  presence test (Publication 519, p. 4). A green card holder who claims
  foreign residency under a tax treaty's tie-breaker rule is treated as a
  nonresident for figuring tax (same page). A couple who chose to be treated
  as US residents for the entire year counts as residents (Publication 519,
  "Choosing Resident Alien Status", p. 11, and "Nonresident Spouse Treated
  as a Resident", p. 13). The 2026 development path's `ResidentAllYear`
  confirmation deliberately does not yet admit a couple relying on a
  section 6013(g) or (h) election: that is a conservative admission rule
  until the election, its effective year and worldwide-income coverage are
  separately confirmed, not a statement that electing couples are
  ineligible.
  - A **nonresident alien** files Form 1040-NR, which cannot use married
    filing jointly or head of household (Form 1040-NR instructions, p. 2).
    Nonresident aliens cannot claim the standard deduction, except students
    and business apprentices eligible for Article 21(2) of the US–India tax
    treaty (Publication 519, p. 39; Form 1040-NR instructions, line 12,
    pp. 20–21). They are taxed only on US-source income and certain income
    connected with a US trade or business, and not every item of US-source
    income is taxable (Publication 519, p. 15). Income effectively
    connected with a US trade or business is taxed at the graduated rates
    (Publication 519, p. 26). Certain US-source income that is not
    effectively connected with a US trade or business is taxed at a flat
    30% or a lower treaty rate (Publication 519, p. 30). A treaty can also
    exempt income (Publication 519, p. 65).
  - A **dual-status alien**, resident for only part of the year, cannot take
    the standard deduction, even for the resident part, cannot use head of
    household, and cannot file jointly without choosing resident status for
    the whole year (Publication 519, p. 46; Form 1040-NR instructions,
    p. 14; Form 1040 instructions, line 12c, p. 34).
  - **Effect:** either direction. Tax can be understated, because the
    resident return gives a standard deduction and the joint or head of
    household rates. It can be overstated, because it taxes income a
    nonresident return leaves out, and taxes at the graduated rates income
    that a nonresident return taxes at a flat 30%, at a lower treaty rate or
    not at all.
- **States.** Every state return is the state's resident return for a
  person who was a full-year resident of that state for its income tax, as
  each [state page](../README.md#what-is-covered) says. Part-year resident and nonresident state returns are not computed.
  `tenforty.state_facts.DEFAULT_INVENTORY` records this as the
  `full_year_resident` baseline.

Sources, retrieved 2026-12-24 (PDF page numbers; the 2024 editions carry
the same rules):

- [Publication 519 (2025)](https://www.irs.gov/pub/irs-prior/p519--2025.pdf),
  US Tax Guide for Aliens: pp. 4, 11, 13, 15, 26, 30, 39, 46, 65. In the
  [2024 edition](https://www.irs.gov/pub/irs-prior/p519--2024.pdf): pp. 4,
  12, 13, 15, 27, 31, 41, 47, 68.
- [Form 1040-NR instructions (2025)](https://www.irs.gov/pub/irs-prior/i1040nr--2025.pdf):
  pp. 2, 14, 20–21. [2024](https://www.irs.gov/pub/irs-prior/i1040nr--2024.pdf):
  pp. 2, 13, 19.
- [Form 1040 instructions (2025)](https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf):
  line 12c, p. 34. [2024](https://www.irs.gov/pub/irs-prior/i1040gi--2024.pdf):
  Exception 3, p. 33.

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
  dependents, as far as they reduce the tax left after the Schedule 3
  credits taken first (Credit Limit Worksheet A; lines 5b, 6l and 6m have no
  input and count as 0), the nonrefundable part.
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
  as 0 (it is not the untaxed part of a Form 1099-R distribution, and is not
  inferred from gross less taxable); and a filer someone can claim as a
  dependent, whose smaller standard deduction can make the credit usable.
  **Effect:** total tax can be overstated for the disability route. Where
  line 13b applies, leaving it out can overstate the credit and understate
  total tax (a binding tax limit or another credit can absorb the
  difference).
- **State retirement provisions.** State returns take this income as
  federally taxed: no state's own Social Security, pension, IRA or
  unemployment exclusion, subtraction, credit or different taxable amount is
  applied, except that Ohio's retirement income credit applies when
  `state_facts.OH(retirement_income=...)` is given, New York subtracts the federally taxable benefits
  (IT-201 line 27) and Massachusetts, Mississippi and New Jersey have no
  Social Security line. The untaxed part of a gross distribution never
  reaches a state return. Each served state with an income tax records
  `state.retirement_income.not_applied`; **state tax can be overstated or
  understated, and state figures with retirement income are provisional**. New Jersey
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
  blindness, in every year 2018-2025. Maine (2024-2025) counts them as the
  blind boxes of its own standard deduction. Any other state's own blindness
  exemption, deduction or credit is not applied, so state tax can be
  overstated. Where tenforty knows the state has such a provision, the
  return records it in
  `result.assumptions` as not applied. Montana and Utah, and Iowa and New
  Mexico for the federal part, take the federal amount through a federal
  figure their return reads. Where the state's provisions for that year were
  not researched, it would record
  `state.blindness.provision_not_researched` instead, which says only that
  nothing was checked; no served state-year does now. In HI, IN, MD, NJ and, for 2024, LA a
  `dependent_exemptions` total that includes the blind exemption applies it.
  See [State facts](state-facts.md#blindness).
- **Someone can claim you as a dependent.** There is no input for it. The
  full standard deduction is given instead of the limited one, and the tax on
  a child's unearned income (Form 8615) is not computed. Tax can be
  understated.
- **Nonresident or dual-status alien, or a part-year or nonresident state
  return.** The return is computed as a full-year resident's return. Out of
  scope; see [Residency](#residency).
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
