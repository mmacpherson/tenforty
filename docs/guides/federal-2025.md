# Federal income tax for 2025

Start here for a federal estimate on Form 1040 for US citizens and resident aliens. Add a state guide for local questions.

## What to ask

Ask a few relevant questions at a time. Leave out names and identifying numbers. Check missing facts before using a default.

- Was the filer a US citizen or resident alien (green card test or substantial presence test) for all of 2025? On a joint return, was the spouse too? If you and your spouse chose to be treated as US residents for the entire year (Publication 519, chapter 1), count both as residents. A nonresident spouse on a separate return, or a nonresident dependent, does not by itself put the return out of scope. If the filer, or on a joint return either spouse, was otherwise a nonresident alien or a dual-status alien, stop: tenforty computes only a resident Form 1040, not Form 1040-NR or a dual-status return. Those returns generally get no standard deduction and cannot use the joint or head of household status. For a nonresident, they tax only US-source income and certain income connected with a US trade or business, tax certain US-source income not connected with one at a flat 30% or a lower treaty rate, and can apply treaty exemptions. A resident estimate can be too high or too low. For a state estimate, was each person filing the state return a full-year resident of that state for its income tax? Part-year resident and nonresident state returns are not computed.
- How are you filing? Choose from `Single`, `Married/Joint`, `Head_of_House`, `Married/Sep`, `Widow(er)`. (`filing_status`)
- The age flags apply the senior deduction automatically where eligible. Who qualifies as 65 or older? (`filer_65_or_older`, `spouse_65_or_older`)
- Was the filer or spouse blind at the end of the year (no better than 20/200 in the better eye with correction, or a field of vision of 20 degrees or less)? Each yes is a box that increases the standard deduction when it is taken. On a married-filing-separately return, count the spouse's box only if the spouse had no gross income, is not filing a return, and cannot be claimed as a dependent on another person's return. (`filer_blind`, `spouse_blind`)
- Can someone claim you as a dependent, or your spouse if you file jointly? If so, the standard deduction is limited to earned income plus a small add-on (the Standard Deduction Worksheet for Dependents), and you cannot claim dependents yourself. On a joint return, answer yes only if the return is filed just to get back withheld or estimated tax. (`filer_claimable_as_dependent`, `spouse_claimable_as_dependent`)
- How many dependents? How many qualify for the child tax credit? Give both counts, even if zero. (`num_dependents`, `num_ctc_dependents`)
- Have you checked earned income credit eligibility and the separate qualifying child count? (`eitc_eligible`, `num_eitc_children`)
- Married/Sep with an EIC child living with you over half the year? Did you have different main homes throughout July to December? If no, did you have a qualifying separation agreement or decree and, if so, separate households at year end? Check filing status first. A separate maintenance decree may make you unmarried for filing purposes. With eitc_eligible=True and a positive child count but no separation answers, the former zero becomes None if a credit is possible. Missouri opt-in then refuses and names the missing fact. Income too high for any credit gives zero without further questions. (`apart_last_six_months`, `separation_agreement_or_decree`, `separate_homes_at_year_end`)
- What wages appear in W-2 box 1? (`w2_income`)
- How much interest was taxable or tax-exempt? (`taxable_interest`, `tax_exempt_interest`)
- What are the totals in 1099-DIV boxes 1a and 1b? Box 1a already includes 1b. (`ordinary_dividends`, `qualified_dividends`)
- Was the sale in a taxable account or a retirement account? For taxable sales, ask for net proceeds after fees, adjusted basis, holding period and other gains or losses. Enter net gains or losses by holding period. Never enter the sale price as the gain. (`short_term_capital_gains`, `long_term_capital_gains`)
- Does the long-term gain include 28% rate gain (Schedule D line 18: collectibles such as art, coins, precious metals, or a collectibles fund) or unrecaptured section 1250 gain (line 19: depreciation taken on real property sold at a gain)? Enter each as the part of the long-term gain it is; it is not added again. Zero if none. (`collectibles_gain`, `unrecaptured_section_1250_gain`)
- What is the total in box 5 (net benefits) of all Forms SSA-1099 and RRB-1099? Filing separately with benefits: did you live with your spouse at any time during the year? Stop, out of scope: a lump-sum payment of benefits for an earlier year (the Pub. 915 election), repayments larger than the year's benefits (box 5 below zero), and a return filing Form 2555, 4563 or 8815 or excluding employer adoption benefits or Puerto Rico income: each changes the Social Security Benefits Worksheet. (`social_security_benefits`, `lived_with_spouse`)
- For each Form 1099-R from a traditional IRA, or from a pension, annuity or employer plan: the gross distribution (box 1) and the taxable amount. The taxable amount is box 2a, or the amount you work out: after Form 8606 basis, by the Simplified Method, for a Roth distribution, a rollover, a conversion or a qualified charitable distribution. Give 0 if none is taxable; it is never assumed. Stop, out of scope: the 10% additional tax on an early distribution (Form 5329), the excise tax on a missed required minimum distribution, and Form 4972 lump-sum averaging. tenforty assumes none applies and records federal.retirement_distributions.no_additional_tax. (`ira_distributions`, `taxable_ira_distributions`, `pensions`, `taxable_pensions`)
- What unemployment compensation is in Form 1099-G box 1, less any you repaid in the same year? (`unemployment_compensation`)
- Any net business, rental or other Schedule 1 income? Count each amount once: Social Security, IRA, pension and unemployment amounts have their own inputs and do not belong in schedule_1_income. (`self_employment_income`, `rental_income`, `schedule_1_income`)
- Itemizing? Prepare allowable non-tax deductions for regular tax and AMT with `tf.FederalItemized(regular_tax=..., amt=...)`. Enter state and local taxes separately. (`standard_or_itemized`, `federal_itemized`, `state_and_local_taxes`)
- Is the business a specified service trade or business? With positive qualified business income, answer True or False if taxable income before the deduction exceeds $197,300 ($394,600 on a joint return). Losses that could exceed the Form 461 limit of $313,000 ($626,000 on a joint return) are outside this estimate. (`qbi_is_sstb`)
- Married filing jointly with self-employment income? Ask which spouse earned it: each spouse with a business files their own Schedule SE. Pass each spouse's net profit (Schedule C line 31) as filer_self_employment_income and spouse_self_employment_income, zero allowed, instead of self_employment_income. On a joint return with business income split by spouse and W-2 wages, both filer_social_security_wages and spouse_social_security_wages are required, even if one is zero. Use W-2 boxes 3 plus 7 for each spouse. For a marginal rate on that business income, set wrt to filer_self_employment_income or spouse_self_employment_income instead of the household total self_employment_income. (`filer_self_employment_income`, `spouse_self_employment_income`, `filer_social_security_wages`, `spouse_social_security_wages`)
- Any qualifying tips or overtime premium already in wages, or qualifying vehicle loan interest? Tips and overtime together cannot exceed W-2 wages. Check Schedule 1-A. (`qualified_tips`, `qualified_overtime`, `vehicle_loan_interest`)

Use backend="auto" or "graph". Choices for on_error are `raise`, `warn`, `ignore`. Batch mode accepts "cross" or "zip".
Income solving accepts on_step="raise" or "closer".

## Brackets and marginal rates

- `federal_tax_bracket` — The statutory ordinary income bracket in percent at total federal taxable income (Form 1040 line 15 for 2024 through 2026). Long-term gains and qualified dividends can put that total in a higher bracket than the next dollar of wages. The bracket excludes other taxes and phase-outs. Use marginal_rate() for planning.
- `qualified_dividends` — The qualified part of ordinary_dividends. For 2024 through 2026, while this part is below the total, wrt='qualified_dividends' reclassifies existing dividends. The total stays fixed, so the rate is often negative. At or above the total, increasing the qualified part raises the total too. For a new qualified dividend, compare two evaluate_return() calls. Add the same amount to ordinary_dividends and qualified_dividends in the second call.

## Defaults to check

- Filing status defaults to Single. Omitted income amounts generally count as zero.
- The default `standard_or_itemized="Auto"` takes the larger deduction. Use `"Standard"` or `"Itemized"` to choose explicitly. If you file separately and your spouse itemizes federally, pass `standard_or_itemized="Itemized"`.
- On a separate return, counting a spouse's age or blindness for the standard deduction assumes the spouse had no gross income, is not filing a return and cannot be claimed as a dependent.
- A net qualified business loss can reduce next year's deduction. This estimate does not track the loss carryforward.
- Omitting the child tax credit count treats every dependent as qualifying.
- With eligibility unknown, the earned income credit can be undetermined. Check for `None`.

## What the estimate covers

- This checklist covers taxable sales. Keep trades inside retirement accounts out of taxable stock gains.
- `federal_total_tax` estimates Form 1040 line 24, including modeled self-employment, net investment income and Additional Medicare taxes. Ordinary employee payroll taxes are excluded.
- Withholding, payments and refundable credits affect your balance. This estimate cannot tell you your refund.
- Some items have no input and may be omitted silently. They include adjustments to income other than the deductible half of self-employment tax (a traditional IRA deduction while covered by a workplace plan also changes the Social Security worksheet, Pub. 590-A, and is out of scope); and Schedule 3 credits such as the education and saver's credits.
- This estimate excludes the child and dependent care credit. If you paid for care so you could work or look for work, check Form 2441.
- Some situations are computed without their special treatment, also without a warning: a nonresident or dual-status alien is computed as a full-year resident, which is outside scope.
- On a joint return given only self_employment_income, wages and self-employment income are household totals, so self-employment tax is not worked out per spouse and can be too high or too low. A joint return with at least $433.14 of self-employment income ($400 of net earnings) records federal.schedule_se.joint_one_schedule_se in result.assumptions. Below that, including a zero or negative total, no record appears, yet if one spouse's business loss offsets the other spouse's profit, self-employment tax on that profit is left out and tax can be understated. Passing each spouse's self-employment income and Social Security wages instead computes a Schedule SE for each spouse, and no such record appears. 28% rate gain and unrecaptured section 1250 gain are taken as the Schedule D line 18 and 19 amounts: losses netted against them, the section 1202 exclusion and Form 4952 line 4g are not modeled, and either amount with a short-term loss is refused.
- A blind filer or spouse gets the federal additional standard deduction when the standard deduction is taken. Maine adds the blind boxes to its own standard deduction; on a Maine married-filing-separately return a spouse box also needs dependent_exemptions=10000 (2024) or 10300 (2025) for the spouse's exemption, and result.assumptions reports me.form_1040me.line_13.spouse_exemption_not_included until the rounded total reaches it. No other state return applies a state's own blindness exemption, deduction or credit automatically from the blind flags. Where tenforty knows the return's state has one, result.assumptions records each such provision as not applied; where the state's provisions for that year were not researched, it records state.blindness.provision_not_researched instead. In Hawaii, Indiana, Maryland, New Jersey and, for 2024, Louisiana a dependent_exemptions total that includes the blind exemption applies it. For Hawaii that is the final Form N-11 line 25 total, in which a blind person's $7,000 disability exemption replaces that person's personal exemption and no dependents' exemptions or own age exemption are added (a non-disabled spouse's amounts still count). For Louisiana 2024 it is the full exemption dollar total, the $4,500 or $9,000 base included, never a count or the $1,000 additional amounts alone. On a married-filing-separately return, include a spouse's amount only if the state's rules allow it for that spouse, not because the federal spouse box is checked.
- A filer who can be claimed as a dependent gets the limited standard deduction of the Standard Deduction Worksheet for Dependents. Form 8615, the tax on certain children's unearned income, is not computed: result.assumptions records federal.form_8615.not_applied when the unearned-income inputs are over the year's threshold, unless the filer is marked 65 or older. A state's own rule for a dependent filer is not applied; a return for a state with an income tax records state.claimable_dependent.follows_federal_figure where the state reads the federal deduction or taxable income, and state.claimable_dependent.provision_not_researched otherwise. A state without an income tax records nothing.
- Social Security benefits, IRA distributions, pensions and unemployment compensation are computed federally: the Social Security Benefits Worksheet, Form 1040 lines 4a-6b and Schedule 1 line 7. The credit for the elderly (Schedule R) is computed for a filer or spouse 65 or older; the under-65 disability route and nontaxable veterans' and other non-Code pensions (line 13b, taken as 0) are not. AZ, CA, IL, IN, ME, NC, NY, OH, OR and VA subtract the federally taxable Social Security benefits. Check state.retirement_income.not_applied in result.assumptions for other state provisions the estimate leaves out.
- See docs/coverage.md (https://github.com/mmacpherson/tenforty/blob/main/docs/coverage.md) for each item's effect on the estimate.

## Try a sample return

```python
import tenforty as tf

result = tf.evaluate_return(
    year=2025,
    filing_status="Single",
    w2_income=60_000,
)
print(result.federal_total_tax)
for note in result.assumptions:
    print(note.text)
```

## Official sources

- [Form 1040, line 24](https://www.irs.gov/pub/irs-prior/f1040--2025.pdf)
- [Form 1040 instructions](https://www.irs.gov/pub/irs-prior/i1040gi--2025.pdf)
