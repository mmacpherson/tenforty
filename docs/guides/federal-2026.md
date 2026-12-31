# Federal income tax for 2026

**Every 2026 estimate is provisional.** Python supports federal estimates,
marginal rates and income solving, alone or with AK, FL, NV, SD, TN, TX,
WA or WY. The browser calculator covers earlier years.
Read the assumptions for the draft instructions each result depends on.

The estimate covers a full-year U.S. resident household within the limits below.
Start with filing status, who can claim whom, each person's W-2 boxes and
each source of income. Keep separate records for each spouse. For example,
a household wage total alone cannot tell you how much of each spouse's
Social Security wage base remains for self-employment tax.

The result is **Form 1040 line 24a**, assuming no Form 1062 installment.
The earned income credit (EIC, line 27a) and additional child tax credit
(ACTC, line 28) are separate. Do not subtract either from line 24a when
comparing the estimate to your return. The estimate does not calculate a refund or balance due.

## State estimates

For a full-year resident of **AK, FL, NV, SD, TN, TX, WA or WY**, pass the
two-letter code as `state`. The state has no individual income tax for 2026.
State AGI, taxable income and total tax are zero. The state tax bracket and
effective rate are `None`. Combined tax equals federal tax. Washington's
capital gains excise tax is separate and excluded. Positive long-term gains
add `wa.capital_gains_excise_tax_not_included` to the result.
For `output="state_total_tax"` the marginal rate is zero in each available
direction. A direction unavailable on the federal estimate stays unavailable
on the state request, even when the state amount is constant.

For every other state, including IN, NJ and VA, `UnsupportedReturnError`
has code `state_year_unavailable` and the state code as `identifier`.
Passing `allow_unvalidated=True` cannot enable a state. A federal refusal
on a supported state request keeps its federal code.

## Reading the input tables

These are the existing scalar input names. **Computes** means the private
calculation uses the input within its general limits. **Subset** identifies
an additional restriction or a required set of facts. **Refused** means
the requested use is unavailable. A zero or blank that means “unused”
does not establish support. In particular, an explicit zero can identify
a business owner or the taxable portion of a distribution.

Use whole cents for monetary inputs. The combined ordinary calculation
limits signed Schedule 1 income, Schedule 1-A amounts, qualified dividends,
short-term gains, special-rate components, Social Security benefits,
IRA and pension distributions (gross and taxable) and unemployment
compensation to $1.25 million each in
magnitude. Smaller household limits can apply. For married separate returns,
[Form 6251 line 4](https://www.irs.gov/pub/irs-pdf/i6251.pdf#page=9)
adds half the excess of AMT income over $640,200, up to $70,100.
A refusal does not establish tax ineligibility.

The federal estimate raises `UnsupportedReturnError`. Read `code` to
distinguish the three kinds of refusal. A batch also gives the original
zero-based position in `details["row_index"]`.

| Code | Meaning |
| --- | --- |
| `federal_missing_fact` | Missing fact the caller can supply. Pass the argument named by `identifier`, including an explicit zero or false answer where applicable. |
| `federal_pending_guidance` | Waiting on final official guidance. Changing the deduction election changes the return. Using Standard in place of itemizing can overstate tax. |
| `federal_out_of_scope` | Outside this estimate's scope. No additional fact resolves the refusal for the same return. |

Invalid values raise `ValueError`, including the shared model's
`ValidationError`, without a refusal code. Graph failures remain runtime
errors. The three codes describe the federal projection. Existing named
errors such as `special_rate_gain_with_loss` retain their own codes.

The [draft Form 1040 instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf#page=39),
printed page 38, omit the surviving-spouse amount on dependent
worksheet line 3. That case awaits final guidance.

For example, an omitted service-business answer above the threshold
can be supplied as `qbi_is_sstb`. A rental loss that may require a
Form 461 adjustment is outside scope. Requesting an EIC rate needs an
eligibility answer and, if eligible, a qualifying child count. Unclassified
earnings can still make that rate unavailable. Each refusal stops the
request. A vector can separately mark unsupported directions with `None`.

The combined calculation has **no upper limit** on wages, Medicare wages,
taxable or tax-exempt interest, ordinary dividends, long-term gains,
rental income, ISO adjustments or business profit. Eligibility and
form restrictions still apply. Inputs must survive decimal transport.
At $70,368,744,177,664 (2⁴⁶), adjacent binary64 results are $0.015625
apart, so some cents become indistinguishable.

The last rate changes depend on the form line, not the gross input.
The figures below are for 2026.

| Input | Last relevant thresholds in the covered calculation |
| --- | --- |
| Wages and other ordinary taxable income | The 37% bracket starts at taxable income of $640,600 single or head, $768,700 joint or surviving spouse, $384,350 separate. |
| Medicare wages and self-employment income | Additional Medicare tax starts above $250,000 joint, $125,000 separate, $200,000 otherwise. The Social Security base is $184,500 per owner. |
| Taxable interest, ordinary dividends, passive rental income and long-term gains | The 3.8% net investment tax uses the smaller of net investment income and MAGI above $250,000 joint or surviving spouse, $125,000 separate, $200,000 otherwise. |
| Tax-exempt interest | No ordinary bracket. The EIC investment ceiling is $12,200. For Social Security, the upper tier begins at $44,000 joint or $34,000 otherwise, with a special separate-together rule and a cap of 85% of benefits. |
| Long-term gains | The 20% band starts above $545,500 single, $579,600 head, $613,700 joint or surviving spouse, $306,850 separate. |
| ISO adjustments and other AMT income | The exemption runs out at $680,200 single or head, $1,280,400 joint or surviving spouse, $640,200 separate. The 28% band starts above $244,500 of ordinary AMT taxable income ($122,250 separate). |
| Business profit | The one-business wage and property limit finishes phasing in at pre-QBI taxable income of $403,500 + $150,000 joint, $201,775 + $75,000 separate, $201,750 + $75,000 otherwise. The minimum deduction can still apply. |

### Reading the provisional records

Every 2026 estimate is provisional until verified against final IRS
guidance. Form 1040 line 16 uses the November 24, 2026 draft instructions.
An estimate with only $60,000 of wages has one draft check, `OrdinaryRoute`.
The ordinary Medicare wage and charity conventions remain separate.

A check applies when a change in the draft text could affect the reported
figures, even if the final line is zero. The final Form 6251 instructions
cover AMT, including the exemption phaseout and Part III. When AMT uses
figures from a draft worksheet, its source still appears in the records.

Read `result.assumptions` for a single return. Each batch row carries the
same records as JSON strings in `assumptions`. A record with ID
`federal.provisional.<check>` names the draft edition, the calculation it
governs and the final IRS source to verify. Its value is the catalog check
name. A check drops out when retired from the packaged catalog.

```python
import tenforty as tf

result = tf.evaluate_return(year=2026, w2_income=60000)
for record in result.assumptions:
    if record.id.startswith("federal.provisional."):
        print(record.text)

detail = tf.marginal_rate(year=2026, w2_income=60000, with_assumptions=True)
print(detail.rate, detail.assumptions)
```

The [final-instruction checks](#what-still-needs-final-instructions)
identify the provisional calculations. A draft dependency carries through
to any total that uses it. For example, even a wage-only calculation
depends on the final Form 1040 line 16 method instructions (OrdinaryRoute).
The published Tax Table and EIC Table are checked separately.

Three inputs have their own sign-off blocks even before the final tax
calculation. Both claimable boxes await the 2026 Form 1040 instructions,
pages 36–38 (DependentDeduction). Social Security benefits await those
instructions for line 6 (SocialSecurityWorksheet). A provisional amount
can still be calculated for the subsets below.

### What the result assumes

Check the records when filing as head of household or qualifying surviving
spouse without claiming a dependent. The result also flags losses taken in
full, an increase to ordinary dividends to include qualified dividends, and
an unanswered credit question for a parent whose income allows the credit.
Enter gains and losses after prior-year carryovers.

A qualified pension stays outside net investment income. Tax-exempt
interest is treated as free of private activity bond adjustments. The
records flag these conventions when changing the treatment could affect tax.
When the business wage or property limit reduces the deduction, supply
`qbi_w2_wages` and `qbi_ubia` to replace the zero defaults.

### Selecting a return

| Input | Status | What the calculation accepts |
| --- | --- | --- |
| `year` | Subset | Pass the integer 2026 explicitly. |
| `filing_status` | Computes | Single, Married/Joint, Married/Sep, Head_of_House or Widow(er) for a qualifying surviving spouse. Status must already be established. |
| `state` | Subset | Optional for AK, FL, NV, SD, TN, TX, WA and WY. |
| `state_facts` | Refused | Leave unset or pass an empty tuple. No state detail applies to these estimates. |
| `dependent_exemptions` | Refused | State-only amount. Leave at zero. |
| `state_adjustment` | Refused | These state estimates have no adjustments. Leave at zero. |
| `backend` | Subset | Use auto or graph. OpenTaxSolver has no 2026 return. |
| `allow_unvalidated` | Refused | Cannot make an unavailable state or year selectable. Either Boolean value leaves the federal scope unchanged. |
| `on_error` | Computes | Scalar and batch estimates accept raise, warn and ignore. Unsupported returns raise under all three policies. |

### Income and investments

| Input | Status | What the calculation accepts |
| --- | --- | --- |
| `w2_income` | Computes | Enter total box 1 wages. The estimate uses that same total for Medicare wages (box 5). |
| `taxable_interest` | Computes | Schedule B line 4 to Form 1040 line 2b. Counts in investment income. |
| `tax_exempt_interest` | Subset | Line 2a without private activity bond adjustments. Counts for taxable benefits and the EIC investment limit. |
| `ordinary_dividends` | Computes | Total dividends on line 3b, including the qualified part. |
| `qualified_dividends` | Subset | Line 3a. If larger than the supplied total, raises line 3b to match. Requires the provisional line 16 worksheet. |
| `short_term_capital_gains` | Subset | Signed Schedule D line 7 total. A loss excludes either positive special-rate amount below. |
| `long_term_capital_gains` | Subset | Signed line 15 total including both special parts. Only the allowed net loss reaches 1040 line 7a and Form 8960. |
| `collectibles_gain` | Subset | Final Schedule D line 18 amount after the 28% Rate Gain Worksheet. Supply the result yourself. |
| `unrecaptured_section_1250_gain` | Subset | Final line 19 amount. Together with line 18 it cannot exceed the long-term gain. |
| `rental_income` | Subset | Fully allowed passive net rent or loss outside qualified business income (QBI). Passive loss limits can defer a loss to another year. Enter only the amount allowed this year under [Form 8582](https://www.irs.gov/pub/irs-pdf/i8582.pdf). A loss cannot reduce other EIC investment categories. The Form 461 screen below also applies. |
| `schedule_1_income` | Subset | Verified signed contribution to Schedule 1 line 9. No input applies the qualified business income deduction to S corporation or partnership income on Schedule K-1. The scalar estimate keeps lines 19 and 24a but leaves EIC undetermined for nonzero amounts unless ineligible. The full family worksheet requires confirmed nonnegative, non-earned income. |
| `incentive_stock_option_gains` | Subset | Form 6251 line 2i exercise adjustment with verified AMT facts. Excluded for claimable filers. |

The special-rate calculation depends on the Schedule D Tax Worksheet and
Form 6251 Part III. Net investment income tax (NIIT) depends on the
Form 8960 instructions. Confirm the investment character of each amount.
An aggregate gain does not identify a special election.

### Active businesses

| Input | Status | What the calculation accepts |
| --- | --- | --- |
| `self_employment_income` | Subset | One active Schedule C net amount. The scalar estimate uses zero covered wages for an unsplit joint business. Explicit joint households supply a split. |
| `filer_self_employment_income` | Subset | Joint filer's own net amount. Supply both owners' amounts and covered wages instead of a household profit. |
| `spouse_self_employment_income` | Subset | Spouse's own net amount. The spouse can own the only business or a second business. |
| `filer_social_security_wages` | Subset | Joint filer's box 3 plus box 7 across employers. The scalar estimate uses the full sum on Schedule SE line 8a. Explicit households require it to fit within box 5 and $184,500. |
| `spouse_social_security_wages` | Subset | Same limits for the spouse separately. A loss cannot offset the other spouse's Schedule SE income. |
| `qbi_w2_wages` | Subset | Verified wages paid by one business for Form 8995-A, separate from household wages. No allocation across two businesses. |
| `qbi_ubia` | Subset | Verified unadjusted basis immediately after acquisition of qualified property for that business. |
| `qbi_is_sstb` | Subset | For positive QBI above the applicable income threshold, identify whether the business provides [specified services](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf), such as health, law or accounting. Service treatment requires one business. |

With a joint split and wages, supply both covered amounts, including zero.
With no wages the scalar estimate treats omitted covered amounts as zero.
For a non-joint business it uses box 1 up to the wage base. Each owner's
Schedule SE line 9 floors the remaining wage base at zero.

Two businesses stop at the Form 8995 limit. Above that limit
the one-business calculation uses draft Form 8995-A. The surviving-spouse
threshold and how much service income counts toward the new minimum
still need confirmation. The minimum can cause tax to fall when profit
rises. A rate at that point does not measure the jump.

### Deductions and age

| Input | Status | What the calculation accepts |
| --- | --- | --- |
| `standard_or_itemized` | Subset | Standard, Itemized or Auto with Schedule A facts. Auto compares deductions and picks Standard on a tie unless a separate spouse itemizes. It does not minimize total tax. |
| `state_and_local_taxes` | Subset | Schedule A line 5d before the line 5e limit. Exclude these taxes from the other itemized amounts. |
| `federal_itemized` | Subset | Supply non-tax deductions for regular tax and AMT separately. The difference affects Form 6251 line 3 when itemizing. |
| `itemized_deductions` | Subset | Legacy non-tax total treated as equally deductible for AMT. A nonzero amount conflicts with federal_itemized. |
| `qualified_tips` | Subset | Eligible employee tips already in wages, Schedule 1-A Part II. Separate filers cannot claim the deduction. |
| `qualified_overtime` | Subset | Eligible premium included in wages, Part III. Together with tips cannot exceed wages. Separate filers cannot claim it. |
| `vehicle_loan_interest` | Subset | Verified qualifying interest, Part IV. The income reduction uses a full or partial increment. |
| `filer_65_or_older` | Computes | Born before January 2, 1962 for the 2026 age box. Also used for Schedule R and the Schedule 1-A senior deduction where eligible. |
| `spouse_65_or_older` | Subset | Married returns with eligible spouse facts. A separate filer gets a record of the assumed conditions below. |
| `filer_blind` | Computes | Standard deduction blindness addition. Does not establish age or disability eligibility. |
| `spouse_blind` | Subset | The same assumed conditions apply as for the spouse age box. |
| `filer_claimable_as_dependent` | Subset | Draft dependent worksheet for eligible single, head-of-household and separate filers. Requires verified status and no dependents, family credits, Schedule 1 other amount, Social Security benefits or ISO adjustment. |
| `spouse_claimable_as_dependent` | Refused | A positive box on a joint return needs the refund-only finding below. Other returns cannot select this box here. |

When a separate spouse itemizes, the standard deduction is zero and an
explicit Standard election is refused. When Standard is available and all
Schedule A amounts are zero, Auto selects Standard at every income.
Otherwise Auto and Itemized stop above the applicable section 68 threshold
pending final Schedule A guidance. The senior deduction is added back
for AMT. The other three Schedule 1-A deductions remain in the calculation.

### Children and other dependents

| Input | Status | What the calculation accepts |
| --- | --- | --- |
| `num_dependents` | Subset | Count claimed dependents including older children and parents. The EIC count can be larger or smaller. The retirement-only child calculation allows at most two, all eligible for the child credit. |
| `num_ctc_dependents` | Subset | Enter the qualifying children under 17 for Schedule 8812. The remaining dependents count on line 6. A noncustodial parent with a valid Form 8332 release can claim the child credit without counting that child for EIC. |
| `num_eitc_children` | Subset | Count EIC qualifying children independently under Schedule EIC. A custodial parent can still count a child after releasing the dependent claim. Only the table column stops at three. |
| `apart_last_six_months` | Subset | Did the spouses have different main homes throughout July 1 to December 31? This differs from the full-year Social Security question. |
| `separation_agreement_or_decree` | Subset | If they shared a main home during those months, did they have a qualifying separation document? |
| `separate_homes_at_year_end` | Subset | For the document route, were they in separate households on December 31? |
| `eitc_eligible` | Subset | Supply the other eligibility tests. False gives zero. An unanswered material question leaves line 27a undetermined while lines 19 and 24a remain available. |

With zero EIC children and verified eligibility, head of household and
qualifying surviving spouse use the same zero-child column as Single
([Publication 1040, p. 16](https://www.irs.gov/pub/irs-pdf/p1040.pdf)).
The age and other childless tests in [Publication 596, chapter 3](https://www.irs.gov/publications/p596)
apply. A married separate filer with zero qualifying children gets zero
under Rule 3. The EIC count already requires the child to have lived
with the filer for more than half the year. With a qualifying child,
[the separate-filer exception](../evidence-summary.md#separated-parents)
requires either different main homes for the last six months or a qualifying
document and separate households at year end. The statutory document list
includes a written separation agreement, a decree of separate maintenance
or related instrument, and a decree requiring support or maintenance payments.
Publication 596 describes this route more narrowly. Use the actual filing
status, which a decree may itself affect.

The record `federal.schedule_eic.separate_parent` identifies the route,
a decisive bar or the next answer needed. When eligibility is unanswered and the income tests allow a credit, the record names the missing answer. This includes a worker without children. When income rules out any
credit, a missing separation answer does not prevent a zero result.

Supply the qualifying child counts separately for each credit. The estimate excludes the refundable additional child tax credit. The EIC calculation checks earned income,
adjusted gross income (AGI) and investment income separately. The draft
EIC worksheets and Schedule 8812 credit limit and earnings instructions
can affect both credits.

### Retirement and benefits

| Input | Status | What the calculation accepts |
| --- | --- | --- |
| `ira_distributions` | Subset | Gross amount. Confirm a rollover or basis recovery for the untaxed part. |
| `taxable_ira_distributions` | Subset | Supply line 4b for any positive gross, including explicit zero if fully excluded. Cannot exceed gross. |
| `pensions` | Subset | Gross qualified-plan pension. Confirm the untaxed part is cost recovery under the Code and the pension is outside pre-retirement disability wages. |
| `taxable_pensions` | Subset | Supply line 5b for any positive gross, from zero through gross. No early-distribution tax may be due on either distribution type. |
| `unemployment_compensation` | Computes | Taxable Schedule 1 line 7 amount. Excluded from earned income and NIIT investment income. |
| `social_security_benefits` | Subset | Supply line 6a. The draft line 6 worksheet uses other income, exempt interest and eligible adjustments. Schedule R uses the untaxed portion. No lump-sum election. |
| `lived_with_spouse` | Subset | Married/Sep only. Answer whether you lived together at any time during the year. Required for positive benefits and when the answer can affect the elderly credit. |

Only the taxable distribution amounts enter AGI. A fully taxable
distribution can leave the printed gross line blank. The calculation
requires facts excluding additional distribution taxes and nonqualified
plan income. It assumes no separately excluded pension on Schedule R
line 13b. Check the distribution and benefits instructions below.

For a separate return, living together in January affects taxable benefits
and Schedule R even if you later separated. For EIC with a qualifying
child, establish whether you shared a home in the last six months.
If you did, the alternate route requires a qualifying agreement, instrument
or decree **and** separate households at year end.
A written agreement alone does not establish both facts.

### Limits on combining facts

The combined family calculation can include retirement income, benefits,
business income, investment gains and itemizing. A separate test of the
credit order applies dependent care, Schedule R, the saver's credit and
then the child credit against the available tax. It excludes retirement
and investment combinations. That test and wage-only health savings
account cases have extra questions in the reference below. They do not
add care, saver or health savings account inputs to the release contract.

### Potential excess business losses

[Form 461](https://www.irs.gov/pub/irs-pdf/f461.pdf) lines 14–16 use net
business losses above $256,000 ($512,000 joint). The $128,000 single-line
test in the [instructions](https://www.irs.gov/pub/irs-pdf/i461.pdf)
determines when to file the form. It does not limit the deduction.

The estimate nets both Schedule C amounts and includes potential losses
from rent and signed other income. Wages and capital losses stay out.
It cannot attribute unclassified gains to a business. If the rental loss
can put the return over the limit, the private worksheet requires
`RentalNotBusiness461` to exclude it, separately from passive loss
eligibility. The scalar estimate cannot supply this fact.
If the remaining possible loss exceeds the limit, preparation refuses
the signed other income. The calculation cannot add back an excess on
Schedule 1 line 8p.

## Finding all refused rows

A batch either returns every row or raises an error. For 2026 federal
estimate refusals, the error describes the first refusing row. Its
`details["refusals"]` lists the first reason for each refusing row, ordered
by zero-based position in the requested result, including repeated
combinations in a cross product. Each entry gives `row_index`, `code` and
`identifier`. Scalar calls have no row list. Routing errors such as
`state_year_unavailable` happen before estimation. Invalid inputs, released
input validation errors and engine failures also remain separate.

For example, inspect all the positions before retrying a zip batch.
Keep the original positions if you decide to run only the remaining rows.

```python
import tenforty as tf

wages = [50_000, 700_000, 60_000]
taxes = [0, 1, 0]
try:
    result = tf.evaluate_returns(
        year=2026, mode="zip", w2_income=wages, state_and_local_taxes=taxes
    )
except tf.UnsupportedReturnError as error:
    if "refusals" not in error.details:
        raise
    refused = {row["row_index"] for row in error.details["refusals"]}
    keep = [i for i in range(len(wages)) if i not in refused]
    if keep:
        remaining = tf.evaluate_returns(
            year=2026, mode="zip",
            w2_income=[wages[i] for i in keep],
            state_and_local_taxes=[taxes[i] for i in keep],
        )
```

## Decisions on omitted facts · 2026-12-28

The scalar estimate describes a scenario. Its records do not certify
facts about a particular household.

A separate filer claiming the extra standard deduction for a spouse's
age or blindness gets a record of the conditions assumed. The spouse had
no gross income, files no return and cannot be claimed as a dependent.
Any net QBI loss carries a notice that the estimate does not track its
carryforward.

- **Active business.** The estimate assumes material participation for
  each Schedule C owner. It records that treatment for the QBI minimum
  and the exclusion from net investment income. An explicitly passive
  business remains outside this path.
- **Business type.** Positive QBI above the filing-status threshold
  requires an explicit `qbi_is_sstb`. Omitting it differs from supplying
  `False`.
- **Itemized deductions.** Supply regular and AMT amounts after their own
  limits and before section 68. The calculation must apply the overall
  reduction only once. Returns requiring that step remain blocked pending
  final instructions and independent verification.
- **Rental losses.** A potential excess business loss still requires
  rental classification for Form 461. Passive-loss treatment alone
  cannot establish it.
- **Charity and special elections.** The estimate uses zero on line 12f
  with the standard deduction. It models current-year Social Security
  benefits and ordinary investment treatment. The explicit worksheet
  path refuses a known line 12f claim, lump-sum benefit election or
  Form 4952 election. The aggregate scalar inputs cannot identify them.

Three claimable cases remain outside the estimate.

- **Joint return with either spouse claimable.** The inputs cannot
  establish filing solely for a refund. Whose earned income belongs on
  the worksheet also remains unresolved.
- **Claimable surviving spouse.** The draft dependent worksheet omits
  this filing status from its line 3 base amounts.
- **Claimable filer with unearned income above $2,700.** Form 8615 may
  require parental tax information. The screen conservatively includes
  adults and does not let losses in other categories hide positive income.

## Planning rates

A plain 2026 call returns a number or a dictionary and emits one
`tf.ProvisionalRateWarning`. Pass `with_assumptions=True` for
`tf.MarginalRateResult` with `.rate` or `tf.MarginalRatesResult` with
`.rates`. Both have `.assumptions` and omit that warning. For 2024 and
2025 the option returns existing conventions without 2026 draft records.

Rate details include checks used at the point and those entered by the
increasing direction. At the simplified QBI threshold, for example,
the point can use Form 8995 while an extra dollar of wages would require
Form 8995-A. The vector reports the union across available directions.

Private planning rates estimate the local change in a selected output
per additional dollar of one supported input. For wages the dollar goes
to the primary earner, with spouse pay fixed. Boxes 1 and 5 rise together, preserving
any difference between wages and Medicare wages. Where covered wages
follow pay, they rise with box 1 up to the Social Security wage base.
Separately supplied covered wages stay fixed. It follows the exact arithmetic
used for the return and converts the resulting rate to a float once.
An unavailable direction is refused individually or shown as missing
in a group of rates.

- Increasing gross IRA or pension distributions holds the taxable part
  fixed. Increasing the taxable part holds gross fixed until the entire
  distribution is taxable. At that point, including a first taxable
  dollar, gross and taxable rise together. An income solve changes only
  the requested amount, so it stops at the other amount. A taxable
  amount cannot exceed gross.
- An extra dollar of legacy itemized deductions increases regular and
  AMT deductions together. A structured split keeps its own amounts.
- At a continuous tie, compare the changes for an increase in the input.
  A minimum follows the smaller slope and a maximum the larger. Brackets
  and continuous phase-outs use the segment approached.
- The Tax Table uses the approached row and the bracket rate at its
  midpoint. Rounding the calculated tax passes through the underlying
  slope. A small raise may leave your reported tax unchanged.
- Other floors, including stepped reductions, contribute zero slope.
  Conditional calculations follow the approached branch, using the
  planning direction if the actual first-order change is zero. The
  slope omits jumps at the QBI minimum or credit eligibility cutoffs.
  At such a jump, compare the two complete returns instead.

## Solving for income

Use `on_step="closer"` to find the nearer result when no cent between
two amounts gives the target. Below $100,000 of taxable income the Tax
Table moves in steps, so skipped targets are common. By default the
solver raises an error with both neighbours. This example varies wages
and holds the other arguments fixed.

```python
import tenforty as tf

answer = tf.solve_for_income(
    20_000, year=2026, taxable_interest=500,
    on_step="closer", with_assumptions=True,
)
print(answer.value, answer.output_value, answer.hit, answer.residual)
print(answer.assumptions, answer.step, answer.step_assumptions)
```

**What moves.** Only the argument named by `for_input` changes. The default
is `w2_income`. Each trial recalculates the whole return, including wage
boxes inferred from pay, deductions, credits and provisional checks.
Explicit facts such as a spouse's covered wages stay fixed. Use any filing
status, federal only or with AK, FL, NV, SD, TN, TX, WA or WY.

You can vary federal dollar inputs for wages, business income (aggregate
or by owner), covered wages, QBI wages or property, interest, dividends,
gains and their special parts, rental and other income, ISO gains, gross
or taxable distributions, benefits, unemployment, tips, overtime,
vehicle interest, state and local taxes or the legacy itemized amount.
Use `tf.guide(year=2026)` for the exact names. Counts, elections, structured
facts, raw graph names and `state_adjustment` are unsupported. Target
`total_tax` (default), any determined federal dollar output, or
`federal_tax_bracket` in percentage points. State fields and effective
rates are unavailable as targets.

**Which answer.** The grid runs from $0 through $2,097,152 in whole cents.
Tips and overtime must fit within wages, special gains within long-term
gains, and taxable distributions within gross. These constraints narrow
the interval. The solver tries the supplied input first if in range,
then scans upwards across the endpoints, that input and powers of two
starting at $1,024. It bisects the first sampled crossing in either
direction. On a flat output it searches for the lower edge on that branch. Credits can make tax fall, so a lower answer may exist on another branch. If no crossing appears, it uses
the remaining budget to refine both sides of sampled peaks and troughs
nearest the target. The public output must be
within 0.000001 of the target on fresh evaluation, comparing their
shortest round-trip decimal representations.

A credit can rise and fall. A tax table can give many wages the same tax.
The result need not be the lowest or only solution. A `no_bracket` error
means the sampled values missed a crossing. A fixed refusal such as an unavailable state stops immediately.
Other refused probes give no indication which way tax moved. The solver
searches up to the boundary from each admissible side and continues at
later samples. It never treats two points across a gap as a step.
A region between two refused samples may go unsearched.

The budget is 128 evaluations including two slots reserved for replay.
If the search fails after a refusal, the first refusal keeps its code,
`details["axis"]` and `details["trial_income"]`. Supplying a missing fact
may allow an answer. Check `details["refusals"]` and the message for
skipped trials and budget exhaustion. On success the warning mentions
any refused probes. In the detailed result, `refusals` lists each trial's
axis, income, code and identifier.

**Steps and records.** If adjacent cents straddle the target, both are
evaluated again. By default `GraphSolverError` with code
`bracket_exhausted` gives both inputs, outputs and records in
`details["neighbours"]`. With `on_step="closer"`, the closer output wins
and the lower input breaks ties. This choice is local. Another income
may hit the target exactly.

A plain success emits one `ProvisionalSolveWarning` for the draft IRS
instructions. It returns a float or, with `on_step="closer"`, a
`SolveResult` even on a hit. With `with_assumptions=True`, you get a
`ProvisionalSolveResult` without that warning. Its `assumptions` belong
to the selected income. On a step, `step_assumptions` gives both sets
in increasing income order. Inspect `search_range` and `sampled` to see
the bounds and actual trials, including replay. [2024 and 2025 solving](../exact-solver-runtime.md) also searches for the lower edge of a flat output, using adjacent floating-point amounts.

## Public argument rehearsal

Rule names identify admission and omission checks. Only applicable conventions and requested but undetermined fields produce records. Defaults follow each argument. Records describe estimate conventions and do not certify caller facts. Departure marks a difference from 2025. Decided marks the omission policies adopted on 2026-12-28.

| Record or rule | Question and arguments | Treatment | Decision |
|---|---|---|---|
| `route` | Which year and state, if any, should the estimate cover? `year=2025`, `state=None`, `backend='auto'`, `state_facts=None`, `state_adjustment=0.0`, `allow_unvalidated=False`, `on_error='raise'` | Select 2026 explicitly. Use auto or graph. Optional state estimates cover AK, FL, NV, SD, TN, TX, WA and WY only. Omit state detail and adjustments. OTS is unavailable. All three error policies preserve support refusals. Unvalidated opt-in cannot enable a state or year. | Departure |
| `status` | Which filing status applies to your full-year resident return? `filing_status='Single'` | Estimate a full-year resident return with the stated filing status and amounts already allocated. Omitted status means Single. | Convention |
| `scope` | How much taxable interest, tax-exempt interest and incentive stock option income do you have? `dependent_exemptions=0.0`, `taxable_interest=0.0`, `tax_exempt_interest=0.0`, `incentive_stock_option_gains=0.0` | Exclude additional income, adjustments, AMT preferences, repayments, care, HSA, saver and other unmodeled taxes and credits. Leave dependent_exemptions at zero for 2026. | Convention |
| `federal.form_1040.line_12f.no_charity` | Are you claiming a charitable deduction without itemizing? | The standard deduction estimate excludes charitable contributions on line 12f. A known claim requires a separate calculation. | Decided 2026-12-28 |
| `federal.schedule_a.line_18.component_limits` | Have you applied each deduction's own limits before the overall limit? | The estimate uses the supplied regular and AMT amounts after component limits and before section 68. Returns needing the overall reduction remain outside scope. | Decided 2026-12-28, Departure |
| `federal.form_8995.line_16.material_participation` | Did each business owner materially participate? | The estimate models each Schedule C owner as materially participating for the active QBI minimum and the Form 8960 line 4b exclusion. | Decided 2026-12-28 |
| `federal.form_1040.line_6b.current_year_benefits` | Did you elect special treatment for lump-sum benefits or investment interest? | The estimate uses current-year benefits and ordinary investment treatment. It excludes a lump-sum benefit election and a Form 4952 election. | Decided 2026-12-28 |
| `medicare` | What are your total W-2 box 1 wages? The estimate uses this total for box 5. `w2_income=0.0` | Use household box 1 as total box 5. The model needs only their totals for Medicare tax. | Convention |
| `federal.schedule_se.line_8a.capped_wages` | How much business profit or loss and Social Security wages belong to each spouse? `self_employment_income=0.0`, `filer_self_employment_income=None`, `spouse_self_employment_income=None`, `filer_social_security_wages=None`, `spouse_social_security_wages=None` | One Schedule SE on unsplit profit. Count capped wages for a nonjoint owner and no covered wages for an unsplit joint business. With a split and wages, require each owner's box 3 plus box 7 total across employers. With zero wages omitted amounts are zero. Each Schedule SE applies its own wage base. A sole nonzero profit or loss identifies its owner. | Convention |
| `payroll` | Do you need a refund estimate or the refundable child credit? | Leave line 28 undetermined. Do not estimate payroll withholding or a refund. | Convention |
| `federal.form_1040.line_12e.spouse_not_itemizing` | Which deduction will you take, and who qualifies for the extra age or blindness amounts? For 2026, age 65 or older means born before January 2, 1962. `standard_or_itemized='Auto'`, `filer_65_or_older=False`, `spouse_65_or_older=False`, `filer_blind=False`, `spouse_blind=False` | Auto compares deduction amounts and takes Standard on ties. Separate filers must choose Itemized if required. Otherwise assume Standard available. The estimate treats the age and blindness flags as qualifying boxes. | Convention |
| `living` | If filing separately, did you live with your spouse at any time during the year? `lived_with_spouse=None` | Require lived_with_spouse for positive benefits or a contingent age credit on separate returns. | Convention |
| `children` | How many dependents do you claim, and how many qualify for the child tax credit? `num_dependents=0`, `num_ctc_dependents=None` | When no subset is supplied, the estimate treats every dependent as a qualifying child with a valid work-authorized Social Security number. The remainder qualifies for ODC. Neither count determines EIC. | Convention |
| `federal.form_1040.line_27a.missing_eligibility_or_count` | Are you eligible for the earned income credit, how many children qualify, and if filing separately which separation test applies? `eitc_eligible=None`, `num_eitc_children=None`, `apart_last_six_months=None`, `separation_agreement_or_decree=None`, `separate_homes_at_year_end=None` | Use the independent EIC child count, capped at three only for table lookup. True covers the other eligibility rules, including childless Rule 11. For a positive childless credit with every relevant adult marked 65 or older, the estimate assumes at least one was born on January 1, 1962. Separate filers need a qualifying child and either different main homes throughout July to December or a qualifying document and separate households at year end. A decisive bar gives zero. Leave line 27a undetermined when a missing answer could change it. | Convention |
| `federal.schedule_e.line_26.passive_rental` | How much net rent and other Schedule 1 income do you have? Enter only rental losses allowed this year after passive loss limits. No input applies the business deduction to S corporation or partnership income on Schedule K-1. `rental_income=0.0`, `schedule_1_income=0.0` | Use allowed net passive rent with no investment expenses. Other income is outside investment income. Refuse potential excess business losses without the Form 461 classification. | Decided 2026-12-28, Departure |
| `federal.form_1040.line_27a.unclassified_earnings` | Does your other income include earnings? | The other income total does not identify earnings. Leave line 27a undetermined when EIC would otherwise be calculated. Keep the nonrefundable credit and total tax. | Departure |
| `federal.form_8995.line_2.domestic_business` | Is the business a specified service trade or business (for example, health, law, accounting or consulting), and what wages and property qualify for the business deduction? `qbi_is_sstb=None`, `qbi_w2_wages=0.0`, `qbi_ubia=0.0` | Use domestic regular-method Schedule C with allowed losses, no carryovers and supplied expensed wages and qualified basis. Require explicit SSTB status for positive QBI above the income threshold. Report omitted business wages or property when zero limits the deduction. Refuse two businesses requiring 8995-A. | Decided 2026-12-28, Departure |
| `federal.schedule_d.line_16.equal_amt_basis` | What dividends and capital gains do you have, including qualified dividends and special-rate gains? `ordinary_dividends=0.0`, `qualified_dividends=0.0`, `short_term_capital_gains=0.0`, `long_term_capital_gains=0.0`, `collectibles_gain=0.0`, `unrecaptured_section_1250_gain=0.0` | Use final eligible components and equal AMT basis without Form 4952 adjustments. Total dividends include the qualified portion. | Convention |
| `federal.schedule_a.line_5e.no_exclusions` | What state and local taxes and other deductions would you claim if you itemized? `federal_itemized=None`, `itemized_deductions=0.0`, `state_and_local_taxes=0.0` | No excluded income added to SALT MAGI. Allow the legacy non-tax total equally for AMT unless a structured split is supplied instead. | Convention |
| `federal.schedule_r.line_13b.qualified_distributions` | What benefits and distributions did you receive, and how much of each IRA distribution and pension is taxable? `ira_distributions=0.0`, `taxable_ira_distributions=None`, `pensions=0.0`, `taxable_pensions=None`, `unemployment_compensation=0.0`, `social_security_benefits=0.0` | Require taxable portions for positive distributions. Estimate qualified plans with rollover or basis recovery, no additional distribution taxes, no disability wages or credit and zero Schedule R line 13b. | Convention |
| `federal.schedule_1a.line_44.eligible_amounts` | How much eligible tip income, overtime premium above regular pay and vehicle loan interest do you have? Include only the premium for overtime. `qualified_tips=0.0`, `qualified_overtime=0.0`, `vehicle_loan_interest=0.0` | Use qualified amounts only. Tips and overtime are included in wages. | Convention |
| `claim` | Can another taxpayer claim you or your spouse as a dependent? `filer_claimable_as_dependent=False`, `spouse_claimable_as_dependent=False` | Claimable flags default to false. Refuse joint claims by either spouse, surviving spouse claims and claimable unearned income over $2,700. Claimable with benefits, other income or ISO also awaits evidence. | Decided 2026-12-28, Departure |

<!-- Generated by scripts/generate_federal_preview.py -->

## What still needs final instructions

These checks block sign-off even where a calculation already runs.
The IRS links point to the current editions. Check the tax year on
each document before relying on it.

| Review item and IRS source | What to verify for 2026 |
| --- | --- |
| [CreditEarnings](https://www.irs.gov/pub/irs-pdf/p503.pdf) | Check final Pub 503 against Form 2441 instructions p. 4 for a Schedule C profit below the Schedule SE filing floor. Include it per draft Pub 503 p. 12. Verify earned income against final 1040 Worksheet B and Schedule 8812 instructions. |
| [OrdinaryRoute](https://www.irs.gov/pub/irs-pdf/i1040gi.pdf) | Verify line 16 method selection and the Qualified Dividends and Capital Gain Tax Worksheet against final 2026 instructions. |
| [ChildCreditLimit](https://www.irs.gov/pub/irs-pdf/i1040s8.pdf) | Compute line 13 from the applicable credit limit worksheets in final 2026 Schedule 8812 instructions. |
| [EarnedIncome8812](https://www.irs.gov/pub/irs-pdf/i1040s8.pdf) | Verify Schedule 8812 line 18a from the final instructions before relying on line 28. |
| [BusinessDeduction](https://www.irs.gov/pub/irs-pdf/i8995.pdf) | Verify the surviving-spouse threshold of $201,750 versus the joint $403,500. Compute line 13b using final 2026 Form 8995 and instructions. Verify the draft line 11 calculation, aggregation before applying 20% and a single return-level minimum. Reconcile Rev. Proc. 2025-32 section 2.12 with 26 USC 199A(i). Verify that $1,000 of aggregate active QBI gates only the $400 minimum and that the minimum can exceed pre-QBI taxable income. Confirm each spouse uses only their own covered wages, both half-tax deductions sum on Schedule 1 line 15 and each reduces its own business basis. |
| [BusinessPhaseIn](https://www.irs.gov/pub/irs-pdf/i8995a.pdf) | Verify Schedule A scaling of QBI, wages and UBIA before the Part II limits and Part III phase-in. Confirm the surviving-spouse threshold of $201,750 versus the joint $403,500. Resolve whether 199A(i) tests SSTB income after the 199A(d)(3) reduction or full QBI for the $400 minimum on lines 40 and 41. Currently use reduced QBI. |
| [ItemizedWorksheet](https://www.irs.gov/pub/irs-pdf/i1040sca.pdf) | Recheck final Schedule A lines 5e and 18, the SALT worksheet and overall deduction limitation. |
| [ScheduleDWorksheet](https://www.irs.gov/pub/irs-pdf/i1040sd.pdf) | Verify the Schedule D Tax Worksheet including lines 21, 28 and 47. |
| [InvestmentNIIT](https://www.irs.gov/pub/irs-pdf/i8960.pdf) | Check plan and unemployment exclusions. Verify MAGI and passive rental losses against final instructions. Check that active Schedule C income enters line 4a and is excluded on line 4b. |
| [EICLookup](https://www.irs.gov/pub/irs-pdf/i1040gi.pdf) | Check Step 5 and the second lookup on AGI, plus Worksheet B treatment of each business above and below the Schedule SE stop. Use the EIC Table in Publication 1040 (2026), pp. 16–27. |
| [DistributionLines](https://www.irs.gov/pub/irs-pdf/i1040gi.pdf) | Verify fully taxable and partial distributions on lines 4a/b and 5a/b, disability pension routing and Schedule 1 line 7 against final instructions. |
| [DependentDeduction](https://www.irs.gov/pub/irs-pdf/i1040gi.pdf) | Verify pp. 36-38, the dependent worksheet and the zero standard deduction when a separate spouse itemizes. Refuse either claimable joint filer pending refund-only and earned income rules, a claimable surviving spouse pending line 3, and claimable filers above $2,700 unearned income pending Form 8615 support. |
| [SocialSecurityWorksheet](https://www.irs.gov/pub/irs-pdf/i1040gi.pdf) | Verify the line 6d checkbox and Social Security Benefits Worksheet lines 1 through 18 against final instructions and Pub 915 Worksheet 1. |
| [GainNIIT](https://www.irs.gov/pub/irs-pdf/i8960.pdf) | Check the allowed capital loss transferred from Form 1040 line 7a to Form 8960 line 5a. |

## Confirmation reference

Only the questions for the selected household and income sources apply.
Some alternatives are mutually exclusive. Answer from your records.
An unknown answer cannot establish a required fact.

| Confirmation | What you confirm |
| --- | --- |
| `AcceptDraft8995` | The filer accepts provisional Form 8995 lines 11–18, including the income limit and active QBI minimum. |
| `AcceptDraft8995A` | The filer accepts provisional Form 8995-A lines 2–41 and Schedule A, including service business scaling and the minimum. |
| `AcceptDraftGainWorksheets` | The filer accepts the provisional Form 1040 line 16 gain worksheets and their transfers to Form 6251 Part III. |
| `AcceptDraftScheduleA` | The filer accepts provisional Schedule A lines 5e and 18 pending final instructions on the tax cap and overall limit. |
| `AcceptProvisional8812` | The filer accepts the draft Schedule 8812 line 13 credit limit and line 18a earnings instructions. |
| `AcceptProvisionalCreditEarnings` | The filer accepts provisional earnings rules for Schedule 8812 line 18a, EIC Worksheet B and, when applicable, Form 2441 lines 4–5. |
| `ActiveNonfarmNonSSTB` | The active Schedule C business is nonfarm and is not a specified service trade or business for Form 8995. |
| `ActualWagesOnlyNoDeemedIncome` | Form 2441 lines 4 and 5 use actual wages with no deemed income for a student or disabled spouse. |
| `AgeRouteOnlyNoDisabilityCredit` | Schedule R eligibility rests only on age. No disability claim or disability income enters line 11. |
| `AllCTCChildrenAlsoEIC` | Every child on Schedule 8812 line 4 is also a qualifying child for Form 1040 line 27a, before the three-child table cap. |
| `AllCarePersonsIncluded` | All qualifying persons on Form 2441 line 2 are included in the supplied Schedule 8812 line 4 count. |
| `AllOwnersEligibleEveryMonth` | Every reported HSA owner was eligible to contribute in each month used for Form 8889 line 3, with full-year eligibility. |
| `AmountsEligibleAndFullyAllowed` | Schedule 1 lines 5 and 9 reflect allowable amounts after applicable limits. Schedule 1-A amounts meet the eligibility tests before the form's caps and phase-outs. |
| `AtLeast18` | For Form 8880 eligibility this person was born on or before January 1, 2009. |
| `AtLeastOneFilerAge25Through64` | The filer or, on a joint return, at least one spouse is age 25 through 64 at year end. |
| `BeforeSection68` | Both supplied non-tax amounts are after component-specific limits but before any overall section 68 reduction. |
| `Box5EqualsBox1CoveredWagesCappedAnnualFICA` | For each earner W-2 boxes 1 and 5 agree, Social Security wages equal box 1 capped at $184,500 and annual boxes 4 and 6 use 6.2% of capped wages and 1.45% of Medicare wages, each rounded half up to cents. |
| `CareAndDependentCreditsOnly` | Form 1040 lines 19–21 include only Schedule 8812 and Form 2441 credits. No refundable credits are claimed. |
| `CarePaidForWorkNoBenefits` | Form 2441 line 2 covers qualified care for work or job search, without reimbursements, prior-year expenses or Part III benefits. |
| `CareSaverAndDependentCreditsOnly` | Form 1040 lines 19–21 include only Schedule 8812, Form 2441 and Form 8880 credits. No refundable credits are claimed. |
| `ChildrenDidNotProvideHalfSupport` | No child provided half or more of their own support. |
| `ChildrenEmploymentSSNsByDueDate` | Each child has an SSN valid for employment issued by the return due date, including extensions. |
| `ChildrenInUSHomeAllYear` | Each child lived with the filer in the United States all year, counting qualifying temporary absences. |
| `ChildrenYoungerUnmarriedUSCitizens` | Each child is an unmarried US citizen younger than the filer or a joint spouse. |
| `ClaimApplicableRefundableCredits` | The return claims the earned income credit and the additional child tax credit whenever each applies. |
| `ClaimableStatusVerified` | Another taxpayer can claim this filer under Form 1040 box 12a. The filer verified that status independently of whether anyone files a claim. |
| `ClaimedChildOrStepchild` | The filer claims their child (including an adopted child) or stepchild among the qualifying children on Schedule 8812 line 4. A foster child alone does not qualify. |
| `CodeWForCurrentYearOnly` | Form 8889 line 9 uses only 2026 employer contributions reported under W-2 box 12 code W. |
| `CountedPriorDistributionsOnly` | Form 8880 line 4 includes all and only countable distributions after 2023 through the filing deadline including extensions, shared across columns when the joint-year rule applies. |
| `CoveredWagesEqualCappedBox1` | Schedule SE line 8a equals this owner's W-2 box 1 capped at the $184,500 Social Security wage base. |
| `CustodyAllocationsVerified` | Schedule 8812 lines 4 and 6 reflect any valid Form 8332 release. Schedule EIC follows residence and competing claims independently of the release. |
| `DeferralsAlreadyExcludedFromBox1` | W-2 box 1 already excludes eligible pretax deferrals. The supplied payroll boxes include their applicable payroll tax amounts. |
| `DeferralsExcludedFromBox1Only` | Form 8880 line 2 deferrals reduce W-2 box 1 but remain in Medicare wages and in Social Security wages up to the wage base. |
| `DomesticNonfarm` | The reported Schedule C activity is a domestic nonfarm business for Schedule SE line 2 and the section 199A deduction. |
| `EICDisallowedOnly` | A current EIC disallowance under Pub 596 chapter 5 bars line 27a. Schedule 8812 credits remain available and no Form 8862 is required. |
| `EachW2Boxes1And3And5Equal` | On each W-2, boxes 1, 3 and 5 are equal. Boxes 4 and 6 must equal 6.2% and 1.45% of that earner's wages respectively, each rounded half up once to cents for the year. |
| `EligibleDependentsOnly` | Every dependent claimed on the return meets the applicable dependent tests. |
| `EligibleForBasicDeductionOnly` | The filer qualifies for the basic standard deduction with no additional amount for either spouse's age or blindness. |
| `EligibleHeadOfHousehold` | The filer meets all head of household tests, including the home cost and qualifying person tests. |
| `EligibleQualifiedDividends` | Form 1040 line 3a includes only dividends eligible for preferential rates after holding-period and other qualification tests. |
| `EligibleSaversNoDistributions` | Each Form 8880 line 2 contributor was born by January 1, 2009, meets the form's nonstudent test and is not claimed on another return. Neither spouse has a countable line 4 distribution. |
| `EligibleUnrelatedLicensedCenter` | Form 2441 line 1 identifies an eligible unrelated care center that meets applicable licensing rules. |
| `EmploymentSSNByDueDate` | This filer has an SSN valid for employment issued by the return due date, including extensions. |
| `EmploymentSSNsAndUSHomeAllYear` | For Form 1040 line 27a, each filer has an employment-valid SSN by the due date including extensions and a US main home throughout the year. |
| `FamilyAllocationConfirmed` | Both spouses agree to the reported family HSA allocation on Form 8889 line 6. |
| `FilingStatusConfirmed` | The filer qualifies for the selected filing status. |
| `FinalScheduleDComponents` | Schedule D lines 7 and 15 include applicable carryovers. Lines 18 and 19 are the final worksheet amounts included in the long-term gain. |
| `FixedCoverageAllYear` | Each owner's self-only or family HDHP coverage on Form 8889 line 1 was unchanged throughout 2026. |
| `JointEligibleInDeathYear` | The filer could have filed jointly in the year of death, whether or not they did. |
| `LossesFullyAllowed` | Schedule C losses carried to Schedule 1 line 3 are deductible in full after any applicable loss limitations. |
| `MAGIEqualsAGI` | Form 8960 line 13 modified AGI equals Form 1040 line 11b. |
| `MaterialParticipation` | Each owner materially participates in the reported business for the active QBI minimum on Form 8995 line 16 or Form 8995-A line 40 and the Form 8960 line 4b exclusion. |
| `NetSSA1099NoRepaymentOrLumpSumElection` | Form 1040 line 6a is the net Social Security amount from Form SSA-1099 box 5, without repayments or a lump-sum election. |
| `NoAdditionalDeductions` | No additional deductions, including non-itemizer charity on Form 1040 line 12f or Schedule 1-A deductions for tips, overtime, car loan interest or seniors. |
| `NoAdditionalMedicareOrRailroadWithholding` | No W-2 includes Additional Medicare Tax or railroad retirement withholding. |
| `NoAdjustments` | There are no adjustments to income on Schedule 1. |
| `NoArcherMSA` | No Archer MSA contributions reduce Form 8889 line 5 through line 4. |
| `NoBusinessWagesOrUBIA` | No section 199A W-2 wages or qualified property basis enters Form 8995-A lines 4 and 7. |
| `NoCapitalGainDistributions` | No capital gain distributions enter Schedule D line 13 or Form 1040 line 7a. |
| `NoCarLoanInterest` | No vehicle loan interest deduction on Schedule 1-A Part IV. |
| `NoCarryovers` | No prior qualified business loss or REIT or partnership loss enters Form 8995 lines 3 and 7. |
| `NoChildJointReturnOrCompetingClaim` | No child filed a joint return and nobody else has a competing claim to a child. |
| `NoChurchIncome` | Schedule SE line 5a has no church employee income. |
| `NoCommunityAllocation` | The reported Form 1040 income and deductions need no community-property allocation on Form 8958. |
| `NoCommunityDomicile` | Neither spouse was domiciled in AZ, CA, ID, LA, NV, NM, TX, WA or WI at any time during the year. |
| `NoCooperativeREITOrPTP` | No cooperative adjustment, qualified REIT dividend or publicly traded partnership item affects Form 1040 line 13b. |
| `NoCredits` | Form 1040 lines 19–21 and refundable credit lines 27a–31 include no credits. |
| `NoCreditsBeyondAgeAndChildOrOtherTaxes` | Only Schedule R and Schedule 8812 credits may apply on Form 1040 lines 19–21 and 28. No other credits or unreported additional taxes apply. |
| `NoCreditsBeyondAgeOrOtherTaxes` | Only the age-based Schedule R credit may apply on Form 1040 lines 19–21. There are no refundable credits or additional taxes outside the supplied facts. |
| `NoCreditsOrOtherTaxes` | No credits or additional taxes apply beyond the amounts computed for this return on Form 1040 lines 17–24a and 27a–31. |
| `NoDependents` | The return has no dependents. |
| `NoDisabilityOrNontaxableBenefits` | No disability income or untaxed benefits affect Form 1040 line 1h or Schedule R lines 11 and 13, apart from separately confirmed exclusions outside line 13. |
| `NoDisallowanceOrForm8862` | This filer has no applicable credit disallowance, claim ban or Form 8862 requirement. |
| `NoDistributions` | No HSA distribution needs reporting on Form 8889 Part II. |
| `NoDoubleCounting` | Each dependent is counted once, in only one Schedule 8812 category. |
| `NoEarlyDistributionTax` | No additional tax on early distributions is due on Form 5329 Part I or Schedule 2 line 8. |
| `NoElectiveCommunityRegime` | Neither spouse elected community property treatment, including in Alaska, Tennessee or South Dakota. |
| `NoExcludedPuertoRicoIncome` | No income from Puerto Rico is excluded. |
| `NoExemptInterestOrAdjustments` | Form 1040 line 2a and Schedule B line 3 are zero. The line 1 interest needs no other adjustment. |
| `NoForeignAccountOrTrust` | Schedule B Part III requires no foreign account or foreign trust disclosure. |
| `NoForeignTaxCredit` | No foreign tax credit is claimed. |
| `NoForm1062` | Form 1062 does not apply. |
| `NoForm2555` | No filer files Form 2555. |
| `NoForm4137Tips` | There are no tips reportable on Form 4137. |
| `NoForm4563` | No income is excluded under Form 4563. |
| `NoForm4952OrBasisDifference` | No Form 4952 election reduces preferential income and no AMT basis difference changes Schedule D amounts for Form 6251 Part III. |
| `NoForm4972` | No tax from Form 4972 is included. |
| `NoForm8919Wages` | There are no wages reportable on Form 8919. |
| `NoForm8958Allocation` | No community income or deduction allocation applies to either spouse. |
| `NoForm8978` | There is no adjustment from Form 8978. |
| `NoIncome` | This spouse has no income to report on Form 1040 lines 1–8. |
| `NoInvestmentIncome` | The household has no investment income. |
| `NoJointVenture` | The Schedule C activity involves no joint venture or division of a shared business between spouses. |
| `NoLine12fCharity` | No non-itemizer charitable deduction on Form 1040 line 12f. |
| `NoLine8Adjustments` | No foreign or territorial income exclusion increases Form 8880 line 8 above Form 1040 line 11a. |
| `NoMedicareForOwners` | No HSA owner was enrolled in Medicare during any month used for Form 8889 line 3. |
| `NoMissedDistributionTax` | No missed required distribution creates excise tax on Form 5329 Part IX. |
| `NoNomineeAmounts` | All interest and dividends on Schedule B lines 1 and 5 belong to the filers, with no amounts held as nominee. |
| `NoOptionalMethodsOrExemptions` | Neither the optional methods in Schedule SE Part II nor a self-employment tax exemption applies. |
| `NoOtherAMTItems` | No other alternative minimum tax adjustments or preferences apply. |
| `NoOtherAdjustments` | Schedule 1 line 26 includes only adjustments computed from the supplied HSA or business facts. |
| `NoOtherAgeOrBlindBoxes` | Only the supplied age or blindness boxes apply on Form 1040 line 12d. |
| `NoOtherBusiness` | No other business contributes profit or loss to Schedule 1 line 3 or Schedule SE. |
| `NoOtherCredits` | Only the Form 8880 credit on Schedule 3 line 4 is claimed on this return. |
| `NoOtherCreditsClaimed` | No other credits claimed, including the Form 2441 care credit on Schedule 3 line 2. |
| `NoOtherCreditsOrTaxes` | All credits and additional taxes on Form 1040 lines 17–24a and 27a–31 are covered by the selected groups. |
| `NoOtherEICChildren` | There are no other qualifying children for the earned income credit. |
| `NoOtherEarningsOrAdjustments` | No other earnings or adjustments change Form 1040 line 27a or Schedule 8812 line 18a. |
| `NoOtherIncomeOrAdjustments` | All Form 1040 lines 1–8 income and Schedule 1 Part II adjustments are accounted for by the supplied facts. |
| `NoOtherQBIOrCarryovers` | Forms 8995 and 8995-A have no QBI items or carryovers outside the supplied Schedule C businesses and related adjustments. |
| `NoOtherScheduleRExclusions` | There are no other nontaxable pensions, annuities or disability amounts to include on Schedule R line 13b. |
| `NoOtherTaxes` | No additional taxes apply beyond those computed for this household. |
| `NoOtherTaxesBeyondSEAndMedicare` | Schedule 2 includes only the computed Schedule SE tax on line 4 and Form 8959 tax on lines 11 and 17b. |
| `NoPartIII` | No failure of a testing period requires income or additional tax on Form 8889 Part III. |
| `NoPartIIIBenefits` | No dependent care benefits, including W-2 box 10 amounts, require Form 2441 Part III. |
| `NoPassiveQBI` | The rental or passive amounts on Schedule 1 line 5 contribute no qualified business income to Form 8995 or 8995-A. |
| `NoPreRetirementDisabilityPension` | No pension payment belongs on Form 1040 line 1h as disability pay before minimum retirement age. |
| `NoPriorExcess` | There is no prior-year HSA excess to report on Form 5329 Part VII line 42. |
| `NoPuertoRicoResidency` | No filer was a Puerto Rico resident during the year. |
| `NoQBICarryoversOrOtherQBIItems` | The only Form 1040 line 13b inputs are the reported business profits and their deductible SE tax adjustments, with no QBI loss carryover. |
| `NoQBIOrCarryovers` | No current qualified business income or prior loss carryover enters Form 1040 line 13b or Form 8995. |
| `NoQualifiedFunding` | No qualified HSA funding distribution enters Form 8889 line 10. |
| `NoQualifyingChildForEIC` | There is no qualifying child for the earned income credit. |
| `NoRailroadCompensation` | No filer received railroad retirement compensation. |
| `NoReclassifiedWages` | No wage amount on Form 1040 line 1 is reclassified as Schedule C business income. |
| `NoRegisteredDomesticPartnership` | Neither spouse was in a registered domestic partnership during the year. |
| `NoReimbursementsOrCarryovers` | No reimbursement, prior-year expense or carryover changes Form 2441 lines 2–3 or 9b. |
| `NoSALTExclusions` | No foreign or territorial exclusions increase MAGI for the Schedule A line 5e state and local tax limit. |
| `NoSchedule1AOrCharity` | There is no Form 1040 line 12f charitable deduction or Schedule 1-A line 44 deduction. |
| `NoSchedule2Line1z` | Schedule 2 line 1z is zero. |
| `NoScheduleJ` | The return does not use Schedule J income averaging. |
| `NoTips` | No tips affect W-2 box 7 or Schedule SE line 8a. |
| `NoUnreportedSpouseCoverage` | All spousal HDHP coverage affecting Form 8889 lines 3 and 6 is reported. |
| `NoW2` | This person's Form 1040 line 1a includes no W-2 wages. |
| `NoWorksheetExclusionsOrSpecialAdjustments` | Pub 915 Worksheet 1 has no excluded income on line 5 and requires no special adjustments or alternate worksheet. |
| `NonTaxAmountsNetOfComponentLimits` | The non-tax amounts for Schedule A line 18 and Form 6251 line 3 already reflect each component's own limits. |
| `NotAnEICChild` | This filer is not another taxpayer's qualifying child for the earned income credit. |
| `NotBlind` | This filer does not qualify for the additional standard deduction for blindness. |
| `NotClaimable` | Nobody else can claim this filer as a dependent. |
| `NotClaimed` | No other taxpayer claims this person as a dependent for 2026 under the Form 8880 eligibility test. |
| `NotRemarriedByYearEnd` | The filer did not remarry through December 31, 2026. |
| `NotStudent` | This person was not a full-time student or full-time farm trainee under the Form 8880 five-calendar-month test. |
| `OneActiveDomesticQualifiedNonSSTB` | Exactly one active domestic business generates qualified income for Form 1040 line 13b and it is not a specified service business. |
| `OneActiveDomesticQualifiedNonSSTBEach` | Each spouse has one active domestic qualified business for Form 1040 line 13b and neither is a specified service business. |
| `OneDomesticPayerPerTypeAtMost` | Schedule B lines 1 and 5 each have at most one payer, located in the United States. |
| `OneW2` | This filer has exactly one W-2. |
| `OnlyClaimedOwnChildrenUnder17` | The only dependents are the filer's own children, all claimed on this return and under age 17 at year end. |
| `OnlySameEligibleChildrenForCTCAndEIC` | The only dependents are the same eligible children for Schedule 8812 line 4 and Form 1040 line 27a. |
| `OnlyVerifiedCTCChildren` | All dependents qualify for Schedule 8812 line 4, with identifiers verified and no other dependents on line 6. |
| `OrdinaryCoveredWagesOnly` | W-2 box 5 includes only ordinary wages subject to both Medicare and Social Security, with box 3 capped at the annual wage base. |
| `OrdinaryWagesOnlyNoCombatClergyOrExcludedPay` | Form 1040 line 1a includes all wages used for EIC, including any separately supplied qualified tips. No unreported tips, combat pay, clergy pay, household employee pay, Medicaid waiver payments or excluded pay change EIC earnings. |
| `OtherIncomeIsNoninvestment` | The supplied Schedule 1 line 9 other income contributes nothing to Form 8960 Part I. |
| `OtherLine9NonEarned` | The supplied Schedule 1 line 9 amount contributes no earnings to Form 1040 line 27a or Schedule 8812 line 18a. |
| `PaidOverHalfHomeCosts` | The filer paid more than half the cost of keeping up the home in 2026. |
| `PassiveRentAndNoInvestmentExpenses` | Schedule 1 line 5 is fully allowed passive rental income or loss on Form 8960 line 4a. No expenses or allocable taxes remain for Part II. |
| `PrimaryHasHSA` | The primary filer owns the HSA reported on Form 8889 Part I. |
| `ProviderNameAddressEINAndPaymentVerified` | The provider name, address, EIN and amount paid on Form 2441 line 1 have been verified. |
| `ProvisionalEarnedIncomeConfirmed` | The supplied Schedule 8812 line 18a earned income equals the sum of all W-2 box 1 wages. |
| `ProvisionalLimitConfirmed` | The supplied Schedule 8812 line 13 limit equals Form 1040 line 18 less all applicable prior Schedule 3 credits, including care on line 2 and savings on line 4, floored at zero. |
| `ProvisionalLine13bConfirmed` | The supplied Form 1040 line 13b is the independently verified provisional QBI deduction for this return, including the taxable income limit. |
| `QualifiedPlansOnly` | The supplied IRA and pension amounts are from qualifying plans excluded from Form 8960 line 3. |
| `QualifyingChildrenUnder13DuringCare` | Each person on Form 2441 line 2 was a qualifying child under 13 when care was provided. |
| `QualifyingRothAndCodeDOnly` | Form 8880 lines 1–2 contain only eligible Roth IRA contributions and W-2 box 12 code D deferrals. |
| `RegularNonfarmSEOnly` | Schedule SE Part I reports only regular nonfarm self-employment earnings from Schedule C. |
| `RegularSEMethod` | Schedule SE Part I uses the regular method, with no optional method, exemption or church employee income. |
| `RentalNotBusiness461` | None of the rental loss on Schedule 1 line 5 is attributable to a trade or business for section 461(l). Form 461 line 11 removes the loss from the business calculation. |
| `RequiredIDsValid` | The filers and claimed dependents have the identification numbers required for the credits claimed. |
| `ResidentAllYear` | For the entire tax year, was this filer a US citizen or US tax resident without relying on a spouse election under section 6013(g) or (h)? Check residency start and end dates. Exclude dual-status and Form 1040-NR returns. |
| `SameChildHomeAllYear` | That same child lived with the filer in their home all year. Count temporary absences for school, vacation, business or medical care. Exclude cases relying on the exceptions for birth, death, adoption, placement or kidnapping. |
| `SameChildrenForCTCAndEIC` | The same children qualify for the child tax credit and the earned income credit. |
| `ScheduleCLine31Only` | Form 1040 income consists only of Schedule C line 31 profit through Schedule 1 line 3. |
| `SeparateSoleOwners` | Each spouse separately owns the business on that spouse's Schedule C and reports its profit on their own Schedule SE line 2. |
| `SignedLine9Verified` | The signed Schedule 1 line 9 contribution is verified after exclusions and loss limits, with no overlap with separately supplied income. |
| `SoleOwnerOnly` | The named spouse alone owns the business whose Schedule C line 31 enters Schedule SE line 2. |
| `SpouseDiedIn2024Or2025` | The spouse died in 2024 or 2025. |
| `SpouseDoesNotItemize` | The spouse does not itemize. Form 1040 box 12b is clear. |
| `SpouseItemizes` | The separately filing spouse itemizes, so Form 1040 box 12b applies and the standard deduction is zero. |
| `SpouseNoGrossIncomeNotFilingNotClaimable` | For the spouse's Form 1040 line 12d boxes, the spouse had no gross income, files no return and cannot be claimed by another taxpayer. |
| `SpouseNotItemizing` | The separately filing spouse does not itemize. Form 1040 box 12b is clear. |
| `StandardDeduction` | The return uses the standard deduction. |
| `StatusAndStandardDeductionVerified` | The selected Form 1040 filing status is correct and the filer qualifies for the standard deduction on line 12e under the supplied boxes. |
| `StatusVerified` | Form 1040 filing status has been verified, including any qualifying person and household costs it requires. |
| `USMainHomeAllYear` | This filer's main home was in the United States all year. |
| `Under65` | This filer is under age 65 at year end. |
| `Under65NotBlindNotClaimable` | For every filer, Form 1040 boxes 12a and 12d for dependency, age and blindness are clear. |
| `UntaxedIRAIsRolloverOrBasis` | Any IRA amount omitted from Form 1040 line 4b is a rollover or recovery of basis under the Internal Revenue Code. |
| `UntaxedPensionIsCodeCostRecovery` | The difference between gross pension income and Form 1040 line 5b is recovery of cost under the Code and adds nothing to Schedule R line 13b. |
| `VerifiedBusinessWagesAlreadyExpensed` | The qualifying W-2 wages on Form 8995-A line 4 are verified business wages already deducted in figuring Schedule C profit. |
| `VerifiedChildAndOtherDependentCounts` | Each dependent is eligible, identified and counted once on Schedule 8812 line 4 or line 6. |
| `VerifiedEICChildCount` | The full qualifying child count for Form 1040 line 27a has been verified under Schedule EIC, including relationship, age, residency and competing claims. |
| `VerifiedQualifiedPropertyBasis` | Form 8995-A line 7 uses verified unadjusted basis immediately after acquisition of qualified property allocable to the business. |
| `W2AndScheduleCLine31Only` | Form 1040 income consists only of W-2 wages on line 1a and Schedule C line 31 profit through Schedule 1 line 3. |
| `WagesAndOrdinaryInvestmentIncomeOnly` | Form 1040 income consists only of line 1a wages, line 2b interest and line 3b dividends with zero qualified dividends on line 3a. |
| `WagesOnly` | All income on the return consists of W-2 wages. |
| `WorkRelatedCarePaidAndIncurredThisYear` | Form 2441 line 2 column d includes only expenses paid and incurred during 2026 so the filers could work or seek work. |
