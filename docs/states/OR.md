# Oregon (Form OR-40, 2024 and 2025)

Graph computes Oregon Form OR-40 for full-year residents in 2024 and 2025,
and the default, `backend="auto"`, sends these returns to graph. OTS also has an Oregon
program for 2024 and 2025, used with `backend="ots"`; it accepts no state
facts. No
backend computes Oregon before 2024. The state facts model is
`state_facts.OR`.

## Social Security benefits

For `social_security_benefits`, the graph subtracts the amount included in
federal adjusted gross income (Form 1040 line 6b) on Form OR-40 line 11.
See the [2024 instructions](https://www.oregon.gov/dor/forms/FormsPubs/form-or-40-inst_101-040-1_2024.pdf)
and [2025 instructions](https://www.oregon.gov/dor/forms/FormsPubs/form-or-40-inst_101-040-1_2025.pdf).
Oregon still uses federal AGI and federal tax to limit its federal tax subtraction.

## Quick start

Use this for a full-year Oregon resident. `state_total_tax` is Form OR-40 line
31 (after the exemption credit, before refundable credits); Portland-area local
income and transit taxes are not included.

Oregon lets you itemize on Schedule OR-A even when you take the federal
standard deduction — pass `state_facts.OR(itemized_deductions=...)` whenever
your Oregon itemized deductions beat the Oregon standard deduction:

```python
from tenforty import evaluate_return, state_facts

result = evaluate_return(
    year=2025,
    state="OR",
    filing_status="Single",
    w2_income=60_000,
    state_facts=state_facts.OR(itemized_deductions=5_000),
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

See [Required facts](#required-facts) for federal itemized expenses, Schedule 1
income, and tax-exempt interest.

## What each result means

| Result field | OR-40 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 7, federal adjusted gross income. Oregon has no Oregon AGI line; additions and subtractions come after it (lines 8-15) | not a tax |
| `state_taxable_income` | Line 19, Oregon taxable income: line 15 (income after additions and subtractions) less the deduction on line 18, floored at 0. Separate filers follow the spouse’s election when supplied | not a tax |
| `state_tax_bracket` | The rate-chart bracket that holds line 19 | not a tax |
| `state_total_tax` | Line 31: line 20 tax less the exemption credit (line 25), not below 0 | After the exemption credit, the only standard credit the inputs determine. Before the political contribution credit (line 26), the Schedule OR-ASC standard and carryforward credits (lines 27 and 30, including the credit for tax paid to another state), and every payment and refundable credit (lines 32-39: the 2025 kicker, the earned income credit, the Oregon Kids Credit, the working family household and dependent care credit). **Portland-area local income taxes and transit taxes are not included** |

Every entry is whole dollars, 50 cents rounding up (instructions p. 14, "Don't
enter cents"). Line 20 uses the tax tables below $50,000 of taxable income
and the rate charts at or above it (instructions, "Tax tables" and "Tax rate
charts"). Graph prices the **published table row**, not the rate schedule:
each $100 row is priced at its midpoint with each bracket's increment rounded
to the dollar, which reproduces every one of the published rows in both
columns for both years (`tests/oregon_graph_test.py` checks all of them
against the transcribed tables in `docs/validation/derivations/or-*-tax-table.csv`).
At or above $50,000 graph applies the chart formula ($4,073 plus 8.75% over
$50,000 for a single filer in 2024, $4,065 in 2025; $3,774 or $3,756 for the
joint chart) and rounds the result.

Oregon starts from federal AGI, so wages are federal W-2 box 1 and a federal
capital loss, carryover included, is already in it. Line 10 subtracts federal
income tax: Form 1040 line 22 (after nonrefundable credits, so after the
child tax credit) less excess advance premium tax credit repayment, plus
income-tax-only Schedule 2 lines 8, 16 and 17, less the American Opportunity
credit (and, for 2025, the refundable adoption credit) and the premium tax
credit; the earned income credit is not subtracted (federal tax liability
subtraction worksheet). It is capped at $8,250 (2024) or $8,500 (2025),
half for married filing separately; the first step down takes effect at
$125,000 ($250,000 joint, head of household, qualifying surviving spouse) of
federal AGI, with each lower endpoint included, falling by a fifth per $5,000
($10,000) step and reaching 0 at $145,000 ($290,000) (Table 4). Graph reads line 22 and the American Opportunity credit from its
federal return; the inputs carry no premium tax credit or Schedule 2 line 8,
16 or 17 tax. Self-employment tax, Additional Medicare Tax and net investment
income tax are not federal income tax for this line and are not subtracted.

The exemption credit (line 25) is $249 (2024) or $256 (2025) for the filer, a
spouse on a joint return and each of `num_dependents`, when federal AGI is
$100,000 or less (single, married filing separately) or $200,000 or less
(all others); above that it is 0 (exemption credit worksheet). A qualifying
surviving spouse claims no exemption for the deceased spouse.

The standard deduction (line 17) is $2,745 single, $5,495 joint, $2,745
married filing separately, $4,420 head of household and $5,495 qualifying
surviving spouse for 2024; $2,835, $5,670, $2,835, $4,560 and $5,670 for 2025
(Table 5). `filer_65_or_older` (line 17a) and `spouse_65_or_older` (line 17c)
each add $1,200 for a single filer or head of household and $1,000 for every
other status. The spouse box counts on a joint or separate return, as on the
federal return; tenforty refuses `spouse_65_or_older` on the other statuses.

On a separate return, the $1,000 increase for a spouse’s age assumes the
spouse had no gross income and is not another taxpayer’s dependent.
The OR-40 instructions say “you or your spouse” on page 16 in
[2024](https://www.oregon.gov/dor/forms/FormsPubs/form-or-40-inst_101-040-1_2024.pdf)
and [2025](https://www.oregon.gov/dor/forms/FormsPubs/form-or-40-inst_101-040-1_2025.pdf).
[ORS 316.695(7)(a)(B)](https://www.oregonlegislature.gov/bills_laws/ors/ors316.html)
requires eligibility under [IRC section 151(b)](https://www.law.cornell.edu/uscode/text/26/151).
Check `or.or_40.line_17c.spouse_eligibility` in `assumptions` when Oregon
uses this increase, even if you itemize federally. The record does not
appear when Oregon itemizes.

For 2025 Oregon subtracts the federal deductions for qualified tips, qualified
overtime compensation and qualified passenger vehicle loan interest that the
federal return claims (Schedule OR-ASC codes 390, 391 and 392; Publication
OR-17, 2025, "Other items"). Graph takes them from federal Schedule 1-A lines
13, 21 and 30. The federal senior deduction is not among them and is not
subtracted.

## Earned income credit

`state_total_tax` stops before the refundable earned income credit on Oregon OR-40
line 36 in 2024 and line 37 in 2025 ([2024](https://www.oregon.gov/dor/forms/FormsPubs/form-or-40_101-040_2024.pdf) and [2025](https://www.oregon.gov/dor/forms/FormsPubs/form-or-40_101-040_2025.pdf)).
Oregon can allow a credit for filers using an ITIN.

The graph reports `or.earned_income_credit.not_included`
for a positive federal credit unless the state screen rules it out. With
dependents and an unanswered federal credit question, it also reports a
possible credit if the federal income tests allow one. This check uses the
stated EIC child count, or the dependent count for the check alone. Supply
`eitc_eligible` and, if eligible, `num_eitc_children` to determine the federal
amount. A state-only claim can go unreported. Check the state return separately.
With `eitc_eligible=True` and no child count, the graph checks all possible
EIC table columns even when you claim no dependents. It reports a possible
credit if any column passes the income and state screens.

## Changes for existing callers (2026-12-18)

- **New refusal on graph and auto, federal itemized expenses without
  Schedule OR-A** (the maintainer's decision, 2026-12-18): a nonzero
  `federal_itemized`, `itemized_deductions` or `state_and_local_taxes` now
  needs `state_facts.OR(itemized_deductions=...)` unless
  `standard_or_itemized="Standard"`. Before, Oregon silently took its
  standard deduction. Example, 2025 single, wages $60,000,
  `federal_itemized=FederalItemized(regular_tax=30000, amt=30000)`: before
  $4,142; now refused, and with a Schedule OR-A amount of $20,000, $2,641
  (federal tax $3,365, line 15 $56,635, line 18 $20,000, line 19 $36,635,
  table row 36,600-36,700 column S $2,897, less $256).
- **New refusals on graph and auto:** a nonzero `schedule_1_income` without
  `taxable_other_income`, and a nonzero `tax_exempt_interest` without
  `taxable_exempt_interest`. Before, the first taxed Social Security and
  Oregon refunds in it in full, and the second left other states' bond
  interest untaxed (with `state.tax_exempt_interest.not_added`). Example,
  2025 single, wages $60,000, `schedule_1_income=10000` that is all taxable
  Social Security: before, $4,711; now refused, and with
  `taxable_other_income=0`, $3,836 (federal AGI $70,000, federal subtraction
  $6,855, Social Security $10,000 subtracted, line 19 $50,310, chart $4,092,
  less $256).
- **Age 65 lowers Oregon tax.** The line 17 boxes were ignored. 2025 single,
  wages $60,000, `filer_65_or_older=True`: before $4,076, now $3,971 (line 15
  $55,885 after the $4,115 federal subtraction, line 17 $4,035, line 19
  $51,850, chart $4,227, less $256).
- **2025 tips, overtime and car loan interest lower Oregon tax.** 2025 single,
  wages $60,000, `qualified_tips=5000`: before $4,044, now $3,603 (line 19
  $47,690, table row 47,600-47,700 column S $3,859, less $256).
- **OTS now receives dependents and the age boxes** (tenforty-3nvf). On OTS
  (`backend="ots"`), 2025 single, wages $60,000, two dependents: before $4,377,
  now $3,865, as graph (line 19 $56,490, chart $4,633, less 3 x $256).
- **OTS refuses the 2025 Schedule 1-A amounts** (`qualified_tips`,
  `qualified_overtime`, `vehicle_loan_interest`); it
  used to ignore them (tenforty-s48h.119).
- New assumption records, listed below.
- The browser calculator now declines an Oregon return with nonzero
  `schedule_1_income`, as it does for Michigan: it has no input for
  `taxable_other_income`.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.OR(taxable_other_income=...)` | `schedule_1_income` is nonzero | Oregon subtracts Social Security and tier 1 railroad benefits in federal AGI (line 11), an Oregon income tax refund (line 12) and other Schedule OR-ASC subtractions such as tier 2 railroad benefits. It does not subtract unemployment, gambling winnings, or other states' or local refunds. Give the part Oregon taxes; 0 is allowed; it cannot be negative or exceed a positive `schedule_1_income` (it must be 0 when that is not positive). The rest is subtracted. |
| `state_facts.OR(itemized_deductions=...)` | `federal_itemized`, `itemized_deductions` or `state_and_local_taxes` is nonzero, unless `standard_or_itemized="Standard"` | Schedule OR-A line 23. It rebuilds the federal itemized deductions without Oregon income tax or Oregon withholding (line 5), with income and property taxes limited to $10,000 for 2024 and $40,000 for 2025 (half for married filing separately, line 9); the federal inputs do not separate Oregon income tax. Oregon takes the larger deduction on line 18 unless a separate filer supplies the spouse’s election. 0 is valid when nothing is deductible for Oregon. As for Virginia, the requirement applies to every return with itemized expenses under `"Auto"`, including one whose federal return ends up taking the standard deduction: Oregon's standard deduction is small, so such expenses can still matter. |
| `state_facts.OR(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Oregon adds interest and dividends on other states' and their subdivisions' bonds (Schedule OR-ASC addition code 158); Oregon bonds stay exempt. The federal amount does not say which state issued them. 0 is allowed; it cannot exceed `tax_exempt_interest`. |

A missing fact raises `UnsupportedInputError` naming the field and why it is
needed, and saying that 0 is valid.

## Optional facts

- `state_facts.OR(spouse_claims_itemized_deductions=...)` (married filing
  separately only): True if your spouse itemizes on their Oregon return, False
  if the spouse takes the standard deduction. OR-40 instructions, Table 5: married filing separately $2,745 (2024) or $2,835 (2025) "If spouse claims standard deduction", 0 "If spouse claims itemized deductions", "even if the standard deduction is more than your itemized deductions." The table states only the spouse-itemizes direction; False is read as the other: if this return itemized, the spouse's standard deduction would be 0. True makes this return
  itemize (`itemized_deductions`, 0 when absent) even below the standard
  deduction; False makes it take the standard deduction even when itemizing
  would be larger. Absent, the larger is taken and
  `or.itemized_deductions.separate_spouse_consistent` is reported. It is the
  spouse's Oregon election, not the federal one (`standard_or_itemized`)
  (review decision, 2026-12-19, tenforty-s48h.131).
- `state_facts.OR(itemized_deductions=...)` on a return with
  `standard_or_itemized="Standard"`: the same Schedule OR-A amount. Oregon
  takes the larger deduction unless a separate filer supplies the spouse’s
  election. If your spouse itemizes, omitting your amount gives you zero.

## Assumptions reported

- `or.itemized_deductions.zero_assumed` (graph, married filing separately).
  When the spouse itemizes on a separate Oregon return
  (`spouse_claims_itemized_deductions=True`), the standard deduction is
  unavailable. If you omit your own itemized amount, the estimate uses zero
  on Form OR-40 line 16. Pass
  `state_facts.OR(spouse_claims_itemized_deductions=True, itemized_deductions=...)`
  with your amount. An explicit zero clears the record.

Each appears in `result.assumptions` only where it can change the result.

- `or.itemized_deductions.separate_spouse_consistent` (graph): on a married
  filing separately return without `spouse_claims_itemized_deductions`, the
  larger of the prepared itemized amount and the standard deduction is taken,
  assuming the spouse made the same choice (OR-40 instructions, Table 5). Reported on every such
  return, even with nothing itemized, because the spouse's election binds this
  one: if the spouse itemizes, this return must itemize even below the
  standard deduction ($2,745 (2024) or $2,835 (2025) too much deducted at most); if the spouse takes
  the standard deduction, so must this return. Pass
  `state_facts.OR(spouse_claims_itemized_deductions=...)` to compute the
  actual case; either value ends the record.
- `or.schedule_or_asc.code_315.us_obligation_interest_taxed`, on a return with
  `taxable_interest` or `ordinary_dividends` and Oregon tax (both engines):
  Oregon subtracts interest and dividends from U.S. government bonds and notes
  (Schedule OR-ASC code 315). No input separates them, so none is subtracted;
  tax is too high by the marginal rate, 4.75% to 9.9%, on such income
  (tenforty-s48h.91).
- `or.local_income_tax_not_included`, on a graph return whose Oregon taxable
  income is above $125,000 (single, married filing separately) or $200,000
  (joint, head of household, qualifying surviving spouse): two Portland-area
  income taxes start there, filed on separate returns with the City of
  Portland Revenue Division and not computed. A full-year resident of the
  Metro district owes the Supportive Housing Services tax, 1% of Oregon
  taxable income above the threshold (Form MET-40); a full-year Multnomah
  County resident owes the Preschool for All tax, 1.5% above it plus another
  1.5% above $250,000 or $400,000 (Form MC-40). Both use full-year residents'
  Oregon taxable income and the same filing-status groups (City of Portland
  Revenue Division, Personal Income Tax Filing and Payment Information). A
  single Multnomah County resident in the Metro district with $200,000 of
  Oregon taxable income owes $750 of Metro tax and $1,125 of Preschool for All
  tax on top of `state_total_tax` (tenforty-s48h.121).
- `or.schedule_or_a.itemized_deductions_not_supplied`, on a graph return with
  `standard_or_itemized="Standard"`, Oregon tax, no `itemized_deductions`,
  and a federal Schedule A total above the Oregon standard deduction: Oregon
  took its standard deduction. Tax may be too high by the marginal rate on
  the difference. Below the standard deduction it is not reported, since
  Schedule OR-A (the federal amounts less Oregon income tax) cannot beat it,
  except for a 2025 filer whose federal SALT limit is phased down above
  $500,000 of MAGI while Oregon's $40,000 limit is not.
- `or.ots.schedule_1_income.taxed`, on an OTS return with `schedule_1_income`:
  OTS keeps all of it in Oregon income.
- `or.ots.schedule_or_a.itemized_deductions_not_used`, on an OTS return
  whose largest itemized input (`itemized_deductions`, `state_and_local_taxes`
  or `federal_itemized`) exceeds the Oregon standard deduction (Table 5 plus
  the age-65 boxes): the OTS map passes no Schedule OR-A amount, so OTS takes
  the standard deduction.
- `state.tax_exempt_interest.not_added`, on an OTS return with
  `tax_exempt_interest`: OTS accepts no state facts and adds nothing.

## Inputs refused or not read

- `schedule_1_income` and `tax_exempt_interest` are refused on graph without
  their facts; each fact is refused above its federal amount. Federal
  itemized expenses are refused without `itemized_deductions` unless
  `standard_or_itemized="Standard"`.
- `spouse_65_or_older` is refused on single, head of household and qualifying
  surviving spouse returns (no spouse box), on every state.
- `dependent_exemptions` and `state_adjustment` are refused when nonzero on
  graph. OTS still ignores `state_adjustment` for Oregon; auto, which sends
  Oregon to graph, refuses it.
- On OTS, 2025 `qualified_tips`, `qualified_overtime` and
  `vehicle_loan_interest` are refused (tenforty-s48h.119).
- `standard_or_itemized` decides the federal deduction only. For separate
  filers, the spouse’s Oregon election controls when supplied.
- These are raw graph inputs only, 0 from the public inputs: the other
  additions (lines 8-11 in the graph's own numbering: other-state interest
  beyond the fact, prior-year federal tax, depreciation, other), the other
  subtractions (Oregon refund, U.S. interest, Social Security, federal and
  military pension, other), the political contribution and other credits, and
  other Oregon taxes.

## Outside the state total in 2024 and 2025

The result flags the kicker for 2025 because the estimate has no prior-year
Oregon tax amount. See line 32 of [2025 OR-40](https://www.oregon.gov/dor/forms/FormsPubs/form-or-40_101-040_2025.pdf).
The [2024 form](https://www.oregon.gov/dor/forms/FormsPubs/form-or-40_101-040_2024.pdf)
uses that line for withholding.

## Known gaps

Sizes are rough; the marginal rate is 4.75% to 9.9%.

- **Filer someone can claim as a dependent**: the state's own rule for such
  a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records
  `state.claimable_dependent.provision_not_researched`. On the graph the
  federal limit reaches this return only through the federal income tax it
  subtracts.
- **2025 kicker (surplus credit), OR-40 2025 line 32.** 9.863% of the
  filer's 2024 total Oregon personal income tax liability (tax before credits
  other than the credit for tax paid to another state; instructions, "Oregon
  surplus (kicker)"), claimed like a payment, so `state_total_tax` (line 31)
  is right without it. A filer with $4,000 of 2024 Oregon tax gets about $395
  back. It needs the 2024 return, which the 2025 inputs do not carry. There is
  no kicker on 2024 returns (tenforty-s48h.122).
- **Other refundable credits**, also outside line 31: the Oregon earned
  income credit, 9% of the federal earned income credit, or 12% when the
  youngest dependent is under 3 (line 37); the Oregon Kids Credit, $1,000
  (2024) or $1,050 (2025) per dependent under 6, up to five, for qualifying
  income up to $25,750 (2024) or $26,550 (2025) and phased out by $30,750 or
  $31,550, not on a separate return (line 38); the working family household
  and dependent care credit and the other Schedule OR-ASC section F credits
  (tenforty-s48h.122).
- **Portland-area and transit taxes** (tenforty-s48h.121): Metro Supportive
  Housing Services and Multnomah County Preschool for All, reported above.
  Also the statewide transit tax, 0.1% of wages, which an employer normally
  withholds (Form OR-STI when one does not), and the TriMet and Lane Transit
  District self-employment taxes on self-employment earnings in those
  districts (Forms OR-TM and OR-LTD). None is computed.
- **U.S. obligation interest** (Schedule OR-ASC code 315; tenforty-s48h.91):
  reported above.
- **Schedule OR-A** on a forced-standard return without the fact: reported
  above.
- **Blindness and disability** (tenforty-s48h.120): the line 17b and 17d
  blind boxes ($1,200 or $1,000 each, about $105 of tax) and the severe
  disability and qualifying-disabled-child exemptions (lines 6a, 6b and 6d,
  $249 or $256 each when federal AGI is $100,000 or less) are not applied;
  tax is overstated by those amounts when they apply. `filer_blind` or
  `spouse_blind` records
  `or.or_40.line_17.blind_standard_deduction_not_applied` and
  `or.or_40.line_6.severe_disability_exemption_not_applied`.
- **Credit for tax paid to other states** (tenforty-s48h.93), a Schedule OR-ASC
  standard credit: not computed; up to the Oregon tax on the income taxed
  elsewhere.
- **Other credits and subtractions the inputs cannot carry**
  (tenforty-s48h.123): the political contribution credit (line 26, up to $50,
  or $100 joint, for federal AGI up to $75,000 or $150,000); the Schedule
  OR-ASC standard credits such as the retirement income credit; the federal
  pension subtraction and other Schedule OR-ASC subtractions (pensions are not
  an input). A filer whom someone else can claim as a dependent has a smaller
  standard deduction and no regular exemption; there is no input for that.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| Dependents (line 6c) and age boxes (17a, 17c) | Passed since 2026-12-18 (tenforty-3nvf); same figures | Computed | OR-40 lines 6c, 17 and 25 |
| `schedule_1_income` | All taxed; `or.ots.schedule_1_income.taxed` | Exempt part subtracted; `taxable_other_income` required | Lines 11-13 |
| `tax_exempt_interest` | Not added; `state.tax_exempt_interest.not_added` | Other-state part added; `taxable_exempt_interest` required | Schedule OR-ASC code 158 |
| Itemized deductions | Standard deduction; `or.ots.schedule_or_a.itemized_deductions_not_used` above line 17 | `itemized_deductions` required with itemized expenses (unless forced Standard) | Line 16, Schedule OR-A |
| 2025 tips, overtime, car loan interest | Refused | Subtracted | Schedule OR-ASC codes 390-392 |
| Line 20 pricing | Table rows priced differently by up to $5.88; chart increments rounded, up to $2 (2024) or $3.50 (2025) | Published table row; chart formula rounded once | `tests/parity/state_parity_policy.py` (`OR_TAX_TABLE_TOLERANCE`, `OR_RATE_CHART_TOLERANCE`) |
| Portland-area taxes record | Not reported | Reported above the threshold | Needs line 19, which OTS rows do not report back for assumptions |
| State facts | Not accepted | All three | Graph-only facts |

## Decisions

1. **Schedule 1 income and tax-exempt interest need the Oregon part**
   (review decision, 2026-12-18; lines 11-13 and Schedule OR-ASC code 158).
   The names and condition ids match the other states; 0 is valid.
2. **The age-65 boxes are computed from `filer_65_or_older` and
   `spouse_65_or_older`** (review decision, 2026-12-18; line 17 instructions).
   The spouse box follows the federal rule for a separate return.
3. **The 2025 Schedule 1-A deductions are subtracted from the federal return**
   (review decision, 2026-12-18; Publication OR-17, "Other items").
4. **Oregon itemized deductions are required with federal itemized
   expenses, as Virginia's are** (the maintainer, 2026-12-18), unless the
   federal standard deduction is forced. On such a forced-standard return the
   fact is optional and its absence is reported only where the federal
   itemized total exceeds Oregon's standard deduction (review decision,
   2026-12-18, after the AGY release audit).
5. **Portland-area taxes are reported, not computed, and only above their
   threshold** (review decision, 2026-12-18), as Michigan reports its city
   tax, since they cannot apply below it.
6. **The kicker and the other refundable credits are documented, not
   reported, and the kicker has no input** (the maintainer, 2026-12-18). They do not change
   `state_total_tax`, which is line 31, before payments and refundable
   credits.
7. **The OTS map passes dependents and the age boxes** (review decision,
   2026-12-18, tenforty-3nvf): our mapping layer, not OTS's tax logic; OTS
   then agrees with graph.
8. **Married filing separately computes the spouse's election from an
   optional fact, reported when absent** (review decision, 2026-12-19,
   tenforty-s48h.131; OR-40 instructions, Table 5). The fact is the spouse's state election,
   separate from the federal `standard_or_itemized`, because the state
   chooses its deduction on its own. It is optional rather than required so
   that no separate return that computes today starts to refuse.

Evidence: [official fixtures](../validation/state-fixtures/OR-2024-2025.md),
[source derivation and Table 4](../validation/derivations/or-2024-2025.md),
[no-surprises derivation](../validation/derivations/or-no-surprises-2024-2025.md).
