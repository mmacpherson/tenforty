# Virginia (Form 760, 2024 and 2025)

Graph computes Virginia Form 760 for full-year residents in 2024 and 2025,
and the default, `backend="auto"`, sends these returns to graph. OTS computes earlier years.

## Quick start

Use this for a full-year Virginia resident who cannot be claimed as someone
else's dependent (a dependent filer with unearned income gets a reduced or $0
standard deduction on Form 760 line 11, which tenforty does not yet model; see
[Known gaps](#known-gaps)). `state_total_tax` is Virginia income tax after the
Spouse Tax Adjustment and low-income credits, before other-state and Schedule CR
credits.

On a joint return, pass the household total wages and the spouse's Virginia AGI
for the Spouse Tax Adjustment (pass `0` for a one-earner couple):

```python
from tenforty import evaluate_return, state_facts

result = evaluate_return(
    year=2025,
    state="VA",
    filing_status="Married/Joint",
    w2_income=100_000,
    state_facts=state_facts.VA(spouse_virginia_adjusted_gross_income=50_000),
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

See [Required facts](#required-facts) for itemized deductions (Virginia follows
the federal itemizing election) and Schedule 1 or tax-exempt interest facts.

## What each result means

| Result field | Form 760 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 9, Virginia AGI | not a tax |
| `state_taxable_income` | Line 15 | not a tax |
| `state_total_tax` | Line 18 less the nonrefundable part of line 23 | After the Spouse Tax Adjustment (line 17) and the Credit for Low-Income Individuals or nonrefundable earned income credit (line 23). Before tax paid to other states (line 24) and Schedule CR credits (line 25), which are not inputs |

Below the filing threshold (Virginia AGI under $11,950, or $23,900 on a joint
return) the tax is 0. Line 16 uses the rate schedule, not the tax table; the
two can differ by up to $1. Amounts are whole dollars, rounded half up.

Line 23 holds one of three credits, whichever is worth more (Schedule ADJ
lines 10-17): the Credit for Low-Income Individuals ($300 per exemption when
Virginia AGI is at or under the poverty guideline), for 2024 a nonrefundable
20% of the federal earned income credit, or the refundable earned income
credit (15% for 2024, 20% for 2025). A refundable credit is paid like a
payment, so it is not subtracted in `state_total_tax`. Nobody on a return
that claims the age deduction or the 65-or-over exemption may take any of
them.

### Joint age deduction rounding

For 2024 and 2025, page 9 of the [2024 instructions](https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf)
and [2025 instructions](https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2025-760-instructions.pdf)
says “All amounts entered on your return must be rounded to the nearest dollar.”
On page 10, worksheet line 15 says “Divide Line 14 by 2.” Form 760 line 4
has a whole-dollar box for each spouse. The worksheet leaves rounding
implicit. The two boxes support rounding each half up at 50 cents before
summing. An odd joint allowance therefore increases the deduction by $1.
Only five of the 122 independent cases change schedule net tax by $1.

The Spouse Tax Adjustment worksheet gives no separate rounding rule.
Tenforty keeps the half on worksheet line 7 exact and rounds each of
the two schedule taxes on lines 8 and 9. This convention is unchanged.

## Retirement income

For `social_security_benefits`, the graph subtracts the amount included in
federal adjusted gross income (Form 1040 line 6b) on Form 760 line 5.
See the [2024 instructions](https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf)
and [2025 instructions](https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2025-760-instructions.pdf).
The subtraction also reduces
the adjusted federal AGI used in the line 4 age deduction worksheet.
Giving `social_security_benefits` together with a positive
`taxable_social_security` is refused, since it carries the benefits twice.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.VA(spouse_virginia_adjusted_gross_income=...)` | Every joint return | The Spouse Tax Adjustment (line 17, up to $259) depends on each spouse's Virginia AGI; `w2_income` is a household total. 0 is valid (one earner). |
| `state_facts.VA(taxable_other_income=...)` | `schedule_1_income` is nonzero | Virginia does not tax Social Security (line 5) or state tax refunds (line 6). Give the part Virginia taxes; 0 is valid; it cannot be negative or exceed a positive `schedule_1_income`. |
| `state_facts.VA(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Virginia taxes interest on other states' bonds (Schedule ADJ line 1). Give that part; 0 is valid; it cannot exceed `tax_exempt_interest`. |
| `state_facts.VA(itemized_deductions=...)` | Any nonzero federal itemized expense with `"Auto"` or `"Itemized"` | Virginia Schedule A line 19. Virginia itemizes exactly when the federal return does, even below its standard deduction. When the federal return takes the standard deduction, a supplied amount is not used. |

The fields are `spouse_virginia_adjusted_gross_income`,
`taxable_other_income`, `taxable_exempt_interest` and `itemized_deductions`.
A missing one raises `UnsupportedInputError` naming the field, why it is
needed, and that 0 is valid.

## Optional facts

- `taxable_social_security`: the Social Security part of the untaxed
  `schedule_1_income`. It also lowers the income used to test the age
  deduction. Absent means none, reported below where it matters.
- `filer_born_on_or_before_january_1_1939`,
  `spouse_born_on_or_before_january_1_1939`: such a person gets the $12,000
  age deduction with no income test. Each needs the matching 65-or-older
  flag. Absent means born later, reported below where income reduced the
  deduction.
- `eitc_eligible` and `num_eitc_children` (top-level inputs): needed for
  Virginia's earned income credit options; absent, only the low-income credit
  is computed, and that is reported.

## Assumptions reported

Each appears in `result.assumptions` only where it can change the result.

- `va.itemized_deductions.zero_assumed` appears when you force `"Itemized"`
  with zero federal expenses and omit the Virginia amount. Virginia follows
  the federal election (Form 760 lines 10–11) and uses zero on Virginia
  Schedule A line 19. Pass `state_facts.VA(itemized_deductions=...)` to give
  the prepared amount. An explicit zero also clears the record.
- `va.itemized_deductions.federal_optimum`: `"Auto"` picks the federal
  deduction on federal amounts and Virginia follows it. Reported only on an
  Auto return with federal itemized expenses (federal Schedule A line 17
  positive); with none, the standard deduction is the only election, so
  there is nothing to choose (review decision, 2026-12-18,
  tenforty-s48h.112).
- `va.credit.dependents_without_virginia_income`: the low-income credit takes
  the return's Virginia AGI as family AGI; dependents are taken to have no
  Virginia income.
- `va.credit.married_separate_spouse_income`: no low-income credit on a
  separate return, because it needs the spouse's Virginia AGI; reported when
  the filer's own AGI is at or under the guideline.
- `va.credit.refundable_eic_chosen`: the refundable earned income credit was
  worth more, so `state_total_tax` is line 18 and the credit is a payment.
- `va.credit.federal_eic_not_determined`: the federal earned income credit
  is not determined, so Virginia's earned income credit options count as 0.
- `va.credit.age_benefits_claimed`: the age deduction and 65-or-over
  exemption are claimed; giving them up for a credit is not computed.
  Reported when that alternative might pay.
- `va.age_deduction.filer_born_after_january_1_1939`,
  `va.age_deduction.spouse_born_after_january_1_1939`: the person is taken
  as born after January 1, 1939, where income reduced their age deduction.
- `va.schedule_adj.line_4.no_us_obligation_income`: Schedule ADJ line 4,
  the subtraction for income from U.S. obligations, is taken as 0 on a return
  with interest or dividends (see Gaps).
- `va.age_deduction.no_social_security_in_exempt_income`: none of the
  untaxed `schedule_1_income` is taken as Social Security, where that
  reduces an income-tested age deduction.

## Inputs refused or not read

- Married filing separately with `filer_65_or_older` or `spouse_65_or_older`
  is refused unless that person was born on or before January 1, 1939: the
  income-based age deduction tests the couple's joint income. The error says
  to pass the 1939 fact, compute the couple as Married/Joint, or prepare the
  separate return elsewhere.
- A 1939 birth-date fact without the matching 65-or-older flag is refused.
- Derivatives of Virginia tax refuse without `eitc_eligible` (and, when True,
  `num_eitc_children`): an evaluation counts an undetermined federal earned
  income credit as 0 and reports it, but a derivative never does (review
  decision, 2026-12-16). A solve counts it as 0 and refuses only where the
  output at the input it returns or reports depends on the facts (proposed
  2026-12-20; see [the exact solver doc](../exact-solver-runtime.md#the-earned-income-credit-on-ohio-and-virginia-solves)).
  On joint returns derivatives and solves also refuse
  household income axes, since the fixed spouse AGI does not say whose new
  income it is.

## Known gaps

- **Filer someone can claim as a dependent**: the state's own rule for such
  a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records
  `state.claimable_dependent.provision_not_researched`. On the graph the
  federal limit reaches this return only through whether the federal return
  itemizes.
- Income from U.S. obligations, Schedule ADJ line 4 (tenforty-s48h.91):
  Treasury and savings-bond interest, and fund dividends from them, are
  taxed; this overstates tax by up to 5.75% of that income. Reported as
  `va.schedule_adj.line_4.no_us_obligation_income` whenever the return has
  interest or dividends.
- Credit for tax paid to other states (tenforty-s48h.93): not computed; for
  income taxed elsewhere, up to the Virginia tax on it.
- Blindness: the $800 exemption is not taken (about $46 of tax).
  `filer_blind` or `spouse_blind` records
  `va.form_760.line_12.blind_exemption_not_applied` (OTS years too).
- Disability income and military pay subtractions: not taken; up to 5.75% of
  the amount subtracted.
- Dependent filers: a filer claimed on another return gets the full standard
  deduction and could be shown a credit they cannot claim.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| `Head_of_House`, `Widow(er)` | Filing Status 1; used to raise ValueError | Filing Status 1 | Form 760 instructions p. 8 and tax.virginia.gov/filing-status (tenforty-r91.9) |
| `state_tax_bracket` at exactly $3,000, $5,000 or $17,000 | The next row (3%, 5%, 5.75%) | The schedule row (2%, 3%, 5%) | Rows end at "not over" ([upstream report 26](../upstream-ots-reports.md#26-va-760-reports-the-next-bracket-at-exactly-3000-5000-and-17000-finding-va-ots-bracket-at-knot)); tax unaffected |
| Below the filing threshold | Taxed | 0 | Instructions p. 34: "Enter $0 as your tax" ([upstream report 7](../upstream-ots-reports.md#7-va-760-tax-is-not-zeroed-below-the-filing-threshold-finding-va-ots-below-threshold)) |
| Forced `"Itemized"` with zero expenses (VA-EMPTY-ITEMIZED) | Takes the Virginia standard deduction | Uses Virginia Schedule A line 19 and records an assumed zero if omitted | Form 760 lines 10–11 follow the federal election even when the deduction is zero |
| Line 17 Spouse Tax Adjustment | Not computed | Computed | Needs the spouse's Virginia AGI fact |
| Line 23 credits | Not computed | Computed | Schedule ADJ lines 10-17 (`tests/va_760_test.py`; parity signature VA-LOW-INCOME-CREDIT-REPRESENTATION, tenforty-h0va) |
| Age boxes, dependents | Refused (tenforty-r91.16, tenforty-r91.22) | Computed | `tests/ots_state_gaps_test.py` |

### Forced itemizing with zero expenses

To prepare line 19, start with the federal Schedule A entries. Use the
Virginia 10% medical floor. Lines 5b and 5c use eligible real and personal
property taxes without the federal SALT cap. The cap matters on line 5a
for general sales tax or, when the limited deduction worksheet applies,
state and local income tax. For 2024 it is $10,000 ($5,000 filing separately).
For 2025 use the applicable federal cap, generally $40,000 ($20,000 filing
separately), phased down at high modified AGI. On line 18 remove state and
local income taxes from the line 17 total, keeping any general sales tax.
Check the foreign tax rules and use the limited worksheet when required.
Pass the difference, line 19. See Virginia Schedule A instructions pp. 1–2
for [2024](https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-schedule-a-instructions.pdf)
and [2025](https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2025-sch-a-instructions.pdf).

If you force `"Itemized"` with all three federal expense inputs zero, pass
`state_facts.VA(itemized_deductions=...)` with Virginia Schedule A line 19,
including an explicit zero when appropriate. The graph checks for a missing
amount only when federal expenses are nonzero. With zero federal expenses,
omitting the Virginia amount gives you no deduction and adds the record
`va.itemized_deductions.zero_assumed`.

The [2024](https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2024-760-instructions.pdf#page=17)
and [2025](https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2025-760-instructions.pdf#page=17)
Form 760 instructions, printed p. 11, require filers to use Virginia line 10
when they itemize federally. Our OTS mapping passes filing status and federal
AGI. The OTS state program uses a zero line 10 to select line 11, with no
separate election input. With a zero Virginia amount and enough income to use
the full deduction, graph taxable income is therefore higher by $8,500 in
2024 or $8,750 in 2025 for Virginia statuses 1 and 3, and by $17,000 or
$17,500 respectively for joint filers.

## Decisions

1. **Joint returns require the spouse's Virginia AGI; 0 is valid**
   (the maintainer, 2026-12-16). No default: a guessed split would change the
   Spouse Tax Adjustment by up to $259.
2. **`state_total_tax` subtracts only a nonrefundable line 23 credit**
   (review decision, 2026-12-16; Schedule ADJ line 17). The option worth more
   is taken; a refundable credit is reported, not subtracted.
3. **Family AGI is the return's Virginia AGI** (review decision, 2026-12-16;
   instructions p. 24), with dependents' income reported as assumed 0.
4. **Separate returns.** The low-income credit requires the spouse's AGI.
   For [separated parents](../evidence-summary.md#separated-parents),
   Schedule ADJ line 14 in both years allocates the earned income credit
   according to the earnings that qualified for the federal credit. Only
   the filer's earnings entered the separate federal return. The reading
   `va.schedule_adj.separate_federal_earnings` assigns the full share to
   that filer even if the spouse has earnings.
5. **An undetermined federal earned income credit counts as 0 and is
   reported** (review decision, 2026-12-16).
6. **Schedule 1 income and tax-exempt interest need the Virginia-taxable
   part** (review decision, 2026-12-16; Form 760 lines 5-6, Schedule ADJ
   line 1). The names and condition ids match the other states.
7. **Born on or before January 1, 1939 is a fact, not a guess** (review
   decision, 2026-12-16; instructions pp. 9-10): absent means born later,
   reported where it changes the result; separate returns accept it.
8. **Age benefits are claimed, not traded for a credit** (review decision,
   2026-12-16; instructions p. 9). A 65-or-older filer may give up the age
   deduction and 65-or-over exemption to claim a line 23 credit instead; that
   alternative is not computed but reported as
   `va.credit.age_benefits_claimed` where it might pay.
9. **Derivatives need the federal earned income credit facts**
   (review decision, 2026-12-16), as everywhere in tenforty. Solves need
   them only where the answer depends on them (proposed 2026-12-20, pending
   the maintainer's ruling).
10. **Rate schedule, not the tax table** (review decision, 2026-12-16;
   instructions p. 13 allows either).

Evidence: [age, exemptions and STA derivation](../validation/derivations/va-760-2024-2025.md),
[credit and facts derivation](../validation/derivations/va-760-credits-facts-2024-2025/).
