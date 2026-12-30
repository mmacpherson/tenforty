# Michigan (MI-1040, 2024 and 2025)

Graph computes Michigan MI-1040 for full-year residents in 2024 and 2025, and
the default, `backend="auto"`, sends these returns to graph. OTS refuses every Michigan
return: it has no Michigan program before 2024, and for 2024 and 2025 its map
applies no personal exemption (tenforty-r91.10).

## Quick start

Use this for a full-year Michigan resident who cannot be claimed as someone
else's dependent (a claimable dependent gets a $1,500 line 9e exemption instead
of the $5,600/$5,800 line 9a personal exemption, so tenforty understates tax
for dependent filers; see [Known gaps](#known-gaps)). `state_total_tax` covers
Michigan state income tax only; Michigan city income taxes are separate.

Filers 65 or older must pass `state_facts.MI(subtractions=...)` (Schedule 1
line 31 less any untaxed `schedule_1_income` already excluded via
`taxable_other_income`; pass `0` for age 65–66 with no eligible subtraction):

```python
from tenforty import evaluate_return, state_facts

result = evaluate_return(
    year=2025,
    state="MI",
    filing_status="Single",
    w2_income=40_000,
    filer_65_or_older=True,
    state_facts=state_facts.MI(subtractions=0),
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

See [Required facts](#required-facts) for age-65+ retirement/standard-deduction
subtractions and Schedule 1 or tax-exempt interest.

## What each result means

| Result field | MI-1040 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 14, income subject to tax: federal AGI (line 10) plus Schedule 1 additions (line 11) less Schedule 1 subtractions (line 13), not below 0 | not a tax |
| `state_taxable_income` | Line 16: line 14 less the exemption allowance (line 15, from line 9f), not below 0 | not a tax |
| `state_total_tax` | "Income Tax" (2024 line 20, 2025 line 21): line 17 (line 16 × 4.25%) less nonrefundable credits, plus use tax (0 from the public inputs) | The inputs determine no nonrefundable credit, so this is line 17. It is before the credit for income tax imposed by government units outside Michigan (line 18), the historic preservation credit (line 19) and, for 2025, the organ donation credit (line 20), none of which is an input. Refundable credits (property tax, farmland preservation, the Michigan earned income tax credit, historic preservation; 2024 lines 25-29, 2025 lines 26-30) are not subtracted. **Michigan city income tax is not included** |

Every entry and line 17 are whole dollars, 50 cents and over rounded up (book
p. 5, "Completing Michigan Forms"). The rate is 4.25% in both years.

Michigan starts from federal adjusted gross income. Wages are therefore
federal W-2 box 1, and a federal capital loss, carryover included, is already
in AGI. There is no W-2 box 16 adjustment and no separate capital loss rule
for ordinary property: MI-1040D applies only to property acquired before
October 1, 1967, U.S. obligations and property outside Michigan. Michigan has
no county or school district income tax.

Line 9a allows $5,600 (2024) or $5,800 (2025) for the filer, for the spouse on
a joint return and for each of `num_dependents`. A federal head of household
or qualifying surviving spouse files as single (book p. 10, Line 7), with the
same exemption count. Age alone gives no exemption.

Two Schedule 1 additions are computed from the inputs:

- Line 1 adds `state_facts.MI.taxable_exempt_interest`, the other-state part
  of `tax_exempt_interest`.
- Line 2 adds back the federal deduction for one-half of self-employment tax
  (federal Schedule 1 line 15, Schedule SE). 2024 MI-1040 Individual Income
  Tax Forms and Instructions, p. 13, Schedule 1 Line 2: "Michigan residents
  enter the deduction taken for self-employment tax on your federal return
  and for other taxes on or measured by income, such as your share of the
  taxes paid by an estate or trust, ...". 2025 book, p. 13, Schedule 1 Line 2:
  "Michigan residents enter the deduction taken for self-employment tax on
  your federal return and for other taxes on or measured by income, to the
  extent they reduced AGI". Schedule 1 (Form 3423) line 2 reads "Deduction for
  taxes on or measured by income, including self-employment tax, taken on your
  federal return" in both years (Rev. 04-24 and Rev. 04-25,
  page 1).
  This changes computed tax for existing callers; see below.

## Earned income credit

`state_total_tax` stops before the refundable earned income credit on Michigan MI-1040
line 27 in 2024 and line 28 in 2025 ([2024](https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2024/MI-1040.pdf) and [2025](https://www.michigan.gov/taxes/-/media/Project/Websites/taxes/Forms/IIT/TY2025/MI-1040.pdf)).

The graph reports `mi.earned_income_credit.not_included`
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

- **Self-employment tax add-back.** A return with `self_employment_income` now
  pays 4.25% more on the federal half-SE-tax deduction. Single, $60,000 of
  Schedule C profit: federal AGI $55,761.13, add-back $4,239, line 16 $54,400
  (2024) / $54,200 (2025), tax $2,312 / $2,304. Before the change it was $2,132
  / $2,124, so the difference is $180.
- **`subtractions` is now line 31 less what tenforty enters itself.** The
  exempt part of `schedule_1_income` (a positive `schedule_1_income` less
  `taxable_other_income`) is subtracted by tenforty. A caller who passed the
  full Schedule 1 line 31 total and has `schedule_1_income` must now pass
  `taxable_other_income` too, and must take the exempt part out of
  `subtractions`. Otherwise that part is subtracted twice. tenforty cannot
  detect the overlap. Where both amounts are nonzero it reports
  `mi.schedule_1.line_31.net_of_entered_amounts`, with the dollar amount it
  subtracted itself.
- **New refusals:** a nonzero `tax_exempt_interest` without
  `taxable_exempt_interest`, and a nonzero `schedule_1_income` without
  `taxable_other_income`. Both used to compute silently: the first left
  other-state bond interest untaxed, the second taxed Social Security and
  Michigan refunds in full.

## Retirement income

The MI-1040 starts from federal adjusted gross income. The Schedule 1
subtraction of taxable Social Security (line 14) and the retirement and
pension deduction (lines 25-27) are not applied to `social_security_benefits`,
`taxable_ira_distributions` or `taxable_pensions`; they and
`unemployment_compensation` record `state.retirement_income.not_applied`, and
the Michigan figure is provisional. Give such amounts on their own inputs,
not in `schedule_1_income`.

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.MI(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Schedule 1 line 1 adds interest from bonds of other states and their subdivisions; Michigan bonds stay exempt. The federal amount does not say which bonds paid it. Give the other-state part; 0 is allowed; it cannot exceed `tax_exempt_interest`. |
| `state_facts.MI(taxable_other_income=...)` | `schedule_1_income` is nonzero | Schedule 1 subtracts taxable Social Security (line 14), Michigan state and city income tax refunds (line 16), and military, railroad and qualifying retirement and pension benefits (lines 11 and 27). It does not subtract unemployment, lottery winnings or other states' refunds. Give the part Michigan taxes; 0 is allowed; it cannot be negative or exceed a positive `schedule_1_income` (it must be 0 when that is not positive). The rest is subtracted on line 13. |
| `state_facts.MI(subtractions=...)` | `filer_65_or_older` or `spouse_65_or_older` is set | The Michigan Standard Deduction (Schedule 1 lines 25-26) starts at 67, and the retirement and pension deduction (line 27, Form 4884) depends on year of birth, so the age-65 flags cannot decide them. |

A missing fact raises `UnsupportedInputError` naming the field and why it is
needed, and saying that 0 is valid.

## Optional facts

- `state_facts.MI(subtractions=...)`, nonnegative, 0 allowed, when not
  required: Schedule 1 line 31 **less** the exempt part of `schedule_1_income`
  that tenforty subtracts itself. Leave that part out, or it is subtracted
  twice. Everything else on Schedule 1 lines 10-30 belongs here: income from
  U.S. government obligations (line 10), military pay (line 14), the age-based
  deductions (lines 25-28), 529 contributions (line 17) and the rest.
  Supplying it, 0 included, says Schedule 1 subtractions are complete, which
  ends the `mi.schedule_1.line_10.us_obligation_interest_taxed` record. Absent,
  it is 0.

## Assumptions reported

Each appears in `result.assumptions` only where it can change the result.

- `mi.city_income_tax_not_included`, on every Michigan graph return:
  `state_total_tax` is the state income tax only. Detroit and about two dozen
  other cities tax their residents and the nonresidents who work there. The
  city tax is filed on a separate city return and is not computed; the City of
  Detroit return is processed by the Michigan Treasury and may be filed with
  the MI-1040 (2025 book, PDF page 2). On top of `state_total_tax`, a Detroit
  resident owes 2.4% of city taxable income, and a nonresident who works in
  Detroit owes 1.2%. The other cities' resident rates are 1% to 2%
  (tenforty-s48h.98).
- `mi.schedule_1.line_10.us_obligation_interest_taxed`, on a return with
  `taxable_interest` or `ordinary_dividends` and no `subtractions`: income from
  U.S. obligations is in federal AGI, and Schedule 1 line 10 subtracts it. No
  input separates it, so it is taxed. Tax is too high by 4.25% of such income
  ($42.50 per $1,000; tenforty-s48h.91). Supply it inside `subtractions`.
- `mi.schedule_1.line_31.net_of_entered_amounts`, where `subtractions` and the
  exempt part of `schedule_1_income` are both nonzero: the record names the
  dollar amount tenforty subtracted itself and says the fact was read as the
  rest of line 31. If that amount is counted twice, Michigan tax is too low by
  4.25% of it.

## Inputs refused or not read

- `tax_exempt_interest` is refused without `taxable_exempt_interest`, and
  `schedule_1_income` without `taxable_other_income`. Each fact is refused
  if it exceeds its federal amount.
- `filer_65_or_older` and `spouse_65_or_older` are refused without
  `subtractions`. They change nothing else: Michigan has no age exemption.
- `dependent_exemptions` and `state_adjustment` are refused when nonzero.
- Itemized deductions (`federal_itemized`, `itemized_deductions`,
  `state_and_local_taxes`) do not change Michigan tax: Michigan starts from
  federal AGI and has no itemized deduction. The 2025 federal Schedule 1-A
  deductions (tips, overtime, car loan interest, seniors) come after AGI and
  do not change it either.
- These are raw graph inputs only: Schedule 1 additions other than lines 1 and
  2, the special exemptions (lines 9b-9e), the nonrefundable credits (lines
  18-20), use tax, withholding, payments and refundable credits.

## Known gaps

Sizes are rough.

- **Filer someone can claim as a dependent**: the state's own rule for
  such a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records `state.claimable_dependent.provision_not_researched`.
- **Credit for income tax imposed by government units outside Michigan**
  (line 18; tenforty-s48h.93). Not computed; worth up to the Michigan tax on
  the income taxed elsewhere (4.25% of it).
- **Michigan city income tax** (tenforty-s48h.98): reported above. A Detroit
  resident owes 2.4% of city taxable income, $1,200 on $50,000.
- **Special exemptions** (lines 9b-9e; tenforty-s48h.99):
  - deaf, blind, hemiplegic, paraplegic, quadriplegic or totally and
    permanently disabled: $3,300 (2024) or $3,400 (2025) each, worth $140 to
    $145 of tax; `filer_blind` or `spouse_blind` records
    `mi.mi_1040.line_9b.special_exemption_not_applied`;
  - qualified disabled veteran: $500, worth $21;
  - stillbirth: $5,600 or $5,800, worth $238 to $247.

  Each overstates tax by that much when it applies. A filer whom someone else
  can claim as a dependent (line 9e) is an unsupported regime.
- **U.S. obligation income** (Schedule 1 line 10; tenforty-s48h.91): reported
  above, 4.25% of it.
- **Other Schedule 1 additions**, none of which comes from the inputs. A
  business with any of these items is off by 4.25% of the net adjustment,
  either way:
  - losses attributable to other states (line 4);
  - oil, gas and mineral expenses (line 6);
  - the federal NOL deduction (line 7);
  - the 2025 P.A. 24 decoupling from federal bonus depreciation, section 174
    and similar business provisions (line 8 or line 23).
- **Refundable credits** are not computed and are not in `state_total_tax`:
  - the property tax (homestead) credit (MI-1040CR);
  - the Michigan earned income tax credit, 30% of the federal credit (2024
    line 27b, 2025 line 28b);
  - the farmland preservation credit;
  - the refundable historic preservation credit.

## Differences from OTS

OTS refuses every Michigan return (see the top of this page), so no reachable
OTS result differs. For 2024 and 2025, OTS also leaves out the line 9a
exemptions, which is why it refuses (tenforty-r91.10).

## Decisions

1. **Whole dollars, half up, on every entry and line 17** (review decision,
   2026-12-16, PR #526; book p. 5).
2. **The line 9a exemption counts the filer, a joint-return spouse and each
   dependent; head of household and qualifying surviving spouse file as
   single** (review decision, 2026-12-16, PR #526; book p. 10).
3. **The age-65 flags require the Schedule 1 subtraction total** (review
   decision, 2026-12-16, PR #526): the Michigan Standard Deduction starts at
   67 and depends on year of birth.
4. **Tax-exempt interest and Schedule 1 income need the Michigan-taxed part**
   (review decision, 2026-12-18; Schedule 1 lines 1, 14 and 16). The names
   and condition ids match the other states. `subtractions` is read as the
   rest of line 31, as California reads its column totals, and the overlap is
   reported where it can occur.
5. **The self-employment tax deduction is added back** (review decision,
   2026-12-18; Schedule 1 line 2). It is computed from the federal return; it
   is not an assumption.
6. **U.S. obligation income is taxed and reported** (review decision,
   2026-12-18; Schedule 1 line 10) until `subtractions` is supplied or an input
   exists (tenforty-s48h.91).
7. **City income tax is reported on every graph return, not computed** (review
   decision, 2026-12-18), as New York reports its city tax, even though
   Michigan's is a separate city return. Detroit's 2.4% is material next to
   the 4.25% state rate.

Evidence: [official-value fixtures](../validation/state-fixtures/MI-2024-2025.md),
[Schedule 1 lines 1, 2, 14 and 16 derivation](../validation/derivations/mi-schedule-1-2024-2025.md).
