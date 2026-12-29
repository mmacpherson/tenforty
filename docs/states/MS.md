# Mississippi (Form 80-105, 2024 and 2025)

Graph computes Mississippi Form 80-105, the resident return, for full-year
residents in 2024 and 2025, and the default, `backend="auto"`, sends both years to graph.
OTS has no Mississippi return in any year, so there is no OTS comparison.

## Quick start

For full-year Mississippi residents. `state_total_tax` is Form 80-105 line 17
(before unmodeled credits); Mississippi has no local income tax. On a joint
return, pass both spouses' line 13 AGI columns (explicit `0` for a non-earning
spouse):

```python
from tenforty import evaluate_return, state_facts

result = evaluate_return(
    year=2025,
    state="MS",
    filing_status="Married/Joint",
    w2_income=50_000,
    state_facts=state_facts.MS(
        taxpayer_adjusted_gross_income=50_000,
        spouse_adjusted_gross_income=0,
    ),
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

For `filing_status="Head_of_House"`, Mississippi Head of Family requires
"a dependent of yours living in the home with you for the entire year"
([2024 Form 80-100 booklet, p. 6, line 4](https://www.dor.ms.gov/sites/default/files/tax-forms/individual/80100241.pdf#page=6);
[2025 Form 80-100 booklet, p. 6, line 4](https://www.dor.ms.gov/sites/default/files/tax-forms/individual/80100251%202.pdf#page=6)),
which is stricter than federal Head of Household. Pass
`state_facts.MS(head_of_family_eligible=False)` when no qualifying dependent
lived in your home all year—for example, your only dependent lived with you for
part of the year under split custody, or lives elsewhere—otherwise Head of
Family is assumed silently. See [Required facts](#required-facts).

## What each result means

| Result field | Form 80-105 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 13, Mississippi AGI (13A plus 13B): page 2 line 66, the total of lines 38 to 48 less the adjustments on lines 50 to 64 | not a tax |
| `state_taxable_income` | Line 16 (16A plus 16B), not below 0: line 13 less the line 14 deduction and the line 15 exemptions | not a tax |
| `state_total_tax` | Line 17, income tax due from the Schedule of Tax Computation: 0% on the first $10,000 and 4.7% (2024) or 4.4% (2025) on the rest, in whole dollars. With the public inputs this equals line 20, net income tax due | The inputs determine no credit. It is before the credit for tax paid to another state (line 18) and other credits (line 19, Form 80-401), none of which is a public input. It leaves out consumer use tax (line 21) and catastrophe savings tax (line 22). Mississippi has no earned income credit |

Mississippi does not start from federal AGI. Page 2 builds income from its
own lines, each a whole-dollar entry (50 cents and over rounds up):

| Line | From |
|---|---|
| 38 Wages | `state_facts.MS.state_wages` (W-2 box 16) when given, else `w2_income` |
| 39 Business income | `self_employment_income` (Schedule C) |
| 40 Capital gain or loss | federal Schedule D line 21, the same $3,000 ($1,500 married filing separately) loss limit ("Capital loss deductions are subject to the same limitations as federal", instructions, Line 40) |
| 41 Rents, royalties, partnerships | `rental_income` |
| 43 Interest | `taxable_interest` plus `state_facts.MS.taxable_exempt_interest` |
| 44 Dividends | `ordinary_dividends` (qualified dividends are part of them) |
| 45 to 48 Alimony, taxable pensions, unemployment, other income | `state_facts.MS.taxable_other_income`, the taxable part of `schedule_1_income`, as one whole-dollar sum |
| 61 Self-employment tax deduction | the federal deduction for half of self-employment tax |

Line 10 gives $1,500 for each of `num_dependents` and for each of
`filer_65_or_older` and `spouse_65_or_older` (the spouse box on married
returns). Line 11 is $6,000 Single, $12,000 married (joint, combined or
separate), $8,000 Head of Family. Married filing separately halves line 12 on
line 15. The standard deduction is $2,300 Single and married filing
separately, $4,600 married joint or combined, $3,400 Head of Family. The
amounts are the same for 2024 and 2025 (instructions p. 5-6).

Mississippi has no city, county or school district income tax, so there is
no local income tax to add.

### Married filing joint or combined

On a married return the Schedule of Tax Computation has a column for each
spouse, and each column has its own $10,000 at 0%. The couple may divide the
deduction and the exemptions between the columns in any amount (instructions,
Line 14 and Line 17). So the split of income between the spouses changes the
tax: wages of $50,000, 2024, give line 16 of $33,400 either way, but a
one-earner couple (columns $50,000 and $0) pays $1,100 and two equal earners
($25,000 each) pay $630, because only one column can use its $10,000 band in
the first case.

tenforty does not guess the split. A Married/Joint return requires
`state_facts.MS(taxpayer_adjusted_gross_income=..., spouse_adjusted_gross_income=...)`,
the two line 13 columns in whole dollars, and computes the lowest lawful tax
by spending the deduction and exemptions on each column's excess over $10,000
first. See [state facts](../state-facts.md) for the consistency check on the
two columns.

## Required facts

Mississippi facts: `taxpayer_adjusted_gross_income`,
`spouse_adjusted_gross_income`, `head_of_family_eligible`,
`taxable_other_income`, `taxable_exempt_interest`, `itemized_deductions` and
`state_wages` (optional).

| Fact | When | Why |
|---|---|---|
| `state_facts.MS(taxpayer_adjusted_gross_income=..., spouse_adjusted_gross_income=...)` | Every Married/Joint return | The two line 13 columns set each spouse's $10,000 zero band (see above). Whole dollars; 0 is valid |
| `state_facts.MS(head_of_family_eligible=...)` | Widow(er) (required); Head_of_House (optional, silent baseline True) | Mississippi Head of Family requires "a dependent of yours living in the home with you for the entire year" ([2024 Form 80-100, p. 6, line 4](https://www.dor.ms.gov/sites/default/files/tax-forms/individual/80100241.pdf#page=6); [2025 Form 80-100, p. 6, line 4](https://www.dor.ms.gov/sites/default/files/tax-forms/individual/80100251%202.pdf#page=6)). Federal Head of Household can apply when no dependent lives in the home all year (for example, your only dependent lived with you eight months under split custody, or is a non-resident parent); pass `False` in those cases to compute Single amounts (note: for a filer who is still married, `False` computes Single amounts without establishing lawful Single status) |
| `state_facts.MS(taxable_other_income=...)` | `schedule_1_income` is nonzero | Mississippi exempts in total Social Security, railroad retirement benefits, and retirement income from federal, state and private retirement systems: pensions, annuities and IRA or 401(k) distributions received on retirement (instructions, Line 46). Mississippi casino winnings reported on Form W-2G are not Mississippi income (instructions, question 7). Give the part Form 80-105 lines 45 to 48 tax: alimony received under an agreement made before 2019, early or excess distributions taxable under Form 5329, unemployment compensation, and Schedule N other income such as non-Mississippi gambling winnings, prizes and awards. Whole dollars; 0 is valid; at most a positive `schedule_1_income` |
| `state_facts.MS(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Interest on obligations of other states, their cities and subdivisions, and other countries is taxable; Mississippi and U.S. obligations stay exempt (instructions, Line 43). Give the taxable part; 0 is valid; at most `tax_exempt_interest` |
| `state_facts.MS(itemized_deductions=...)` | `itemized_deductions`, `federal_itemized` or `state_and_local_taxes` is nonzero | Mississippi itemized deductions (Form 80-108 Schedule A line 8) leave out state income taxes, taxes in lieu of them and Mississippi gaming losses. Line 14 takes the larger deduction unless a separate filer supplies the spouse’s election. With an itemizing spouse, an explicit 0 gives a zero deduction. |

A missing fact raises `UnsupportedInputError` naming the field, the reason
and that 0 is valid. Social Security, IRA and pension income go on their own
inputs (`social_security_benefits`, `taxable_ira_distributions`,
`taxable_pensions`): Form 80-105 builds income without them. Mississippi
exempts Social Security and qualified retirement income, but an early
(nonqualified) distribution is taxable; tenforty does not ask which, so a
positive taxable IRA or pension amount records
`state.retirement_income.not_applied` (value `not_included`), and
Mississippi tax can be understated if any of it was early. A positive
`unemployment_compensation` is refused, because no input carries it to line
47: pass unemployment in `schedule_1_income` and include it in
`taxable_other_income`. For example, $3,000 of unemployment and nothing else
on Schedule 1 is `schedule_1_income=3_000` with `taxable_other_income=3_000`.

## Optional facts

- `state_facts.MS(spouse_claims_itemized_deductions=...)` (married filing
  separately only): True if your spouse itemizes on their Mississippi return, False
  if the spouse takes the standard deduction. Form 80-100 instructions, Deductions: "if one spouse itemizes then the other spouse must also itemize. You cannot take the standard deduction if your spouse takes itemized deductions." True makes this return
  itemize (`itemized_deductions`, 0 when absent) even below the standard
  deduction; False makes it take the standard deduction even when itemizing
  would be larger. Absent, the larger is taken and
  `ms.itemized_deductions.separate_spouse_consistent` is reported. It is the
  spouse's Mississippi election, not the federal one (`standard_or_itemized`)
  (review decision, 2026-12-19, tenforty-s48h.131).
- `state_wages`: total W-2 box 16 ("State wages, tips, etc."), which line 38
  takes (instructions, Line 38). It replaces `w2_income` on line 38 only;
  federal tax still uses `w2_income`. Absent, line 38 is `w2_income`, reported
  below.
- `itemized_deductions` may be given without federal itemized amounts:
  Mississippi allows itemizing when the federal return takes the standard
  deduction.

## Assumptions reported

- `ms.itemized_deductions.zero_assumed` (graph, married filing separately).
  When the spouse itemizes on a separate Mississippi return
  (`spouse_claims_itemized_deductions=True`), the standard deduction is
  unavailable. If you omit your own itemized amount, the estimate uses zero
  on Form 80-105 line 14. Pass
  `state_facts.MS(spouse_claims_itemized_deductions=True, itemized_deductions=...)`
  with your amount. An explicit zero clears the record.

Each appears in `result.assumptions` only where it can change the result.

- `ms.itemized_deductions.separate_spouse_consistent` (graph): on a married
  filing separately return without `spouse_claims_itemized_deductions`, the
  larger of the prepared itemized amount and the standard deduction is taken,
  assuming the spouse made the same choice (Form 80-100 instructions, Deductions). Reported on every such
  return, even with nothing itemized, because the spouse's election binds this
  one: if the spouse itemizes, this return must itemize even below the
  standard deduction ($2,300 too much deducted at most); if the spouse takes
  the standard deduction, so must this return. Pass
  `state_facts.MS(spouse_claims_itemized_deductions=...)` to compute the
  actual case; either value ends the record.
- `ms.form_80105.line_38.federal_wages`: `state_wages` was not given on a
  return with wages, so line 38 is W-2 box 1. Where box 16 differs (for
  example wages a Mississippi resident earned in another state and the
  employer reported only to that state), Mississippi tax moves by 4.7% (2024)
  or 4.4% (2025) of the difference.
- `ms.form_80108.part_ii.us_obligation_interest_taxed`: Form 80-108 Part II
  subtracts interest on U.S. obligations (Schedule B line 2) and the part of
  dividends paid from it (line 5). No input separates it, so none is
  subtracted; reported on a return with taxable interest or ordinary
  dividends and a taxed balance above $10,000.
- `state.tax_exempt_interest.not_added` is no longer reported on graph
  Mississippi returns: the required fact adds the taxable part.

## Inputs refused or not read

- Refused when nonzero: `dependent_exemptions` (use `num_dependents`, with
  the age-65 flags) and `state_adjustment` (no Mississippi line; use
  `taxable_other_income` or `itemized_deductions`). The message says to pass
  0.
- A Head_of_House or Widow(er) return taken as Mississippi Head of Family
  (`head_of_family_eligible` absent on Head_of_House, or True) with
  `num_dependents` 0 is refused: Head of Family needs a qualifying dependent
  living in the home for the entire year. The message says to pass
  `num_dependents` (at least 1), or
  `state_facts=tenforty.state_facts.MS(head_of_family_eligible=False)` for a
  federal head of household when no qualifying dependent lived in the home all
  year (for example, your only dependent lived with you under split custody for
  less than 12 months, or is a parent living elsewhere), which computes Single
  amounts.
- Not read: the federal QBI inputs, `incentive_stock_option_gains`, and for
  2025 `qualified_tips`, `qualified_overtime` and `vehicle_loan_interest`:
  each is a federal deduction below AGI or an AMT item with no Mississippi
  line. `num_ctc_dependents`, `num_eitc_children` and `eitc_eligible` have no
  Mississippi effect.
- `filer_blind` and `spouse_blind` give the federal additional standard
  deduction; Mississippi's blind exemption is not applied (see Known gaps).
- Raw graph inputs only: farm income (line 42), the line 45 to 48 split, the
  line 50 to 64 adjustments other than the self-employment tax deduction,
  prepared line 10 exemptions, credits and payments.

## Known gaps

- **Filer someone can claim as a dependent**: the state's own rule for
  such a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records `state.claimable_dependent.provision_not_researched`.
- **Credit for tax paid to another state** (line 18, Form 80-160): no input
  (tenforty-s48h.93). A resident with income taxed by another state can owe
  much less than reported, up to the Mississippi tax on that income.
- **U.S. obligation interest** (Form 80-108 Part II lines 2 and 5): taxed,
  reported above; Mississippi tax is too high by 4.7% (2024) or 4.4% (2025)
  of it (tenforty-s48h.91).
- **Blindness**: line 8 gives $1,500 for a blind filer and a blind spouse.
  It is not applied: `filer_blind` or `spouse_blind` records
  `ms.form_80_105.line_8.blind_exemption_not_applied`, and tax can be too
  high by $70.50 (2024) or $66 (2025) per box, at most two boxes. Raw graph
  callers can set the prepared line 10 amount (tenforty-s48h.117).
- **Losses on Schedule N**: `taxable_other_income` cannot be negative, so a
  Mississippi net operating loss carryforward or other Schedule N loss is not
  expressible; a negative `schedule_1_income` has no Mississippi effect
  (tenforty-s48h.117).
- **Other credits** (line 19, Form 80-401) and the catastrophe savings and
  use taxes: raw inputs only.
- **Raw line names**: the graph's raw nodes after line 17 (`L18` to `L25`)
  are not numbered as on the form; `state_total_tax` is right for the public
  inputs (tenforty-s48h.118).
- **Self-employment tax on joint returns**: a joint return does not say whose
  wages `w2_income` is, so federal Schedule SE line 8a stays 0 and the line 61
  deduction can be too high (tenforty-bga3).
- **State income tax refunds**: Form 80-105 has no line for one and the
  instructions do not address it. Mississippi allows no deduction for state
  income tax, so leaving a refund out of `taxable_other_income` is the usual
  reading; tenforty takes whatever the fact says.

## Differences from OTS

OTS has no Mississippi return for any year, so nothing to compare.
`backend="ots"` refuses Mississippi.

## Decisions

1. **Married/Joint returns require both line 13 columns** (earlier review,
   [ms-pr447-review-independent.md](../validation/derivations/ms-pr447-review-independent.md)).
   The split changes tax materially and the inputs hold household totals.
2. **Mississippi 2025 is back in graph scope** (the maintainer, 2026-12-18).
   It left scope on 2026-11-11 (tenforty-s48h.77) because line 17 multiplied
   the taxed balance by 4.4% in binary floating point, and 259 of the 4,000
   exact half-dollar ties under $1,000,000 rounded down by $1. Line 17 now
   multiplies the whole-dollar balance by the rate in thousandths, an exact
   integer, and divides by 1,000, so every tie lands exactly and rounds up
   ("50 cents and over", 2025 instructions p. 22). Both years use it.
3. **Schedule 1 income, tax-exempt interest and federal itemized amounts need
   the Mississippi part** (review decision, 2026-12-18). They used to be
   refused outright (Schedule 1 income, itemized amounts) or silently left
   out (other states' bond interest). The names and condition ids match the
   other states; 0 is valid.
4. **`taxable_other_income` is whole dollars** (review decision,
   2026-12-18): it is the sum of the whole-dollar entries on lines 45 to 48,
   so the married column check needs no extra rounding allowance.
5. **`state_wages` is optional and reported when absent** (review decision,
   2026-12-18), as for Massachusetts, California, New Jersey and
   Pennsylvania: box 16 usually equals box 1, and the default never departs
   from what the W-2 shows.
6. **U.S. obligation interest is taxed and reported** (review decision,
   2026-12-18) until an input separates it (tenforty-s48h.91).
7. **The married-filing-separately itemizing rule is computed from an
   optional fact and reported when absent** (review decision, 2026-12-19,
   tenforty-s48h.131; it replaces the 2026-12-18 decision to document it
   only, which rested on there being no fact to silence the record). The
   effect is at most 4.7% (2024) or 4.4% (2025) of the $2,300 standard
   deduction, $108 or $101, but the rule is on the form and the fact now
   settles it, as in the other states with the rule.

Evidence: [independent derivation](../validation/derivations/ms-no-surprises-2024-2025.md),
[exemptions and rounding](../validation/derivations/ms-2024-2025-exemptions-rounding.md),
[page 2 rounding](../validation/derivations/ms-page2-rounding-source-audit.md).
