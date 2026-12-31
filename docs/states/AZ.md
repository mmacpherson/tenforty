# Arizona (Form 140, 2024 and 2025)

Graph computes Arizona Form 140 for full-year residents in 2024 and 2025, and
the default, `backend="auto"`, sends these returns to graph. OTS computes earlier years.

## Social Security benefits

For `social_security_benefits`, the graph subtracts the amount included in
federal adjusted gross income (Form 1040 line 6b) on Form 140 line 30.
See the [2024 instructions](https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2024_140i.pdf)
and [2025 instructions](https://azdor.gov/sites/default/files/document/FORMS_INDIVIDUAL_2025_140i.pdf).

## Quick start

Use this for a full-year Arizona resident. Arizona has no city or county income
tax; `state_total_tax` is Form 140 line 52 (after the dependent and family
income tax credits, before Form 301 credits). Note that the Form 140 line 44
charitable-contribution increase to the standard deduction is not a public
input (see [Known gaps](#known-gaps)).

```python
from tenforty import evaluate_return

result = evaluate_return(
    year=2025,
    state="AZ",
    filing_status="Single",
    w2_income=60_030,
)
print(result.state_total_tax)
for assumption in result.assumptions:
    print(assumption.text)
```

If you have long-term capital gains on assets acquired after December 31, 2011,
pass `state_facts=state_facts.AZ(post_2011_long_term_capital_gains=...)` for
the 25% line 24 subtraction; see [Required facts](#required-facts) for itemized
deductions and Schedule 1 or tax-exempt interest.

## What each result means

| Result field | Form 140 line | After which credits |
|---|---|---|
| `state_adjusted_gross_income` | Line 42, Arizona adjusted gross income: federal AGI (line 12) plus additions, less subtractions and the line 38-41 exemptions | not a tax |
| `state_taxable_income` | Line 45: line 42 less the line 43 deduction (and line 44, 0 from the public inputs) | not a tax |
| `state_total_tax` | Line 52: line 46 (line 45 × 2.5%) less the dependent tax credit (line 49) and the family income tax credit (line 50), never below 0 | After lines 49 and 50. Before the Form 301 nonrefundable credits (line 51, including the credit for tax paid to other states), and before payments and refundable credits (lines 53 to 58), none of which is a public input |

Every entry and line 46 are whole dollars, 50 cents and over rounded up
(instructions, "Tips for Preparing Your Return", p. 4). Arizona starts from
federal adjusted gross income (line 12), so wages are federal W-2 box 1 and a
federal capital loss, carryover included, is already in it; Arizona has no
W-2 box 16 adjustment. Arizona has no city or county income tax, and Form 140
has no line for one.

Line 49 is $100 for each dependent under 17 (box 10a, taken as
`num_ctc_dependents`) and $25 for each other dependent (box 10b), less 5% for
each $1,000 or part of federal AGI over $200,000 ($400,000 joint)
(instructions pp. 21-22). Line 50 follows Worksheets I and II and the printed
income limits (instructions p. 22). Line 38 is $2,100 for each filer 65 or
older (`filer_65_or_older`, and `spouse_65_or_older` on a joint return). For
2025, the federal Schedule 1-A deductions (tips, overtime, car loan interest,
senior) are subtracted, as the Middle Class Tax Cuts Package worksheet allows.
A federal qualifying surviving spouse files as head of household (box 5).

## Required facts

| Fact | When | Why |
|---|---|---|
| `state_facts.AZ(taxable_exempt_interest=...)` | `tax_exempt_interest` is nonzero | Line 15 adds back interest from other states' municipal bonds; Arizona bonds stay exempt (instructions, Line 15, p. 8). The federal amount does not say which paid it. Give the other-state part; 0 is allowed; it cannot exceed `tax_exempt_interest`. |
| `state_facts.AZ(taxable_other_income=...)` | `schedule_1_income` is nonzero | Arizona subtracts U.S. Social Security and railroad retirement benefits included federally (line 30, p. 15). Give the part Arizona taxes; 0 is allowed; it cannot be negative or exceed a positive `schedule_1_income`. The rest is subtracted. Form 140 has no subtraction for a state income tax refund, so a refund included federally belongs in this part. |
| `state_facts.AZ(itemized_deductions=...)` | The return has federal itemized expenses (`federal_itemized`, `itemized_deductions` or `state_and_local_taxes`), under either federal election | Line 43 takes Arizona's own itemized amount, which differs from the federal one (no state income tax). Arizona takes the larger deduction unless a separate filer supplies the spouse’s election. |

A missing one raises `UnsupportedInputError` naming the field, why it is
needed, and that 0 is valid.

## Optional facts

- `state_facts.AZ(spouse_claims_itemized_deductions=...)` (married filing
  separately only): True if your spouse itemizes on their Arizona return, False
  if the spouse takes the standard deduction. Form 140 instructions, page 5, Box 6: "If one of you itemizes, you both must itemize. If one of you takes a standard deduction, you both must take a standard deduction." True makes this return
  itemize (`itemized_deductions`, 0 when absent) even below the standard
  deduction; False makes it take the standard deduction even when itemizing
  would be larger. Absent, the larger is taken and
  `az.itemized_deductions.separate_spouse_consistent` is reported. It is the
  spouse's Arizona election, not the federal one (`standard_or_itemized`)
  (review decision, 2026-12-19, tenforty-s48h.131).
- `state_facts.AZ(post_2011_long_term_capital_gains=...)`: line 5 of the
  Form 140 worksheet for net long-term gain on assets acquired after
  December 31, 2011, taken as given; line 24 subtracts 25% of it. Absent with a
  long-term gain, the gain is treated as acquired before 2012, as line 23
  directs when the date cannot be determined, and that is reported.

## Assumptions reported

- `az.itemized_deductions.zero_assumed` (graph, married filing separately).
  When the spouse itemizes on a separate Arizona return
  (`spouse_claims_itemized_deductions=True`), the standard deduction is
  unavailable. If you omit your own itemized amount, the estimate uses zero
  on Form 140 line 43. Pass
  `state_facts.AZ(spouse_claims_itemized_deductions=True, itemized_deductions=...)`
  with your amount. An explicit zero clears the record.

Each appears in `result.assumptions` only where it can change the result.

- `az.long_term_gain.acquired_before_2012` (graph): a positive
  `long_term_capital_gains` without `post_2011_long_term_capital_gains`
  takes no line 24 subtraction.
- `az.form_140.line_28.us_obligation_interest_taxed` (OTS and graph): on a
  return with `taxable_interest` or `ordinary_dividends`, none of it is taken
  as interest on U.S. obligations, which line 28 subtracts (see Known gaps).
- `az.itemized_deductions.separate_spouse_consistent` (graph): on a married
  filing separately return without `spouse_claims_itemized_deductions`, the
  larger of the prepared itemized amount and the standard deduction is taken,
  assuming the spouse made the same choice (Form 140 instructions, page 5, Box 6). Reported on every such
  return, even with nothing itemized, because the spouse's election binds this
  one: if the spouse itemizes, this return must itemize even below the
  standard deduction ($14,600 (2024) or $15,750 (2025) too much deducted at most); if the spouse takes
  the standard deduction, so must this return. Pass
  `state_facts.AZ(spouse_claims_itemized_deductions=...)` to compute the
  actual case; either value ends the record.
- `state.tax_exempt_interest.not_added` (OTS only): OTS does not add
  `tax_exempt_interest` to Arizona income. Graph requires the fact instead.
- `az.ots.form_140.line_43.separate_spouse_not_known` (OTS only, every married-filing-separately return): line 43 is the Arizona standard deduction (tenforty sends `L43_Deductions: Standard`),
  with no input for the spouse's choice. The form (Form 140 instructions p. 5, Box 6) makes separate
  filers both itemize or both take the standard deduction, so where the
  spouse chose differently OTS's deduction is wrong, by up to the standard
  deduction. OTS cannot take the spouse's choice; on `backend="graph"`, pass
  `state_facts.AZ(spouse_claims_itemized_deductions=...)` to compute it.

## Inputs refused or not read

- `tax_exempt_interest` is refused without `taxable_exempt_interest`, and
  `schedule_1_income` without `taxable_other_income`.
- A `taxable_exempt_interest` above `tax_exempt_interest`, or a
  `taxable_other_income` above a positive `schedule_1_income` (or nonzero when
  it is not positive), is refused.
- Lines 13, 15 to 18 (beyond the line 15 fact), 25 to 34 (beyond the exempt
  rest of `schedule_1_income`), 39 to 41, 44, 47, 48 and 53 to 55 are raw graph
  inputs only. Their raw node names follow an older line layout; the raw L47
  and L48 nodes are an alternative family credit amount and the Form 301
  credits.

## Known gaps

- **Filer someone can claim as a dependent**: the state's own rule for
  such a filer was not researched and is not applied.
  `filer_claimable_as_dependent`, or `spouse_claimable_as_dependent` on a
  joint return, records `state.claimable_dependent.provision_not_researched`.
- **U.S. obligation interest** (line 28; tenforty-s48h.91). Treasury and
  savings-bond interest in `taxable_interest` is taxed; Arizona subtracts it.
  Tax is too high by 2.5% of that interest ($25 per $1,000). Reported as
  `az.form_140.line_28.us_obligation_interest_taxed` whenever the return has
  interest or dividends.
- **Credit for tax paid to other states** (Form 309 via Form 301, line 51;
  tenforty-s48h.93). Not computed; up to the Arizona tax on the income taxed
  elsewhere.
- **Exemptions and the charitable increase** (tenforty-s48h.88), raw inputs
  only:
  - blind, line 39: $1,500 each, about $38 of tax per blind filer or spouse;
    `filer_blind` or `spouse_blind` does not set it, and the return records
    `az.form_140.line_39.blind_exemption_not_applied`;
  - other exemptions, line 40: $2,300 each, about $58;
  - qualifying parents and grandparents, line 41: $10,000 each, $250 of tax;
    a parent counted in `num_dependents` instead gets the $25 box 10b credit,
    so the return overstates tax by about $225 per such parent;
  - increased standard deduction for charitable contributions, line 44: 33%
    (2024) or 34% (2025) of the contributions, about 0.8% of the amount given
    (about $42 on $5,000).
- **Other subtractions** not taken from natural inputs: government and
  uniformed-services pensions (lines 29a and 29b), military pay (line 32) and
  the Other Subtractions schedule (line 36). Each overstates tax by 2.5% of the
  amount.
- **Capital loss carried in from before Arizona residency** (Other Additions
  item L): not added. It applies only to a loss from non-Arizona sources
  incurred before residency.

## Differences from OTS

| | OTS | Graph | Why |
|---|---|---|---|
| Age 65 (line 38), dependents (line 49) | Refused when nonzero | Computed | Instructions pp. 20 and 21 (`tests/ots_state_gaps_test.py`) |
| Lines 49 and 50 credits | Inputs the map does not fill, so 0 | Computed | Instructions pp. 21-22 |
| Line 43 with federal itemized expenses | Standard deduction | Required prepared Arizona amount | Instructions p. 21 |
| Widow(er) | Out-of-bounds read ([upstream report 2](../upstream-ots-reports.md#2-getazstddedamt-reads-out-of-bounds-for-widower-filers)) | Head-of-household standard deduction | Form 140 box 5 |
| Entries and line 46 | Cents | Whole dollars, half up | Instructions p. 4 |
| `tax_exempt_interest` | Not added, reported | Read with the required fact | Line 15 |
| `schedule_1_income` | Taxed in full | Read with the required fact | Line 30 |
| 2025 Schedule 1-A deductions | Not subtracted | Subtracted | MCTCP worksheet |

## Decisions

1. **Whole dollars, half up, on every entry and line 46** (review decision,
   2026-12-16; instructions p. 4).
2. **A federal qualifying surviving spouse takes the head-of-household
   standard deduction** (review decision, 2026-12-16; Form 140 box 5).
3. **Box 10a is `num_ctc_dependents`** (review decision, 2026-12-16): a child
   under 17 without an SSN gets the $25 credit, not $100 (instructions p. 21).
4. **Prepared Arizona itemized amount is required when federal itemized
   expenses are present** (review decision, 2026-12-16; line 43).
5. **Post-2011 gains are an optional fact; absent, the gain is treated as
   pre-2012 and reported** (review decision, 2026-12-16; line 23: "If the date
   of acquisition cannot be determined, the asset is considered to have been
   acquired before January 1, 2012").
6. **The 2025 Schedule 1-A deductions are taken** (review decision,
   2026-12-16): optional on the MCTCP worksheet and always to the filer's
   benefit.
7. **Tax-exempt interest and Schedule 1 income need the Arizona-taxed part**
   (review decision, 2026-12-17; lines 15 and 30). The names and condition
   ids match the other states. Form 140 has no subtraction for state income
   tax refunds, so none is assumed.
8. **U.S. obligation interest is taxed and reported** (review decision,
   2026-12-17; line 28, instructions p. 14), on both engines, until an input
   exists (tenforty-s48h.91).
9. **Married filing separately takes the larger deduction and reports the
   spouse-consistency rule** (review decision, 2026-12-18, tenforty-s48h.107;
   instructions p. 5, Box 6), as California does. Since 2026-12-19
   (tenforty-s48h.131) the spouse's Arizona election is an optional fact,
   `spouse_claims_itemized_deductions`, that computes the forced election
   either way; absent, the larger is taken and reported. The fact is the
   spouse's state election, separate from the federal `standard_or_itemized`,
   because Arizona allows itemizing whatever the federal return does.

Evidence: [official-value fixtures](../validation/state-fixtures/AZ-2024-2025.md),
[senior deduction and gains derivation](../validation/derivations/az-2025-senior-gains.md),
[line 15 and line 30 derivation](../validation/derivations/az-facts-2024-2025.md).
