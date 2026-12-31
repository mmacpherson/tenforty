# Iowa resident estimates for 2025

Iowa remains outside the validated set. For a full-year resident, select the graph and opt in. Give the `county` and school `district` where you lived on December 31, using the numeric codes on [Iowa's 2025 surtax chart](https://revenue.iowa.gov/media/4382/download?inline). The pair determines the school and emergency medical services surtax. Both codes are required, including in zero-rate districts.

```python
import tenforty as tf

result = tf.evaluate_return(
    year=2025,
    state="IA",
    backend="graph",
    allow_unvalidated=True,
    w2_income=50_000,
    state_facts=tf.state_facts.IA(county=77, district=1737),
)
```

The [IA 1040](https://revenue.iowa.gov/media/4402/download?inline) outputs are federal AGI on line 1c, signed Iowa taxable income on line 4 and state and local tax on line 20. Line 4 can be negative even if federal taxable income is zero. Line 20 includes personal, age, blindness and dependent credits and the local surtax. Refundable earned income and child care credits enter later, outside this total. The estimate covers ordinary residents without special additions, carryovers, other credits or taxes.

When federal EIC is positive, `ia.ia_1040.line_25.earned_income_credit_refundable` explains that the 15% Iowa credit comes after line 20. With dependents and Iowa taxable income below $90,000, `ia.ia_1040.line_24.care_credit_refundable` points to the child and dependent care or early childhood development credit. Neither record establishes a refund.

## Facts to supply

- With taxable interest, state the direct federal obligation portion in `treasury`. With exempt interest, give the Iowa-taxable portion in `municipal`. With taxable pension or IRA income, give the amount eligible for Iowa's subtraction in `eligible_pension`. Supply zero where none qualifies. Taxable Social Security is removed separately.
- If either filer checks a federal age box, say whether a filer had turned 65 by December 31 in `senior_dec31`. This matters for January 1 birthdays. Federal age and blindness boxes feed the personal credits.
- For one qualifying student, `textbooks` is the eligible K–12 expense before the credit limit.
- Separate filers give `partner_senior` unless `senior_dec31=True` already settles the age test. Supply `partner_income` and `partner_taxable` from the other spouse's [41-145 worksheet](https://revenue.iowa.gov/media/4386/download?inline), lines 1g and 1a. Give both amounts together. Iowa asks for them when even a spouse
  without a loss could affect the result. That can happen even with a negative
  line 4 because the couple divides the alternate tax by income shares.
  When only a spouse's loss could matter, the record `ia.41_145.no_partner_loss`
  explains the calculation without that loss. Enter both amounts to model it. Use the same worksheet for both returns. State `column_b=False` on the first and `column_b=True` on the second to receive the remainder after the first spouse's share.

## Worksheet choices

The [expanded instructions](https://revenue.iowa.gov/media/4435/download?inline) and the alternate worksheet leave two choices that can affect tax. The result records which was used. The estimate rounds Iowa entries to whole dollars. Set `round_once=True` to round the combined tax once instead. Under Iowa rule 701-301.5 and the line 4 instructions, the income worksheets restore at most federal AGI, with zero restored if AGI is negative. Select `cap_deduction=False` for the full deduction printed on the worksheet. Use consistent choices for both spouses.

Look for `ia.round.by_line` or `ia.round.once` for the rounding method and `ia.addback.full` or `ia.addback.capped` for the deduction restored.

## 2024 limitation

The 2024 graph leaves out the state exemption credit. For blindness it reports `ia.ia_1040.line_8.blind_exemption_credit_not_applied`. The 2025 calculation includes the credit.

## Earned income credit notices

For both years the graph flags a possible refundable credit on
[IA 1040 line 25](https://revenue.iowa.gov/media/4090/download?inline=)
when you claim dependents and the federal credit could be positive but
is undetermined. It checks the stated EIC child count or, for this check
alone, the dependent count. Supply `eitc_eligible` and, if eligible,
`num_eitc_children` to determine the federal credit. The record
`ia.earned_income_credit.not_included` also flags a positive federal
credit in 2024. In 2025 the existing line 25 notice covers that case.
With `eitc_eligible=True` and no child count, the graph checks all possible
EIC table columns even when you claim no dependents. It reports a possible
credit if any column passes the income and state screens.
