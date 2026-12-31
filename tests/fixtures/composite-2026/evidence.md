# Composite federal returns for 2026

[returns.csv](returns.csv) preserves the independent aqx-2026-composite
derivation, including both copies of the itemize column. The reader checks
their agreement. Each row identifies its sources in source_note. The
deriver retrieved the documents on December 30, 2026 UTC, worked 99 checks
and used no tax software to set the amounts.

The deriver used the [draft Form 1040 instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
for the Tax Table (interval midpoint, whole dollars), the Tax Computation
Worksheet (unrounded), the qualified dividend worksheet and the EIC table.
The separate federal_tax_table_2026_test.py checks all 2,062 intervals
against [final Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf#page=2),
pages 2–13. Keep this grid's original PROV_ labels. Of 4,591 result
comparisons, 1,125 use a marked source cell and cannot establish final coverage.

## Comparisons

The projection test compares 11 dollar fields on [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf)
lines 11a, 13b, 15, 19, 22, 24a and 27a, [Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf)
line 11 and [Schedule 2](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf)
lines 4, 6 and the sum of 11 and 17b. The last two entries split Additional
Medicare Tax between self-employment and wages. Compare the exact decimal
amount converted once to the result's float representation.

The first comparison on 86236cb4 matched all 401 returns in grids 1–8.
Grid 9 has three cases.

- Two separate returns with qualifying tips stop at qualified_tips.
  Only the refusal is checked.
- Nine itemizers supply a gift after the 0.5% floor, in cents. In this grid
  all business earnings fit under the wage base. Subtract half the
  [Schedule SE](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) lines 4a and
  10–13 tax (profit × 0.9235 × 0.153 ÷ 2) when finding AGI for the
  [draft Schedule A worksheet](https://www.irs.gov/pub/irs-dft/i1040sca--dft.pdf#page=14),
  page 14. The fixture keeps fractions of a cent on Schedule A line 15.
  The taxable income comparison accounts for the difference between
  that entry and the same entry rounded half up to cents. All tax amounts
  agree without adjustment.
- Nine standard filers have a line 12f gift outside the estimate.
  Check the disclosure and the taxable income difference equal to line 12f.
  Leave lines 22 and 24a unasserted because they include that deduction.

## Columns outside the comparison

The first 40 columns are case labels and household inputs. All children
meet the stipulated EIC conditions. Separate filers lived apart all year.
IRA distributions are fully taxable. The two itemize entries must agree.

| Other columns beyond the mapped lines above | Reason |
| --- | --- |
| f1040 lines 1z–11b, sch_c, sch1, sse, schd, ss | Income components, transfers and worksheet detail feed AGI. The projection reports AGI and SE tax. |
| sch1a, std_deduction, scha, qbi, f8995a, f1040 lines 12e–14 | Deduction details feed taxable income and QBI. Line 12f and Schedule A line 15 also explain the two grid 9 differences. |
| use_qdcgtw, qdcgtw, f6251 through line 10, f1040 lines 16–18 | Rate selection, regular tax and AMT intermediates have no separate result here. |
| f8959, f8960, remaining sch2 lines, f1040 line 23 | Component worksheets and subtotals feed the reported additional taxes. |
| sch8812, eic, f1040 lines 20–21 | Credit eligibility, lookup and limitation steps feed the credit and net income tax fields. |
| f1040 lines 24b–37 except 27a, alt_f8959_l24_if_employer_withheld_addl_medicare | Installments, withholding alternatives, other refunds, payments and settlement fall outside the reported total. |
| prov_columns, source_note | Provenance and draft dependencies. |
