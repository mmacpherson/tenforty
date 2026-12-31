# Form 6251 for separate filers in 2026

[Edition checks](editions.csv) record the year printed inside each IRS
PDF on December 30, 2026. The [final instructions](https://www.irs.gov/pub/irs-pdf/i6251.pdf)
match the [November 19 draft](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf)
(SHA-256 `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc`).
Compare the output of `pdftotext -raw` after removing the draft cover
and each page's draft watermark and splitting on whitespace. All 14,420
tokens agree in order. Existing fixture prefixes identify the source
used at derivation time.

- Page 2, lines 1a–2a, removes Schedule 1-A line 43 from deductions,
  preserves negative income and restores the standard deduction or
  deductible taxes. Pages 4 and 8 cover ISO and other adjustments.
- Page 9, line 4, uses the subtotal before the separate-filer addition.
  Add half the excess above $640,200, capped at $70,100 from $780,400.
  The published example takes $660,200 to $670,200.
- Page 10 applies the exemption worksheet to adjusted line 4.
  [Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf) lines 6–11
  and instructions pages 12–13 compare tentative minimum and regular tax.
- Page 13 retains the Part III transfers from the regular gain worksheets
  for unchanged basis and positive regular taxable income. The
  [line 13 comparison](../gains-2026/amt-transfer/evidence.md) documents
  the 15% band interpretation. The Form 1040 and Schedule D worksheets
  remain subject to their own final instructions, as does Schedule A
  for itemizers.

The Schedule 8812 instructions and Publication 503 also show 2026.
Publication alone does not verify the corresponding credit calculations.

## Independent separate-filer grid

[returns.csv](returns.csv) is the unchanged aqx-2026-mfs-amt derivation of
December 30, 2026. Each source_note identifies pages and lines. The inputs
end at point_label. The 175 hand checks cover 62 cases. The derivation uses
[Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf) pp. 1–2, the instructions
above (especially p. 9), [Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf)
pp. 11–12, 16–18 and the [draft 1040 instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
for the tax table and gain worksheets. Line 4 adds half the separate filer's
excess over $640,200 up to $70,100. The exemption uses adjusted line 4.
The calculation keeps fractional dollars through tax, including lines 4–5,
Medicare and net investment income tax. Table amounts use published dollars.

On f112334e, 72 returns reached line 24a. The tests compare 3,784 cells
exactly at the float interface, including 429 provisional cells tracked by
the PROV_ prefix. Only the other 3,355 count toward final coverage.

- All eight grid 4 returns stop at us_schedule_a_Over. The test checks the
  refusal only. Schedule A columns scha_l5a, l5d, l5e, l7, l8e, l10,
  total_before_limit, idw_l6 through idw_l8 and l18 depend on this route.
  Neither alt_two37 nor alt_addback for f1040_l24a and f6251_l11 establishes
  a section 68 rule. No downstream amount enters the comparisons.
- The printed instruction after line 34 skips 35–37 when line 14 is zero.
  For g3-gain0, g3-gain50000 and g3-gain200000 the unused line 35 sum is
  759,900, 834,900 and 990,100 respectively. The derivation fills zero.
  All three rows agree on lines 38–40, AMT and total tax.
- Blank cells are unreached. f6251_l8 is the foreign tax credit, fixed
  absent here with no separate node. f1040_l16_method, f6251_l5_method,
  f6251_l7_method, f6251_l40_source, f8959_reached and f8960_reached
  describe routing. The tests compare the amounts on those routes.
  prov_columns, evidence_kind and source_note describe provenance.
