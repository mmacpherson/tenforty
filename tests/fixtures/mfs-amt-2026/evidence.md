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
