# Virginia income transfers, 2026

Independent derivation `aqx-2026-state-va-transfers`, retrieved 2026-12-28
without access to the repository or tax software. Verification covered
101 hand checks and a byte-identical rebuild. The 285 [cases](cases.csv)
have SHA-256 `d1e7c8f7a6bb33f3a54fc7da8eee491f0adafaf4e7b835a7d3c732b2f13578bb`.
The [worked examples](worked_examples.csv) identify their pages. The
existing Virginia tests check the Smiths and the schedule example.

[Form 760 instructions](https://www.tax.virginia.gov/sites/default/files/vatax-pdf/2026-760-instructions.pdf)
pages 10–14, 20, 26–27 and 36 govern the following comparisons.

- G1 transfers dividends once and uses the allowed gain or loss from
  [Schedule D](https://www.irs.gov/pub/irs-pdf/f1040sd.pdf), lines 16 and 21.
  Use the schedule throughout, including the seam with the optional table.
- G2 uses each spouse's realized amount on the separate-income worksheet.
  Allocate limited losses to their owner or equally for joint holdings.
  Use exact halves on spouse tax adjustment line 7, then round the two
  taxes on lines 8 and 9 to whole dollars.
- On the 18 G1 head-of-household and surviving-spouse credit rows,
  neither taxpayer has an age amount to waive. Compare the automatic
  credit with E2. E1 omits the credit and is inapplicable there.
- G3 and G4 use the entered AGI and taxable Social Security amounts rounded
  separately. Deduct the latter on line 5. Enter both age boxes rounded
  half up. Keep the 24 alternative benefit-free cases as separate inputs.
  Compare E1 on its own chain and E2 where available on its own chain.
  E2 forgoes the age amounts for the [Schedule ADJ](https://www.tax.virginia.gov/sites/default/files/taxforms/individual-income-tax/2026/schedule-adj-2026.pdf)
  line 17 credit. No itemized amounts are modeled here.
- G5 leaves two owners unspecified. The private adapter requires both
  dividend and benefit ownership. Taxable benefits cancel from each
  spouse's column. The tests compare separate VAGI without treating
  either taxable benefit share as a published allocation.
  When G4 or G5 omits a gross distribution or qualified dividend amount,
  tests supply two explicit completions and compare only stipulated cells.

The [federal instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
are draft. Preserve `PROV_` markers for benefit and EIC calculations.
195 rows have such cells and 49 have provisional bottom lines. Those
cells cannot establish readiness. Compare only populated schedule-chain
cells at the precision supplied by the derivation.
