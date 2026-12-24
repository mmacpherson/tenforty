# Single filer with one W-2 and Schedule C profit, 2026

Claude independently derived these 31 cases from IRS documents retrieved
on 2026-12-24 UTC, without access to tenforty code or outputs. A second
review checked B4, C2 and C6 by hand and reran the derivation's 209 checks.
The CSV retains the inputs, admission decisions and line values. Blank
cells denote skipped or uncompleted lines.

## Household and inputs

The filer has one active domestic qualifying business, ordinary income,
the basic standard deduction, no dependents or EIC children, no tips,
no special wages and no other adjustments or credits. Schedule C line 31
is supplied. The endpoint is [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf)
line 24a, before payments.

Supply W-2 boxes 1, 3 and 5 separately. In this limited case box 5 covers
at least box 1 and box 3 equals box 5 capped at 184,500. See the
[W-2 instructions](https://www.irs.gov/pub/irs-pdf/iw2w3.pdf), pp. 18–19.
The 220,000 box 1 and 225,000 box 5 ceilings limit this test population.
The 19,540 wage floor conservatively excludes EIC cases. See
[Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf)
§§2.12, 4.06, 4.14 and 4.26 for the minimum deduction parameters,
EIC cutoff, standard deduction and 201,750 pre-QBI threshold.

## Arithmetic and evidence limits

* [Schedule SE](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf), lines 2–13.
  Multiply profit by 0.9235. Refuse earnings below 400. Box 3 goes to
  line 8a. Below the wage base, multiply the smaller of earnings and
  the unused base by 0.124. At the base, skip lines 8b–10 and use only
  0.029 times earnings on line 12. The skipped cells stay blank even
  though the Social Security component contributes zero to the sum.
  Half of line 12 goes to [Schedule 1](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf)
  line 15. AGI is box 1 plus profit less that adjustment.
* **Line 13b is a provisional supplied value.** The [2026 Form 8995](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf)
  and [instructions](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf) were
  drafts on the retrieval date. The stipulated amount is
  `min(0.20 × (profit − Schedule 1 line 15), 0.20 × (AGI − 16,100))`.
  Wages enter only the taxable-income cap. Assigning the entire adjustment
  to the single business is the deriver's interpretation. Results depending
  on line 13b remain provisional. Refuse amounts below 400, including C5
  where the draft minimum would change the stipulated amount.
* [Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf), pp. 2–15.
  Subtract line 14 from AGI and use the Single Tax Table below 100,000,
  otherwise worksheet Section A. [Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf)
  lines 1a–11 add back only the standard deduction here. Require zero AMT.
* [Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf), lines 1–18 and
  [instructions](https://www.irs.gov/pub/irs-pdf/i8959.pdf), p. 2, Example 4.
  Charge 0.009 on box 5 above 200,000 and separately on SE earnings
  above the unused threshold, which cannot fall below zero.
  [Schedule 2](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) takes SE tax
  on line 4, the SE Medicare increment on line 11 and the wage increment
  on line 17b. Lines 15 and 20 combine on line 21 to Form 1040 line 23.
  Add that to line 22 for line 24a.

Keep unrounded decimal products through the lookup and worksheet.
The absolute comparison tolerance of 1e-8 dollars allows binary64
roundoff across the arithmetic chain (100 operations at 500,000 times
2^-53 is under 6e-9), well below the 0.00009 increment on a cent.
