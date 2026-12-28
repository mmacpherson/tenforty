# 2026 owner, credit and benefit combinations

Independent derivation by aqx-2026-remaining-owners, section B. The deriver
used IRS primary sources retrieved 2026-12-28 UTC, without access to the
repository, tax software or its output. Offline verification reproduced the
file byte for byte and checked 71 quotations and 127 hand values, including
12 table rows. A second calculation checked the 18 B1 rows. Of 108 fields,
107 matched numerically and one was blank at the Schedule SE stop.

| LF file | SHA-256 |
| --- | --- |
| Source cases.csv | 948e835a0c057d03e50a313c5441aac3271e11f19461f024e3a8a7f375e865d4 |
| Committed cases.csv | 948e835a0c057d03e50a313c5441aac3271e11f19461f024e3a8a7f375e865d4 |

## Inputs and readings

- B1 has 18 joint returns. Assign $180,000 or $190,000 to one earner
  or split it evenly. Vary which spouse owns the $10,000 or $200,000
  business. Two further cases bracket the Schedule SE stop with $433.13
  and $433.14 of profit.
- B2 uses 36 joint returns with one eight-year-old. Wages of $25,000 or
  $45,000 go to the filer or split evenly. Either spouse can earn the
  $10,000 profit. In one combination the spouse instead has a $5,000 loss
  alongside the filer's profit. The request specifies **reading B**.
  The $2,000 overtime component is already in the primary earner's wages.
  Compare the 12 baseline and 24 `-readingB` rows. The other 24 rows
  labelled A in `in_overtime_reading` add $2,000 to wages. They are
  retained as alternatives and excluded from the expected values.
- B3 uses eight single and joint returns. The filer is 65, the joint
  spouse 64. At $80,000 and $151,000, include $5,000 of tips and $2,000
  of overtime in wages. Use $1,000 of qualified car interest, $12,000 in
  benefits and either zero or $200,000 of ISO adjustment. In B2 pension
  cases and B3, $8,000 of a $10,000 qualified pension is taxable. The
  remainder is cost recovery.

## Arithmetic and provenance

1. Per owner, [Schedule SE](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf)
   lines 2–13 take 92.35% of positive Schedule C profit. Stop below $400.
   Apply 12.4% to earnings within the remaining $184,500 after that
   earner's boxes 3 and 7 and 2.9% to all subject earnings. Deduct half
   on Schedule 1 line 15. [Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf)
   lines 1–18 use box 5 totals and the sum of the reached SE lines 6.
   The tests compare the tax side through Schedule 2 lines 11 and 17b.
2. Subtract the owner's half SE tax from each business profit. Net losses
   against profits on [draft Form 8995](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf)
   lines 1–5. Limit 20% of positive QBI to 20% of positive income after
   lines 12e and 13a. Lines 16–17 allow at least $400 when aggregate
   active QBI reaches $1,000, even when taxable income floors at zero.
   All owners materially participate. The scalar projection lacks that
   fact and refuses when the minimum can affect the calculation.
3. Use the [draft Form 1040 instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
   line 6 Social Security Benefits Worksheet and EIC Worksheet B. Include
   both businesses less deductible SE tax in earned income, excluding
   pension and benefits. Use [Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf)
   for the printed Tax and EIC Table intervals and Tax Computation
   Worksheet at $100,000. [Schedule 8812](https://www.irs.gov/pub/irs-pdf/f1040s8.pdf)
   and its [draft instructions](https://www.irs.gov/pub/irs-dft/i1040s8--dft.pdf)
   limit line 13 to Form 1040 line 18 here. For the one child take the
   least of unused credit, $1,700 and 15% of earnings above $2,500.
4. [Schedule 1-A](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf)
   lines 13 and 25 truncate thousands and line 34 rounds them up.
   [Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf) line 1a excludes
   only the senior deduction on line 43 from the Schedule 1-A deductions.
   Line 2a adds back the standard deduction and line 2i takes the ISO
   adjustment. [Schedule R](https://www.irs.gov/pub/irs-pdf/f1040sr.pdf)
   line 13a uses untaxed benefits. Cost recovery is excluded from line 13b.

The `PROV_` cell prefix follows draft dependencies through the calculation.
Blank fields are unreached. W-2 withholding products are exact cents for
these inputs ([Publication 15](https://www.irs.gov/pub/irs-prior/p15--2026.pdf),
p. 29). Keep unrounded products elsewhere, including partial cents on
Schedule SE. Compare directly after the final float conversion.
