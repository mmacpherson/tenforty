# Independent child and dependent counts for 2026

Independent derivation by aqx-2026-remaining-counts, group A. The deriver
worked from IRS sources without access to the implementation or its output.
Retrieved 2026-12-28 UTC. Offline verification rebuilt the 52 rows byte for
byte and checked 115 hand values, 57 quotations and 22 editions. A second
calculation checked Form 1040 lines 19 and 28 on the 32 A2 rows.

| LF file | SHA-256 |
| --- | --- |
| Deriver cases.csv | 964682a6287803745db2d094f2e4a25874ba551a770b33a058b367aa75eef33d |
| Committed cases.csv | 964682a6287803745db2d094f2e4a25874ba551a770b33a058b367aa75eef33d |

## Populations

- A1 (12). Apply [Form 8332](https://www.irs.gov/pub/irs-pdf/f8332.pdf)
  and [Publication 596](https://www.irs.gov/pub/irs-pdf/p596.pdf), p. 15.
  A released claim gives the noncustodial parent the child credit and
  leaves the EIC child with the custodial parent. Without a release the
  custodial parent has both. Test the noncustodial parent under the
  childless rules when appropriate. A resident 17-year-old adds one other
  dependent and one EIC child. Use Single where stipulated even if head
  of household is available.
- A2 (32). Count each eligible child under 17, other dependent and EIC
  child separately. A dependent parent adds only an other dependent.
  Use the three-child column for three or more EIC children. Apply the
  EIC-only disallowance under Publication 596 chapter 5 independently.
  Each missing-answer control has two companion rows. Both readings give
  the same lines 19, 24a and 28. At $20,000 they differ on line 27a.
  At $65,000 the income test alone rules out EIC. The scalar projection
  leaves line 27a undetermined whenever the answer is missing.
- A3 (8). Each stipulated $100,000 Schedule C loss is fully allowable.
  [Schedule SE](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) stops at
  line 4c. Add the loss to wages for earned income on draft Worksheet B,
  Part 2 line 2b and line 4b. The loss on [draft Form 8995](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf)
  line 18 gives no current deduction. Split joint wages equally with any
  odd cent to the filer except in J2, where the filer has all the wages
  and each spouse has a loss.

## Derivation and precision

Use [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf) lines 11a–18
and the status standard deduction. Read the Tax Table and EIC Table
from [Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf)
at the printed intervals for taxable income and for earned income or AGI
under [draft 1040 instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
line 27a, Worksheets A and B.

[Schedule 8812](https://www.irs.gov/pub/irs-pdf/f1040s8.pdf) lines 4–12
use $2,200 per CTC child and $500 per other dependent. Limit the credit
by [draft instructions](https://www.irs.gov/pub/irs-dft/i1040s8--dft.pdf)
p. 5, Credit Limit Worksheet A. Line 17 takes the smaller of unused credit
and $1,700 per CTC child. Line 20 takes 15% of earned income above $2,500.
For Part II-B subtract EIC from payroll taxes, floor at zero, take the
larger of that and line 20, then limit to line 17. At wages $125,000 and
$125,000.01 the ordinary withholding stipulation puts line 25 below line 20.
Without the boxes the interval extends from line 20 to line 17.

For each W-2 use [Publication 15](https://www.irs.gov/pub/irs-prior/p15--2026.pdf)
section 9, 6.2% through $184,500 and 1.45% on Medicare wages. Round each
annual box to cents half up. J2 skips Part II-B. Compare the tax side of
[Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf), not its Part V
payment reconciliation. Keep fractional amounts through the computation.
Compare at the final float conversion with no tolerance. Empty cells are
unreached or unknown. A PROV_ prefix marks dependence on draft instructions
or a draft form, including downstream values.
