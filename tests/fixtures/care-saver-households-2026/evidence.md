# Joint wage returns with three credits, 2026

**Independent derivation.** Claude (Opus) used IRS documents retrieved on
2026-12-24 UTC, without access to tenforty. A second reviewer recomputed
the eight returns by hand. The CSV preserves the supplied amounts and
completed lines, omitting draft worksheet columns.

Each spouse has a single W-2 and qualifies for the saver’s credit. Both are
30, neither is a student or dependent, and neither has dependent care benefits.
The [care assumptions](../care-households-2026/evidence.md) apply, with
Form 8880 as the one additional credit. Code D contributions already reduced
box 1. Here box 5 includes them. There are no other differences between
the boxes, no additional income or adjustments, and no refundable credits
in this calculation.

## Calculation order

1. Form 1040 lines 11a–18 use the sum of boxes 1, the joint standard deduction
   and the joint Tax Table column (Publication 1040 pp. 2–13). Each case
   has zero AMT and Additional Medicare Tax.
2. Form 2441 Part II limits qualified expenses by the number of qualifying
   people and each spouse’s wages. Multiply line 6 by the rate on line 8.
   The worksheet on p. 5 of the instructions subtracts Schedule 3 lines 1
   and 6l (both zero here) from Form 1040 line 18. The smaller of that limit
   and line 9c carries to Schedule 3 line 2.
3. Form 8880 lines 1–7 use each spouse’s Roth deposits and code D amounts
   less distributions. Subtract joint-year distributions in both columns
   and owner-only distributions in the corresponding column. Floor each
   difference at zero and cap it at $2,000. Line 9 uses the joint AGI column.
   Line 11 uses the p. 2 worksheet, subtracting Schedule 3 lines 1–3, 6d and
   6l from Form 1040 line 18. Only line 2 is nonzero here. The smaller of
   lines 10 and 11 goes to Schedule 3 line 4.
4. Schedule 3 line 8 adds lines 2 and 4 and carries to Form 1040 line 20.
   Schedule 8812 line 13 is a [supplied input](../credit-order-2026/evidence.md) equal to line 18
   less those two credits, floored at zero. Line 14 limits the child credit
   to that amount. Form 1040 lines 19–24a subtract the credits from tax,
   floor at zero and add no other taxes.

CS3 and CS4 reverse the spouses. CS5 stops on Form 8880 line 7 because
the shared distribution exhausts both contributions. CS6–CS8 bracket
the $80,500 rate boundary to the cent. CS8 enters zero on line 9 and stops.
After a stop the uncompleted fields are blank and Schedule 3 line 4 is zero.

For CS1, line 18 is $4,067. Care uses $2,100, leaving $1,967 for the
Form 8880 limit. The saver’s credit is $4,000 × 10% = $400, leaving
$1,567 for Schedule 8812. Line 24a is zero. Checking the intermediate
amounts distinguishes other allocations that would also yield zero.

The tests retain exact products. The absolute $0.00000001 tolerance
covers binary64 arithmetic over this wage range and is smaller than the
$0.0001 increment of a cent multiplied by a two-place rate.

## Source editions

| Document | SHA-256 |
| --- | --- |
| [Form 8880 (2026)](https://www.irs.gov/pub/irs-pdf/f8880.pdf) | `a85be44f0743eb3c4df9cb7523b452553275fc6725e6cf9ad28b63c7354a4802` |
| [Form 2441 (2026)](https://www.irs.gov/pub/irs-pdf/f2441.pdf) | `c2ce8c73aba7257f08716ea4345b47c1284fda17b05d77807b5ac7582447a360` |
| [Instructions for Form 2441 (2026)](https://www.irs.gov/pub/irs-pdf/i2441.pdf) | `a0bc7b58bc41890c9b52dd73019cc9de0ae0519c8926c690d012b3557226781b` |
| [Schedule 3 (2026)](https://www.irs.gov/pub/irs-pdf/f1040s3.pdf) | `86c6d0c15c80a287c61cbc01fa9c15690aaa4bec6f4d5a918eef2c3b1703f92c` |
| [Schedule 8812 (2026)](https://www.irs.gov/pub/irs-pdf/f1040s8.pdf) | `05b96bd809b37cfd0c223ac0909d2d82645eb8bfd6244701189f40ab8a4ab45c` |
| [Form 1040 (2026)](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [Publication 1040 (2026)](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [Form 6251 (2026)](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [Form 8959 (2026)](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
