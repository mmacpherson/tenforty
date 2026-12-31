# Child care and dependent credits on 2026 wage returns

**Independent derivation.** Claude (Opus) read the IRS documents below on
2026-12-24 UTC without repository access. A second reviewer checked the 24
requested returns by hand. Another 123 cases probe rate changes at one cent
below, at and one cent above the printed upper limits.

- `cases.csv` contains 102 admitted returns. The original 24 cases are S01–S07,
  H01–H07 and J08–J17. J09 and J10 swap the higher and lower earners.
- `below-floor.csv` contains 45 Single cases around the $15,000–$43,000
  boundaries. They check Form 2441 in isolation through line 9a. The household
  path refuses them before evaluating credits. See the
  [dependent household evidence](../dependent-households-2026/evidence.md)
  for the EIC floors, tax table and AMT calculations.

## Assumptions and arithmetic

The caller confirms filing status and eligibility. Each owner has one W-2,
box 5 equals box 1, and box 10 is zero. Wages are the only income and each
owner's earned income equals their box 1. All children qualify for Schedule
8812 line 4. Those under 13 qualify for care throughout the care period.
Ages illustrate the classifications. One eligible unrelated licensed center
received the work-related expenses during 2026. There are no deemed earnings,
benefits, reimbursements, carryovers, prior-year expenses or other credits.

1. Form 2441 Part II lines 2–6 cap total eligible expenses at $3,000 for
   one qualifying person and $6,000 for two or more. Take the smallest of
   that amount, the filer's wages and the spouse's wages (repeat the filer's
   wages for a nonjoint return).
2. Line 7 equals Form 1040 line 11a. On the 2026 instructions p. 5, line 8
   includes the upper endpoint of each row. The rate falls from 50% to 35%
   in one-point steps above $15,000 through $43,000. It remains 35% through
   $75,000 ($150,000 joint), then falls one point per $2,000 ($4,000 joint)
   to 20% above $103,000 ($206,000 joint). See the
   [isolated Form 2441 fixtures](../form2441-2026/) for the printed bands.
3. Line 9a is line 6 times line 8 and equals line 9c here. The final
   Credit Limit Worksheet on p. 5 subtracts Schedule 3 lines 1 and 6l
   (both zero) from Form 1040 line 18. Line 11 is the smaller of line 9c
   and this limit. Schedule 3 lines 2 and 8 carry it to Form 1040 line 20.
4. Schedule 8812 line 13 is a [supplied input](../credit-order-2026/evidence.md) equal to
   Form 1040 line 18 less Schedule 3 lines 2 and 4, floored at zero.
   Line 4 is zero here. The draft worksheet columns are excluded.
   Schedule 8812 lines 5–14 limit the $2,200 per eligible child to the
   remaining tax. Form 1040 line 19 takes that credit. Subtract lines 19
   and 20 from line 18 and floor at zero. Line 23 is zero, so line 22 equals
   line 24a. The cases stop before payments and refundable credits.

Keep exact decimal products, including the tax worksheet fractions of a cent.
The $0.00000001 absolute tolerance allows binary64 error far below a
$0.0001 change from a one-cent input times a two-place rate.

## Source editions

| Document | SHA-256 |
| --- | --- |
| [Form 2441 (2026)](https://www.irs.gov/pub/irs-pdf/f2441.pdf) | `c2ce8c73aba7257f08716ea4345b47c1284fda17b05d77807b5ac7582447a360` |
| [Instructions for Form 2441 (2026)](https://www.irs.gov/pub/irs-pdf/i2441.pdf) | `a0bc7b58bc41890c9b52dd73019cc9de0ae0519c8926c690d012b3557226781b` |
| [Schedule 3 (Form 1040) 2026](https://www.irs.gov/pub/irs-pdf/f1040s3.pdf) | `86c6d0c15c80a287c61cbc01fa9c15690aaa4bec6f4d5a918eef2c3b1703f92c` |
| [Schedule 8812 (Form 1040) 2026](https://www.irs.gov/pub/irs-pdf/f1040s8.pdf) | `05b96bd809b37cfd0c223ac0909d2d82645eb8bfd6244701189f40ab8a4ab45c` |
| [Form 1040 (2026)](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [Publication 1040 (2026)](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [Form 6251 (2026)](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [Form 8959 (2026)](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
