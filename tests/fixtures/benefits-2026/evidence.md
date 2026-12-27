# Social Security benefits, 2026

**Independent derivation.** The aqx-2026-lift5-benefits deriver used
section 3 of 2026-lift5-inputs.md and IRS sources without repository access.
The 2026-12-27 verification rebuilt 160 rows, checked 92 source parameters
and 130 hand values, and parsed 2,062 Tax Table rows. A second calculation
matched 1,220 cells over the 122 complete cases (6b, 11a, 16, AMT, 18,
Schedule 3 line 6d, 19, 23, 24a and 28).

| LF file | SHA-256 |
|---|---|
| Derivation cases.csv | `99810d7d0885e12dd50621dea1d8da3716ea80f70ff6e6a710bd0521c20e8ae4` |
| Repository cases.csv | `99810d7d0885e12dd50621dea1d8da3716ea80f70ff6e6a710bd0521c20e8ae4` |

## Inputs and transfers

| Group | Complete cases | Mapped cells | Inputs and principal checks |
|---|---:|---:|---|
| A | 53 | 6,572 | Pensions around both thresholds and the taxable ceiling, joint allocation, MFS living answers |
| B | 32 | 3,910 | Taxable and exempt interest, distributions, unemployment, Schedule C, half SE, alternate ages |
| C | 18 | 2,240 | Forced itemizing or ISO AMT, Schedule R limits and line 6d on Schedule 3 |
| D | 15 | 1,961 | Wages and interest around the senior deduction and NIIT thresholds |
| E | 2 | 314 | Qualified dividends, gain and ISO adjustment, preferential tax and AMT |
| F | 2 | 296 | One qualifying child with EIC barred, Single and Head of Household, 8812 and 1040 lines 19 and 28 |

All 122 check the reached Social Security Benefits Worksheet lines, 1040
lines 6a, 6b, 11a, 15, 16 and 24a and the Schedule R reduction where
reached. The 15,293 mapped cells include repeated transfers, including
Pub 915 Worksheet 1 line 19. Additional checks cover the 1040 line 6d
box, gross line placement, scalar total tax and five zip outputs.
Blanks skip a line comparison. The PROV_ prefix inside a cell marks a
draft dependency. Compare exact products without optional whole-dollar
rounding. The $0.00000001 absolute allowance covers final conversion
to binary64. No rounding enters the threshold comparisons.

For 31 incomplete separate returns, exercise both living answers against
the supplied branch columns (6b, 15, 24a and Schedule R line 22).
Require the answer on all 30 with positive benefits, even if the two
tax figures coincide. The zero-benefit control has no age credit question.

## Calculation

- Final Pub 915 Worksheet 1 (pp. 8–11, 17) and draft 1040 instructions
  pp. 34–35. Combine household box 5 amounts. Assume no repayments,
  lump-sum election, special adjustments or Worksheet 1 line 5 exclusions.
  Add half the benefit to 1z, 2b, 3b, 4b, 5b, 7a, 8 and exempt interest.
  Subtract the applicable Schedule 1 adjustments including half SE.
  Enter zero if the result is nonpositive.
- Joint returns subtract $32,000 and use a $12,000 first band.
  Single, head, surviving spouse and separate apart all year subtract
  $25,000 and use $9,000. Take half the positive excess within that band
  up to half the benefit, plus 85% above the band. Separate filers who
  lived together at any time take 85% of worksheet line 7 directly.
  Cap both calculations at 85% of the benefit. Only 6b enters AGI.
- The deriver records gross receipts in the 4a and 5a columns even for
  fully taxable distributions. Compare these to the gross inputs and
  apply the [retirement evidence](../retirement-2026/evidence.md)
  separately for form placement (draft 1040 instructions pp. 29–30).
  Group C prose calls $1,000 other deductions. The CSV explicitly
  puts it on Schedule A line 7, with zero other deductions. The tests
  follow the CSV and check the corresponding AMT add-back.
- Final Schedule R p. 2 and instructions p. 4. Use 6a less 6b on
  13a, zero on 13b and add 13c to 17 on 18. Subtract from 12,
  then apply the 15% rate and limit by available tax including AMT.
  Group B defaults to age 40 with exceptions to early distribution
  tax. The four age-65 alternatives are distinct inputs.
- Schedule 1-A Part V and Form 8960 use AGI here. Benefits do not enter
  investment income or earned income. Group F uses draft 8812 Worksheet A
  after Schedule R. Draft worksheets also govern Form 8995, Schedule A,
  the qualified dividend calculation, Form 6251 transfers and Form 8960
  instructions. Tax Table below $100,000 and computation worksheet
  otherwise, applied separately to each taxable base.

## Published worked examples

Pub 915 p. 4 Worksheet A, pp. 8–11 Examples 1–4 and p. 13 Terry Jackson
before the lump-sum election give six worksheet checks (71 mapped cells).
Feed the combined income through the raw wage input. Example 2 supplies
a $1,000 IRA deduction. Feed that amount through the raw Schedule 1
adjustment path using the HSA contribution input solely to reach the
same worksheet line 6. These are worksheet checks only. The seventh
published row, Schedule R instructions p. 5 Jesse, uses disability
box 2. Retain it as evidence outside the age route.

## Source ledger

| Document | Retrieved UTC | SHA-256 |
|---|---|---|
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | 2026-12-27T18:52:10Z | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | 2026-12-27T18:52:17Z | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | 2026-12-27T18:52:18Z | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | 2026-12-27T18:52:18Z | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | 2026-12-27T18:52:18Z | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040s3.pdf](https://www.irs.gov/pub/irs-pdf/f1040s3.pdf) | 2026-12-27T18:52:18Z | `86c6d0c15c80a287c61cbc01fa9c15690aaa4bec6f4d5a918eef2c3b1703f92c` |
| [f1040sr.pdf](https://www.irs.gov/pub/irs-pdf/f1040sr.pdf) | 2026-12-27T18:52:19Z | `945275e6be3cc7353a3faf165ddd7ccb79e3c8a43abe6678d4c47f8207594cb5` |
| [i1040sr.pdf](https://www.irs.gov/pub/irs-pdf/i1040sr.pdf) | 2026-12-27T18:52:19Z | `8e3304b3f6c1ed669dee3fb6fa2841f09cbaf362531b1b0d1ee21340ec746fae` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | 2026-12-27T18:52:19Z | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | 2026-12-27T18:52:20Z | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [f1040s8.pdf](https://www.irs.gov/pub/irs-pdf/f1040s8.pdf) | 2026-12-27T18:52:20Z | `05b96bd809b37cfd0c223ac0909d2d82645eb8bfd6244701189f40ab8a4ab45c` |
| [f1040sd.pdf](https://www.irs.gov/pub/irs-pdf/f1040sd.pdf) | 2026-12-27T18:52:21Z | `740d5abb79630ef1ef30e2b199e53685b666f9ec8aaf3137b221204eca6d0f9e` |
| [f1040sse.pdf](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) | 2026-12-27T18:52:22Z | `a42f5a19c0e84a966a49b5f4ca021d3f49c4fda2e087da0b00bf2003525f8655` |
| [i1040sse.pdf](https://www.irs.gov/pub/irs-pdf/i1040sse.pdf) | 2026-12-27T18:52:22Z | `7054fa6c86d893018f69d15f461430a58a1ee3759e817de660ef6cdfe84dc2c0` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | 2026-12-27T18:52:23Z | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | 2026-12-27T18:52:23Z | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [p915.pdf](https://www.irs.gov/pub/irs-pdf/p915.pdf) | 2026-12-27T18:52:24Z | `96379c9698f185cced2107ce22bb7ed27da5a974e3ef7bca5df2d75e62f6d65a` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | 2026-12-27T18:52:30Z | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | 2026-12-27T18:52:30Z | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [i1040s8--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040s8--dft.pdf) | 2026-12-27T18:52:31Z | `d1b1893ee232e2cd909a94ac2ef3ba9f2bb2a9591f8f238a6c61b75db3bf4335` |
| [f1040sa--dft.pdf](https://www.irs.gov/pub/irs-dft/f1040sa--dft.pdf) | 2026-12-27T18:52:31Z | `cb9d9e8da952e486d1e024a3b713021d63728a4b67b209290458f87a6aab6631` |
| [f8995--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf) | 2026-12-27T18:52:32Z | `d698390e2990de21b8df9ccb485f9309b817707d4871581118337bf7c1b14fd8` |
| [i8995--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf) | 2026-12-27T18:52:32Z | `08734962e67437d741b4d3f234a10296f230ac161058f01b2185d4c7e07125c4` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | 2026-12-27T18:52:34Z | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
