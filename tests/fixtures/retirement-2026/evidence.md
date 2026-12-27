# Retirement income and unemployment in 2026

**Independent derivation.** The aqx-2026-lift5-retirement deriver worked
from the retirement section of 2026-lift5-inputs.md without repository
access. The 2026-12-27 verification rebuilt all 130 rows, checked 78 hand
values, 26 Tax Table cells and Schedule R examples 1 and 2. A second
calculation checked Form 1040 lines 11a, 16, 17, 18, 23 and 24a and
Schedule 3 line 6d on every row (910 matches).

| LF file | SHA-256 |
|---|---|
| Derivation cases.csv | `0ac93201396f9de7efe085baf9bd5c55d76a9b1a60adb31bf1534b8b991f8317` |
| Repository cases.csv | `0ac93201396f9de7efe085baf9bd5c55d76a9b1a60adb31bf1534b8b991f8317` |

## Inputs and line checks

| Group | Computed in tests | Mapped cells | Focus |
|---|---:|---:|---|
| A | 46 | 3,597 | Gross and taxable amounts, 1040 lines 4a–5b, Schedule 1 lines 7 and 10 |
| B | 62 | 5,256 | Schedule R, its tax limit, Schedule 3 and itemizing |
| C | 20 | 1,973 | Senior deduction, AGI and investment tax thresholds |

The two other B rows include a pension exclusion outside the Code.
They test refusal at admission on UntaxedPensionIsCodeCostRecovery.
For the 128 admitted rows the test compares reached lines mapped by
`_nodes`, scalar total tax and batch AGI, taxable income, AMT and total
tax. Blanks skip a comparison except for 92 checks of the numeric zero
placeholder on blank gross lines. The tests strip the PROV_ prefix
inside draft-dependent cells. Alternative readings in alt_ columns
are for review only. Absolute tolerance $0.00000001 covers conversion
of exact results to binary64. Products retain fractional cents.

## Calculation and limits

- Draft 1040 instructions pp. 29–32, 93. Preserve gross receipts separately.
  Report the gross on 4a or 5a for a partial or fully excluded distribution.
  A fully taxable distribution leaves the corresponding gross line blank.
  Add only 4b and 5b to line 9. Unemployment enters Schedule 1 line 7
  and flows through line 10 to Form 1040 line 8.
- Schedule R instructions pp. 1, 4, 6 and form p. 2. Use age boxes 1,
  3, 7 or 8. IRA rollovers or basis recovery and pension cost recovery
  under the Code leave 13b at zero. No other Schedule R exclusions apply.
  Reduce the initial amount by half the positive excess of AGI over
  line 15. Stop at a nonpositive line 19. Otherwise take 15% and limit
  it to available line 18 tax including AMT. Prior credits are zero.
  Compare reached lines 10, 12 and 14–22 and the limit worksheet,
  then Schedule 3 lines 6d, 7 and 8. Line 13b is a scope condition.
- Schedule 1-A Part V reduces each eligible senior's $6,000 by 6%
  of MAGI above $75,000 ($150,000 joint), floored at zero. Separate
  filers receive zero. Form 6251 line 1a excludes that deduction.
- Draft 1040 instructions p. 38 and draft Form 8995 instructions
  pp. 3, 5. The new income types affect AGI and the income limit,
  with earned income and business income calculated separately.
  Business profit is reduced by deductible half SE tax. Use the draft
  Tax Table below $100,000 and the Tax Computation Worksheet otherwise,
  including the ordinary portion in the qualified dividends worksheet.
- Draft 8960 instructions pp. 1, 8. Qualified plan distributions
  and unemployment increase MAGI but contribute zero investment income.
  Assume no early distribution tax or missed distribution tax and no
  disability pension before minimum retirement age.

## Source ledger

The date and hashes identify the editions used even when an IRS URL changes.

| Document | Retrieved UTC | SHA-256 |
|---|---|---|
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | 2026-12-27T18:52:31Z | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | 2026-12-27T18:52:33Z | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | 2026-12-27T18:52:34Z | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | 2026-12-27T18:52:35Z | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040s3.pdf](https://www.irs.gov/pub/irs-pdf/f1040s3.pdf) | 2026-12-27T18:52:36Z | `86c6d0c15c80a287c61cbc01fa9c15690aaa4bec6f4d5a918eef2c3b1703f92c` |
| [f1040sr.pdf](https://www.irs.gov/pub/irs-pdf/f1040sr.pdf) | 2026-12-27T18:52:37Z | `945275e6be3cc7353a3faf165ddd7ccb79e3c8a43abe6678d4c47f8207594cb5` |
| [i1040sr.pdf](https://www.irs.gov/pub/irs-pdf/i1040sr.pdf) | 2026-12-27T18:52:39Z | `8e3304b3f6c1ed669dee3fb6fa2841f09cbaf362531b1b0d1ee21340ec746fae` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | 2026-12-27T18:52:40Z | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | 2026-12-27T18:52:41Z | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [f1040sse.pdf](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) | 2026-12-27T18:52:42Z | `a42f5a19c0e84a966a49b5f4ca021d3f49c4fda2e087da0b00bf2003525f8655` |
| [i1040sse.pdf](https://www.irs.gov/pub/irs-pdf/i1040sse.pdf) | 2026-12-27T18:52:44Z | `7054fa6c86d893018f69d15f461430a58a1ee3759e817de660ef6cdfe84dc2c0` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | 2026-12-27T18:52:46Z | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | 2026-12-27T18:52:46Z | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | 2026-12-27T18:53:32Z | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | 2026-12-27T18:53:33Z | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [f8995--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf) | 2026-12-27T18:53:34Z | `d698390e2990de21b8df9ccb485f9309b817707d4871581118337bf7c1b14fd8` |
| [i8995--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf) | 2026-12-27T18:53:36Z | `08734962e67437d741b4d3f234a10296f230ac161058f01b2185d4c7e07125c4` |
| [p575--dft.pdf](https://www.irs.gov/pub/irs-dft/p575--dft.pdf) | 2026-12-27T18:53:37Z | `ba325be68d9c43f14ec94b326ada3b66a5293c2ce9121b422a54816a91912595` |
| [f1040sa--dft.pdf](https://www.irs.gov/pub/irs-dft/f1040sa--dft.pdf) | 2026-12-27T18:56:38Z | `cb9d9e8da952e486d1e024a3b713021d63728a4b67b209290458f87a6aab6631` |
| [i1040sca--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sca--dft.pdf) | 2026-12-27T18:56:39Z | `68cd7e21cfe702f885f0dd670aaa7e66df79036161503b70b12add41f2bdf605` |
