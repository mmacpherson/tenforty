# Standard Deduction Worksheet for Dependents, 2026

**Independent derivation.** The aqx-2026-lift5-dependent deriver used
section 1 of 2026-lift5-inputs.md and IRS sources on 2026-12-27, without
repository or calculator access. Offline verification rebuilt the CSV
byte for byte, checked 66 quotations and 210 hand values, including 17
table cells. A separate recomputation matched 510 cells on 85 rows,
excluding two joint business controls and the incomplete student return.

| File (LF) | SHA-256 |
|---|---|
| Derivation cases.csv | `88f7e229112a9a1ac7f8cda7ece125f14d08d040eb0b12c55e6ce7f042404be5` |
| Repository cases.csv | `88f7e229112a9a1ac7f8cda7ece125f14d08d040eb0b12c55e6ce7f042404be5` |

| Group | Computed | Refused | Mapped cells | Inputs and checks |
|---|---:|---:|---:|---|
| 1 | 39 | 0 | 2,687 | Single and separate wages, age, blindness, spouse itemizing, worksheet lines 1–4c and 1040 lines 12e–24a |
| 2 | 2 | 21 | 125 | Head of household and Single baseline, joint and surviving spouse refusals |
| 3 | 12 | 4 | 980 | Schedule C profit and loss, Schedule SE stop, pensions, unemployment, interest, dividends and long gains, Schedule 1 line 15, Form 8995 and qualified dividends worksheet |
| 4 | 10 | 0 | 676 | Schedule A election and ties with and without blindness, Form 6251 and final tax |

## Calculation and scope

Draft 1040 instructions pp. 36–38 and Rev. Proc. 2025-32 §4.14
give the line 12a worksheet. With Schedule 1 lines 6, 8r, 8t and 8u
excluded, earned income is wages plus signed Schedule C profit less
Schedule 1 line 15. Below $400 of net SE earnings the SE deduction
is zero. Take the greater of $1,350 and earned income plus $450, limit
to $16,100 ($24,150 for Head of Household), then add $2,050 per age
or blindness box ($1,650 on a separate return). A January 1, 1962
birthday counts for age. Apply Exception 2 on p. 37 when a separate
spouse itemizes. The standard amount becomes zero, including additions.
Auto uses the available standard amount on a tie unless itemizing is
mandatory. With $5,000 wages and $1,000 interest the tie is $5,450,
or $7,500 with blindness.

Use Schedule 1-A Part V and Schedule R lines 10–22 on the age route.
Schedule R uses the credit limit on p. 4. The child AMT exemption
alternative in Rev. Proc. §4.11 changes no row. The 2026 Form 6251
and draft instructions have no corresponding worksheet. ISO adjustments
remain outside this scope. Compute the regular tax with Pub 1040 pp. 2–13
and the draft 1040 p. 41 worksheet where indicated. Keep intermediate
amounts exact, including half SE tax. The absolute $0.00000001 comparison
allowance covers final conversion to binary64 only.

The caller verifies claimability. Nine admitted controls test arithmetic
under stipulated facts, including adults at or above the qualifying
relative gross income limit. They do not establish legal eligibility.
The private path refuses all 22 joint claims pending the refund-only
and individual earnings questions, and the surviving spouse because
worksheet line 3 omits that status. The draft Form 8615 screen
(1040 instructions p. 39 and i8615 p. 1) needs facts beyond income.
Both $3,000 gain examples refuse, including the adult. The screen sums
taxable interest, total dividends including qualified dividends once,
positive net gains, positive passive rent, taxable IRA and pension
amounts and unemployment. Losses cannot offset another category.
Aggregate other income and Social Security benefits stay outside the
screen. No alternative calculation or unreached blank is an expectation.

`PROV_` inside a cell marks a draft dependency. The per-row
`prov_dependencies` identifies the affected steps, including Schedule A,
the earned income footnote, the Form 8995 minimum and the gain worksheet.
Recheck the catalog entry `DependentDeduction` when final instructions arrive.

## Source ledger

| IRS source | Retrieved UTC | SHA-256 |
|---|---|---|
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | 2026-12-27T18:52:06Z | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | 2026-12-27T18:52:06Z | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | 2026-12-27T18:52:15Z | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | 2026-12-27T18:54:43Z | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | 2026-12-27T18:54:43Z | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | 2026-12-27T18:54:43Z | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040s3.pdf](https://www.irs.gov/pub/irs-pdf/f1040s3.pdf) | 2026-12-27T18:54:44Z | `86c6d0c15c80a287c61cbc01fa9c15690aaa4bec6f4d5a918eef2c3b1703f92c` |
| [f1040sr.pdf](https://www.irs.gov/pub/irs-pdf/f1040sr.pdf) | 2026-12-27T18:54:44Z | `945275e6be3cc7353a3faf165ddd7ccb79e3c8a43abe6678d4c47f8207594cb5` |
| [i1040sr.pdf](https://www.irs.gov/pub/irs-pdf/i1040sr.pdf) | 2026-12-27T18:54:44Z | `8e3304b3f6c1ed669dee3fb6fa2841f09cbaf362531b1b0d1ee21340ec746fae` |
| [f1040sse.pdf](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) | 2026-12-27T18:54:44Z | `a42f5a19c0e84a966a49b5f4ca021d3f49c4fda2e087da0b00bf2003525f8655` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | 2026-12-27T18:54:45Z | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [f1040sd.pdf](https://www.irs.gov/pub/irs-pdf/f1040sd.pdf) | 2026-12-27T18:54:47Z | `740d5abb79630ef1ef30e2b199e53685b666f9ec8aaf3137b221204eca6d0f9e` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | 2026-12-27T18:54:53Z | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [i8615--dft.pdf](https://www.irs.gov/pub/irs-dft/i8615--dft.pdf) | 2026-12-27T18:54:54Z | `ac1ec51a5367dfa8187ea9fef43fb6cbf87b4ca1324bf3084c5557407a03160f` |
| [f8995--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf) | 2026-12-27T18:54:56Z | `d698390e2990de21b8df9ccb485f9309b817707d4871581118337bf7c1b14fd8` |
| [i8995--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf) | 2026-12-27T18:54:56Z | `08734962e67437d741b4d3f234a10296f230ac161058f01b2185d4c7e07125c4` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | 2026-12-27T18:55:55Z | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [f1040sa--dft.pdf](https://www.irs.gov/pub/irs-dft/f1040sa--dft.pdf) | 2026-12-27T18:58:46Z | `cb9d9e8da952e486d1e024a3b713021d63728a4b67b209290458f87a6aab6631` |
