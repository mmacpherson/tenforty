# Business wages and property for 2026

**Independent derivation.** The aqx-2026-lift5-qbi deriver worked from
section 4 of 2026-lift5-inputs.md and primary sources on 2026-12-27
without repository access. Offline verification reproduced all 198 rows
byte for byte, checked 125 hand values including five printed Tax Table
cells and verified 83 source quotations. A second calculation matched
1,140 cells on the 190 standard-deduction rows. The eight itemized rows
rely on the first derivation.

| File (LF) | SHA-256 |
|---|---|
| Derivation cases.csv | `b6f39ce3561ba933ba8383d96da2bd28ec6f5788b6fe012019fce237d83912cd` |
| Repository cases.csv | `b6f39ce3561ba933ba8383d96da2bd28ec6f5788b6fe012019fce237d83912cd` |

## What is checked

| Group | Rows | Numeric comparisons | Main inputs and lines |
|---|---:|---:|---|
| A | 70 | 8,240 | Five statuses, both business types, threshold, midpoint and end of phase-in |
| B | 68 | 8,334 | Wage and basis switches, Part II lines 4–13 and Part III lines 17–26 |
| C | 36 | 4,416 | Small profits, losses, minimum, Schedule A and Schedule C of 8995-A |
| L | 8 | 1,440 | Qualified dividends and long gains, income limit, ISO, preferential AMT |
| IT | 8 | 1,182 | Forced itemizing, SALT and section 68 screen, pre-QBI income |
| D | 8 | 872 | $400,000 profit with zero or positive wages and basis above the phase-in range |

The 24,484 cells include transfers checked against their source nodes.
The tests check form selection on every row, Part III completion on
every row and all ten lines when reached (102 rows). All 60 populated
service schedules cover lines 2–13. Parts II and IV share the component
from line 13 on lines 15, 16, 27 and 32 under the stipulated exclusions.
Blank cells skip comparisons. Unmodeled constant zeros such as REIT,
PTP, cooperative and prior-year carryover amounts are scope assumptions.
The loss controls check Schedule C lines 1a, 3 and 6 where populated.
The zip test checks AGI, deduction, taxable income, AMT and total tax.

All IDs are provisional. Strip the PROV_ prefix from individual cells
and parse decimals and n/d values as exact fractions. No optional
rounding. The absolute tolerance of $0.00000001 allows final binary64
conversion only. Computations use the printed Tax Table below $100,000
and the Tax Computation Worksheet otherwise (draft 1040 instructions
PDF pp. 73–85). For dividends and gains the worksheet on p. 42 applies
that test to each base separately.

## Calculation and readings awaiting confirmation

- Use a single active domestic business with profit F already reduced
  by its wages paid Y. The owner's wages W enter 1040 line 1a. Only
  that owner's covered wages reduce the Schedule SE wage base. Subtract
  the deductible half of SE tax from F. No other business, aggregation,
  carryover, cooperative or REIT amounts apply.
- Draft Form 8995 p. 2, instructions p. 6 and 8995-A instructions p. 7.
  Compare taxable income before QBI to the threshold. Start with AGI
  less deductions including 13a, using the itemized amount before
  section 68. None of these cases needs a section 68 reduction.
- Rev. Proc. 2025-32 section 4.26 and draft 8995-A pp. 2–3. Use Form
  8995 through $403,500 joint, $201,775 separate, $201,750 otherwise.
  For surviving spouses use the last category. Preserve the alternative
  joint threshold in qj_ columns outside expectations. Phase in over
  $150,000 joint and $75,000 otherwise under P.L. 119-21 section 70105.
- Draft Schedule A (8995-A) p. 2 lines 5–13. Within that range,
  multiply service income, Y and qualified property basis U by one
  minus excess over threshold divided by range. Above the range the
  service business contributes zero. A loss business contributes no
  wages or basis to Part II (Schedule C, December 2022).
- Draft 8995-A pp. 2–3. Line 3 is 20% of eligible QBI. Line 10 is
  the greater of 50% of wages or 25% of wages plus 2.5% of basis.
  When line 3 exceeds 10 inside the range, subtract the phase-in
  fraction of the difference from line 3. Otherwise line 11 supplies
  the smaller amount. Limit the component to 20% of positive income
  before QBI less net capital gain including qualified dividends.
- Instructions for 8995-A p. 8 line 40 and section 199A(d)(3) and (i).
  Apply the $400 minimum after the income limit if active QBI reaches
  $1,000. Use the service income after the applicable percentage.
  Full income changes 13 rows. The active_qbi_reading_B and rdB_
  columns retain this alternative outside expectations. Revisit both
  readings in the provisional catalog when instructions become final.

## Source ledger

| Document | Retrieved UTC | SHA-256 |
|---|---|---|
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | 2026-12-27T18:52:28Z | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | 2026-12-27T18:52:29Z | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | 2026-12-27T18:52:29Z | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | 2026-12-27T18:52:30Z | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040sse.pdf](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) | 2026-12-27T18:52:30Z | `a42f5a19c0e84a966a49b5f4ca021d3f49c4fda2e087da0b00bf2003525f8655` |
| [i1040sse.pdf](https://www.irs.gov/pub/irs-pdf/i1040sse.pdf) | 2026-12-27T18:52:31Z | `7054fa6c86d893018f69d15f461430a58a1ee3759e817de660ef6cdfe84dc2c0` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | 2026-12-27T18:52:32Z | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | 2026-12-27T18:52:33Z | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | 2026-12-27T18:52:33Z | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | 2026-12-27T18:52:33Z | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [f1040sd.pdf](https://www.irs.gov/pub/irs-pdf/f1040sd.pdf) | 2026-12-27T18:52:34Z | `740d5abb79630ef1ef30e2b199e53685b666f9ec8aaf3137b221204eca6d0f9e` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | 2026-12-27T18:52:44Z | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [f1040sa--dft.pdf](https://www.irs.gov/pub/irs-dft/f1040sa--dft.pdf) | 2026-12-27T18:52:44Z | `cb9d9e8da952e486d1e024a3b713021d63728a4b67b209290458f87a6aab6631` |
| [i1040sca--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sca--dft.pdf) | 2026-12-27T18:52:44Z | `68cd7e21cfe702f885f0dd670aaa7e66df79036161503b70b12add41f2bdf605` |
| [f8995--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf) | 2026-12-27T18:52:45Z | `d698390e2990de21b8df9ccb485f9309b817707d4871581118337bf7c1b14fd8` |
| [i8995--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf) | 2026-12-27T18:52:45Z | `08734962e67437d741b4d3f234a10296f230ac161058f01b2185d4c7e07125c4` |
| [f8995a--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995a--dft.pdf) | 2026-12-27T18:52:45Z | `ab37e54f8be99cbc3a2e3c338324b9450e51c4ea8ebbd8fc9a752ce7fab43a49` |
| [i8995a--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995a--dft.pdf) | 2026-12-27T18:52:46Z | `1f546f38ae4650ab4026ed8c8a61dfd93a457d52d0c429c0a8eefeebae8f97df` |
| [f8995aa--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995aa--dft.pdf) | 2026-12-27T18:52:46Z | `b3de8da56451b067a23bce66c6d46a791eae3559c248888843eda4b561b6bdf3` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | 2026-12-27T18:52:47Z | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | 2026-12-27T18:52:47Z | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | 2026-12-27T18:52:47Z | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [PLAW-119publ21.htm](https://www.govinfo.gov/content/pkg/PLAW-119publ21/html/PLAW-119publ21.htm) | 2026-12-27T18:53:47Z | `84000b07c382db50ead04ce65b70983e2dcd699a931d80cd3d2edac584e9004d` |
| [USCODE-2024-26-199A.htm](https://www.govinfo.gov/content/pkg/USCODE-2024-title26/html/USCODE-2024-title26-subtitleA-chap1-subchapB-partVI-sec199A.htm) | 2026-12-27T18:53:48Z | `3040a9ee50907163a7224e3930b8cbdc31bf83a5d29329e6ed28141f2e65d91c` |
| [ecfr-26-1.199A-1.htm](https://www.ecfr.gov/api/renderer/v1/content/enhanced/current/title-26?part=1&section=1.199A-1) | 2026-12-27T18:54:21Z | `0b3609146dbdb6e0714bca92aba708f3070d69c73c7749e35460c0690af3c5c6` |
| [ecfr-26-1.199A-5.htm](https://www.ecfr.gov/api/renderer/v1/content/enhanced/current/title-26?part=1&section=1.199A-5) | 2026-12-27T18:54:22Z | `9212df4a4146653b8fc08f89d08968d544b0ed1f5b3bef9e3925a6547d08ab97` |
| [f8995ac.pdf](https://www.irs.gov/pub/irs-pdf/f8995ac.pdf) | 2026-12-27T18:59:27Z | `30074d5ce00204c6ab09a6146b95043f1e4f81cf6849590dc2caab08b09ae99b` |
