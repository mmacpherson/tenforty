# 2026 SALT with ordinary income, Schedule 1-A, NIIT and AMT

**Independent derivation.** The lift 1 SALT deriver worked without
repository access on 2026-12-26 UTC. Offline verification checked 67
source quotes and 74 hand values including four Tax Table cells. The
conductor recomputed 858 cells across all 66 returns.

- Source cases.csv SHA-256 `c8b861eea8712fb6d54a1913b758804b2d28118cb2041c8533629e9a5f0b2deb`
- Fixture cases.csv SHA-256 `c8b861eea8712fb6d54a1913b758804b2d28118cb2041c8533629e9a5f0b2deb`

## Calculation and precision

Combine wages, Schedule B lines 4 and 6, and Schedule 1 lines 5 and 9.
Rental losses are stipulated fully allowed and passive. In the two signed
controls use the supplied negative line 9 contribution directly. The
synthetic line 8z entry does not establish a reason for the loss.
Schedule 1-A line 3 and the SALT worksheet use this same AGI.

Under section 164(b)(6)–(7) and draft Schedule A instructions pages 7–8,
reduce $40,400 by 30% of MAGI above $505,000 ($252,500 separate),
floor at $10,000, then halve for separate filers. Line 5e takes the lesser
of this limit and taxes paid. The worksheet rows all have taxes paid at
least as large as the limit. Add R to line 7 for line 18. No row reaches
section 68 (Itemized Deduction Worksheet page 15). Auto takes Standard
on ties even if Itemized would cost less in total tax.

Form 1040 lines 12e and 13a deduct the election and Schedule 1-A line 44.
Apply draft Form 1040 instructions page 40 to line 16 using the Tax Table
below $100,000 and the computation worksheet on page 85 otherwise
(Rev. Proc. 2025-32 section 4.01). Form 6251 line 1a excludes the senior
deduction. Add back the standard deduction or line 7 on line 2a, ISO on
2i and R minus A on line 3 only when itemizing. Compare lines 9 and 10.
Form 8960 lines 8 and 12 include interest, dividends and rent with no
state tax allocated on 9b. Apply section 1411 to lines 13–17. Combine
with Form 8959 line 12 via Schedule 2 lines 6 and 17b through line 21
and Form 1040 lines 23 and 24a.

Keep products unrounded. Compare populated mapped lines including
explicit zeros with absolute tolerance $0.00000001 for binary arithmetic,
well below the $0.0005 separate-filer floor probe. Skip blanks.
Schedule A, its worksheets and the AMT exemption worksheet use draft
layouts (`PROV_`). See each row's `draft_dependency` for downstream
dependencies including the Tax Table, Form 6251 line 3 placement and
Form 8960 instructions.

## Sources retrieved 2026-12-26 UTC

| Source | SHA-256 |
| --- | --- |
| [final_f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [final_f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [final_f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [final_f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [final_f1040s3.pdf](https://www.irs.gov/pub/irs-pdf/f1040s3.pdf) | `86c6d0c15c80a287c61cbc01fa9c15690aaa4bec6f4d5a918eef2c3b1703f92c` |
| [final_f1040sb.pdf](https://www.irs.gov/pub/irs-pdf/f1040sb.pdf) | `f4b1827b12113dcdc2b5e14181b3c658fa5553a277dea02e5106000b592815af` |
| [final_f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [final_f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [final_f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [final_i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [final_f1040sr.pdf](https://www.irs.gov/pub/irs-pdf/f1040sr.pdf) | `945275e6be3cc7353a3faf165ddd7ccb79e3c8a43abe6678d4c47f8207594cb5` |
| [final_i1040sr.pdf](https://www.irs.gov/pub/irs-pdf/i1040sr.pdf) | `8e3304b3f6c1ed669dee3fb6fa2841f09cbaf362531b1b0d1ee21340ec746fae` |
| [dft_f1040sa.pdf](https://www.irs.gov/pub/irs-dft/f1040sa--dft.pdf) | `cb9d9e8da952e486d1e024a3b713021d63728a4b67b209290458f87a6aab6631` |
| [dft_i1040sca.pdf](https://www.irs.gov/pub/irs-dft/i1040sca--dft.pdf) | `68cd7e21cfe702f885f0dd670aaa7e66df79036161503b70b12add41f2bdf605` |
| [dft_i1040gi.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [dft_i6251.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [dft_i8960.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [usc26_164.html](https://www.law.cornell.edu/uscode/text/26/164) | `a999141f1ac0f7dacfa91304df2bf34ae2f85c4c78c7766722066471cae08e93` |
| [usc26_68.html](https://www.law.cornell.edu/uscode/text/26/68) | `4915f8f83745b27f7fb9e309f216278321655b1fff00d81f6094bdbecd655fad` |
| [usc26_1411.html](https://www.law.cornell.edu/uscode/text/26/1411) | `e03b34fe5fc07c1be67da272550fdcc115773c2e75f24dffa29f8dccca394cb5` |
