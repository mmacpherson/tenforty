# 2026 Schedule R with Schedule A and AMT

**Independent derivation.** The credits deriver worked without repository
access on 2026-12-26 UTC. The conductor independently recomputed ten
amounts per return. Offline verification covered 84 source quotes and
93 hand values including 14 published Tax Table cells. The LF files match.

- Source cases.csv SHA-256 `a522d20dc1a6d86d3bfa5428ed2e32569070fb4c1c2209b3d77a5ff0d6cfa022`
- Fixture cases.csv SHA-256 `a522d20dc1a6d86d3bfa5428ed2e32569070fb4c1c2209b3d77a5ff0d6cfa022`

## Calculation and precision

Use the eight age and living-arrangement shapes in the fixture. For each
election apply Form 1040 page 2 line 12e and Schedule A lines 5e and 18–19.
Auto uses the larger deduction and Standard on ties, even if that costs
more tax. Separate spouse itemization makes Schedule A mandatory even
at zero. Schedule 1-A page 3 Part V feeds line 13a. Form 6251 page 1
excludes line 43 from line 1a and adds back either Schedule A taxes or
the standard deduction. ISO enters line 2i. Carry AMT to 1040 line 17.

Schedule R page 1 boxes 1, 3, 7 and 8 select line 10 on page 2.
Subtract half the positive excess of AGI over line 15. There are no
nontaxable benefits here. Stop at a nonpositive line 19. Otherwise
multiply by 15% and cap at the Credit Limit Worksheet on page 4 of
the final Schedule R instructions. Its starting tax includes AMT.
Schedule 3 lines 1, 2 and 6l are zero. Line 22 flows through Schedule 3
line 6d to 1040 line 20. A separate filer who lived with the spouse
at any time is ineligible. With a smaller forced deduction, line 18 can
be positive even at low AGI without ISO.

Use whole dollars from the referenced Pub. 1040 table interval. Preserve
other products unrounded, including the $0.00075 tentative credits near
the line 19 stop. Compare populated numeric lines at absolute tolerance
1e-8 and zero relative tolerance for successive binary64 operations, as
in the [election cases](../../itemized-2026/evidence.md). Leave skipped
cells blank. Test election and line 19 checkbox separately.

## Provisional dependencies and sources

Schedule R and its instructions are final. Keep the election cases
provisional for Schedule A, the line 12b restriction and line 16 method
instructions. No row reaches section 68 or the MFS add-back. The ledger
includes earlier editions checked for availability. The source_note and
prov_dependency columns identify row-specific references.

| Source | SHA-256 |
| --- | --- |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040sr.pdf](https://www.irs.gov/pub/irs-pdf/f1040sr.pdf) | `945275e6be3cc7353a3faf165ddd7ccb79e3c8a43abe6678d4c47f8207594cb5` |
| [i1040sr.pdf](https://www.irs.gov/pub/irs-pdf/i1040sr.pdf) | `8e3304b3f6c1ed669dee3fb6fa2841f09cbaf362531b1b0d1ee21340ec746fae` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [i6251.pdf](https://www.irs.gov/pub/irs-pdf/i6251.pdf) | `b130e87362006177794ac29affd2637652cc4c8c03e54227891e2d1b9c976753` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040s3.pdf](https://www.irs.gov/pub/irs-pdf/f1040s3.pdf) | `86c6d0c15c80a287c61cbc01fa9c15690aaa4bec6f4d5a918eef2c3b1703f92c` |
| [f1040sa.pdf](https://www.irs.gov/pub/irs-pdf/f1040sa.pdf) | `c14acf3478f4c33f27ac6e8ecd9f94b6fb25b16745b341728bd27847d2ef56bb` |
| [i1040sca.pdf](https://www.irs.gov/pub/irs-pdf/i1040sca.pdf) | `b0999b12d9dc4b13868501a9c1879011c00d2fc035f13a1391251d355a6242c8` |
| [f1040sb.pdf](https://www.irs.gov/pub/irs-pdf/f1040sb.pdf) | `f4b1827b12113dcdc2b5e14181b3c658fa5553a277dea02e5106000b592815af` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [i1040gi.pdf](https://www.irs.gov/pub/irs-pdf/i1040gi.pdf) | `482e9c487c608f1bbeaceef35bc3c0933e8b35443cfff447e4279d590468364a` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [f1040sa--dft.pdf](https://www.irs.gov/pub/irs-dft/f1040sa--dft.pdf) | `cb9d9e8da952e486d1e024a3b713021d63728a4b67b209290458f87a6aab6631` |
| [i1040sca--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sca--dft.pdf) | `68cd7e21cfe702f885f0dd670aaa7e66df79036161503b70b12add41f2bdf605` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [i8960.pdf](https://www.irs.gov/pub/irs-pdf/i8960.pdf) | `b10fbb23ff4a053db197285497a00914c558e3ae0cdf5c956b7c0c7867376428` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
