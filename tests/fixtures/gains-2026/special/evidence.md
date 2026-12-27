# Special-rate gains for 2026

**Independent derivation.** The special deriver worked without repository access on 2026-12-26 UTC.
The conductor verified the offline recomputation and independently checked the figures.
The 77 rows retain the original LF bytes.

- Source cases.csv SHA-256 `31842f1b6cb9bf7a983cccaa10cd8bc2837c9b496a200d81c60f013542252370`
- Fixture cases.csv SHA-256 `31842f1b6cb9bf7a983cccaa10cd8bc2837c9b496a200d81c60f013542252370`

C and U are final lines 18 and 19 included in LT. On the draft Schedule D Tax Worksheet line 21 include ordinary bracket room through the 24% band, with U first. Use line 21 plus line 22 on line 28. SPC-M-W200k leaves all $30,000 at 15% on line 30. Lines 39 and 42 carry the remaining 25% and 28% amounts. Line 47 takes the smaller of lines 45 and 46.

All cases use one W-2 with equal boxes 1 and 5 and the standard deduction.
Ordinary dividends include QD. No carryovers, Form 4952 election, AMT basis
difference or allocable investment expenses apply. Use Schedule D page 2,
Form 1040 lines 7a and 16, the draft Form 1040 and Schedule D tax worksheets,
Form 6251 Parts I–III and Form 8960 lines 5a–17. Apply Rev. Proc. 2025-32
sections 4.01 and 4.03 to ordinary and preferential rates. Use the Tax Table
below $100,000 separately on each ordinary tax calculation. Retain unrounded
products, blank skipped cells and explicit zeros. The PROV_ columns preserve
draft dependencies including the regular worksheets and AMT transfers.

Use absolute tolerance $0.00000001 and zero relative tolerance. The
inputs have cent precision. Worksheet rate products keep sub-cent
precision. This allows binary representation error through chained
subtractions while distinguishing the $0.0002 joint cap margin.
A blank line is skipped. Folded transfers use the source node.

## Sources retrieved 2026-12-26 UTC

| Source | SHA-256 |
| --- | --- |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040sb.pdf](https://www.irs.gov/pub/irs-pdf/f1040sb.pdf) | `f4b1827b12113dcdc2b5e14181b3c658fa5553a277dea02e5106000b592815af` |
| [f1040sd.pdf](https://www.irs.gov/pub/irs-pdf/f1040sd.pdf) | `740d5abb79630ef1ef30e2b199e53685b666f9ec8aaf3137b221204eca6d0f9e` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [i1040sd--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sd--dft.pdf) | `19edf0b79b86bd5b0ea16c7d989618eee7cffd448b8c593c62b9059bafc4758a` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [usc26_1.html](https://www.law.cornell.edu/uscode/text/26/1) | `41366e741b8e1f3ab1f61ec7eba118506aa01a7afe9f2eb3354031f0a2a07c5c` |
| [usc26_1411.html](https://www.law.cornell.edu/uscode/text/26/1411) | `e03b34fe5fc07c1be67da272550fdcc115773c2e75f24dffa29f8dccca394cb5` |
| [usc26_55.html](https://www.law.cornell.edu/uscode/text/26/55) | `abb9f5e491e892fdacce5f127bef4758a6e53ec4f6ab263966cfd1d77774cef8` |
