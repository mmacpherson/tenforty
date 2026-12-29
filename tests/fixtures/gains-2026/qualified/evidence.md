# Qualified Dividends and Capital Gain Tax Worksheet for 2026

**Independent derivation.** The qualified deriver worked without repository access on 2026-12-26 UTC.
The conductor verified the offline recomputation and independently checked the figures.
The 133 rows retain the original LF bytes.

- Source cases.csv SHA-256 `3ce0a75302e140ebd65ac668a0d2fd407e0310dbc3fa776e5e2bb74818049791`
- Fixture cases.csv SHA-256 `3ce0a75302e140ebd65ac668a0d2fd407e0310dbc3fa776e5e2bb74818049791`

Apply the draft Form 1040 line 16 worksheet. Lines 6 and 13 use
the breakpoints for each status. Lines 22 and 24 select the tax method
separately for lines 5 and 1. Line 25 takes the lesser of lines 23 and 24.
The seven synthetic controls test where line 24 binds, including the joint
crossing between $2,757.14 and $2,757.15.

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
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040sd.pdf](https://www.irs.gov/pub/irs-pdf/f1040sd.pdf) | `740d5abb79630ef1ef30e2b199e53685b666f9ec8aaf3137b221204eca6d0f9e` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040sb.pdf](https://www.irs.gov/pub/irs-pdf/f1040sb.pdf) | `f4b1827b12113dcdc2b5e14181b3c658fa5553a277dea02e5106000b592815af` |
| [i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [i1040tt.pdf](https://www.irs.gov/pub/irs-pdf/i1040tt.pdf) | `3c8edcb5025135d04faa2b9f1ea31f258ca4f759fbebc6345ab8afb6470f933b` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [dft-i1040gi.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [dft-i1040sd.pdf](https://www.irs.gov/pub/irs-dft/i1040sd--dft.pdf) | `19edf0b79b86bd5b0ea16c7d989618eee7cffd448b8c593c62b9059bafc4758a` |
| [dft-i6251.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [dft-i8960.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
