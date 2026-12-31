# 2026 Form 6251 line 13 with positive AMT

**Independent derivation.** The lift 2 AMT transfer deriver worked from
primary sources without repository access. Offline verification checked
21 hashes, 82 quotes, 16 parameters and 175 hand values, including three
complete Part III calculations. The conductor recomputed 77 cells.
All six LF rows reproduce byte for byte.

- Source cases.csv SHA-256 `4ed25d5e58c737ec58d5c8633633f56265b11ccb67aece7f6f1da1c1fd5f7c53`
- Fixture cases.csv SHA-256 `4ed25d5e58c737ec58d5c8633633f56265b11ccb67aece7f6f1da1c1fd5f7c53`

## Provisional form reading

Use wages, interest, dividends and Schedule D gains with the standard
deduction. The ISO adjustment enters Form 6251 line 2i. On the draft
1040 instructions page 41, Qualified Dividends and Capital Gain Tax
Worksheet line 4 adds lines 2 and 3. Line 10 limits that sum to taxable
income for regular tax. Final Form 6251 page 2 line 13 takes line 4.
These cases use the regular worksheet amounts under the draft Form 6251
instructions page 13. Line 16 takes the smaller of lines 12 and 15.
Compare Part III through line 40, AMT on line 11 and total tax on 1040
line 24a. The three surviving-spouse wage points around $32,200 put
line 4 one cent above, equal to and one cent below taxable income.

Rev. Proc. 2025-32 sections 4.03, 4.10 and 4.14 give the breakpoints,
exemptions and deductions. Worksheet line 22 uses the $0 to under $5
row on Pub 1040 page 2. Line 24 uses page 14 sections A and B. Keep
products unrounded. The shared absolute tolerance of $0.00000001 allows
for binary arithmetic on sub-million-dollar amounts and retains the
$0.0005 difference at the one-cent boundary.

## Open 15% band question

The deriver reads the cross-reference from 26 USC 55(b)(3)(C)(ii) to
1(h)(1)(C)(ii) as potentially limiting the 15% band by regular taxable
income. At the four positive excesses that would shift the excess to
20%, raising AMT by $11.783, $305, $610 and $0.0005 respectively.
[Final instructions](../../mfs-amt-2026/evidence.md) p. 13 still direct
the filer to the regular worksheet amounts when none of statements 1–3
apply. Form 6251 line 13 specifies worksheet line 4, even above regular
taxable income. The tests use that printed rule. The alternative statutory
interpretation remains a question about the 15% band. The regular
worksheet still depends on the draft Form 1040 instructions.

The CSV retains three alternatives for review. `STAT1_` floors the
statutory excess, `STAT2_` uses the literal expression without a floor,
and `PROV_L10_` tests a hypothetical substitution of worksheet line 10
for line 4 that the deriver found no source for.

## Source ledger

| Source | Retrieved UTC | SHA-256 |
| --- | --- | --- |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | 2026-12-27T00:43:33Z | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | 2026-12-27T00:43:33Z | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040sb.pdf](https://www.irs.gov/pub/irs-pdf/f1040sb.pdf) | 2026-12-27T00:43:34Z | `f4b1827b12113dcdc2b5e14181b3c658fa5553a277dea02e5106000b592815af` |
| [f1040sd.pdf](https://www.irs.gov/pub/irs-pdf/f1040sd.pdf) | 2026-12-27T00:43:34Z | `740d5abb79630ef1ef30e2b199e53685b666f9ec8aaf3137b221204eca6d0f9e` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | 2026-12-27T00:43:34Z | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [i6251.pdf](https://www.irs.gov/pub/irs-pdf/i6251.pdf) | 2026-12-27T00:43:34Z | `b130e87362006177794ac29affd2637652cc4c8c03e54227891e2d1b9c976753` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | 2026-12-27T00:43:35Z | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [i1040gi.pdf](https://www.irs.gov/pub/irs-pdf/i1040gi.pdf) | 2026-12-27T00:43:35Z | `482e9c487c608f1bbeaceef35bc3c0933e8b35443cfff447e4279d590468364a` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | 2026-12-27T00:43:35Z | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [i1040sd.pdf](https://www.irs.gov/pub/irs-pdf/i1040sd.pdf) | 2026-12-27T00:43:36Z | `650643a686378b7573e4f4476ee4e7c9f9bab1384314dca32dc336f7b2276002` |
| [i1040sd--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sd--dft.pdf) | 2026-12-27T00:43:36Z | `19edf0b79b86bd5b0ea16c7d989618eee7cffd448b8c593c62b9059bafc4758a` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | 2026-12-27T00:43:37Z | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [i8960.pdf](https://www.irs.gov/pub/irs-pdf/i8960.pdf) | 2026-12-27T00:43:37Z | `b10fbb23ff4a053db197285497a00914c558e3ae0cdf5c956b7c0c7867376428` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | 2026-12-27T00:43:37Z | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | 2026-12-27T00:43:37Z | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | 2026-12-27T00:43:38Z | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | 2026-12-27T00:43:38Z | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | 2026-12-27T00:43:51Z | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [lii_26usc55.html](https://www.law.cornell.edu/uscode/text/26/55) | 2026-12-27T00:43:55Z | `abb9f5e491e892fdacce5f127bef4758a6e53ec4f6ab263966cfd1d77774cef8` |
| [lii_26usc1.html](https://www.law.cornell.edu/uscode/text/26/1) | 2026-12-27T00:43:56Z | `41366e741b8e1f3ab1f61ec7eba118506aa01a7afe9f2eb3354031f0a2a07c5c` |
| [lii_26usc1411.html](https://www.law.cornell.edu/uscode/text/26/1411) | 2026-12-27T00:47:12Z | `e03b34fe5fc07c1be67da272550fdcc115773c2e75f24dffa29f8dccca394cb5` |
