# 2026 preferential income with Schedule A

**Independent derivation.** The lift 2 itemized deriver used primary
sources without repository access. Offline verification checked 39
source hashes, 124 quotes, 82 hand values and a byte-identical rebuild.
The conductor independently checked 1,444 cells. All 94 LF rows are included.

- Source cases.csv SHA-256 `17fe610c988ca315bc47e776d0813dc5201f59be1eccf17806080247ab94c29a`
- Fixture cases.csv SHA-256 `17fe610c988ca315bc47e776d0813dc5201f59be1eccf17806080247ab94c29a`

## Computation

- Group 1 varies LT at the SALT phase-down and ST around a $10,000 loss.
  Use Schedule D page 2 lines 16 and 21 to carry the allowed amount to
  Form 1040 line 7a and Form 8960 line 5a. Include that amount in SALT
  MAGI. Draft Schedule A instructions PDF page 9 apply the 30% phase-down
  before the floor, then halve for separate filers on worksheet line 10.
- Group 2 varies qualified dividends around the preferential thresholds
  in Rev. Proc. 2025-32 section 4.03. The separate upper triple misses
  the edge because SALT is capped. Both extra controls are retained.
  Each dollar then adds $1.15 to taxable income. The two bracketing
  cents give $306,849.989 and $306,850.0005 on Form 1040 line 15.
- Group 3 compares elections on the same gain mix. Schedule D page 2
  line 20 routes to the Schedule D Tax Worksheet. On Form 6251 add
  back Schedule A line 7 and the stipulated houseboat interest R less A
  on lines 2a and 3 when itemizing. With Standard, add back the standard
  deduction alone. Use the regular worksheet transfers in Part III.
  No state tax is allocated to Form 8960 line 9b.
- Group 4 compares Auto at ties, including Schedule 1-A and age and
  blindness boxes, then brackets the first positive ISO AMT. Auto uses
  Standard on equality unless the spouse mandates itemization, even if
  that costs more total tax. Only the senior deduction is removed from
  deductions on Form 6251 line 1a.

Use the draft Schedule A page 3 line 18 screen on 11b less 13a and
13b. All 36 positive screens stop at the status comparison on worksheet
line 6 (draft instructions PDF page 15). No section 68 reduction applies.
Preserve the provisional worksheet columns and each draft_dependency.
Use the original Tax Table amounts below $100,000 and the computation
worksheet otherwise for each ordinary comparison. Keep products unrounded.
Compare populated mapped cells with zero relative tolerance and absolute
tolerance $0.00000001 for binary arithmetic, well below the $0.0005
separate-filer threshold excess. Skip blank cells.

## Source ledger

| Source | Retrieval UTC | SHA-256 |
| --- | --- | --- |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | 2026-12-27T00:04:01Z | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | 2026-12-27T00:04:01Z | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | 2026-12-27T00:04:02Z | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040sb.pdf](https://www.irs.gov/pub/irs-pdf/f1040sb.pdf) | 2026-12-27T00:04:03Z | `f4b1827b12113dcdc2b5e14181b3c658fa5553a277dea02e5106000b592815af` |
| [f1040sd.pdf](https://www.irs.gov/pub/irs-pdf/f1040sd.pdf) | 2026-12-27T00:04:03Z | `740d5abb79630ef1ef30e2b199e53685b666f9ec8aaf3137b221204eca6d0f9e` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | 2026-12-27T00:04:04Z | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | 2026-12-27T00:04:04Z | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | 2026-12-27T00:04:04Z | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | 2026-12-27T00:04:07Z | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | 2026-12-27T00:04:08Z | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | 2026-12-27T00:04:08Z | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | 2026-12-27T00:04:25Z | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [f1040sa--dft.pdf](https://www.irs.gov/pub/irs-dft/f1040sa--dft.pdf) | 2026-12-27T00:04:25Z | `cb9d9e8da952e486d1e024a3b713021d63728a4b67b209290458f87a6aab6631` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | 2026-12-27T00:04:40Z | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [i1040sca--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sca--dft.pdf) | 2026-12-27T00:04:40Z | `68cd7e21cfe702f885f0dd670aaa7e66df79036161503b70b12add41f2bdf605` |
| [i1040sd--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sd--dft.pdf) | 2026-12-27T00:04:40Z | `19edf0b79b86bd5b0ea16c7d989618eee7cffd448b8c593c62b9059bafc4758a` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | 2026-12-27T00:04:41Z | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | 2026-12-27T00:04:41Z | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [usc26-1.htm](https://www.law.cornell.edu/uscode/text/26/1) | 2026-12-27T00:04:56Z | `41366e741b8e1f3ab1f61ec7eba118506aa01a7afe9f2eb3354031f0a2a07c5c` |
| [usc26-55.htm](https://www.law.cornell.edu/uscode/text/26/55) | 2026-12-27T00:04:57Z | `abb9f5e491e892fdacce5f127bef4758a6e53ec4f6ab263966cfd1d77774cef8` |
| [usc26-56.htm](https://www.law.cornell.edu/uscode/text/26/56) | 2026-12-27T00:04:57Z | `327af43516e051b09f7c253ff651568684d8f35d3b0dc277d990c1db250a17a3` |
| [usc26-68.htm](https://www.law.cornell.edu/uscode/text/26/68) | 2026-12-27T00:04:58Z | `4915f8f83745b27f7fb9e309f216278321655b1fff00d81f6094bdbecd655fad` |
| [usc26-164.htm](https://www.law.cornell.edu/uscode/text/26/164) | 2026-12-27T00:04:58Z | `a999141f1ac0f7dacfa91304df2bf34ae2f85c4c78c7766722066471cae08e93` |
| [usc26-1211.htm](https://www.law.cornell.edu/uscode/text/26/1211) | 2026-12-27T00:04:59Z | `4d506f9dac40fd07e71776bf4a53f2803fba40ba992c40244703ff8bcb3577c3` |
| [usc26-1411.htm](https://www.law.cornell.edu/uscode/text/26/1411) | 2026-12-27T00:04:59Z | `e03b34fe5fc07c1be67da272550fdcc115773c2e75f24dffa29f8dccca394cb5` |
| [usc26-63.htm](https://www.law.cornell.edu/uscode/text/26/63) | 2026-12-27T00:04:59Z | `56e2a39debef03785018a194e0eb526f419121c240b64a7f976f5305c05fbcb8` |
| [usc26-224.htm](https://www.law.cornell.edu/uscode/text/26/224) | 2026-12-27T00:05:00Z | `d58125b86656be3f6fb7dbd9fc0c8313cf3aeebea7431829fd60734e8fd466c7` |
| [usc26-225.htm](https://www.law.cornell.edu/uscode/text/26/225) | 2026-12-27T00:05:00Z | `dac9157b0126dafe00605986acab451498b809718684535802555320b7ae2553` |
| [usc26-163.htm](https://www.law.cornell.edu/uscode/text/26/163) | 2026-12-27T00:05:01Z | `53ffe40298098e81a13e4f8a61f807299bd7e9856ff9ce55aee0dc5b6e1b091d` |
| [usc26-151.htm](https://www.law.cornell.edu/uscode/text/26/151) | 2026-12-27T00:05:01Z | `c39a650268339ca6a15cd62ac188d703e7cb8be28cea98ffca8d742b8a7cc17b` |
| [usc26-3101.htm](https://www.law.cornell.edu/uscode/text/26/3101) | 2026-12-27T00:05:02Z | `a9783c3b0a6815d4fde8bd9ae5d0c2765fdf792dbc8e11ef0293a8a4332f7753` |
| [usc26-1222.htm](https://www.law.cornell.edu/uscode/text/26/1222) | 2026-12-27T00:05:02Z | `875a1e53e50a83c22cfbce98863197bffbea981a362fe266d2f9b0bff0dac140` |
