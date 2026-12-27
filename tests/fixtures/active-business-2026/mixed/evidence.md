# Mixed 2026 business returns

**Independent derivation.** The lift 3 mixed deriver used the group 3
request in 2026-lift3-business-inputs.md without access to this repository
or any tax software. Offline verification checked 93 quotations, 21 tax
computation rows, 2,062 Tax Table rows and 77 hand calculations. The
conductor independently checked 1,177 cells, taking the Schedule R
credit from the derivation. The tests compare that credit directly to
the separate worksheet output. Both copies use LF.

| File | SHA-256 |
| --- | --- |
| aqx-2026-lift3-mixed/cases.csv | `6852674ea3e21a272696b1fb3e77d75d23bb979d58bb62705c0dfc2ff7999e07` |
| cases.csv | `6852674ea3e21a272696b1fb3e77d75d23bb979d58bb62705c0dfc2ff7999e07` |

| Inputs | Rows | Principal comparisons |
| --- | ---: | --- |
| Interest, dividends, net capital gain or loss and active profit | 56 | Schedule D 15, 16 and 21, Form 8995 lines 11–17 and 1040 lines 13b–16 |
| Special gains with ISO and deduction elections | 25 | QBI net capital gain, both line 16 worksheets as applicable, 6251 lines 1a–11 and Part III |
| NIIT threshold pairs, including joint split and surviving spouse | 12 | Both Schedules SE, 8960 lines 4a–4c and 12–17, 8959, Schedule 2 and the two 8995-A cases |
| Age, blind boxes, tips, overtime, car interest, itemizing and ISO | 14 | Schedule 1-A, election, 6251, Schedule R lines 10–22 including the tax limit, 1040 lines 18, 20, 22 and 24a |

## Arithmetic

Apply the [owner](../owners/evidence.md) rules for Schedule SE and the
[phase-in](../high/evidence.md) rules for the deduction. Draft Form 8995
instructions p.6 lines 11–12 subtract the deduction election and Schedule
1-A line 44 before the income limit. Include qualified dividends plus
the positive lesser of Schedule D lines 15 and 16, including every
special-rate component. For surviving spouses use the $201,750 limit
(Rev. Proc. 2025-32 §4.26), so two rows require Form 8995-A.

Draft Form 8960 instructions pp.2 and 23 exclude active business income.
Line 4a combines Schedule C profit and passive rent. Line 4b reverses the
profit. The SE deduction enters only through AGI. No investment expense
allocation or foreign income exclusion applies. The same MAGI feeds
Schedule 1-A parts II–V. Form 6251 line 1a excludes the senior deduction
on line 43 and keeps the full QBI deduction. The [itemized gains
cases](../../gains-2026/itemized/evidence.md) give the line 2a and 3 rules.

Schedule R p.2 and its instructions p.4 Credit Limit Worksheet start
from 1040 line 18 including AMT, with no competing credits here. At
$5,000 wages and $1,500 profit, half the SE tax is $105.971625. For
married separate living apart, subtract half of AGI over $5,000 from
$3,750 and take 15%, giving $457.947871875. The $498 regular tax allows
the full credit. Living together bars it. Single and joint age cases
with $200,000 ISO use $750 against AMT.

Each row identifies draft dependencies and Tax Table lookups. All 107
computations through 1040 line 24a remain provisional. Use exact products,
parse decimals and fractions with Fraction, and compare populated numeric
cells with absolute $1e-8 tolerance for final conversion to binary64 only. Blank cells
are skipped. Tax Table entries use the published rows.

## Sources

| File | Retrieved UTC | SHA-256 |
| --- | --- | --- |
| [f8995--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf) | 2026-12-27T01:58:18Z | `d698390e2990de21b8df9ccb485f9309b817707d4871581118337bf7c1b14fd8` |
| [f8995a--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995a--dft.pdf) | 2026-12-27T01:58:18Z | `ab37e54f8be99cbc3a2e3c338324b9450e51c4ea8ebbd8fc9a752ce7fab43a49` |
| [f8995aa--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995aa--dft.pdf) | 2026-12-27T01:58:19Z | `b3de8da56451b067a23bce66c6d46a791eae3559c248888843eda4b561b6bdf3` |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | 2026-12-27T01:58:20Z | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | 2026-12-27T01:58:20Z | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | 2026-12-27T01:58:21Z | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | 2026-12-27T01:58:21Z | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040sa--dft.pdf](https://www.irs.gov/pub/irs-dft/f1040sa--dft.pdf) | 2026-12-27T01:58:22Z | `cb9d9e8da952e486d1e024a3b713021d63728a4b67b209290458f87a6aab6631` |
| [f1040sd.pdf](https://www.irs.gov/pub/irs-pdf/f1040sd.pdf) | 2026-12-27T01:58:22Z | `740d5abb79630ef1ef30e2b199e53685b666f9ec8aaf3137b221204eca6d0f9e` |
| [f1040sse.pdf](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) | 2026-12-27T01:58:23Z | `a42f5a19c0e84a966a49b5f4ca021d3f49c4fda2e087da0b00bf2003525f8655` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | 2026-12-27T01:58:23Z | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | 2026-12-27T01:58:24Z | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | 2026-12-27T01:58:24Z | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [f1040sr.pdf](https://www.irs.gov/pub/irs-pdf/f1040sr.pdf) | 2026-12-27T01:58:25Z | `945275e6be3cc7353a3faf165ddd7ccb79e3c8a43abe6678d4c47f8207594cb5` |
| [i8995--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf) | 2026-12-27T01:58:31Z | `08734962e67437d741b4d3f234a10296f230ac161058f01b2185d4c7e07125c4` |
| [i8995a--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995a--dft.pdf) | 2026-12-27T01:58:31Z | `1f546f38ae4650ab4026ed8c8a61dfd93a457d52d0c429c0a8eefeebae8f97df` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | 2026-12-27T01:58:33Z | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [i1040sd--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sd--dft.pdf) | 2026-12-27T01:58:36Z | `19edf0b79b86bd5b0ea16c7d989618eee7cffd448b8c593c62b9059bafc4758a` |
| [i1040sse.pdf](https://www.irs.gov/pub/irs-pdf/i1040sse.pdf) | 2026-12-27T01:58:36Z | `7054fa6c86d893018f69d15f461430a58a1ee3759e817de660ef6cdfe84dc2c0` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | 2026-12-27T01:58:37Z | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | 2026-12-27T01:58:37Z | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | 2026-12-27T01:58:38Z | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [i1040sr.pdf](https://www.irs.gov/pub/irs-pdf/i1040sr.pdf) | 2026-12-27T01:58:39Z | `8e3304b3f6c1ed669dee3fb6fa2841f09cbaf362531b1b0d1ee21340ec746fae` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | 2026-12-27T01:58:40Z | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | 2026-12-27T01:58:43Z | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [i1040sca--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sca--dft.pdf) | 2026-12-27T01:58:48Z | `68cd7e21cfe702f885f0dd670aaa7e66df79036161503b70b12add41f2bdf605` |
| [lii26-199A.html](https://www.law.cornell.edu/uscode/text/26/199A) | 2026-12-27T01:59:41Z | `06f20c96b0da69dbdccbe88bd015777b0782fa0985aaaf8aa40266542844df38` |
| [lii26-1.html](https://www.law.cornell.edu/uscode/text/26/1) | 2026-12-27T01:59:42Z | `41366e741b8e1f3ab1f61ec7eba118506aa01a7afe9f2eb3354031f0a2a07c5c` |
| [lii26-55.html](https://www.law.cornell.edu/uscode/text/26/55) | 2026-12-27T01:59:42Z | `abb9f5e491e892fdacce5f127bef4758a6e53ec4f6ab263966cfd1d77774cef8` |
| [lii26-56.html](https://www.law.cornell.edu/uscode/text/26/56) | 2026-12-27T01:59:43Z | `327af43516e051b09f7c253ff651568684d8f35d3b0dc277d990c1db250a17a3` |
| [lii26-68.html](https://www.law.cornell.edu/uscode/text/26/68) | 2026-12-27T01:59:44Z | `4915f8f83745b27f7fb9e309f216278321655b1fff00d81f6094bdbecd655fad` |
| [lii26-151.html](https://www.law.cornell.edu/uscode/text/26/151) | 2026-12-27T01:59:44Z | `c39a650268339ca6a15cd62ac188d703e7cb8be28cea98ffca8d742b8a7cc17b` |
| [lii26-163.html](https://www.law.cornell.edu/uscode/text/26/163) | 2026-12-27T01:59:45Z | `53ffe40298098e81a13e4f8a61f807299bd7e9856ff9ce55aee0dc5b6e1b091d` |
| [lii26-164.html](https://www.law.cornell.edu/uscode/text/26/164) | 2026-12-27T01:59:45Z | `a999141f1ac0f7dacfa91304df2bf34ae2f85c4c78c7766722066471cae08e93` |
| [lii26-224.html](https://www.law.cornell.edu/uscode/text/26/224) | 2026-12-27T01:59:46Z | `d58125b86656be3f6fb7dbd9fc0c8313cf3aeebea7431829fd60734e8fd466c7` |
| [lii26-225.html](https://www.law.cornell.edu/uscode/text/26/225) | 2026-12-27T01:59:46Z | `dac9157b0126dafe00605986acab451498b809718684535802555320b7ae2553` |
| [lii26-1411.html](https://www.law.cornell.edu/uscode/text/26/1411) | 2026-12-27T01:59:47Z | `e03b34fe5fc07c1be67da272550fdcc115773c2e75f24dffa29f8dccca394cb5` |
| [lii26-22.html](https://www.law.cornell.edu/uscode/text/26/22) | 2026-12-27T01:59:47Z | `477bf7f154a5a3edaebbfeb0b9d530d243e497482609bcbbcd561b72abac1585` |
| [lii26-63.html](https://www.law.cornell.edu/uscode/text/26/63) | 2026-12-27T01:59:48Z | `56e2a39debef03785018a194e0eb526f419121c240b64a7f976f5305c05fbcb8` |
| [lii26-1222.html](https://www.law.cornell.edu/uscode/text/26/1222) | 2026-12-27T06:10:46Z | `875a1e53e50a83c22cfbce98863197bffbea981a362fe266d2f9b0bff0dac140` |
