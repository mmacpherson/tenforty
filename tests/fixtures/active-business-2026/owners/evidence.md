# 2026 active businesses and wage ownership

**Independent derivation.** The lift 3 owners deriver used
2026-lift3-business-inputs.md without access to the repository or tax
software. Offline verification checked 37 source hashes, 46 parameters,
27 rule quotes, three Tax Table rows, hand checks, edges and an identical
rebuild. The conductor independently recomputed 1,088 cells. Both copies
use LF.

| File | SHA-256 |
| --- | --- |
| aqx-2026-lift3-owners/cases.csv | `dcf4d0bbfeed29527d4671925cbbf0577d5aa1848e8404a050f46630a39c5e47` |
| cases.csv | `dcf4d0bbfeed29527d4671925cbbf0577d5aa1848e8404a050f46630a39c5e47` |

## Input and line coverage

| Inputs | Rows | Principal checks |
| --- | ---: | --- |
| Joint wage and profit swaps | 10 | Each Schedule SE lines 2–13 where reached, each QBI after deductible half |
| Different W-2 boxes, including 12 synthetic controls | 16 | 1040 line 1a, SE lines 8a–10, Form 8959 lines 1, 4 and 13–18 |
| Five statuses across the two Medicare thresholds | 30 | 8959 lines 7, 12 and 18, Schedule 2 lines 11, 15, 17b, 17d and 21 |
| Wage base exhaustion, zero or $10,000 wages | 8 | SE lines 6, 9–13 and 8995 income limit |
| Joint profit and loss | 4 | Schedule 1 lines 3 and 15, 8959 line 13, 8995 lines 1–2 and 13–17 |

**Ownership.** Apply Schedule SE page 1 separately per owner (instructions
page 2). Put box 3 plus box 7 on line 8a. Below the $400 stop keep signed
line 4c and skip the rest. When reached, line 10 uses the smaller of
line 6 and the remaining $184,500 wage base. Only the owning business
deducts line 13 under 26 CFR 1.199A-3(b)(1)(vi).

**Additional Medicare Tax.** Form 8959 instructions pages 1 and 4 combine
box 5 wages and the reached SE line 6 amounts. A stopped spouse contributes
zero. Multiply each excess by 0.009. In 2026 Schedule 2 takes Form 8959
line 18 on line 11 and line 12 on line 17b. These direct transfers share
the source nodes. Separate downstream subtotals check both destinations.

**QBI and income tax.** Combine signed QBI after the deductible halves.
Apply the income limit under 26 USC 199A(a) before checking the minimum
under subsection (i). All cases fit Rev. Proc. 2025-32 section 4.26.
Retain provisional labels through Form 1040 line 13b and downstream until
the final 8995 instructions confirm the draft layout. Use Pub 1040's joint
$82,400 to under $82,450 row for OWN-D-W0 and the Tax Computation Worksheet
for the other rows. Keep products unrounded. The parent fixture's absolute
tolerance of $0.00000001 allows for final conversion to binary64 on six-figure values
while preserving sub-cent changes at the wage-base and Medicare thresholds.

## Source ledger

| Source | Retrieved UTC | SHA-256 |
| --- | --- | --- |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | 2026-12-27T01:58:17Z | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | 2026-12-27T01:58:19Z | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040sse.pdf](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) | 2026-12-27T01:58:21Z | `a42f5a19c0e84a966a49b5f4ca021d3f49c4fda2e087da0b00bf2003525f8655` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | 2026-12-27T01:58:24Z | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [f8995--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf) | 2026-12-27T01:58:28Z | `d698390e2990de21b8df9ccb485f9309b817707d4871581118337bf7c1b14fd8` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | 2026-12-27T01:58:36Z | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | 2026-12-27T01:58:37Z | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | 2026-12-27T01:58:38Z | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | 2026-12-27T01:58:40Z | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | 2026-12-27T01:58:41Z | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [i1040sse.pdf](https://www.irs.gov/pub/irs-pdf/i1040sse.pdf) | 2026-12-27T01:58:45Z | `7054fa6c86d893018f69d15f461430a58a1ee3759e817de660ef6cdfe84dc2c0` |
| [i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | 2026-12-27T01:58:47Z | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | 2026-12-27T01:58:59Z | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [i8995--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf) | 2026-12-27T01:59:02Z | `08734962e67437d741b4d3f234a10296f230ac161058f01b2185d4c7e07125c4` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | 2026-12-27T01:59:06Z | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | 2026-12-27T01:59:08Z | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [usc26-199A.html](https://www.law.cornell.edu/uscode/text/26/199A) | 2026-12-27T01:59:46Z | `06f20c96b0da69dbdccbe88bd015777b0782fa0985aaaf8aa40266542844df38` |
| [usc26-1401.html](https://www.law.cornell.edu/uscode/text/26/1401) | 2026-12-27T01:59:49Z | `7f2b07efa4302158aadf98a4d572d4921e8bffa07e36c22e898418892fccd46f` |
| [usc26-1402.html](https://www.law.cornell.edu/uscode/text/26/1402) | 2026-12-27T01:59:51Z | `3d1b43cc2de1277979798ea840ad16139a2ffa3f2bd6efe6812136c0615aa1e9` |
| [usc26-6017.html](https://www.law.cornell.edu/uscode/text/26/6017) | 2026-12-27T01:59:54Z | `b2e5ad4e50570b8f8e78c0305ccd8ffe12d52072e8638a816243694157ecbfa8` |
| [usc26-164.html](https://www.law.cornell.edu/uscode/text/26/164) | 2026-12-27T01:59:56Z | `a999141f1ac0f7dacfa91304df2bf34ae2f85c4c78c7766722066471cae08e93` |
| [cfr26-1.1401-1.html](https://www.law.cornell.edu/cfr/text/26/1.1401-1) | 2026-12-27T02:00:44Z | `7438d087fe0adb3612472e7f4e12647a37b8622c97796778ae42d4d013d30259` |
| [cfr26-1.199A-3.html](https://www.law.cornell.edu/cfr/text/26/1.199A-3) | 2026-12-27T02:02:59Z | `5a302fb267eb5d6720a9c4695ca7387fdb6abff6f68ce16cbd5b2435f51243c8` |
| [usc26-1411.html](https://www.law.cornell.edu/uscode/text/26/1411) | 2026-12-27T02:03:02Z | `e03b34fe5fc07c1be67da272550fdcc115773c2e75f24dffa29f8dccca394cb5` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | 2026-12-27T02:03:04Z | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
