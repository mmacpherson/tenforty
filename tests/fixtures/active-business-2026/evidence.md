# Active businesses in 2026

**Independent derivation.** Claude's group 5 deriver worked without repo access
from 2026-first-parity-inputs.md. The conductor verified the derivation and
separately recomputed half of SE tax, AGI, QBI deduction, taxable income,
regular tax, SE tax, other taxes and total tax. Both copies use LF.

| File | SHA-256 |
| --- | --- |
| aqx-2026-se/cases.csv | `6519e2e581a1c62dd363ea7f329865175ed6daffd726da2a8fa6e3cecf41f831` |
| cases.csv | `6519e2e581a1c62dd363ea7f329865175ed6daffd726da2a8fa6e3cecf41f831` |

## Input and line coverage

| Inputs | Group 5 cases | Checks on populated cells |
| --- | --- | --- |
| Single profit, joint owner profits with B zero or 10,000 | S and J vary, 27 | Each Schedule SE 2, 3, 4a, 4c, 6, 8a, 8d, 9–13. Schedule 1 lines 3, 9, 10, 15, 26. Schedule 2 line 4 |
| Two profits or losses, mirrors, other statuses | J pair and M/H/Q, 11 | Owner QBI, Form 8995 lines 1i, 1ii, 2, 4, 5, 10, 11, 13–18 |
| Box 1 and 5 wages and covered wages by owner | J cov and covswap, 10 | SE wage bases, Form 8959 lines 1, 4–7, 12–18, Schedule 2 lines 2–4, 11, 15, 17b, 17d, 20–21 |
| Profit at located boundaries for the minimum, ordinary deduction, wage base, Medicare and 8995-A | S/J loc, 20 | Form 6251 lines 1a, 1b, 2a, 4–7, 9–11 and 1040 lines 1a, 1z, 8–10, 11a/b, 12e, 13b, 14–23, 24a/c |

Every group uses all four line sets where populated. Of 68 rows, 62 enter the private result path. Four synthetic covered amounts above box 5 check refusal then arithmetic in isolation. Two over-limit controls check the 8995-A refusal and upstream lines. Positive QBI uses provisional test ids on 55 rows. The independent fixture supplies 5,704 numeric checks with absolute tolerance 1e-8 and zero relative tolerance.

## Arithmetic

Use signed Schedule C profits and unrounded products. Test the $400 stop
after multiplying each positive profit by 0.9235. Apply the $184,500 base
to each owner's covered wages separately. Deduct half that owner's SE tax
from their profit before adding the two QBI amounts. Zero for B represents
a business with zero profit. There are no passive businesses, carryovers,
other adjustments, preferential gains or credits.

Draft Form 8995 lines 15–17 take the greater of the limited 20% amount
and $400 when active QBI reaches $1,000. This can reduce tax as profit
rises across the minimum. Treat line 13b and downstream totals as
provisional on positive QBI. Rev. Proc. 2025-32 supplies the final taxable
income limits. Each row identifies its Tax Table interval or rate band
and source. Blank cells skip a line. Explicit zeros count. The tolerance
allows binary64 propagation through the products and subtractions
(less than 100 ulps at $2^19) while distinguishing fractional cents.

## Source snapshots

| Source | Retrieved UTC | SHA-256 |
| --- | --- | --- |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | 2026-12-26T03:12:08Z | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | 2026-12-26T03:12:09Z | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | 2026-12-26T03:12:09Z | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040sse.pdf](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) | 2026-12-26T03:12:09Z | `a42f5a19c0e84a966a49b5f4ca021d3f49c4fda2e087da0b00bf2003525f8655` |
| [i1040sse.pdf](https://www.irs.gov/pub/irs-pdf/i1040sse.pdf) | 2026-12-26T03:12:10Z | `7054fa6c86d893018f69d15f461430a58a1ee3759e817de660ef6cdfe84dc2c0` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | 2026-12-26T03:12:10Z | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | 2026-12-26T03:12:10Z | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | 2026-12-26T03:12:11Z | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | 2026-12-26T03:12:13Z | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | 2026-12-26T03:12:26Z | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [f8995--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf) | 2026-12-26T03:12:26Z | `d698390e2990de21b8df9ccb485f9309b817707d4871581118337bf7c1b14fd8` |
| [i8995--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf) | 2026-12-26T03:12:27Z | `08734962e67437d741b4d3f234a10296f230ac161058f01b2185d4c7e07125c4` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | 2026-12-26T03:12:27Z | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | 2026-12-26T03:12:27Z | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
