# 2026 active business minimum

**Independent derivation.** The lift 3 minimum deriver worked from
2026-lift3-business-inputs.md without repository or tax software access.
Offline verification checked 30 source hashes, 97 quotes, 2,062 Tax
Table rows, 132 hand checks and a byte-identical rebuild. The conductor
recomputed 1,248 cells independently. Both files use LF.

| File | SHA-256 |
| --- | --- |
| aqx-2026-lift3-minimum/cases.csv | `394cde909783c21d68770744810ee37ed56d72fa234ba8fa922a82381140e8b4` |
| cases.csv | `394cde909783c21d68770744810ee37ed56d72fa234ba8fa922a82381140e8b4` |

## Scope and calculations

| Inputs | Rows | Principal checks |
| --- | ---: | --- |
| Single and joint, no wages, profit grid | 14 | Schedule SE stop, Schedule 1 lines 3 and 15, signed 8995 line 11 and 6251 line 1b |
| Profit around aggregate QBI of $1,000 and $2,000, including wages $900 below Standard | 20 | Draft 8995 lines 15–17, 1040 lines 13b–16 and 24a |
| Five statuses at income limits, plus Single and joint with $1,500 profit | 49 | Income before QBI crossing zero and $400, component versus income limit |
| Joint losses, exchanged owners and profit pairs | 11 | Two sets of SE lines, 8995 lines 1i, 1ii, 2, 4, 5, 10, 11 and 13–18 |
| Single participation pair | 2 | Active calculation and named refusal of the nonparticipating control |

Each owner uses Schedule SE page 1 lines 2–13. Carry a loss unchanged on
4a and stop below $400 on 4c. Above the stop, these wages leave enough
base for both taxes. Subtract the owner's half tax from profit before
combining the businesses. With no other adjustments the positive
above-stop contribution is profit times (1 − 0.9235 × 0.153 / 2).
A joint row without a second business supplies zero spouse profit.

Draft Form 8995 instructions PDF page 6 and 26 USC 199A(a) and (i)
support testing the aggregate after losses and deductible halves. The
deriver treats $1,000 as the threshold for the $400 minimum only.
Recheck the broader wording in Rev. Proc. 2025-32 section 2.12 when
final instructions arrive. A $700 profit each can qualify jointly.
The minimum can exceed the income limit and pre-QBI income. Carry the
full line 17 to 1040 line 13b. Floor line 15 at zero and retain the sign
of 6251 line 1b. Only a business loss enters 8995 line 18. At $60,000
wages the $1,076.01 to $1,076.02 profit step can reduce total tax.

The private path requires material participation in each business. The
nonparticipating control retains its independent values in the CSV and
tests refusal at admission. For the other 95 cases compare both the
draft and statutory deduction and taxable income. Use Pub 1040 page 2
onward with the exact interval and status in each row. Zero rental income
makes 8960 line 4a equal Schedule 1 line 3. Draft 8960 instructions PDF
pages 2 and 8 exclude active income on 4b. The graph folds this exclusion
into the net on 4c. Compare that net and the tax on line 17.

All 96 cases retain provisional labels until final instructions confirm
the calculation. Preserve unrounded products. As in the parent fixture,
the absolute tolerance of $0.00000001 accommodates final conversion to binary64
on six-figure amounts and remains well below one cent.

## Sources

The ledger includes the editions used for this calculation. The IRS
final URLs for Form 8995 and its instructions still served 2025 at retrieval.

| Source | Retrieved UTC | SHA-256 |
| --- | --- | --- |
| [f8995--dft.pdf](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf) | 2026-12-27T01:58:17Z | `d698390e2990de21b8df9ccb485f9309b817707d4871581118337bf7c1b14fd8` |
| [i8995--dft.pdf](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf) | 2026-12-27T01:58:18Z | `08734962e67437d741b4d3f234a10296f230ac161058f01b2185d4c7e07125c4` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | 2026-12-27T01:58:19Z | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | 2026-12-27T01:58:40Z | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | 2026-12-27T01:58:42Z | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | 2026-12-27T01:58:43Z | `975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | 2026-12-27T01:58:44Z | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | 2026-12-27T01:58:45Z | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040sse.pdf](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) | 2026-12-27T01:58:45Z | `a42f5a19c0e84a966a49b5f4ca021d3f49c4fda2e087da0b00bf2003525f8655` |
| [i1040sse.pdf](https://www.irs.gov/pub/irs-pdf/i1040sse.pdf) | 2026-12-27T01:58:45Z | `7054fa6c86d893018f69d15f461430a58a1ee3759e817de660ef6cdfe84dc2c0` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | 2026-12-27T01:58:46Z | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [f8960.pdf](https://www.irs.gov/pub/irs-pdf/f8960.pdf) | 2026-12-27T01:58:46Z | `1f830ecfc27b7500bb3057fd9a8836f521f27532d9d5d2e3a0360cc801b2c42b` |
| [i8960--dft.pdf](https://www.irs.gov/pub/irs-dft/i8960--dft.pdf) | 2026-12-27T01:58:47Z | `fcf06c3f4e3e24fa717542febc05e72b6eae3335b0352e61b1f83bd96198a11a` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | 2026-12-27T01:58:47Z | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | 2026-12-27T01:58:48Z | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | 2026-12-27T01:59:11Z | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [usc26-199A-cornell.html](https://www.law.cornell.edu/uscode/text/26/199A) | 2026-12-27T01:59:19Z | `06f20c96b0da69dbdccbe88bd015777b0782fa0985aaaf8aa40266542844df38` |
| [usc26-1411-cornell.html](https://www.law.cornell.edu/uscode/text/26/1411) | 2026-12-27T01:59:19Z | `e03b34fe5fc07c1be67da272550fdcc115773c2e75f24dffa29f8dccca394cb5` |
| [usc26-172-cornell.html](https://www.law.cornell.edu/uscode/text/26/172) | 2026-12-27T02:01:51Z | `5cffd82a0a58851e6380264431082592227ba58fa927227ce319d704817a0ab2` |
| [usc26-469-cornell.html](https://www.law.cornell.edu/uscode/text/26/469) | 2026-12-27T02:01:51Z | `f75052e15332d619b74e9505335344f1708d383f846d1097997365ffba873e84` |
