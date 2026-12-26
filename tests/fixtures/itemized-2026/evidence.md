# 2026 Schedule A and the AMT add-back

**Independent derivation.** Claude derivers without repository access
used separate groups in the 2026-itemized-inputs request. The conductor
reran verification and independently recomputed key lines. Preserve blank
cells for skipped amounts and compare explicit zeros. The files are LF
copies. The column names follow each group's original worksheet labels.

| Group | Source cases.csv SHA-256 | Repository cases.csv SHA-256 |
| --- | --- | --- |
| choice | `f365a44a333c81feb8ca089a7744c232ce9a82c454eb071d96b2b7ac85e24c05` | `f365a44a333c81feb8ca089a7744c232ce9a82c454eb071d96b2b7ac85e24c05` |
| salt | `56e4f01dd0ab5238523172053fc63e508d05027d291a8929dca0cc2c2f05c55f` | `56e4f01dd0ab5238523172053fc63e508d05027d291a8929dca0cc2c2f05c55f` |
| limit | `8dd3b42844cafdfa68eb81d52e4b8949e6efe6c59e8b8616c10707c071eb07e9` | `8dd3b42844cafdfa68eb81d52e4b8949e6efe6c59e8b8616c10707c071eb07e9` |

## What each group establishes

| Input | Rows | Lines compared where populated |
| --- | --- | --- |
| A. Elections, ISO, spouse itemization, age and blindness, regular and AMT components | 66 admitted, A042 refused at preparation | Schedule A 5a, 5d, 5e, 7, 18, 19, Schedule 1-A 1, 3, 15, 27, 36, 40–44, Form 6251 line 3 |
| B. Wages, state and local taxes, mortgage interest and ISO adjustments | 70 forced Itemized cases, including 12 smaller elections | SALT worksheet 1, 2, 4–10, Schedule A 5a, 5d, 5e, 7, 18, overall worksheet 1, 2, 4, 5 |
| C. Wages near each overall threshold, taxes, non-tax amounts and ISO | 20 at or below the threshold, four forced Standard, 58 refusals | Same worksheet inputs for admitted cases. Compare Schedule A line 18 only below or at the threshold. Check evaluation stage and guard id on refusal. |

Also compare selection, standard deduction, 1040 lines 1a/z, 9–11b,
12d–f, 13a/b, 14–24a, Form 6251 lines 1a/b, 2a, 2i, 4 before and after
adjustment, 5–7, 9–11, Schedule 2 lines 1z, 2, 3, 11, 15, 17b/d, 20–21
and Form 8959 lines 1–7 and 12 where populated. Use the tax table cells
and bands identified in each row (Pub. 1040 pages 2–15). Keep unrounded
products. Absolute tolerance 1e-8 with zero relative tolerance allows
binary64 error across successive additions, subtractions and rate
products (under 43 ulps at $2^20). The MFS case one cent above the
phase-out start distinguishes the order even at sub-cent precision.

## Scope and finality

- Auto chooses the larger deduction, taking Standard at equality even
  if Itemized would reduce total tax. A separate filer whose spouse
  itemizes uses Itemized even at zero (A041). Forced Standard then
  fails on standard_or_itemized (A042). Schedule A line 19 requires a
  strictly smaller deduction. See Form 1040 line 12b and draft Schedule A.
- Group A supplies regular and AMT non-tax amounts separately.
  When itemizing, transfer the difference to Form 6251 line 3. The
  houseboat example relies on the draft instructions to that line.
  The reverse difference is a synthetic arithmetic control. When
  taking Standard, ignore both amounts. Form 6251 line 1a excludes
  Schedule 1-A line 43.

- [26 USC 164(b)(6)–(7)](https://www.law.cornell.edu/uscode/text/26/164)
  corroborates the draft Schedule A line 5e worksheet on page 8 of its
  instructions. No section 911, 931 or 933 exclusions. Start with $40,400,
  subtract 30% of positive MAGI excess over $505,000 ($252,500 separate),
  floor at $10,000, then halve for separate returns. Limit taxes paid
  to this amount. Form 6251 page 1 line 2a adds back Schedule A line 7
  when itemizing and the standard deduction otherwise.
- Supply non-tax amounts after their own component limits and before
  [section 68](https://www.law.cornell.edu/uscode/text/26/68). The
  statute's 2/37 and the draft worksheet's 5.4% on page 14 differ.
  [Section 56(b)(1)(E)](https://www.law.cornell.edu/uscode/text/26/56)
  excludes the reduction for AMT. The 2026 form and draft instructions
  do not specify the reversal. No high-income itemization calculation
  is admitted. Group C's alternative readings and illustrative allocations
  are retained for provenance only. Forced Standard is unaffected.
- Schedule A and instructions remain provisional. The source ledger
  includes prior editions checked for availability. Final URLs for
  Schedule A, its instructions and the instructions to 1040 and 6251
  served 2025 editions at retrieval.

## Source snapshots, 2026-12-26 UTC

| URL | Groups | SHA-256 |
| --- | --- | --- |
| [f1040sa--dft.pdf](https://www.irs.gov/pub/irs-dft/f1040sa--dft.pdf) | choice, salt, limit | `cb9d9e8da952e486d1e024a3b713021d63728a4b67b209290458f87a6aab6631` |
| [i1040gi--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf) | choice, salt, limit | `d25f70df6575fd1347d9b220a2a8e70d7c49bf20b8428179456d9ecce5219f3f` |
| [i1040sca--dft.pdf](https://www.irs.gov/pub/irs-dft/i1040sca--dft.pdf) | choice, salt, limit | `68cd7e21cfe702f885f0dd670aaa7e66df79036161503b70b12add41f2bdf605` |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | choice, salt, limit | `e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc` |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | choice, salt, limit | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | choice, salt, limit | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | choice, limit | `d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54` |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | choice, salt, limit | `f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88` |
| [f1040sa.pdf](https://www.irs.gov/pub/irs-pdf/f1040sa.pdf) | choice, salt, limit | `c14acf3478f4c33f27ac6e8ecd9f94b6fb25b16745b341728bd27847d2ef56bb` |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | choice, salt, limit | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | choice, salt, limit | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [i1040gi.pdf](https://www.irs.gov/pub/irs-pdf/i1040gi.pdf) | choice, limit | `482e9c487c608f1bbeaceef35bc3c0933e8b35443cfff447e4279d590468364a` |
| [i1040sca.pdf](https://www.irs.gov/pub/irs-pdf/i1040sca.pdf) | choice, salt, limit | `b0999b12d9dc4b13868501a9c1879011c00d2fc035f13a1391251d355a6242c8` |
| [i6251.pdf](https://www.irs.gov/pub/irs-pdf/i6251.pdf) | choice, salt, limit | `b130e87362006177794ac29affd2637652cc4c8c03e54227891e2d1b9c976753` |
| [i8959.pdf](https://www.irs.gov/pub/irs-pdf/i8959.pdf) | salt, limit | `552f796206d50dde3b974753a9ed53c010c211b1a705f38005371eeaac4f301c` |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | choice, salt | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [f6251--2017.pdf](https://www.irs.gov/pub/irs-prior/f6251--2017.pdf) | limit | `ad9abdf0b9b1d64cd7bdabe3870e2b7323223abae216f50cf611dab9bd5f483b` |
| [164](https://www.law.cornell.edu/uscode/text/26/164) | salt, limit | `a999141f1ac0f7dacfa91304df2bf34ae2f85c4c78c7766722066471cae08e93` |
| [199A](https://www.law.cornell.edu/uscode/text/26/199A) | limit | `06f20c96b0da69dbdccbe88bd015777b0782fa0985aaaf8aa40266542844df38` |
| [55](https://www.law.cornell.edu/uscode/text/26/55) | limit | `abb9f5e491e892fdacce5f127bef4758a6e53ec4f6ab263966cfd1d77774cef8` |
| [56](https://www.law.cornell.edu/uscode/text/26/56) | limit | `327af43516e051b09f7c253ff651568684d8f35d3b0dc277d990c1db250a17a3` |
| [63](https://www.law.cornell.edu/uscode/text/26/63) | limit | `56e2a39debef03785018a194e0eb526f419121c240b64a7f976f5305c05fbcb8` |
| [68](https://www.law.cornell.edu/uscode/text/26/68) | salt, limit | `4915f8f83745b27f7fb9e309f216278321655b1fff00d81f6094bdbecd655fad` |
