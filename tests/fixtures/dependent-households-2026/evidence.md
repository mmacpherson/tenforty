# Schedule 8812 Part I on 2026 wage returns

**Independent derivation.** Claude (Opus, isolated from the repository) used the
IRS documents below on 2026-12-24 UTC. A second reviewer checked the 27
ordinary tax amounts and the separate phaseout examples by hand.

The 33 rows in `cases.csv` cover Single, Head of Household and Married Filing
Jointly. The six REFUSE rows have inputs only. The remaining rows use a supplied
Schedule 8812 line 13 equal to Form 1040 line 18, with no other credits.
The [final edition check](../credit-order-2026/evidence.md) confirms that equality. The 2026 Worksheet A
instructions were still in draft at retrieval. No worksheet result is used
as evidence. The caller establishes filing status, required identification,
eligibility and distinct counts before entering the amounts.

In `phaseout.csv` the isolated limit is stipulated at $5,000. Lines 12–14
are blank when line 8 is at most line 11. In those rows the only subsequent
amount checked is the zero credit carried to the return.

## Arithmetic

- Wages equal AGI. Each filer has one W-2 with boxes 1 and 5 equal, is under
  65, is not blind and cannot be claimed as a dependent. There are no other
  EIC children. The lower bounds are the completed EIC phaseouts for three or
  more children (Publication 1040 pp. 26–27 and Rev. Proc. §4.06(1)).
- Form 1040 lines 12e–15 subtract the standard deduction ($16,100 Single,
  $24,150 Head of Household, $32,200 joint) and floor taxable income at zero.
  For line 16, use the printed Tax Table interval below $100,000 (Publication
  1040 pp. 2–13) and the applicable Tax Computation Worksheet section above
  or at $100,000 (pp. 14–15). Keep unrounded products, including fractions of
  a cent. The $0.00000001 absolute comparison tolerance covers binary64 error
  over the tested range and is smaller than a $0.0001 worksheet increment.
- Form 6251 lines 4–11 use wages less the applicable exemption, floored at
  zero, times 26%. No tentative tax exceeds regular tax. Form 8959 lines 1–12
  have no excess over $200,000 ($250,000 joint). Thus lines 17 and 23 are zero.
- Schedule 8812 p. 1 lines 1–8 use unadjusted AGI, $2,200 per qualifying child
  under 17 and $500 per other eligible dependent. Lines 9–11 round any excess
  over $200,000 ($400,000 joint) up to a multiple of $1,000 and take 5%.
  If the combined credit exceeds that reduction, line 14 is the smaller of
  the difference and the supplied line 13. Form 1040 lines 19–24a subtract
  that credit from line 18 and floor at zero. The refundable credit is outside
  this calculation.

## Sources

| Document | SHA-256 |
| --- | --- |
| [Schedule 8812 (Form 1040) 2026](https://www.irs.gov/pub/irs-pdf/f1040s8.pdf) | `05b96bd809b37cfd0c223ac0909d2d82645eb8bfd6244701189f40ab8a4ab45c` |
| [Form 1040 (2026)](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | `b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef` |
| [Publication 1040 (2026), Tax Table, Tax Computation Worksheet, EIC Table](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | `c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9` |
| [Form 6251 (2026)](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | `e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c` |
| [Form 8959 (2026)](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | `ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe` |
| [Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | `e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b` |
