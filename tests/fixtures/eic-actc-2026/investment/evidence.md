# Wage households with investment income, 2026

**Independent derivation.** The isolated lift 4 EIC researcher
(`aqx-2026-lift4-eic`, sources retrieved 2026-12-27 UTC) rebuilt all
210 rows from official sources without repository access. Verification
checked 116 hand values, including 42 printed cells, and the two EIC
tables against each other. The conductor separately recomputed AGI, EIC
and ordinary line 16 where applicable, deferring to the printed end rows.
The original and committed LF files share SHA-256
`a590828f1b62835cec85635d93e527d91aa63de08a396c871526645ca721c202`.
Each row has a source note. Blank means skipped or unknown.

## Eligibility and lookups

[Publication 596](https://www.irs.gov/pub/irs-pdf/p596.pdf), pp. 4–7,
17, 19 and 28–39, Rules 1, 3, 6, 11 and 15 and Worksheet 1.
Use January 2 birthdays. Check the age range on either joint filer for
childless returns. A separate filer with a qualifying child at home
can qualify through separate homes for the last six months, or legal
separation under a written agreement or decree plus separate homes at
year end. Assume the separated-spouse box checked when claiming under
that rule. One case lacks enough facts. Its line 27a stays blank.

Add both interest amounts, all ordinary dividends, positive net capital
gain and positive net passive rent. Rental losses are stipulated fully
allowed. Compare the sum to $12,200 inclusive. Use the printed column
for the child count and filing status, including starred final intervals.
[Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf) pp. 2–13
and 16–27 supplies ordinary tax and corroborates the EIC cells.
[Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf)
§4.06 lists the thresholds. The [draft instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
Worksheet A looks up wages, then the smaller credit on wages or AGI
when the second lookup applies. Its low-AGI bypass is provisional.
The alternate lookup columns agree on this grid. The graph's table
encoding is checked separately against every printed interval.

## Credit transfers

[Schedule 8812](https://www.irs.gov/pub/irs-pdf/f1040s8.pdf) pp. 1–2
and its [draft instructions](https://www.irs.gov/pub/irs-dft/i1040s8--dft.pdf)
Credit Limit Worksheet A and Earned Income Chart. In this scope the
same children qualify for both credits. Subtract prior credits from
line 18, limit line 14 to that remainder and use ordinary wages on
18a. Carry EIC into Part II-B line 24. The annual wage convention in
[the wage evidence](../evidence.md) applies separately to each owner.
Line 21 adds boxes 4 and 6 after rounding each half up to cents.
Keep other products unrounded. Use absolute error at most 1e-8 for
binary64 arithmetic, and compare the whole-dollar EIC exactly.
`PROV_` marks the dependent worksheet, ACTC and total-tax values
and the preferential tax worksheet computations pending final instructions.
