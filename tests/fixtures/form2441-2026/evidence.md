# 2026 Form 2441 Part II

Claude derived these fixtures independently from IRS documents retrieved
2026-12-23, without access to tenforty. A second pass checked the table
visually and recomputed the cases independently.

**Published table rows.** `line8-bands.csv` transcribes both columns of the
[2026 instructions, page 5](https://www.irs.gov/pub/irs-pdf/i2441.pdf#page=5).
Each lower endpoint is exclusive and each upper endpoint inclusive. Apply
the table to the supplied positive AGI without rounding it to whole dollars.

**Independent derivation.** `cases.csv` uses synthetic line inputs to isolate
[Form 2441, page 1](https://www.irs.gov/pub/irs-pdf/f2441.pdf#page=1).
Eligibility is given, including the line A exception for separate filers
(instructions p. 2). Earned income includes any adjustments (p. 4).
All expenses were incurred and paid in 2026. There are no dependent care benefits.

- L3 is the smaller of expenses and the limit of $3,000 for one qualifying
  person or $6,000 for two or more.
- L5 is spouse earnings on a joint return and filer earnings otherwise.
  L6 is the least of L3, filer earnings and L5, floored at zero.
- L9a and L9c equal L6 times the table decimal L8. Only joint filers use
  the joint column. The products in these cases are exact to the cent.
- The Credit Limit Worksheet (instructions p. 5) subtracts Schedule 3
  lines 1 and 6l from Form 1040 line 18. Both offsets are nonnegative
  here. L10 records the available limit as zero where the worksheet stops.
  L11 is the smaller of L9c and L10.

SHA-256 of the retrieved editions

- Form 2441 (2026) `c2ce8c73aba7257f08716ea4345b47c1284fda17b05d77807b5ac7582447a360`
- Instructions (August 21, 2026) `a0bc7b58bc41890c9b52dd73019cc9de0ae0519c8926c690d012b3557226781b`
