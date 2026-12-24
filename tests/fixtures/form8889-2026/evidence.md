# HSA calculations for 2026

**Independent derivation.** Claude derived these 44 synthetic cases from
[Form 8889, page 1](https://www.irs.gov/pub/irs-pdf/f8889.pdf) and its
[2026 instructions](https://www.irs.gov/pub/irs-pdf/i8889.pdf) without
access to tenforty. A second pass checked all cases independently.

One owner is under 55 and eligible all year with unchanged coverage.
There is no separate spouse HSA or prior excess. Inputs are prepared
line amounts. The cases do not determine whether excess employer
contributions were included in wages or whether a withdrawal corrected
a contribution. Case c36 gives the same deduction either way.

- Line 3 is $4,400 for self-only or $8,750 for family coverage. Subtract
  Archer MSA contributions, floored at zero, for lines 5, 6 and 8.
- Line 11 adds employer contributions (including cafeteria plan amounts)
  and qualified funding. Subtract it from line 8, floored at zero, for
  line 12. Line 13 is the lesser of lines 2 and 12 (instructions, line 13).
- Subtract rollovers and timely corrections on line 14b from 14a.
  Subtract qualified expenses from 14c, floored at zero, for line 16.
  Case c44 deliberately exceeds net distributions to exercise the floor.
- Line 17b is 20% of line 16 less the excepted portion, with the
  subtraction performed before multiplication. All products are exact
  to cents. The test allows 1e-10 dollars for binary64 representation
  and arithmetic, well under one cent.

Retrieved 2026-12-24 UTC. SHA-256 digests

- Form `e206d84f0ce3b2a4add7a97e5de8f873b11bd0a16e34e7cd98f9c4dcc87a178d`
- Instructions `198d8e1bd14219db52bd96559f1a62806d3213cd3ef9e9ce503365404373f83c`
