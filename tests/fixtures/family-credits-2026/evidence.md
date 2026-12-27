# Dependent counts, phase-out and ACTC payroll

**Independent derivations**, isolated lift 4 children and payroll researchers,
2026-12-27 UTC. Each used primary sources without repository access.
The children verifier checked 80 hand values. The payroll verifier checked
104, including worked examples and printed cells. The conductor recomputed
1,496 and 1,330 cells respectively, using the printed final partial EIC
intervals where a midpoint formula disagreed. Source and committed LF
digests are identical for each file.

| Source | Rows | SHA-256 |
|---|---:|---|
| aqx-2026-lift4-children | 136 | `55db158fc40cb8e34b233d34792ca8c81de0120935a28ae0b971d5760729b572` |
| aqx-2026-lift4-payroll | 133 | `c657b0fac97ab25302f6d980027c0b26a6234b60dc1cc55a8b4e9cce9597143b` |

## Rules and controls

- [Schedule 8812](https://www.irs.gov/pub/irs-pdf/f1040s8.pdf) p. 1
  lines 4–12. Given all other eligibility facts, each child under 17
  contributes $2,200 and each other dependent $500. Reduce by 5% of
  excess over $400,000 joint or $200,000 otherwise, with the excess
  rounded up to a multiple of $1,000. A 17-year-old counts for EIC and
  the other dependent credit, a dependent parent only for the latter.
- [Draft 8812 instructions](https://www.irs.gov/pub/irs-dft/i1040s8--dft.pdf)
  Credit Limit Worksheet A and earned income chart. Line 18 tax
  including AMT is available after earlier credits. Schedule 8812 p. 2
  lines 16a–27 limit unused credit by $1,700 per child under 17.
  Use 15% over $2,500. For three or more such children with line 20 below
  line 17, also compare with employee payroll taxes plus Schedule 1 line 15
  less EIC, floored at zero, and limit the larger amount by line 17.
- [Publication 596](https://www.irs.gov/pub/irs-pdf/p596.pdf) Rules 6 and 7,
  Worksheet 1 and printed table pp. 28–39. Use the three-child column
  for larger counts. [Draft 1040 instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
  Worksheet B combines wages and active profit or loss less each owner's
  [Schedule SE](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) line 13.
  A stopped owner has zero deduction. Passive rent is investment income
  outside QBI. Other income is stipulated non-earned and noninvestment.
- [Publication 15](https://www.irs.gov/pub/irs-prior/p15--2026.pdf) pp. 1–2.
  The ordinary payroll cases stipulate annual employee amounts rounded
  half up once to cents per owner and box. The synthetic cases replace
  these inputs only in the worksheet test. No annual cap is reached
  where Part II-B applies. [Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf)
  lines 12 and 18 feed tax. Its withholding reconciliation is outside
  the total-tax endpoint.

The files identify draft-dependent amounts with `PROV_` and row notes.
Keep 8812 lines 13 and 18a provisional until their instructions are final,
including where payroll has unprefixed earnings. Use the tax table or
computed tax per the source notes. Preserve subcent products. Absolute
tolerance 1e-8 covers binary64 operations below the smallest tested tax
step. Omit blank cells after stops. The two family files use different
line prefixes, with one expected value per reachable line.
