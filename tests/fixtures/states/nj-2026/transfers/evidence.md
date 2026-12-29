# NJ wages and retirement transfers, 2026

Independent derivation `aqx-2026-state-nj-transfers`, retrieved 2026-12-28
without tax software or access to the repository. [cases.csv](cases.csv)
has 322 rows, SHA-256
`92c763e2eaab75d3a86178599c0696db34bb162ee9b93b4ad90daa8775db5c47`.
Verification rebuilt the file, checked source hashes, 71 passages, 93 hand
checks and the 2,000-row state table. [examples.csv](examples.csv) records
25 published examples and chart references, with editions and pages.
The tests exercise E02 and E03 on the pension method alone. The January 2026
[bulletin](https://www.nj.gov/treasury/taxation/pdf/pubs/tgi-ee/git1&2.pdf)
covers earlier years. E04 motivates a precision refusal.

## Sources and arithmetic

Use the [2026 NJ-1040 instructions](https://nj.gov/treasury/taxation/pdf/current/1040i.pdf).

- G1 and G2 use pages 8–9 for W-2 box 16. The additional amount is the
  stated employee 403(b) deferral. Federal earned wages remain box 1.
- G3 and G5 use Worksheet C on page 15 by owner. Divide the amount above
  opening NJ basis by the sum of year-end value and distributions. Multiply
  by gross withdrawals. Reduce basis by the exempt withdrawal.
- G4 uses pages 13–14, Worksheets A and B. Three years of level receipts
  must cover contributions and the employer must also contribute to use
  three-year recovery. Otherwise apply contributions divided by stipulated
  expected return to annual payments. Limit recovery to remaining basis.
  The stipulation is independent of the alternative actuarial calculation.
  Both employer answers are tested at $36,001. The 2025-start EN controls
  stipulate prior recovery inconsistent with the General Rule and refuse.
- G6 includes seven completions. Also remove the relevant fact and check
  refusal. No tax is inferred from an incomplete return.

Pages 20–21 and the [existing exclusion readings](../evidence.md) determine
the comparison in advance. Use `__gb_c` on the 80 joint rows with one spouse
aged 62 or older and `__ws_c` otherwise. D9 in this file is the line 3
transfer before the owner limit. Compare the limited transfer to line 28b
as no special exclusion applies. Use line 29 for filing. Compare populated
cells at entered precision with one final numeric conversion. Skip unreached
lines, would-be amounts, lines 40a, 41, 56 and 59–61, alternative whole-dollar
entries and Pub. 939 alternatives. Pages 31 and 63 govern tax and page 42
governs the credit. The 48 marked cases carry provisional cells from the
[draft federal EIC worksheet and table](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf).
Exclude those cells from readiness.
