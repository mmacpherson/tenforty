# Indiana income transfers, 2026

Independent derivation `aqx-2026-state-in-transfers`, retrieved 2026-12-28,
without access to this repository or tax software. Verification covered 82
source passages, 150 hand checks and byte-for-byte regeneration of
[cases.csv](cases.csv), SHA-256
`8fa3f5f630c8616baeae0edcacbe4e33dc7c3d096d8704dce742bf2853c77f0b`.
[Worked examples](worked_examples.csv) give the page and inputs for each
published example. The existing county tests exercise Jacob and Becca
and Sam and Molly.

Use the [2026 IT-40 booklet](https://forms.in.gov/Download.aspx?id=17336),
pp. 5–6, 26, 30 and 52–53, and [CT-40](https://forms.in.gov/Download.aspx?id=17279).

- G1 and G2 transfer ordinary dividends, Schedule D's allowed gain or loss,
  taxable traditional IRA distributions and private pensions through federal
  AGI. Round IT-40 line 1 and Schedule 2 line 5 separately. Subtract direct
  federal obligation interest and taxable Social Security on Schedule 2.
  Schedule 3 line 5 tests the rounded line 1, including the $39,999.50 case.
- G3 compares the refundable elderly and earned income credits, including
  the five voluntary filings. Five companion controls supply federal cells
  only. There is no assertion of a filing requirement at equality.
- G4 uses the stated owner or recipient for each item and its subtraction.
  Each jointly held item splits equally. For each residence column subtract
  its exemptions and apply its January 1 rate. Round each county tax before
  summing. Compare both explicit negative-column elections to `vOWN_` and
  `vOWN_XF_` respectively, using common cells where the variants agree.
- G5 refuses the incomplete ownership and unknown pension taxability
  controls. Exercise both zero and fully qualified dividend completions,
  and two gross IRA amounts for the same taxable distribution. Compare
  only populated amounts supplied by the independent derivation.

Use the [2026 Form 1040 instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf)
for the Social Security worksheet and EIC steps. The derivation labels
30 benefit rows and 95 EIC rows. Draft-dependent cells marked `PROV_`
and their downstream amounts supply no readiness evidence.
