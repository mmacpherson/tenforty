# Ordinary federal income, tax year 2026

**Independent derivation.** Four separate Claude derivers without repository
access used the same inputs-only request (2026-first-parity-inputs.md,
groups 1–4). The conductor verified their scripts and recomputed the main
form totals separately. Each row carries the source references, table
interval or worksheet band, inputs and arithmetic. All snapshots were
retrieved on 2026-12-26 UTC. The two hashes match because the original
CSVs already used LF. No cells were rewritten.

| Source set | Source SHA-256 | Repository cases.csv SHA-256 |
| --- | --- | --- |
| aqx-2026-signed | f03b7416300cd6f6f5f59c7e2de8f5b2a5944eafe425195c5e0446aedd7f7701 | f03b7416300cd6f6f5f59c7e2de8f5b2a5944eafe425195c5e0446aedd7f7701 |
| aqx-2026-wages | d0cbc0ec68a1d678f6e27a4c566bccf35c4ce7742d4067b2889b87d29a21c62d | d0cbc0ec68a1d678f6e27a4c566bccf35c4ce7742d4067b2889b87d29a21c62d |
| aqx-2026-1a | db41af290ebea66b5fdd38f6cc0ead90ebb4340fe7870acd258619868d60a128 | db41af290ebea66b5fdd38f6cc0ead90ebb4340fe7870acd258619868d60a128 |
| aqx-2026-age-blind | 8430523b80a87d662551d4fc39f526e951c840d9b5d7f3a5aa3920c4b6589ce4 | 8430523b80a87d662551d4fc39f526e951c840d9b5d7f3a5aa3920c4b6589ce4 |

## Reading the rows

* Signed (43). Add Schedule E line 41 as supplied to Schedule 1 line 5,
  then include 8z through line 9. Losses are fully allowed by stipulation.
  Negative 8z is a line control only. Tax-exempt interest has no private
  activity bond component. Schedule B filing requirements are provisional.
* Wages (161). Sum each W-2 box independently. Form 8959 lines 6–7 use
  0.9% of excess box 5 wages. A filing requirement can exist at zero tax.
  The nine box-5-only triples are synthetic amount controls.
* Schedule 1-A (62). Wages include qualified tips and overtime. Lines
  13 and 25 discard partial thousands and line 34 rounds up. Apply the
  printed caps and reductions before summing line 44. Separate filers'
  tips and overtime are refusal and worksheet controls.
* Age and blindness (60). Compare birth dates with 1962-01-02. Count
  eligible boxes on the final Form 1040-SR chart, page 4. The spouse boxes
  on separate returns presuppose the stated spouse conditions. Part V
  reduces each eligible $6,000 amount by 6% of excess MAGI. Only line 43
  is excluded from deductions on Form 6251 line 1a.

**Published table row.** For taxable income below $100,000 use the status
column in Pub 1040 pp. 2–13. Otherwise apply its worksheet pp. 14–15.
Use unrounded products throughout. At magnitudes below 2^21 dollars,
40 operations at one binary64 ulp each cost less than $1e-8. Use that
absolute tolerance with zero relative tolerance. Blanks denote skipped
lines. Signed phase-out differences and draft chart columns are diagnostic.

Form 6251 lines 4–7 use [26 USC § 55(d)(2) and (4)(A)(ii)(IV)](https://www.law.cornell.edu/uscode/text/26/55)
for the 50% substitution and Rev. Proc. 2025-32 for thresholds.
**Provisional controls only.** Above $640,200 on a separate return the
draft Form 6251 instructions p. 8 add half the excess up to $70,100.
The five affected rows use PROV_ columns for the affected lines only.
Private preparation refuses these returns. All 326 rows have zero AMT,
so this evidence cannot establish the positive-AMT path.

## Assertions by input

All groups compare populated cells on Form 1040 lines 1a, 1z, 2a–b, 3a–b,
8–11b, 12e–f, 13a–b, 14–23 and 24a, Schedule 1 lines 3, 5, 8z, 9, 10,
15, 26, Schedule 2 lines 2–4, 11, 15, 17b, 17d, 20, 21, Form 6251 lines
1a–b, 2a, 4–7, 9–11 and Form 8959 lines 1–18. Direct transfers use the
source node. “Cells” counts those checks and the additional ones below.
The 305 admitted rows also compare the scalar result to line 24a.

| Inputs | Row ids | Additional checks | Cells per set |
| --- | --- | --- | ---: |
| Other income, allowed net rent, taxable and exempt interest, ordinary dividends | g1a-8z, g1a-rent, g1b, g1c | Schedule B 2–4 and 6 | 2,502 |
| Household wages, per-owner boxes 1 and 5 | G2-S/J/M/H/Q | Five provisional controls use draft-dependent cells where the main column is blank | 10,465 |
| Qualified tips, overtime and vehicle interest | 3a–3d | Schedule 1-A 1, 3, 9, 13–15, 21, 25–27, 30, 34–36, 40–44 | 3,658 |
| Filer and spouse age and blindness, combined deductions | 4A–4C, 4E, 4F | 1040 box count on 12d and the same Schedule 1-A lines | 3,148 |

## Source snapshots

| Source | SHA-256 |
| --- | --- |
| [f1040.pdf](https://www.irs.gov/pub/irs-pdf/f1040.pdf) | b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef |
| [f1040s.pdf](https://www.irs.gov/pub/irs-pdf/f1040s.pdf) | 17b661981490833a336288a334f7625b5599440cf765025e359f659daf217032 |
| [f1040s1.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) | 975a0829bf951d2fd8e9120a7e24b795eed4d7651b0fd5969cca2c7188cb62c7 |
| [f1040s1a.pdf](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) | d9fa8bcd087b92d10cad7be644b7369e18ecd719d9524f5b0849d2a9a2840b54 |
| [f1040s2.pdf](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) | f77ecdf5d4cd5096e544e4f93c3263bbb0bd444f4dc20b08c627b6d01190ae88 |
| [f1040sb.pdf](https://www.irs.gov/pub/irs-pdf/f1040sb.pdf) | f4b1827b12113dcdc2b5e14181b3c658fa5553a277dea02e5106000b592815af |
| [f1040se.pdf](https://www.irs.gov/pub/irs-pdf/f1040se.pdf) | e42733cb9e7e8de228a0d8d98a0194600d62d344db5e41c77fe3f8b66e64dafa |
| [f1040sr.pdf](https://www.irs.gov/pub/irs-pdf/f1040sr.pdf) | 945275e6be3cc7353a3faf165ddd7ccb79e3c8a43abe6678d4c47f8207594cb5 |
| [f6251.pdf](https://www.irs.gov/pub/irs-pdf/f6251.pdf) | e5fda128e9345ae30e3ac45d21abb093303018882e378b39b80303280d60d38c |
| [f8959.pdf](https://www.irs.gov/pub/irs-pdf/f8959.pdf) | ee48624dcd7a58e11f907e6c9ff832df605a536d6f286724683467f9bc6717fe |
| [i6251--dft.pdf](https://www.irs.gov/pub/irs-dft/i6251--dft.pdf) | e8d862034f9bffbd63a9111ee493d2e72e4d6df9919dd6454addb447f906c6dc |
| [p1040--dft.pdf](https://www.irs.gov/pub/irs-dft/p1040--dft.pdf) | 407bc35ab09aaf034689341d7469b9b082cd2ceaa652e38ca5874c1dd1c3f12e |
| [p1040.pdf](https://www.irs.gov/pub/irs-pdf/p1040.pdf) | c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9 |
| [rp-25-32.pdf](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) | e9ada115fb43a4af5ea326ca91edd40ab0bf29b9be01d2c13d7b8fa96214635b |

## Published rate schedule boundaries

The line 16 tests use [Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf)
retrieved 2026-12-30 UTC (SHA-256 in the source table above). The printed
breakpoints, tax at the breakpoint and adjacent rates come from Table 1
on page 10 for surviving spouses, Table 2 on pages 10–11 for heads of
household and Table 4 on pages 11–12 for married separate filers. Page 18
gives the standard deductions. Use wages equal to taxable income plus
the deduction. Check line 16 in cents by applying the lower rate one
dollar below each breakpoint and the higher rate one and a thousand
dollars above. These are checks of the published schedule, with no
whole-return tax or Medicare amount inferred from the implementation.
