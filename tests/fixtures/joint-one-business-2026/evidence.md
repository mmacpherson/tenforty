# Joint wages with one Schedule C owner, 2026

Claude independently derived the 48 cases from IRS documents retrieved
2026-12-24 UTC without access to tenforty code or outputs. A second
review checked G1-3, G4-1, G4-6 and G5-1at by hand and reran 280 checks.
The CSV preserves the inputs and intermediate amounts. Blank fields
include skipped Schedule SE lines 8b–10 and the unused RRTA section
of Form 8959. The tests compare completed lines only.

The development graph takes [Schedule C](https://www.irs.gov/pub/irs-pdf/f1040sc.pdf)
line 31 for one active domestic qualified nonfarm business. Both spouses are
under 65, use the basic standard deduction, have no dependents or EIC
children, and have no other income, adjustments, credits or preference items.
The return ends at [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf)
line 24a, before payments.

## Ownership and wages

Each working spouse supplies one ordinary W-2 with boxes 1, 3 and 5,
no tips and no special wages. A spouse without a W-2 must explicitly
confirm no wages (business owner) or no income (other spouse). At least
one spouse earns wages. The total box 1 and box 5 ceilings of 300,000
and 325,000 limit the test population. The wage and AGI floors of
26,820 exclude EIC cases. See [Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf)
§§4.06 and 4.14.

* Each box 5 must cover box 1. Each box 3 must equal that employee's
  box 5 capped at 184,500 for the covered wages in this slice. See
  [W-2 instructions](https://www.irs.gov/pub/irs-pdf/iw2w3.pdf), pp. 18–19.
* [Schedule SE](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf), lines 2–13.
  Earnings equal profit times 0.9235 and must reach 400. Only the business
  owner's box 3 goes to line 8a. Below the wage base, multiply the smaller
  of earnings and the owner's unused base by 0.124. At the base skip lines
  8b–10. Add 0.029 times earnings. Half the resulting tax goes to
  [Schedule 1](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) line 15.
* [Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf), lines 1–18.
  Add both boxes 5. Charge 0.009 on wages above 250,000 and separately
  on SE earnings above the unused joint threshold, floored at zero.
  [Schedule 2](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) carries SE tax
  on line 4, the SE increment on line 11 and the wage increment on line
  17b. Lines 15 and 20 combine on line 21 to Form 1040 line 23.

## Deduction and tax

**Line 13b is provisional and must be supplied.** The guard checks
`min(0.20 × (profit − Schedule 1 line 15), 0.20 × (joint AGI − 32,200))`.
The entire adjustment is attributed to the one business. Both spouses'
wages enter the taxable-income cap only. Exclude deductions under 400
and pre-QBI taxable income above 403,500. See the [draft Form 8995](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf),
its [draft instructions](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf)
and Rev. Proc. 2025-32 §§2.12 and 4.26.

Require the explicit ordinary route. Use [Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf)
pp. 2–15 joint Tax Table below 100,000 and worksheet Section B otherwise.
[Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf) lines 1a–11 add
back the standard deduction. Independently require line 6 at most 244,500
for the first rate band and zero on line 11. Add Form 1040 lines 22 and
23 for total tax.


## Interpretation and precision

The [Schedule SE instructions](https://www.irs.gov/pub/irs-pdf/i1040sse.pdf),
p. 2, specify a separate schedule per person with self-employment income.
Keeping the other spouse's wages off line 8a follows from that structure.
Attributing the full Schedule 1 line 15 adjustment to the only business
is also an interpretation in the provisional calculation. See the
[Form 8959 instructions](https://www.irs.gov/pub/irs-pdf/i8959.pdf),
pp. 3–4, for the joint wage total and the Kathleen and Liam example.

G6-2 and G6-P4lo would receive a different deduction under the draft
minimum. Both are refused. G7-P3hi exceeds the supported Form 6251
rate band even though its AMT would be zero. The six wage patterns use
the same unrounded calculations. Both evaluators compare against the
independent decimal products with an absolute tolerance of 1e-8 dollars,
including G7-P2lo. At 500,000 dollars, 100 binary64 operations at
unit roundoff 2^-53 give a scale under 6e-9 dollars. The tolerance
is well below the 0.00009 Medicare increment on one cent.
