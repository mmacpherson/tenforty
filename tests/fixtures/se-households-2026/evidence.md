# Single filer with Schedule C profit only, 2026

Claude independently derived the two CSVs on 2026-12-24 UTC from the IRS
sources below without access to tenforty. The conductor checked R08, R09
and R16 by hand and reran the independent checks of 119 individual values
and 2,062 Tax Table rows. The files retain all 25 household rows and three
isolated threshold controls. Blank cells mean the calculation stopped.
The draft-only worksheet columns are omitted.

## Scope and provisional input

The filer has one active domestic qualifying non-service business, ordinary
income only, no employees' wages received, no dependents or EIC children,
no other adjustments or credits, and the basic standard deduction.
Supply Schedule C line 31. Expense classification and Schedule C preparation
are outside the test. The endpoint is Form 1040 line 24a, before payments.

**Form 1040 line 13b is stipulated.** On the retrieval date the final
Form 8995 and instructions were still for 2025. The [2026 draft form](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf)
and [draft instructions](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf)
inform a consistency check only. In this restricted case QBI is stipulated
as profit less half the SE tax. Taxable income before QBI is AGI less
16,100. Supply the smaller of 20% of each amount. Results downstream
of this input, including AMT and total tax, remain provisional.

[Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf)
§§2.12, 4.06, 4.14 and 4.26 supply the minimum deduction parameters,
EIC cutoff, standard deduction and Single threshold. Both SE earnings
and AGI must reach 19,540. This conservative restriction keeps the cases
outside the no-child EIC range. Refuse when the stipulated deduction
would fall below 400 or pre-QBI taxable income exceeds 201,750.
The isolated ceiling rows test the latter limit at adjacent cents and
equality, independently of whether a cent-denominated profit reaches it.

## Derivation

1. [Schedule SE](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf) p. 1,
   lines 2–13 and [instructions](https://www.irs.gov/pub/irs-pdf/i1040sse.pdf) p. 1.
   Multiply profit by 0.9235. Stop below 400. With no covered wages,
   line 12 is 12.4% of earnings up to 184,500 plus 2.9% of all earnings.
   Line 13 is half of line 12.
2. [Schedule 1](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf) lines 3, 10,
   15 and 26 carry profit and half the tax to [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf)
   lines 8 and 10. Subtract the adjustment to get AGI, then subtract
   lines 12e and 13b for taxable income. Lines 12f and 13a are zero.
3. [Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf) pp. 2–14.
   Below 100,000, take the Single column for the interval containing
   unrounded taxable income, lower bound inclusive. X-TI100k-lo is in
   [99,950, 100,000). Above that table use worksheet A, 22% less 5,288
   through 105,700 and 24% less 7,402 for the remaining admitted cases.
4. [Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf) p. 1, lines 1a–11.
   Add back only the standard deduction. Apply 26% to the positive excess
   over 90,100. Tentative minimum tax never exceeds regular tax here.
5. [Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf) p. 1, Part IV
   and [instructions](https://www.irs.gov/pub/irs-pdf/i8959.pdf) p. 1.
   With zero wages and RRTA, tax SE earnings above 200,000 at 0.9%.
   [Schedule 2](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf) lines 4 and 11
   take SE tax and this additional tax. Lines 15 and 21 carry the sum to
   Form 1040 line 23. Line 24a adds it to line 22.

Use unrounded decimal arithmetic throughout except for the printed table
amounts. R15 has 0.000028215 of additional Medicare tax. The absolute
comparison tolerance of 1e-8 dollars allows binary64 arithmetic error
across these short paths (even 100 operations at 500,000 dollars times
2^-53 is under 6e-9 dollars). It is below that first positive Medicare
amount. The consistency guard uses equality after reconstructing the
decimal units of profit and half the SE tax. It never rounds tax to cents.
