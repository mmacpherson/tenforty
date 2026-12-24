# Two Schedule C owners on one joint return, 2026

Claude independently derived 51 cases from IRS documents retrieved
2026-12-24 UTC, without access to tenforty code or output. A separate
recalculation of all 40 admitted totals agreed. The CSV retains the
original decimal strings. Blank lines include Schedule SE lines 8b–10
when skipped and Form 8959 Part II for households without RRTA wages.

Each spouse supplies positive [Schedule C](https://www.irs.gov/pub/irs-pdf/f1040sc.pdf)
line 31 profit from one separate active domestic qualified nonfarm
business. At least one spouse works for wages. Each spouse supplies
one W-2 or confirms no W-2. The [one-business scope](../joint-one-business-2026/evidence.md)
also applies here for the wage limits, basic joint deduction, exclusions
and explicit ordinary tax method.

## Arithmetic and interpretations

1. Follow the [Schedule SE instructions](https://www.irs.gov/pub/irs-pdf/i1040sse.pdf)
   p. 2 on joint returns. Compute [Schedule SE](https://www.irs.gov/pub/irs-pdf/f1040sse.pdf)
   lines 2–13 separately. Each owner's earnings are 0.9235 times profit.
   Refuse if either falls below 400. With no tips, we interpret line 8a
   as the owner's own box 3 because each schedule identifies one spouse.
   Below 184,500, line 10 is 0.124 times the lesser of earnings and the
   unused base. At the base skip to line 11. Add 0.029 times earnings.
2. Sum profits on [Schedule 1](https://www.irs.gov/pub/irs-pdf/f1040s1.pdf)
   line 3 and taxes on [Schedule 2](https://www.irs.gov/pub/irs-pdf/f1040s2.pdf)
   line 4. Both Schedules SE point to the same Schedule 1 line 15, so
   we interpret it as the sum of their line 13 deductions.
3. On [Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf), combine
   both boxes 5 on line 1 and both SE earnings on line 13. Apply 0.009
   to wages above 250,000 and separately to earnings above the unused
   joint threshold, floored at zero. Carry lines 12 and 18 to Schedule 2
   lines 17b and 11 respectively. Line 21 goes to
   [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf) line 23.
4. Subtract Schedule 1 line 15 from wages plus profits, then subtract
   32,200 to get taxable income before the business deduction. Require
   at most 403,500. See [Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf)
   §§2.12, 4.06, 4.14 and 4.26.
5. **Line 13b is supplied and provisional.** Attribute each half-tax
   deduction to its owner's business. Check the supplied value against
   20% of the lesser of combined adjusted business profits and pre-deduction
   taxable income. Wages enter only the second quantity. The attribution
   is an interpretation. Combining before taking 20%, the line 11 method
   and applying the minimum once per return depend on the
   [draft Form 8995](https://www.irs.gov/pub/irs-dft/f8995--dft.pdf) and
   [draft instructions](https://www.irs.gov/pub/irs-dft/i8995--dft.pdf).
   Refuse stipulations below 400. G5-P4lo and G5-P5hi are refused where
   the draft minimum would change the result.
6. Subtract line 13b and use [Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf)
   pp. 2–15, joint Tax Table below 100,000 and worksheet B otherwise.
   [Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf) lines 1a–11
   add back the standard deduction. Require line 6 at most 244,500 and
   zero on line 11. Add Form 1040 lines 22 and 23 for line 24a.

Compare unrounded completed lines within 1e-8 dollars absolute, with
zero relative tolerance. At 500,000 dollars a hundred binary64 rounding
steps of relative size 2^-53 amount to about 5.6e-9 dollars. Admission
guards use their own exact comparisons. A placeholder deduction on a
refused row with blank line 13b only exercises the earlier guard.
