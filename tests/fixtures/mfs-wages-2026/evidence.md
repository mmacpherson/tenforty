# Separate returns with one W-2, 2026

Independent derivation by Claude on 2026-12-24 UTC from the IRS sources below, without access to tenforty code or results. A second calculation checked all 32 admitted line 24a values. The CSV preserves the original amounts and admission flags, including nine refusals. Method names identify the printed table intervals or worksheet rows. Blank fields are uncompleted or inapplicable.

## Scope

Require one ordinary W-2 from the filer, explicit ordinary tax treatment, no dependents, no qualifying child for EIC, no other income, credits or adjustments, full-year US residency and eligibility for the basic standard deduction only. Neither spouse gives rise to an additional deduction for age or blindness. Exclude spouse itemization, non-itemizer charitable deductions and vehicle loan interest. The spouse's wages are outside this return.

- [Publication 596](https://www.irs.gov/pub/irs-pdf/p596.pdf), pp. 5 and 15, Rule 3. The separate-spouse exception requires a qualifying child. Living apart alone cannot qualify this household. The $1 wage floor is a test boundary. The three cases around $19,540 check for accidental use of the Single floor.
- [Publication 555](https://www.irs.gov/pub/irs-pdf/p555.pdf), December 2024, pp. 2–4, and [Form 8958](https://www.irs.gov/pub/irs-pdf/f8958.pdf). Conservatively exclude either spouse's domicile at any time in a community-property state, elective regimes, registered domestic partnerships and any allocation. These exclusions limit the supported cases even if an exception might apply.
- [Form 1040](https://www.irs.gov/pub/irs-pdf/f1040.pdf), p. 2, box 12b and lines 12e–14. Require box 12b clear and line 12f zero. The [2026 draft instructions](https://www.irs.gov/pub/irs-dft/i1040gi--dft.pdf), p. 38, describe the spouse-itemization restriction and charitable cap. These cases use neither calculation. [Schedule 1-A](https://www.irs.gov/pub/irs-pdf/f1040s1a.pdf) Part IV is excluded separately. The OrdinaryRoute requirement remains provisional pending final line 16 instructions.

## Arithmetic

1. Form 1040 lines 1a, 1z, 9 and 11a–b equal box 1. Lines 12e and 14 are $16,100 from the form margin and [Rev. Proc. 2025-32](https://www.irs.gov/pub/irs-drop/rp-25-32.pdf) section 4.14. Line 15 is the positive part of line 11b less line 14.
2. [Publication 1040](https://www.irs.gov/pub/irs-pdf/p1040.pdf), pp. 2–14. Use the MFS column at unrounded taxable income below $100,000. Otherwise use Section C, 22% less $5,288 through $105,700 and 24% less $7,402 above that within this scope. Lines 18 and 22 equal line 16.
3. [Form 6251](https://www.irs.gov/pub/irs-pdf/f6251.pdf), lines 1a–11. Keep line 1b signed. Add back line 12e to recover wages. Subtract $70,100 and floor at zero. Multiply line 6 by 26% through $122,250 and subtract regular tax, floored at zero. Require line 11 zero. C1 probes the first-band limit outside the household ceiling. The $640,200 line 4 instruction cannot apply in range.
4. [Form 8959](https://www.irs.gov/pub/irs-pdf/f8959.pdf), lines 1–7 and 12. Take 0.9% of the excess of the filer's own box 5 over $125,000. Require zero. With no other taxes, lines 17 and 23 are zero and line 24a equals line 22. Box 6 affects payments outside this endpoint.
5. C2 probes only the investment threshold in [26 USC 1411(b)(2)](https://uscode.house.gov/view.xhtml?req=granuleid:USC-prelim-title26-section1411) and [Form 8960](https://www.irs.gov/pub/irs-pdf/f8960.pdf), lines 13–15. MAGI equals wages plus interest in these controls. The threshold is exceeded strictly above $125,000. All three requests with interest are refused at admission.

Only the printed Tax Table supplies whole-dollar values. Keep worksheet and other products unrounded. Compare computed lines with absolute tolerance $0.00000001 for binary64 arithmetic on dollar amounts up to six digits. This is well below the $0.00009 Medicare effect of one cent. Admission uses exact cents and no tolerance.
