# 2026 Form 1040 with one W-2

Independent derivation by Claude on 2026-12-24 UTC. Claude used the
published sources and the independently checked Tax Table transcription
in `../federal_tax_table/irs_tax_table_2026.csv`.

The filer is Single, under 65, sighted, cannot be claimed and has no
dependents. The only income is wages from one W-2. The filer takes
the standard deduction and has no other deductions, adjustments,
credits, other taxes or Form 1062 amount. The examples stipulate
ordinary taxation. They test arithmetic across the income range
without deciding whether a particular filer qualifies for a credit.

Form 1040 pages 1–2 carry box 1 to lines 1a, 1z, 9, 11a and 11b.
The printed Single standard deduction of $16,100 supplies lines 12e
and 14. Subtract it from wages and floor at zero for line 15.
Use unrounded taxable income to select the Single column in
Publication 1040 pages 2–13 or Worksheet A on page 14.
Line 16 carries through to line 24a unchanged. The test allows
$0.00000001 for double-precision arithmetic on these amounts,
well below half a cent.

## Line 16 evidence by case

- W01 — Tax Table row at least 0 but less than 5, Single: 0
- W02 — Tax Table row at least 0 but less than 5, Single: 0
- W03 — Tax Table row at least 0 but less than 5, Single: 0
- W04 — Tax Table row at least 0 but less than 5, Single: 0
- W05 — Tax Table row at least 5 but less than 15, Single: 1
- W06 — Tax Table row at least 15 but less than 25, Single: 2
- W07 — Tax Table row at least 3400 but less than 3450, Single: 343
- W08 — Tax Table row at least 3400 but less than 3450, Single: 343
- W09 — Tax Table row at least 3400 but less than 3450, Single: 343
- W10 — Tax Table row at least 12400 but less than 12450, Single: 1243
- W11 — Tax Table row at least 18900 but less than 18950, Single: 2023
- W12 — Tax Table row at least 33900 but less than 33950, Single: 3823
- W13 — Tax Table row at least 50400 but less than 50450, Single: 5806
- W14 — Tax Table row at least 58900 but less than 58950, Single: 7676
- W15 — Tax Table row at least 73950 but less than 74000, Single: 10987
- W16 — Tax Table row at least 74000 but less than 74050, Single: 10998
- W17 — Tax Table row at least 74000 but less than 74050, Single: 10998
- W18 — Tax Table row at least 99950 but less than 100000, Single: 16707
- W19 — worksheet Section A: at least 100,000 but not over 105,700, x 22% - 5,288.00
- W20 — worksheet Section A: at least 100,000 but not over 105,700, x 22% - 5,288.00
- W21 — worksheet Section A: over 105,700 but not over 201,775, x 24% - 7,402.00

## Sources

| Document | URL | SHA-256 |
|---|---|---|
| Form 1040 (2026) | https://www.irs.gov/pub/irs-pdf/f1040.pdf | b9c7d6f6027374fdd5dc4688bd9c8b1098084fabe719910aa2607c8e897ee2ef |
| Publication 1040 (2026) | https://www.irs.gov/pub/irs-pdf/p1040.pdf | c2d2ddd8a3f7a6b4cf7d77b468ff69931e3ef134d855335580e61095b78fe0e9 |
