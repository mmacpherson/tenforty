# NY IT-201 tax computation worksheets, 2021, 2024 and 2025 (OTS refusal witnesses)

- Scope: the line 39 figures `tests/ots_ny_worksheet_exit_test.py` holds OTS
  to, for wage-only resident returns with the standard deduction, no
  dependents and no New York modifications, so line 33 is the wages.
- Primary derivation: hand arithmetic by Claude Opus 5.5 (claude-opus-5-5),
  2026-12-18, from the IT-201-I booklets below (pdftotext). Not blind: the
  deriver had the repository and OTS source open, but no figure came from
  either backend.
- Blind check: `cold-derive NY` run `cold-ny-ots-ny-worksheets-20261219T022944Z`
  (DeepSeek V4.1 Flash and GLM 5.3 Flash, sandboxed with the official documents
  only). Agreement is per figure below; every disagreement was rechecked by
  hand.

## Sources

| Document | URL | Used for |
|---|---|---|
| 2024 IT-201-I | https://www.tax.ny.gov/pdf/2024/inc/it201i_2024.pdf | Rate schedule (p. 33); worksheet 10 (p. 36); worksheet 11 (p. 37); standard deduction $8,000 single |
| 2025 IT-201-I | https://www.tax.ny.gov/pdf/2025/inc/it201i_2025.pdf | The same rows and worksheets as 2024 |
| 2021 IT-201-I | https://www.tax.ny.gov/pdf/2021/inc/it201i_2021.pdf | Rate schedule (p. 51); worksheets 4, 5, 9, 13, 14 (pp. 52-56); standard deductions $8,000 / $16,050 / $11,200 |

## Figures

| Case | Worksheet | Line 39 | Arithmetic | Blind run |
|---|---|---|---|---|
| A. 2024 Single, $5,100,000 | 10 | 524,476.00 | line 38 5,092,000; line 3 = 449,929 + 10.3% x 92,000 = 459,405; + 32,571 + 32,500 x 1.0000 | both agree |
| B. 2025 Single, $30,000,000 | 11 | 3,269,128.00 | 10.9% x 29,992,000 | both agree |
| C. 2021 Joint, $4,000,000 | 4 | 384,451.18 | line 1 >= $2,205,350, so line 3: 9.65% x 3,983,950 | DeepSeek agrees; GLM 321,364.90 (did not take the line 3 stop) |
| D. 2021 HoH, $2,000,000 | 14 | 191,919.20 | line 1 >= $1,666,450: 9.65% x 1,988,800 | DeepSeek agrees; GLM 191,719.20 (arithmetic slip of $200) |
| E. 2021 Joint, $2,205,352 | 4 | 211,267.64 | line 1 >= $2,205,350: 9.65% x 2,189,302 | DeepSeek agrees (211,268); GLM 148,181.37 (the schedule tax alone, no worksheet) |
| F. 2021 Single, $1,127,499 | 9 | 108,001.48 | line 3 108,031.65; line 4 = 72,166 + 9.65% x 41,949 = 76,214.08; line 7 = 108,031.65 - 76,214.08 - 1,646 = 30,171.57; line 9 = 49,949 / 50,000 = 0.9990; line 11 = 76,214.08 + 1,646 + 30,141.40 | DeepSeek agrees (108,001); GLM 75,039.78 (wrong line 4) |
| G. 2021 HoH, $1,627,650 | 13 | 110,726.83 | line 38 1,616,450, line 1 >= $319,300: 6.85% x 1,616,450 | both agree |

Two further 2021 cases in the test, Joint $5,050,000 (worksheet 5 at or above
its $5,050,000 stop: 10.3% x 5,033,950 = 518,496.85) and Single $1,127,548
(worksheet 9, 49,998 / 50,000 rounds to 1.0000: 9.65% x 1,119,548 =
108,036.38), are the same stops applied by hand; they were not in the blind
run. Nor were Joint $5,049,998 and $5,049,999 (worksheet 5 below its stop,
line 9 = 49,998 / 50,000 and 49,999 / 50,000, both 1.0000 to four places, so
line 11 = line 3: 10.3% x 5,033,948 = 518,496.64 and 10.3% x 5,033,949 =
518,496.75), added after review of #543.

Line 39 is entered in whole dollars; OTS keeps cents, so the tests allow the
half dollar that rounding allows.
