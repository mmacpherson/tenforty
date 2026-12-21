# NJ-1040 hand derivation, tax years 2024 and 2025: senior retirement exclusions (lines 28a/28b/28c)

- Evidence kind: **independent derivation** from the official NJ Division of Taxation booklets and forms below. No tax software or library was consulted or run. `python3` was used only as a calculator (Decimal multiplication) and as a text parser to find rows in the official Tax Table PDF.
- Derivation and retrieval date: **2026-12-20**.
- Deriver: a blind Claude agent (Opus 5.5) with no access to the tenforty repository or its output.

| Document | URL | sha256 |
|---|---|---|
| 2024 NJ-1040 instructions (i2024.pdf) | https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/2024/1040i.pdf | 06d08e69b2c732e1882dda507149efed7c364c8b77efee0f242bd0158d7ad6d3 |
| 2025 NJ-1040 instructions (i2025.pdf) | https://www.nj.gov/treasury/taxation/pdf/other_forms/tgi-ee/2025/1040i.pdf | fe7977419b70d0c3dcc392c328adc5f58f3b99937e0d2f79aecf6ac368872c31 |
| 2024 Form NJ-1040 (f2024.pdf) | (as supplied) | ea42e8d33faa16b71d96b7c8e70d82cdbea95f993ce8bcad4da83b48f7fd35c5 |
| 2025 Form NJ-1040 (f2025.pdf) | (as supplied) | 3d15ad99f3ced62a38eb53c25bd53830a0b9e3927abcb75030ef06ec4c7eb6a3 |

Page citations are the **printed booklet page numbers**. The PDF page number is the printed page plus 2; for example, booklet p.20 is PDF page 22.

## 1. Rules applied, with citations (identical in 2024 and 2025)

### Exemptions (booklet p.6, "Exemptions – Lines 6–12")
- Line 6 Regular: $1,000 for yourself, plus $1,000 for your spouse on a joint return. A separate filer claims only themself.
- Line 7 Senior 65+: $1,000 if you were 65 or older on the last day of the tax year. The age test is "born in 1959 or earlier" for 2024 and "born in 1960 or earlier" for 2025. On a joint return the spouse gets $1,000 if they were 65 or older.
- Line 13 is the total. Line 30 is line 13 (booklet p.23).

### Income lines
- Line 15: wages from W-2 box 16 (p.8).
- Line 16a: taxable interest, e.g. from a bank (p.10).
- Line 17: dividends (pp.10–11). The form has no special treatment for qualified dividends.
- Line 18: net business profit from Schedule NJ-BUS-1 Part I line 4 (p.11).
- Line 19: net gains from Schedule NJ-DOP line 4 (p.11). The form has no special treatment for long-term gains.
- Line 27 is the sum of lines 15, 16a, 17 through 20a, and 21 through 26 (form label; booklet p.19).

### Line 28a – Pension/Retirement Exclusion (booklet p.20)
- Qualifications: you (and/or your spouse if filing jointly) were 62 or older, or blind/disabled, on the last day of the tax year; **and** line 27 is $150,000 or less.
- Line 28a is the lesser of:
  - Line A: line 20a.
  - Line B: an amount from the chart, by income on line 27:

| Filing status | $0–$100,000 | $100,001–$125,000 | $125,001–$150,000 |
|---|---|---|---|
| Joint | $100,000 | 50% of line 20a | 25% of line 20a |
| Single / Head of household / Qualifying widow(er) | $75,000 | 37.5% of line 20a | 18.75% of line 20a |
| Separate | $50,000 | 25% of line 20a | 12.5% of line 20a |

- In every scenario line 20a = 0, so line A = 0 and **line 28a = 0**.

### Line 28b – Other Retirement Income Exclusion (booklet p.20, Worksheet D on p.21)
- Age requirement: "If you were 62 or older on the last day of the tax year". The Worksheet D header says "Age Requirement: 62 or older".
- Joint filers: "If you are filing jointly and only one spouse is 62 or older, only the income of that spouse can be excluded. You cannot exclude the income of the spouse who is younger than 62" (p.20). Worksheet D below line 9 repeats: "Joint filers: If only one spouse is 62 or older, only the income of that spouse can be excluded."

Worksheet D (p.21):
- **Gate:** "Is income on line 27 MORE than $150,000?" If yes, no entry on line 28b.
- **Line 1:** maximum exclusion, from the Worksheet D chart. This chart's percentages are of **line 27**, not line 20a.

| Filing status | $0–$100,000 | $100,001–$125,000 | $125,001–$150,000 |
|---|---|---|---|
| Joint | $100,000 | 50% of line 27 | 25% of line 27 |
| Single / Head of household / Qualifying widow(er) | $75,000 | 37.5% of line 27 | 18.75% of line 27 |
| Separate | $50,000 | 25% of line 27 | 12.5% of line 27 |

- **Line 2:** line 28a.
- **Line 3:** line 1 − line 2. "Is the amount on line 3 MORE than $0?" If no, no entry.
- **Lines 4–7:** NJ-1040 lines **15** (wages), **18** (business profit), **21** (partnership share) and **22** (S-corporation share).
- **Line 8:** the sum of lines 4 through 7. "Is the amount on line 8 MORE than $3,000?" If yes, you are not eligible and make no entry on line 28b.
- **Line 9:** unclaimed exclusion = line 3. Enter it on line 28b.
- Special Exclusion ($3,000 or $6,000): not applicable, because every filer is or will be eligible for Social Security.

### Lines 28c and 29
- Line 28c = line 28a + line 28b (p.20).
- Line 29 = line 27 − line 28c. "If zero or less, make no entry" (p.20).

### Filing threshold (booklet p.3; repeated on p.20 under line 29)
- You must file if line 29 is more than $20,000 (joint, head of household, qualifying widow(er)) or $10,000 (single, separate).
- "You are not required to file a return if your income is at or below the filing threshold" (p.20).
- You still file if you had NJ withholding, made estimated payments or are due a credit, "and are due a refund" (p.3).

### Lines 38 to 42
- Line 38 = lines 30 through 37c. Only line 30 applies here (p.25).
- Line 39 = line 29 − line 38 (p.25). The booklet gives no floor for line 39. A negative result is treated as no taxable income, so line 39 is 0.
- Line 41 = 0 (given).
- Line 42 = line 39 − line 41 (p.31).

### Line 43 (booklet p.31)
- "If the income on line 42 is less than $100,000, use the Tax Table on page 54. Otherwise, calculate the tax by using the Tax Rate Schedules on page 63."
- Tax Table columns: "1 or 3" (single, separate) and "2, 4, or 5" (joint, head of household, qualifying widow(er)). Each row is "At least / But less than" in $50 steps.
- Tax Rate Schedule Table A (single, separate), "Over $75,000 but not over $500,000": tax = line 42 × .0637 − $2,126.25 (p.63).

### Line 54
- Line 54 = lines 50 through 53c (p.41). With no credits, use tax, interest or shared-responsibility payment, line 54 = line 50 = line 45 = line 43.

### Rounding (booklet p.4)
- "Instead of making dollars-and-cents entries ... you can round and use whole dollar amounts. If you round, do so for all lines." Amounts of 50 cents or more round up; less than 50 cents rounds down.
- Every Tax Table amount is already whole dollars.
- Only the Rate Schedule results (scenarios D, E, F) produce cents. I give the exact product, the cents entry (half-up to the cent) and the whole-dollar entry under the p.4 rule. All other figures are exact whole dollars.

### Do 2024 and 2025 differ? No, for these lines.
- Booklet pages 20–21 (lines 28a/28b/28c/29, Worksheet D, filing threshold) are **textually identical** apart from the year. I checked this with a whitespace-normalised `diff` of `pdftotext` output: zero differences.
- The Tax Rate Schedules on p.63 are identical: same brackets, rates and subtraction amounts.
- Every number on Tax Table pages 54–62 is identical between the two years. I checked this with a token `diff`: zero differences.
- The only change that touches these scenarios is the Senior 65+ birth-year text: 1959 or earlier (2024) versus 1960 or earlier (2025). Both still mean age 65 or older at year end, so every age-66 filer qualifies in both years.
- The 2025 form adds a Digital Assets question. It does not affect the figures.

**Every figure below is therefore the same for 2024 and 2025.**

## 2. Scenario derivations (each applies to both 2024 and 2025)

Unless stated otherwise:
- Lines 20a, 21, 22, 23–26 and 31–37c are 0.
- Lines 8–12 are 0 (exemptions).
- Line 28a = 0, because line 20a = 0 (p.20).
- Line 41 = 0, so line 42 = line 39.

### A. Single, 66. Interest 30,000; dividends 20,000; long-term gain 10,000
- Exemptions: line 6 = 1,000; line 7 = 1,000; line 13 = 2,000.
- Income: line 15 = 0; line 16a = 30,000; line 17 = 20,000; line 18 = 0; line 19 = 10,000; **line 27 = 60,000**.
- Line 28a = 0.
- Worksheet D:
  - Line 27 is 60,000, which is not more than 150,000, so continue.
  - Line 1 = $75,000 (single, $0–$100,000 band).
  - Line 2 = 0.
  - Line 3 = 75,000, which is more than 0.
  - Lines 4–7 = 0, 0, 0, 0.
  - Line 8 = 0, which is not more than 3,000.
  - Line 9 = 75,000.
- **Line 28b = 75,000.** Line 28c = 75,000.
- **Line 29:** 60,000 − 75,000 = −15,000, which is "zero or less", so no entry (0).
- Filing threshold: line 29 is 0, at or below $10,000. Not required to file, no tax.
- Line 30 = 2,000; line 38 = 2,000.
- Line 39 = 0 − 2,000, which is below 0, so 0. Line 41 = 0. **Line 42 = 0.**
- **Line 43 = 0.** Tax Table p.54, row 0 / 50, column "1 or 3" = 0.
- **Line 54 = 0.**
- Note: line 9 of Worksheet D is line 3, uncapped, so line 28b (75,000) exceeds line 27 (60,000). If line 28b were capped at the income available, it would be 60,000. Line 29 is 0 either way.

### B. Single, 66. Interest 90,000
- Exemptions: line 6 = 1,000; line 7 = 1,000; line 13 = 2,000.
- Line 16a = 90,000; **line 27 = 90,000**.
- Line 28a = 0.
- Worksheet D: line 1 = 75,000; line 2 = 0; line 3 = 75,000; lines 4–7 = 0; line 8 = 0; line 9 = 75,000.
- **Line 28b = 75,000.** Line 28c = 75,000.
- **Line 29 = 15,000**, which is above $10,000, so filing is required.
- Line 30 = 2,000; line 38 = 2,000; line 39 = 13,000; line 41 = 0; **line 42 = 13,000**.
- **Line 43 = 182:** Tax Table p.55, row at least 13,000 / less than 13,050, column "1 or 3".
- **Line 54 = 182.**

### C. Single, 66. Interest 110,000
- Exemptions: line 13 = 2,000.
- **Line 27 = 110,000.** Line 28a = 0.
- Worksheet D:
  - 110,000 is not more than 150,000, so continue.
  - Line 1: single, $100,001–$125,000 band, so 37.5% × line 27 = 0.375 × 110,000 = 41,250.
  - Line 2 = 0; line 3 = 41,250; line 8 = 0; line 9 = 41,250.
- **Line 28b = 41,250.** Line 28c = 41,250.
- **Line 29 = 68,750.** Line 30 = 2,000; line 38 = 2,000; line 39 = 66,750; **line 42 = 66,750**.
- **Line 43 = 2,197:** Tax Table p.60, row 66,750 / 66,800, column "1 or 3".
- **Line 54 = 2,197.**

### D. Single, 66. Interest 140,000
- Exemptions: line 13 = 2,000.
- **Line 27 = 140,000.**
- Worksheet D: line 1 is in the $125,001–$150,000 band, so 18.75% × 140,000 = 26,250. Line 3 = 26,250; line 8 = 0; line 9 = 26,250.
- **Line 28b = 26,250.** Line 28c = 26,250.
- **Line 29 = 113,750.** Line 30 = 2,000; line 38 = 2,000; **line 42 = 111,750**.
- Line 42 is not below $100,000, so use the **Rate Schedule**: Table A, bracket over 75,000 but not over 500,000.
- 111,750 × .0637 = 7,118.475; minus 2,126.25 = **4,992.225**.
- **Line 43 = 4,992.23** with cents (half-up at the cent), or **4,992** in whole dollars (p.4).
- **Line 54:** the same.

### E. Single, 66. Interest 150,000 (exactly at the limit)
- Exemptions: line 13 = 2,000.
- **Line 27 = 150,000.**
- Worksheet D gate: "MORE than $150,000?" No, because 150,000 is not more than 150,000. The p.20 text also says "$150,000 or less", so the filer is eligible.
- Line 1: band $125,001–$150,000, so 18.75% × 150,000 = 28,125. Line 3 = 28,125; line 8 = 0; line 9 = 28,125.
- **Line 28b = 28,125.** Line 28c = 28,125.
- **Line 29 = 121,875.** Line 30 = 2,000; **line 42 = 119,875**.
- Rate Schedule Table A, bracket over 75,000 but not over 500,000.
- 119,875 × .0637 = 7,636.0375; minus 2,126.25 = **5,509.7875**.
- **Line 43 = 5,509.79** with cents, or **5,510** in whole dollars.
- **Line 54:** the same.

### F. Single, 66. Interest 150,001
- Exemptions: line 13 = 2,000.
- **Line 27 = 150,001.**
- Worksheet D gate: 150,001 is MORE than 150,000. "You are not eligible ... Make no entry on line 28b." **Line 28b = 0** (no entry), and Worksheet D lines 1–9 are not completed.
- Line 28c = 0. **Line 29 = 150,001.** Line 30 = 2,000; **line 42 = 148,001**.
- Rate Schedule Table A, bracket over 75,000 but not over 500,000.
- 148,001 × .0637 = 9,427.6637; minus 2,126.25 = **7,301.4137**.
- **Line 43 = 7,301.41** with cents, or **7,301** in whole dollars.
- **Line 54:** the same.
- Note the cliff: one dollar more of income than E raises the tax by about $1,791.62.

### G. Joint, both 66. Interest 120,000
- Exemptions: line 6 = 2,000; line 7 = 2,000; line 13 = 4,000.
- **Line 27 = 120,000.**
- Worksheet D: joint filer, $100,001–$125,000 band, so 50% × 120,000 = 60,000. Line 3 = 60,000; line 8 = 0; line 9 = 60,000.
- **Line 28b = 60,000.** Line 28c = 60,000.
- **Line 29 = 60,000**, which is above $20,000.
- Line 30 = 4,000; **line 42 = 56,000**.
- **Line 43 = 953:** Tax Table p.59, row 56,000 / 56,050, column "2, 4, or 5".
- **Line 54 = 953.**

### H. Joint, both 66. Interest 130,000
- Exemptions: line 13 = 4,000.
- **Line 27 = 130,000.**
- Worksheet D: band $125,001–$150,000, so 25% × 130,000 = 32,500. Line 3 = 32,500; line 8 = 0; line 9 = 32,500.
- **Line 28b = 32,500.** Line 28c = 32,500.
- **Line 29 = 97,500.** Line 30 = 4,000; **line 42 = 93,500**.
- **Line 43 = 2,392:** Tax Table p.62, row 93,500 / 93,550, column "2, 4, or 5".
- **Line 54 = 2,392.**

### I. Head of household, 66 (lines 10–12 = 0). Interest 80,000
- Exemptions: line 6 = 1,000; line 7 = 1,000; line 13 = 2,000.
- **Line 27 = 80,000.**
- Worksheet D: head of household, $0–$100,000 band, so line 1 = 75,000. Line 3 = 75,000; line 8 = 0; line 9 = 75,000.
- **Line 28b = 75,000.** Line 28c = 75,000.
- **Line 29 = 5,000.** That is at or below the **$20,000** head-of-household threshold (p.3, p.20), so the filer is not required to file.
- Line 30 = 2,000; line 39 = 3,000; **line 42 = 3,000**.
- Mechanical Tax Table entry: p.54, row 3,000 / 3,050, column "2, 4, or 5" = **42**.
- **Chosen line 43 / 54 = 0**, because at or below the threshold there is no tax. See ambiguity 3.
- **Alternative: 42 / 42.**

### J. Separate, 66. Interest 70,000
- Exemptions: line 6 = 1,000; line 7 = 1,000; line 13 = 2,000. The spouse files their own return.
- **Line 27 = 70,000.**
- Worksheet D: separate filer, $0–$100,000 band, so line 1 = 50,000. Line 3 = 50,000; line 8 = 0; line 9 = 50,000.
- **Line 28b = 50,000.** Line 28c = 50,000.
- **Line 29 = 20,000**, which is above $10,000.
- Line 30 = 2,000; **line 42 = 18,000**.
- **Line 43 = 252:** Tax Table p.56, row 18,000 / 18,050, column "1 or 3".
- **Line 54 = 252.**

### K. Separate, 66. Interest 110,000
- Exemptions: line 13 = 2,000.
- **Line 27 = 110,000.**
- Worksheet D: band $100,001–$125,000, so 25% × 110,000 = 27,500. Line 3 = 27,500; line 8 = 0; line 9 = 27,500.
- **Line 28b = 27,500.** Line 28c = 27,500.
- **Line 29 = 82,500.** Line 30 = 2,000; **line 42 = 80,500**.
- **Line 43 = 3,003:** Tax Table p.61, row 80,500 / 80,550, column "1 or 3".
- **Line 54 = 3,003.**

### L. Single, 66. Wages 2,999; interest 90,000
- Exemptions: line 13 = 2,000.
- Line 15 = 2,999; line 16a = 90,000; **line 27 = 92,999**.
- Worksheet D:
  - Line 1 = 75,000; line 2 = 0; line 3 = 75,000.
  - Line 4 (line 15) = 2,999; lines 5–7 = 0; line 8 = 2,999, which is not more than 3,000.
  - Line 9 = 75,000.
- **Line 28b = 75,000.** Line 28c = 75,000.
- **Line 29 = 17,999.** Line 30 = 2,000; **line 42 = 15,999**.
- **Line 43 = 224:** Tax Table p.55, row 15,950 / 16,000, column "1 or 3".
- **Line 54 = 224.**

### M. Single, 66. Wages 3,000; interest 90,000 (exactly at the $3,000 test)
- Exemptions: line 13 = 2,000.
- **Line 27 = 93,000.**
- Worksheet D:
  - Line 1 = 75,000; line 3 = 75,000.
  - Line 4 = 3,000; line 8 = 3,000. "MORE than $3,000?" No, so the filer is eligible.
  - Line 9 = 75,000.
- **Line 28b = 75,000.** Line 28c = 75,000.
- **Line 29 = 18,000.** Line 30 = 2,000; **line 42 = 16,000**.
- **Line 43 = 224:** Tax Table p.56, row 16,000 / 16,050, column "1 or 3".
- **Line 54 = 224.**

### N. Single, 66. Wages 3,001; interest 90,000
- Exemptions: line 13 = 2,000.
- **Line 27 = 93,001.**
- Worksheet D: line 1 = 75,000; line 3 = 75,000; line 4 = 3,001; line 8 = 3,001, which is MORE than 3,000. Not eligible, so **line 28b = 0** (no entry).
- Line 28c = 0. **Line 29 = 93,001.** Line 30 = 2,000; **line 42 = 91,001**.
- **Line 43 = 3,672:** Tax Table p.62, row 91,000 / 91,050, column "1 or 3".
- **Line 54 = 3,672.**

### O. Single, 66. Business profit 3,500; interest 60,000
- Exemptions: line 13 = 2,000.
- Line 18 = 3,500; line 16a = 60,000; **line 27 = 63,500**.
- Worksheet D: line 1 = 75,000; line 3 = 75,000; line 4 = 0; line 5 (line 18) = 3,500; line 8 = 3,500, which is more than 3,000. **Line 28b = 0** (no entry).
- Line 28c = 0. **Line 29 = 63,500.** Line 30 = 2,000; **line 42 = 61,500**.
- **Line 43 = 1,907:** Tax Table p.59, row 61,500 / 61,550, column "1 or 3".
- **Line 54 = 1,907.**

### P. Single, 60. Interest 90,000
- Exemptions: line 6 = 1,000; line 7 = 0 (under 65); line 13 = 1,000.
- **Line 27 = 90,000.**
- Line 28a = 0. Also, the age test fails (60 is under 62).
- The line 28b age requirement of 62 or older (p.20; Worksheet D header) is not met, so Worksheet D is not completed and **line 28b = 0**.
- **Line 29 = 90,000.** Line 30 = 1,000; **line 42 = 89,000**.
- **Line 43 = 3,545:** Tax Table p.62, row 89,000 / 89,050, column "1 or 3".
- **Line 54 = 3,545.**

### Q. Single, 63. Interest 90,000
- Exemptions: line 6 = 1,000; line 7 = 0 (63 is under 65); line 13 = 1,000.
- **Line 27 = 90,000.**
- 63 meets the 62-or-older requirement.
- Worksheet D: line 1 = 75,000; line 3 = 75,000; line 8 = 0; line 9 = 75,000.
- **Line 28b = 75,000.** Line 28c = 75,000.
- **Line 29 = 15,000.** Line 30 = 1,000; **line 42 = 14,000**.
- **Line 43 = 196:** Tax Table p.55, row 14,000 / 14,050, column "1 or 3".
- **Line 54 = 196.**

### R. Joint; filer 66, spouse 58. Dividends 50,000 (filer's); interest 40,000 (spouse's)
- Exemptions: line 6 = 2,000; line 7 = 1,000 (filer only); line 13 = 3,000.
- Line 16a = 40,000; line 17 = 50,000; **line 27 = 90,000**.
- Line 28a = 0.
- Worksheet D: line 1 = 100,000 (joint, $0–$100,000 band); line 2 = 0; line 3 = 100,000; line 8 = 0. Line 9 is literally 100,000.
- The joint-filer rule (p.20 and the note under Worksheet D line 9) says "only the income of that spouse can be excluded". The spouse is 58, so only the filer's 50,000 of dividends can be excluded.
- **Chosen line 28b = 50,000:** the lesser of the line 3 unclaimed exclusion (100,000) and the 62-or-older spouse's income (50,000). Line 28c = 50,000.
- **Line 29 = 40,000**, which is above $20,000.
- Line 30 = 3,000; **line 42 = 37,000**.
- **Line 43 = 578:** Tax Table p.57, row 37,000 / 37,050, column "2, 4, or 5".
- **Line 54 = 578.**
- Alternative (literal line 9 = line 3, no per-spouse cap): line 28b = 100,000; line 29 = 0 (no entry); line 42 = 0; line 43 = 0; line 54 = 0.

### S. Joint, both 63. Interest 100,000
- Exemptions: line 6 = 2,000; line 7 = 0; line 13 = 2,000.
- **Line 27 = 100,000.**
- Both spouses meet the 62-or-older requirement.
- Worksheet D: 100,000 falls in the "$0 – $100,000" band (the next band starts at $100,001), so line 1 = 100,000. Line 3 = 100,000; line 8 = 0; line 9 = 100,000.
- **Line 28b = 100,000.** Line 28c = 100,000.
- **Line 29:** 100,000 − 100,000 = 0, so no entry (0). That is at or below $20,000, so the filer is not required to file.
- Line 30 = 2,000; line 39 = 0 (negative, treated as 0); **line 42 = 0**.
- **Line 43 = 0; line 54 = 0.**

## 3. Summary table (identical for 2024 and 2025)

| Scenario | Line 27 | Line 28b | Line 29 | Line 42 | Line 43 | Source of line 43 |
|---|---|---|---|---|---|---|
| A | 60,000 | 75,000 | 0 | 0 | 0 | Table p.54, 0–50 |
| B | 90,000 | 75,000 | 15,000 | 13,000 | 182 | Table p.55, 13,000–13,050, col 1/3 |
| C | 110,000 | 41,250 | 68,750 | 66,750 | 2,197 | Table p.60, 66,750–66,800, col 1/3 |
| D | 140,000 | 26,250 | 113,750 | 111,750 | 4,992.23 (4,992) | Schedule A: ×.0637 − 2,126.25 |
| E | 150,000 | 28,125 | 121,875 | 119,875 | 5,509.79 (5,510) | Schedule A |
| F | 150,001 | 0 | 150,001 | 148,001 | 7,301.41 (7,301) | Schedule A |
| G | 120,000 | 60,000 | 60,000 | 56,000 | 953 | Table p.59, 56,000–56,050, col 2/4/5 |
| H | 130,000 | 32,500 | 97,500 | 93,500 | 2,392 | Table p.62, 93,500–93,550, col 2/4/5 |
| I | 80,000 | 75,000 | 5,000 | 3,000 | 0 (alt. 42) | Below threshold; table p.54, 3,000–3,050, col 2/4/5 = 42 |
| J | 70,000 | 50,000 | 20,000 | 18,000 | 252 | Table p.56, 18,000–18,050, col 1/3 |
| K | 110,000 | 27,500 | 82,500 | 80,500 | 3,003 | Table p.61, 80,500–80,550, col 1/3 |
| L | 92,999 | 75,000 | 17,999 | 15,999 | 224 | Table p.55, 15,950–16,000, col 1/3 |
| M | 93,000 | 75,000 | 18,000 | 16,000 | 224 | Table p.56, 16,000–16,050, col 1/3 |
| N | 93,001 | 0 | 93,001 | 91,001 | 3,672 | Table p.62, 91,000–91,050, col 1/3 |
| O | 63,500 | 0 | 63,500 | 61,500 | 1,907 | Table p.59, 61,500–61,550, col 1/3 |
| P | 90,000 | 0 | 90,000 | 89,000 | 3,545 | Table p.62, 89,000–89,050, col 1/3 |
| Q | 90,000 | 75,000 | 15,000 | 14,000 | 196 | Table p.55, 14,000–14,050, col 1/3 |
| R | 90,000 | 50,000 (alt. 100,000) | 40,000 (alt. 0) | 37,000 (alt. 0) | 578 (alt. 0) | Table p.57, 37,000–37,050, col 2/4/5 |
| S | 100,000 | 100,000 | 0 | 0 | 0 | — |

In every scenario line 28a = 0 and line 41 = 0. Line 54 equals line 43.

## 4. Ambiguities and the readings chosen

1. **Scenario R (joint filers, only one spouse 62 or older).**
   - The booklet says only that spouse's income "can be excluded" (p.20; note under Worksheet D line 9), but Worksheet D itself has no line that applies that limit. Line 9 is simply line 3.
   - Chosen reading: cap line 28b at the 62-or-older spouse's income in line 27 (50,000). This gives a tax of 578.
   - Alternative (literal worksheet): 100,000, which gives line 29 = 0 and a tax of 0.
   - The booklet also does not say whether the $3,000 test on line 8 counts both spouses' wages and business income or only the older spouse's. The literal worksheet uses the joint return lines, so both. This does not matter for scenario R.
2. **Line 28b larger than the income it excludes (scenarios A and S, and in principle I).**
   - Line 9 = line 3 with no cap at line 27. Line 29 has a floor: "if zero or less, make no entry".
   - A capped reading changes line 28b in A (75,000 becomes 60,000) but never changes line 29 or the tax.
3. **Filing threshold versus line 43 (scenario I; trivially A and S).**
   - The booklet (pp.3 and 20) says a filer at or below the threshold is not required to file. It also says a filer with withholding files only if "due a refund".
   - It never says outright that line 43 is zeroed when a return is filed anyway.
   - Chosen reading: no tax at or below the threshold, so I gives 43 = 54 = 0. (Background knowledge from outside the supplied documents, not used as evidence: NJ statute N.J.S.A. 54A:2-4 is commonly understood to impose no tax at or below these amounts.)
   - Alternative (mechanical form arithmetic): Tax Table 3,000–3,050, column 2/4/5 = 42.
   - A and S have line 42 = 0, so the question does not change their result.
4. **Amounts exactly at a limit.**
   - E: line 27 = 150,000 passes "MORE than $150,000? No" and is within "$150,000 or less". It takes the 18.75% band "$125,001–$150,000". Eligible.
   - M: line 8 = 3,000 is not "MORE than $3,000". Eligible.
   - S: 100,000 falls in "$0–$100,000". Full $100,000.
   - There is no gap between the bands $100,000 and $100,001, or $125,000 and $125,001, for whole-dollar income. Fractional income would fall between bands; that does not arise here.
5. **The phase-out percentage base differs between the two charts.**
   - The line 28a chart (p.20) gives percentages "of line 20a".
   - The Worksheet D maximum-exclusion chart (p.21) gives percentages "of line 27".
   - I applied each chart as printed. Line 20a = 0, so 28a = 0 regardless. Worksheet D line 1 uses the line 27 base.
6. **Line 39 below zero.** The booklet gives no "make no entry" floor for line 39. I treat negative taxable income as 0. Only A and S, which are already 0, are affected.
7. **Rounding (D, E, F only).** The Rate Schedule produces fractional cents. I report half-up to the cent and the whole-dollar entry allowed by p.4. The booklet does not say how to round sub-cent results in the dollars-and-cents mode.
8. **Scenario I filing status.** Head of household normally requires a qualifying person. As instructed, I took the status as given, with lines 10–12 = 0.

## How tenforty uses this record

The derivation above was made blind, from the official documents only. The
tests in `tests/nj_retirement_exclusion_test.py` pin every scenario's lines 29
and 42 and line 54 tax on the graph backend for 2024 and 2025, with
rate-schedule tax kept to the cent, half a cent up. Ages map to the inputs as
follows: 66 is `filer_65_or_older=True` (and `spouse_65_or_older=True` for a
joint spouse); 60 and 63 are `state_facts.NJ(filer_62_or_older=False/True)`
(and `spouse_62_or_older`). Wages are `w2_income` with `state_wages` equal to
box 1; business is `self_employment_income`.

For scenario R tenforty takes the reading the deriver chose: lines 28a and
28b together are capped at the eligible spouse's own income, given as
`state_facts.NJ(eligible_spouse_income=50_000)`. The literal worksheet would
give tax 0 (ambiguity 1 above). For scenario I it takes no tax at or below
the filing threshold, as N.J.S.A. 54A:2-4 provides (ambiguity 3).

## Band edges in cents (T1-T6), derived 2026-12-21

Independent derivation under a stated convention, by the same blind deriver, from the same official files only. The convention was supplied: line 27 above $100,000.00 is in the second band and above $125,000.00 in the third; a percentage of line 27 is entered to the cent, half up; entries keep cents. The derivation follows as written.

### NJ-1040 band-edge follow-up (T1–T6), tax years 2024 and 2025

- Evidence kind: **independent derivation under a stated convention.** It uses the same official documents as `derivation.md` in this folder; their sha256 values are listed there.
- No tax software was run. `python3` was used only as a Decimal calculator and to read rows from the Tax Table PDF.
- Derivation date: 2026-12-20.

#### Stated convention (given by the requester; not printed in the booklet)
- (a) Worksheet D bands:
  - more than $100,000.00 falls in "$100,001–$125,000";
  - more than $125,000.00 falls in "$125,001–$150,000";
  - exactly $100,000.00 or $125,000.00 stays in the lower band.
- (b) A percentage of line 27 is entered to the cent, rounded half up.
- (c) Every other entry keeps its cents. The Tax Table row is chosen using line 42 with cents.

#### Rules from the booklet (identical in 2024 and 2025)
- Worksheet D (booklet p.21): line 1 is the maximum exclusion.
  - Single: $75,000, then 37.5% of line 27, then 18.75% of line 27.
  - Joint: $100,000, then 50% of line 27, then 25% of line 27.
- Worksheet D line 2 = line 28a = 0.
- Worksheet D line 3 = line 1 − line 2.
- Worksheet D lines 4–7 = NJ-1040 lines 15, 18, 21 and 22. Each is 0 here.
- Worksheet D line 8 = 0, so the $3,000 test passes. Line 9 = line 3.
- Lines 28b and 28c = line 9 (p.20). Line 29 = line 27 − line 28c (p.20).
- Exemptions (p.6): $1,000 Regular plus $1,000 Senior 65+ per person aged 66. Line 13 is 2,000 for a single filer and 4,000 for a joint couple.
- Line 42 = line 29 − line 13 (lines 30, 38, 39, 41, 42; pp.23, 25, 31).
- Line 43 uses the Tax Table, because line 42 is below $100,000 (p.31).
  - The column is "1 or 3" for single, or "2, 4, or 5" for joint.
  - The Tax Table rows are numerically identical in 2024 and 2025.
- Line 54 = line 43: there are no credits, use tax, interest or shared-responsibility payment (p.41).

#### Derivations (each applies to both years)

**T1. Single, 66. Line 27 = 100,000.00** (the "$0–$100,000" band, by convention (a))
- Worksheet D: line 1 = 75,000.00; line 2 = 0; line 3 = 75,000.00; lines 4–8 = 0; line 9 = 75,000.00.
- Line 28b = 75,000.00. Line 29 = 25,000.00. Line 13 = 2,000. Line 42 = 23,000.00.
- Line 43 = **333**: Tax Table p.56, row at least 23,000 / but less than 23,050, column "1 or 3".
- Line 54 = 333.

**T2. Single, 66. Line 27 = 100,000.01** (the middle band, by convention (a))
- Line 1 = 0.375 × 100,000.01 = 37,500.00375, which rounds half up to 37,500.00.
- Line 3 = 37,500.00; line 8 = 0; line 9 = 37,500.00.
- Line 28b = 37,500.00. Line 29 = 62,500.01. Line 13 = 2,000. Line 42 = 60,500.01.
- Line 43 = **1,852**: Tax Table p.59, row 60,500 / 60,550, column "1 or 3".
- Line 54 = 1,852.

**T3. Single, 66. Line 27 = 125,000.00** (the middle band, by convention (a))
- Line 1 = 0.375 × 125,000.00 = 46,875.00.
- Line 3 = 46,875.00; line 9 = 46,875.00.
- Line 28b = 46,875.00. Line 29 = 78,125.00. Line 13 = 2,000. Line 42 = 76,125.00.
- Line 43 = **2,723**: Tax Table p.61, row 76,100 / 76,150, column "1 or 3".
- Line 54 = 2,723.

**T4. Single, 66. Line 27 = 125,000.01** (the top band; also not more than $150,000, so eligible)
- Line 1 = 0.1875 × 125,000.01 = 23,437.501875, which rounds to 23,437.50.
- Line 3 = 23,437.50; line 9 = 23,437.50.
- Line 28b = 23,437.50. Line 29 = 101,562.51. Line 13 = 2,000. Line 42 = 99,562.51.
- Line 42 is below 100,000, so the Tax Table applies.
- Line 43 = **4,217**: Tax Table p.62, row 99,550 / 99,600, column "1 or 3".
- Line 54 = 4,217.

**T5. Joint, both 66. Line 27 = 100,000.01** (the middle band)
- Line 1 = 0.50 × 100,000.01 = 50,000.005, which rounds half up to 50,000.01.
- Line 3 = 50,000.01; line 9 = 50,000.01.
- Line 28b = 50,000.01. Line 29 = 50,000.00. Line 13 = 4,000. Line 42 = 46,000.00.
- Line 43 = **735**: Tax Table p.58, row 46,000 / 46,050, column "2, 4, or 5".
- Line 54 = 735.

**T6. Joint, both 66. Line 27 = 125,000.01** (the top band)
- Line 1 = 0.25 × 125,000.01 = 31,250.0025, which rounds to 31,250.00.
- Line 3 = 31,250.00; line 9 = 31,250.00.
- Line 28b = 31,250.00. Line 29 = 93,750.01. Line 13 = 4,000. Line 42 = 89,750.01.
- Line 43 = **2,185**: Tax Table p.62, row 89,750 / 89,800, column "2, 4, or 5".
- Line 54 = 2,185.

#### Summary (identical for 2024 and 2025)

| Scenario | Line 27 | Worksheet D lines 1 = 3 = 9 = 28b | Line 29 | Line 13 | Line 42 | Line 43 = line 54 | Table row / column / page |
|---|---|---|---|---|---|---|---|
| T1 | 100,000.00 | 75,000.00 | 25,000.00 | 2,000 | 23,000.00 | 333 | 23,000–23,050 / 1 or 3 / p.56 |
| T2 | 100,000.01 | 37,500.00 | 62,500.01 | 2,000 | 60,500.01 | 1,852 | 60,500–60,550 / 1 or 3 / p.59 |
| T3 | 125,000.00 | 46,875.00 | 78,125.00 | 2,000 | 76,125.00 | 2,723 | 76,100–76,150 / 1 or 3 / p.61 |
| T4 | 125,000.01 | 23,437.50 | 101,562.51 | 2,000 | 99,562.51 | 4,217 | 99,550–99,600 / 1 or 3 / p.62 |
| T5 | 100,000.01 | 50,000.01 | 50,000.00 | 4,000 | 46,000.00 | 735 | 46,000–46,050 / 2, 4, or 5 / p.58 |
| T6 | 125,000.01 | 31,250.00 | 93,750.01 | 4,000 | 89,750.01 | 2,185 | 89,750–89,800 / 2, 4, or 5 / p.62 |

In every scenario Worksheet D line 2 = 0, lines 4–8 = 0, and line 28a = 0.

#### Ambiguities
1. The booklet's bands are printed in whole dollars. It does not say where a line 27 with cents, such as 100,000.01 or 125,000.01, belongs. Every result above rests on convention (a).
2. The booklet does not say how to round a percentage of line 27. Convention (b) matters only in T5: 50,000.005 becomes 50,000.01. Truncating instead gives 50,000.00, so line 29 would be 50,000.01 and line 42 46,000.01. That is still the same Tax Table row, so the tax is still 735.
3. Cents never move a line 42 across a $50 Tax Table row edge here, so convention (c) does not change any tax.
4. Booklet p.4 lets a filer round every line to whole dollars instead. Under that option, line 27 = 100,000.01 becomes 100,000. Whole-dollar rounding is therefore an alternative to the convention, not part of it.
   - T2 and T5 would then fall in the $0–$100,000 band. T2 would match T1, and T5 would give 28b = 100,000, line 29 = 0 and tax 0.
   - T4 and T6 would round to 125,000, the middle band.
   - I did not apply this option, because the convention says to keep cents.
