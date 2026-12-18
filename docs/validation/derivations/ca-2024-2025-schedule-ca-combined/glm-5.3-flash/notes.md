# Notes — CA Form 540 derivation (task scenarios C1 2025, C2 2024)

All work is from the official documents in /sources only (file names below match
/sources/INDEX.md). "2024 booklet" = 44637271-2024-540-booklet.pdf, "2025 booklet" =
b48ee24b-2025-540-booklet.pdf, "2025 SCH-CA" = 0927485b-2025-540-ca.pdf, "2024 SCH-CA" =
e6efd18c-2024-540-ca.pdf, "2025 rate schedules" = ad70ee34-2025-540-tax-rate-schedules.pdf,
"2024 rate schedules" = 80d4cb7e-2024-540-tax-rate-schedules.pdf,
"2025 tax table" = 0414ffb0-2025-540-taxtable.pdf, "f1040-2024" = 0a7a5435-f1040--2024.pdf,
"f1040-2025" = 3d31c226-f1040--2025.pdf.

## Common rules

- Form 540 is in whole dollars: Form 540 (3be81dcc-2025-540.pdf / 7729c31d-2024-540.pdf)
  Side 1 header: "Whole dollars only".
- Tax: Form 540 line 31 — 2025 booklet p.46 (Taxable Income instructions):
  "Tax Table – If your taxable income on line 19 is $100,000 or less, use the tax table
  beginning on page 69. … Tax Rate Schedules – If your taxable income on line 19 is over
  $100,000, use the tax rate schedule for your filing status on page 75."
- Rate-schedule rounding: 2024 rate schedules (80d4cb7e) example: "Step 4: They round the
  amount from Step 3 to two decimals (if necessary) and add it to the tax amount for their
  income range. After rounding the result, they will enter $4,768 on Form 540, line 31."
  i.e., because Form 540 line 31 is whole dollars, the two-decimal result is rounded to
  whole dollars at line 31.
- Exemption amounts appear on Form 540 itself: lines 7/8/9 "Multiply the number you enter in
  the box by the pre-printed dollar amount": 2024 = $149 (line 7) and $461 (line 10);
  2025 = $153 (line 7) and $475 (line 10).
- Exemption credits (line 32): Form 540 line 32: "Exemption credits. Enter the amount from
  line 11. If your federal AGI is more than [$244,857 (2024) / $252,203 (2025)], see
  instructions." 2024 booklet pp.46–47: "If your filing status is: … Single or married/RDP
  filing separately … $244,857 … Yes Complete the AGI Limitation Worksheet … No Follow the
  instructions on Form 540, line 32." 2025 booklet p.46 has the same worksheet with
  $252,203. Neither scenario's federal AGI exceeds the threshold, so no worksheet and
  line 32 = line 11 in full.
- 2024 line 62 (Mental Health Services Tax): 2024 booklet: "If your taxable income is more
  than $1,000,000, compute the Mental Health Services Tax…" — 0 for both scenarios. 2025
  line 62 is Behavioral Health Services Tax (only on income over $1,000,000) — 0 for C1.

## Scenario C1 — 2025, Single

- Taxable income interest: C1 Schedule CA (540) line 2:
  Column B (subtraction): line 2 instructions, 2025 booklet p.59: "Enter in column B the
  interest you received from: • U.S. savings bonds … • U.S. Treasury bills, notes, and
  bonds. …" → U.S. Treasury note interest of $1,500 subtracted in column B.
  Column C (addition): "Enter in column C the interest you identified as tax-exempt
  interest on your federal Form 1040 or 1040-SR, line 2a, and which you received from: …
  • Non-California state bonds. • Non-California municipal bonds issued by a county, city,
  town, or other local government unit." → Oregon bond tax-exempt interest of $1,000 added
  in column C.
- Unemployment: Schedule CA line 7: "California excludes unemployment compensation from
  taxable income. Enter on line 7, column B the amount of unemployment compensation shown
  in column A." (Schedule CA instructions 2025, p.61–62; same text at 2025 booklet
  "Line 7 – Unemployment Compensation"). → $2,000 column B.
- Lottery: Schedule CA line 8b: "California lottery winnings – California excludes
  California lottery winnings from taxable income. Enter in column B the amount of
  California lottery winnings included in the federal amount on line 8b, column A." →
  $3,000 column B.
- 529→Roth: Schedule CA line 8z ("Special rules for certain distributions from qualified
  IRC Section 529 tuition plans"): "California law does not conform to this federal
  provision. Rollover distribution from an IRC Section 529 plan to a Roth IRA is includible
  in California taxable income. For California purposes, enter the rollover distribution
  amount from an IRC Section 529 plan to a Roth IRA that was excluded from income for
  federal purposes on line 8z, column C." → full $5,000 column C. (Any additional 2.5%-type
  tax would go to Form 540 line 63 via FTB 3805P; the scenario stipulates no line 63
  amount, so line 63 = 0.)
- Standard deduction 2025 Single: Form 540 line 18: "Single or Married/RDP filing
  separately … $5,706".

Schedule CA (540) 2025, Part I entries:

| Line | Descrip. | Col A (federal) | Col B (subtr.) | Col C (add.) |
|---|---|---:|---:|---:|
| 1a | W-2 box 1 wages | 80,000 | 0 | 0 |
| 2 | Taxable interest (1040 line 2b) | 1,500 | 1,500 (U.S. Treasury) | 1,000 (Oregon bonds) |
| Sec B 7 | Unemployment (Sched 1 line 7) | 2,000 | 2,000 | 0 |
| Sec B 8b | CA lottery winnings | 3,000 | 3,000 | 0 |
| Sec B 8z | Other income (529→Roth rollover; excluded federally, so no col A) | 0 | 0 | 5,000 |
| 26 | Adjustments | 0 (no adjustments listed apply; common facts: none) | 0 | 0 |
| 27 | Total | 86,500 | 6,500 | 6,000 |

Line 27 is "Total. Subtract line 26 from line 10 in columns A, B, and C." (Schedule CA form).
Column A total 86,500 equals federal AGI, confirming column A arithmetic.

Form 540 (2025):

- 13 = federal AGI (f1040-2025 line 11b: "Amount from line 11a (adjusted gross income)") =
  80,000 + 1,500 + 2,000 + 3,000 = 86,500
- 14 = Schedule CA line 27 col B = 1,500 + 2,000 + 3,000 = 6,500
- 15 = 86,500 − 6,500 = 80,000
- 16 = Schedule CA line 27 col C = 1,000 + 5,000 = 6,000
- 17 = 80,000 + 6,000 = 86,000 (CA AGI)
- 18 = CA standard deduction Single = 5,706 (standard deduction on federal, no itemizing)
- 19 = 86,000 − 5,706 = 80,294
- 31 = Tax Table, taxable income in row "80,251 / 80,350": 2025 Tax Table (0414ffb0,
  booklet p.73): "80,251 80,350 3,907 1,940 2,191" — status 1 (Single) tax = 3,907
- 32 = 153 (exemption credit; line 11 = 1 × $153; AGI 86,500 ≤ 252,203 so not limited)
- 33 = 3,907 − 153 = 3,754
- 35 = 3,754 + 0 (line 34 blank per scenario) = 3,754
- 48 = 3,754 − 0 (line 47 credits = none) = 3,754
- 62 = 0 (income far below $1,000,000)
- 64 = 3,754 + 0 (line 61 AMT none) + 0 (62) + 0 (63, per scenario) = 3,754

Rounding choices: all Form 540 amounts are whole dollars; Schedule CA entries are whole;
line 31 from the Tax Table is already a whole-dollar table figure (no rounding needed).

## Scenario C2 — 2024, Married/RDP filing jointly, two dependents

- HSA: Schedule CA line 1h: "Employer health savings account (HSA) contribution – Enter the
  amount of any employer HSA contribution from federal Form W-2, Wage and Tax Statement,
  box 12, code W on line 1h, column C." (2024 booklet, Schedule CA instructions, p.58) →
  $4,000 column C. This is what reconciles box 1 ($140,000, column A) to W-2 box 16 CA
  wages of $144,000 (Form 540 line 12 = 144,000, per W-2).
- State tax refund: Schedule CA Section B, line 1: "California does not tax the state income
  tax refund. Enter in column B the amount of state tax refund entered in column A." (2024
  booklet, Schedule CA instructions, Page 58–59) → $900 column B.
- US savings bond interest: Schedule CA line 2 column B: "Enter in column B the interest you
  received from: • U.S. savings bonds (except for interest from series EE U.S. savings bonds
  issued after 1989 that qualified for the Education Savings Bond Program exclusion)." →
  $2,000 column B (ordinary savings bonds, no exclusion stated).
- Standard deduction 2024 MFJ: Form 540 line 18: "Married/RDP filing jointly, Head of
  household, or Qualifying surviving spouse/RDP $11,080".
- Exemption amounts: Form 540 2024 line 7 "X $149", line 10 "X $461".

Schedule CA (540) 2024, Part I entries:

| Line | Descrip. | Col A (federal) | Col B (subtr.) | Col C (add.) |
|---|---|---:|---:|---:|
| 1a | W-2 box 1 wages | 140,000 | 0 | 0 |
| 1h | Other earned income (employer HSA, W-2 box 12 code W) | 0 | 0 | 4,000 |
| 2 | Taxable interest (1040 line 2b) | 2,000 | 2,000 (U.S. savings bonds) | 0 |
| Sec B 1 | Taxable refunds/offsets of state income taxes (Sched 1 line 1) | 900 | 900 | 0 |
| 26 | Adjustments | 0 | 0 | 0 |
| 27 | Total | 142,900 | 2,900 | 4,000 |

Form 540 (2024):

- 13 = federal AGI (f1040-2024 line 11: "Subtract line 10 from line 9. This is your adjusted
  gross income") = 140,000 + 900 + 2,000 = 142,900
- 14 = Schedule CA line 27 col B = 2,000 + 900 = 2,900
- 15 = 142,900 − 2,900 = 140,000
- 16 = Schedule CA line 27 col C = 4,000
- 17 = 140,000 + 4,000 = 144,000 (equals W-2 box 16 CA wages, as expected)
- 18 = 11,080 (CA standard deduction MFJ)
- 19 = 144,000 − 11,080 = 132,920
- 31 = over $100,000, so Tax Rate Schedule Y (2024 rate schedules, 80d4cb7e): row "111,732 /
  141,212 … 3,859.04 + 8.00% of the amount over 111,732".
  3,859.04 + 0.08 × (132,920 − 111,732) = 3,859.04 + 0.08 × 13,188 = 3,859.04 + 1,695.04
  = 5,554.08 → rounded to whole dollars per the schedule's Step-4/example convention:
  5,554
- 32 = line 11 = line 7 (2 × $149 = 298) + line 10 (2 × $461 = 922) = 1,220 (AGI 142,900 ≤
  244,857, so not limited; full amount)
- 33 = 5,554 − 1,220 = 4,334
- 35 = 4,334 + 0 (line 34 blank) = 4,334
- 48 = 4,334 − 0 (line 47 = 0) = 4,334
- 62 = 0 (taxable income not more than $1,000,000)
- 64 = 4,334 + 0 (61) + 0 (62) + 0 (63, per scenario) = 4,334

## Uncertainties

- C1: The Schedule CA (2025) instructions direct 529→Roth rollover amounts to line 8z
  column C and, separately, to form FTB 3805P (Additional Taxes on Qualified Plans) for the
  additional tax, which is reported on Form 540 line 63. The scenario stipulates no line 63
  amount, so line 63 is reported as 0; the sources supplied do not by themselves confirm
  that no FTB 3805P additional tax arises from a $5,000 rollover (it would depend on
  plan/earnings data not provided). The California income inclusion of the full $5,000 on
  Schedule CA line 8z column C is unaffected.
- No other gaps: every figure used is directly grounded in a quoted instruction, table row,
  or rate-schedule row above.
