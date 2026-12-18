# California individual income tax — blind derivation notes

Tax years 2024 and 2025. All figures are whole dollars. All citations are to the official files in `/sources` listed in `/sources/INDEX.md`.

## 1. Framework and rounding

- Federal AGI is Form 1040 line 11 for 2024 and line 11b for 2025. 2025 Form 1040 line 11a says: “Subtract line 10 from line 9. This is your adjusted gross income”; line 11b says: “Amount from line 11a (adjusted gross income).” (`3d31c226-f1040--2025.pdf`, p. 1, lines 11a–11b.) The 2024 form line 11 says: “Subtract line 10 from line 9. This is your adjusted gross income.” (`0a7a5435-f1040--2024.pdf`, p. 1, line 11.)
- Federal line 9 adds line 1z, line 2b, line 3b, line 4b, line 5b, line 6b, line 7, and line 8. It does **not** add line 2a tax-exempt interest. 2024 form line 9: “Add lines 1z, 2b, 3b, 4b, 5b, 6b, 7, and 8. This is your total income.” (`0a7a5435-f1040--2024.pdf`, p. 1, line 9.) 2025 form line 9: “Add lines 1z, 2b, 3b, 4b, 5b, 6b, 7a, and 8. This is your total income.” (`3d31c226-f1040--2025.pdf`, p. 1, line 9.) Therefore the tax-exempt interest in F3 and F5 does not increase federal AGI.
- Schedule CA (540) Part I line 27 column B is the total subtractions and column C is the total additions. 2024 instructions: “Subtract line 26 from line 10.” (`3914916d-2024-540-ca-instructions.html`, “Line 27 – Total”.) 2025 instructions: “Subtract line 26 from line 10 in column B and column C.” (`60ab07e7-2025-540-ca-instructions.html`, “Line 27 – Total”.) Column B goes to Form 540 line 14 and column C to Form 540 line 16 (`... line 27, column B to Form 540, line 14`; `... line 27, column C to Form 540, line 16`).
- Form 540 line 13 is federal AGI. Line 14 is Schedule CA line 27 column B; line 15 = line 13 − line 14. Line 16 is Schedule CA line 27 column C; line 17 combines lines 15 and 16. Line 18 is the California standard deduction; line 19 = line 17 − line 18, not below zero. (2024: `7729c31d-2024-540.pdf`, p. 1, lines 13–19; 2025: `3be81dcc-2025-540.pdf`, p. 1, lines 13–19.)
- Line 31 tax: the booklet says “Tax Table – If your taxable income on line 19 is $100,000 or less, use the tax table beginning on page 69” and “Tax Rate Schedules – If your taxable income on line 19 is over $100,000, use the tax rate schedule for your filing status on page 75.” (`44637271-2024-540-booklet.pdf`, p. 13, “Line 31 – Tax”; same text at `b48ee24b-2025-540-booklet.pdf`, p. 13.)
- Line 32 is the exemption credit from line 11 unless federal AGI exceeds the filing-status threshold. Booklet: “If your federal AGI on line 13 is more than the amount shown below for your filing status, your credits will be limited.” (`44637271-2024-540-booklet.pdf`, p. 14, AGI Limitation Worksheet; `b48ee24b-2025-540-booklet.pdf`, p. 14.) No scenario exceeds its threshold, so no AGI Limitation Worksheet computation was needed.
- Line 33: “Subtract line 32 from line 31. If less than zero, enter -0-.” Line 35: “Add line 33 and line 34.” Line 47: “Add line 40 through line 46. These are your total credits.” Line 48: “Subtract line 47 from line 35. If less than zero, enter -0-.” (Form 540 2024 p. 2 and Form 540 2025 p. 2, lines 33, 35, 47, 48.)
- Line 62: the 2024 Mental Health Services Tax / 2025 Behavioral Health Services Tax applies only if taxable income is more than $1,000,000: “If your taxable income is more than $1,000,000, compute the Mental Health Services Tax using whole dollars only.” (`44637271-2024-540-booklet.pdf`, p. 16; 2025 parallel: `b48ee24b-2025-540-booklet.pdf`, p. 16, “Line 62 – Behavioral Health Services Tax”.) No scenario reaches $1,000,000, so line 62 = 0.
- Line 64: “Add line 48, line 61, line 62, and line 63. This is your total tax.” (Form 540 2024 p. 3; Form 540 2025 p. 3.) No AMT (line 61) and no line 63 amounts per the common facts. No credits on lines 40–46, so lines 47 = 0, line 35 = line 33, line 48 = line 35.
- Rounding: the tax tables are already stated in whole dollars. The only computed tax is F2’s rate-schedule tax; I rounded the two-decimal result to the nearest whole dollar, consistent with the schedule’s own example: $4,768.10 is entered as $4,768 (`ad70ee34-2025-540-tax-rate-schedules.pdf`, p. 1, “How to Figure Tax Using the 2025 California Tax Rate Schedules”). All other lines are whole-dollar amounts, so no further rounding was required.

## 2. Exemption amounts

| Item | 2024 | 2025 | Citation |
|---|---:|---:|---|
| Personal exemption, each | $149 | $153 | Form 540 line 7 preprinted amount (`7729c31d-2024-540.pdf` p. 1; `3be81dcc-2025-540.pdf` p. 1) |
| Dependent exemption, each | $461 | $475 | Form 540 line 10 preprinted amount (`7729c31d-2024-540.pdf` p. 1; `3be81dcc-2025-540.pdf` p. 1) |

Form 540 line 11: “Exemption amount: Add line 7 through line 10. Transfer this amount to line 32.” (2024 p. 1; 2025 p. 1.)

- F1: 1 × $149 = $149.
- F2: 2 × $153 = $306.
- F3: 1 × $149 = $149.
- F4: 1 × $153 + 1 × $475 = $628.
- F5: 1 × $149 = $149.

## 3. Standard deduction

Form 540 line 18 uses the larger of California itemized deductions or the California standard deduction. The standard deduction chart says:

- 2024: Single $5,540; Married/RDP filing jointly $11,080; Married/RDP filing separately $5,540; Head of household $11,080; Qualifying surviving spouse/RDP $11,080. (`44637271-2024-540-booklet.pdf`, p. 13, “California Standard Deduction Chart for Most People”; also printed on `7729c31d-2024-540.pdf`, p. 1, line 18.)
- 2025: Single $5,706; Married/RDP filing jointly $11,412; Married/RDP filing separately $5,706; Head of household $11,412; Qualifying surviving spouse/RDP $11,412. (`b48ee24b-2025-540-booklet.pdf`, p. 13; also printed on `3be81dcc-2025-540.pdf`, p. 1, line 18.)

The common facts say everyone uses the standard deduction and no one can be claimed as a dependent, so the dependent standard-deduction worksheet is not used.

## 4. Scenario rules and arithmetic

### F1 — 2024, Single, $60,000 wages, $3,000 unemployment

Federal AGI = $60,000 + $3,000 = **$63,000** (`0a7a5435-f1040--2024.pdf`, p. 1, lines 1a, 8, 9, 11; unemployment is Schedule 1 income carried to Form 1040 line 8).

Schedule CA line 7 column B = **$3,000**. Rule: “California excludes unemployment compensation from taxable income. Enter on line 7, column B the amount of unemployment compensation shown in column A.” (`3914916d-2024-540-ca-instructions.html`, “Line 7 – Unemployment Compensation”.) Column C = **$0**.

- line 13 = 63,000
- line 14 = 3,000
- line 15 = 60,000
- line 16 = 0
- line 17 = 60,000
- line 18 = 5,540
- line 19 = 54,460
- line 31 = 1,848. 2024 Tax Table, p. 3, row “54,451 54,550”, column “1 Or 3” = 1,848. Header: “Filing status: 1 or 3 (Single; Married/RDP Filing Separately).” (`91aba43f-2024-540-taxtable.pdf`, p. 3.)
- line 32 = 149; no AGI limitation (63,000 ≤ 244,857).
- line 33 = 1,848 − 149 = 1,699
- line 35 = 1,699
- line 48 = 1,699
- line 62 = 0
- line 64 = 1,699

### F2 — 2025, Married/RDP filing jointly, $120,000 wages, $1,200 state refund, $800 raffle

Federal AGI = $120,000 + $1,200 + $800 = **$122,000** (`3d31c226-f1040--2025.pdf`, p. 1, lines 1a, 8, 9, 11a, 11b; the refund and prize are Schedule 1 income carried to Form 1040 line 8).

Schedule CA line 1 column B = **$1,200**. Rule: “California does not tax the state income tax refund. Enter in column B the amount of state tax refund entered in column A.” (`60ab07e7-2025-540-ca-instructions.html`, “Line 1 – Taxable Refunds, Credits, or Offsets of State and Local Income Taxes”.)

Schedule CA line 8i raffle = **$0 adjustment**. The form has line 8i “Prizes and awards” (`0927485b-2025-540-ca.pdf`, p. 2) but the instructions give no line 8i adjustment. The only related specific rule is for California lottery winnings: “California excludes California lottery winnings from taxable income... Make no adjustment for lottery winnings from other states. They are taxable by California.” (`60ab07e7-2025-540-ca-instructions.html`, “b. Gambling”.) A raffle prize is not California lottery winnings, so the $800 remains taxable in both systems. See the uncertainty note below.

- line 13 = 122,000
- line 14 = 1,200
- line 15 = 120,800
- line 16 = 0
- line 17 = 120,800
- line 18 = 11,412
- line 19 = 109,388
- line 31 = **3,633**. Because line 19 > $100,000, use the 2025 Schedule Y (Married/RDP Filing Jointly). The row “82,904 115,084” says “$2,044.02 + 6.00%” of the amount over “82,904” (`ad70ee34-2025-540-tax-rate-schedules.pdf`, p. 1). Computation: 109,388 − 82,904 = 26,484; 26,484 × 0.06 = 1,589.04; 2,044.02 + 1,589.04 = 3,633.06; rounded to whole dollars = 3,633.
- line 32 = 306; no AGI limitation (122,000 ≤ 504,411).
- line 33 = 3,633 − 306 = 3,327
- line 35 = 3,327
- line 48 = 3,327
- line 62 = 0
- line 64 = 3,327

### F3 — 2024, Single, $70,000 wages, $2,000 tax-exempt interest ($1,500 Oregon, $500 California)

Federal AGI = **$70,000**. The $2,000 is line 2a tax-exempt interest; line 9 does not include line 2a. (`0a7a5435-f1040--2024.pdf`, p. 1, lines 2a, 2b, 9, 11.)

Schedule CA line 2 column C = **$1,500**. Rule: “Enter in column C the interest you identified as tax-exempt interest on your federal Form 1040 or 1040-SR, line 2a, and which you received from: ... Non-California state bonds. Non-California municipal bonds issued by a county, city, town, or other local government unit.” (`3914916d-2024-540-ca-instructions.html`, “Line 2 – Taxable Interest”.) The $1,500 Oregon general obligation bond interest is therefore an addition. The $500 State of California bond interest is not listed as an addition and is already exempt for California, so it produces no adjustment. Column B = **$0**.

- line 13 = 70,000
- line 14 = 0
- line 15 = 70,000
- line 16 = 1,500
- line 17 = 71,500
- line 18 = 5,540
- line 19 = 65,960
- line 31 = 2,740. 2024 Tax Table, p. 4, row “65,951 66,050”, column “1 Or 3” = 2,740; header “Filing status: 1 or 3 (Single; Married/RDP Filing Separately).” (`91aba43f-2024-540-taxtable.pdf`, p. 4.)
- line 32 = 149; no AGI limitation (70,000 ≤ 244,857).
- line 33 = 2,740 − 149 = 2,591
- line 35 = 2,591
- line 48 = 2,591
- line 62 = 0
- line 64 = 2,591

### F4 — 2025, Head of household, one dependent, $55,000 W-2 box 1, $3,000 employer HSA, W-2 box 16 $58,000

Federal AGI = **$55,000**. The $3,000 employer HSA contribution is excluded from W-2 box 1, so it is not in federal wages. (`3d31c226-f1040--2025.pdf`, p. 1, lines 1a, 9, 11a, 11b.)

Schedule CA line 1h column C = **$3,000**. Rule: “Employer health savings account (HSA) contribution – Enter the amount of any employer HSA contribution from federal Form W-2, Wage and Tax Statement, box 12, code W on line 1h, column C.” (`60ab07e7-2025-540-ca-instructions.html`, “h. Other Earned Income”.) Column B = **$0**.

- line 13 = 55,000
- line 14 = 0
- line 15 = 55,000
- line 16 = 3,000
- line 17 = 58,000
- line 18 = 11,412
- line 19 = 46,588
- line 31 = 710. 2025 Tax Table, p. 3, row “46,551 46,650”, column “4” (Head of Household) = 710. (`0414ffb0-2025-540-taxtable.pdf`, p. 3; header “Filing status: ... 4 (Head of Household)”.)
- line 32 = 1 × 153 + 1 × 475 = 628; no AGI limitation (55,000 ≤ 378,310).
- line 33 = 710 − 628 = 82
- line 35 = 82
- line 48 = 82
- line 62 = 0
- line 64 = 82

### F5 — 2024, Married/RDP filing separately, $50,000 wages, $2,000 unemployment, $1,000 Los Angeles County bond interest

Federal AGI = $50,000 + $2,000 = **$52,000**. The $1,000 is line 2a tax-exempt interest and is not in federal AGI (`0a7a5435-f1040--2024.pdf`, p. 1, lines 1a, 2a, 8, 9, 11).

Schedule CA line 7 column B = **$2,000** under the same unemployment rule quoted for F1. Schedule CA line 2 column C = **$0**: the Los Angeles County bond interest is California municipal bond interest, not “Non-California state bonds” or “Non-California municipal bonds” (`3914916d-2024-540-ca-instructions.html`, “Line 2 – Taxable Interest”). Column B = **$0**.

- line 13 = 52,000
- line 14 = 2,000
- line 15 = 50,000
- line 16 = 0
- line 17 = 50,000
- line 18 = 5,540 (Married/RDP filing separately)
- line 19 = 44,460
- line 31 = 1,248. 2024 Tax Table, p. 3, row “44,451 44,550”, column “1 Or 3” = 1,248; header “Filing status: 1 or 3 (Single; Married/RDP Filing Separately).” (`91aba43f-2024-540-taxtable.pdf`, p. 3.)
- line 32 = 149; no AGI limitation (52,000 ≤ 244,857).
- line 33 = 1,248 − 149 = 1,099
- line 35 = 1,099
- line 48 = 1,099
- line 62 = 0
- line 64 = 1,099

## 5. Unresolved points / supported readings

1. **F2 raffle prize.** The documents do not contain a specific Schedule CA line 8i instruction for raffle prizes. The supported reading used here is no adjustment: the prize is taxable federally and California provides no exclusion except for California lottery winnings, which the instructions separately address on line 8b. If a subtraction were intended for line 8i, F2’s line 27 column B and every California line after line 13 would be lower by $800. No such rule appears in the supplied documents.
2. **Schedule CA line 2 subline.** The printed Schedule CA has a single line 2a field for the federal tax-exempt interest amount and columns A/B/C at line 2b. The line 2 instructions direct the non-California tax-exempt interest to “column C” without naming 2a or 2b. The figures are therefore reported as line 2b, column C in the notes and in the JSON they affect only the line 27 column C total, not any Form 540 line. The line 27 totals and all Form 540 lines are unaffected by this presentation choice.
