# California individual income tax - tax years 2024 and 2025

All amounts below are whole dollars unless a rate-schedule computation is being shown. The sources are the official forms, instructions, tax table, and rate schedules in `/sources`.

## Common rules used

### Federal AGI

- 2025 Form 1040, page 1, lines 8, 9, 11a, and 11b (`3d31c226-f1040--2025.pdf`):
  - line 9: "Add lines 1z, 2b, 3b, 4b, 5b, 6b, 7a, and 8. This is your total income."
  - line 11a: "Subtract line 10 from line 9. This is your adjusted gross income."
  - line 11b: "Amount from line 11a (adjusted gross income)."
- 2024 Form 1040, page 1, lines 8 through 11 (`0a7a5435-f1040--2024.pdf`):
  - line 9: "Add lines 1z, 2b, 3b, 4b, 5b, 6b, 7, and 8. This is your total income."
  - line 11: "Subtract line 10 from line 9. This is your adjusted gross income."

### California Schedule CA (540), Part I, line 27

2025 Schedule CA (540), page 4, line 27 (`0927485b-2025-540-ca.pdf`):

> "27 Total. Subtract line 26 from line 10 in columns A, B, and C."

2024 Schedule CA (540), page 4, line 27 (`e6efd18c-2024-540-ca.pdf`) uses the same wording.

The column B total is the total of the Part I subtractions and the column C total is the total of the Part I additions. These totals are carried to Form 540 lines 14 and 16, respectively:

- 2025 Form 540, page 1, line 14 (`3be81dcc-2025-540.pdf`): "California adjustments - subtractions. Enter the amount from Schedule CA (540), Part I, line 27, column B."
- 2025 Form 540, page 1, line 16: "California adjustments - additions. Enter the amount from Schedule CA (540), Part I, line 27, column C."
- 2024 Form 540, page 1, lines 14 and 16 (`7729c31d-2024-540.pdf`) use the same wording.

### Form 540 taxable income and standard deduction

- 2025 Form 540, page 1: line 13 is federal AGI; line 15 is line 13 minus line 14; line 17 is "Combine line 15 and line 16"; line 18 is the larger of California itemized deductions or the California standard deduction; line 19 is "Subtract line 18 from line 17. This is your taxable income."
- 2025 standard deduction, Form 540 page 1 line 18: Single or Married/RDP filing separately `$5,706`; Married/RDP filing jointly, Head of household, or Qualifying surviving spouse/RDP `$11,412`.
- 2024 standard deduction, Form 540 page 1 line 18: Single or Married/RDP filing separately `$5,540`; Married/RDP filing jointly, Head of household, or Qualifying surviving spouse/RDP `$11,080`.
- Because the facts say the standard deduction is used on the California return, line 18 is the standard deduction in both cases.

### Form 540 tax, exemption credits, and total tax

- 2025 Form 540 instructions, "Line 31 - Tax" (`2856af24-2025-540-booklet.html`):
  - "Tax Table - If your taxable income on line 19 is $100,000 or less, use the tax table. Use the correct filing status column in the tax table."
  - "Tax Rate Schedules - If your taxable income on line 19 is over $100,000, use the tax rate schedule for your filing status."
- The same two rules appear in the 2024 Form 540 instructions, "Line 31 - Tax" (`9db325be-2024-540-booklet.html`).
- 2025 Form 540 instructions, "Line 32 - Exemption Credits": "Exemption credits reduce your tax. If your federal AGI on line 13 is more than the amount shown below for your filing status, your credits will be limited." The listed limits are `$252,203` for Single or Married/RDP filing separately, `$504,411` for Married/RDP filing jointly or Qualifying surviving spouse/RDP, and `$378,310` for Head of household.
- 2024 Form 540 instructions, "Line 32 - Exemption Credits": the limits are `$244,857` Single/Married-RDP filing separately, `$489,719` Married/RDP filing jointly or Qualifying surviving spouse/RDP, and `$367,291` Head of household.
- The AGI Limitation Worksheet applies only when federal AGI exceeds those thresholds. It does not apply to either scenario.
- 2025 Form 540 page 1: line 7 personal exemption is `$153` per personal exemption; line 10 dependent exemption is `$475` per dependent. Line 11 is the sum of lines 7 through 10 and is transferred to line 32.
- 2024 Form 540 page 1: line 7 personal exemption is `$149`; line 10 dependent exemption is `$461`.
- 2025 Form 540 page 2, lines 33, 35, 48, 62, 64:
  - line 33: "Subtract line 32 from line 31. If less than zero, enter -0-."
  - line 35: "Add line 33 and line 34."
  - line 48: "Subtract line 47 from line 35. If less than zero, enter -0-."
  - line 64: "Add line 48, line 61, line 62, and line 63. This is your total tax."
- 2024 Form 540 page 2 uses the same line relationships for lines 33, 35, 48, 62, and 64.
- 2025 Form 540 instructions, "Line 62 - Behavioral Health Services Tax": "If your taxable income is more than $1,000,000, compute the Behavioral Health Services Tax using whole dollars only"; the rate is `1%`.
- 2024 Form 540 instructions, "Line 62 - Mental Health Services Tax": the same `$1,000,000` threshold and `1%` rate apply.

### Rounding

- The Form 540 and Schedule CA amounts are entered in whole dollars.
- The tax-table amount is already a whole dollar amount.
- For the 2024 rate-schedule computation, the rate schedule's own example says to round the Step 3 multiplication to two decimals and then enter the result on Form 540 line 31 in whole dollars. The example computes `$4,920.48` and enters `$4,920`. C2 therefore computes `$5,554.08` and enters `$5,554`.

## C1 - 2025, Single

### Facts and federal AGI

- W-2 box 1 wages: `80,000`
- Federal taxable interest: `1,500` U.S. Treasury notes
- Federal Schedule 1 line 7 unemployment compensation: `2,000`
- Federal Schedule 1 line 8b California State Lottery winnings: `3,000`
- Federal line 2a tax-exempt interest: `1,000` State of Oregon bonds
- Section 529-to-Roth IRA rollover: `5,000`, excluded from federal income
- No adjustments to income

Federal AGI:

`80,000 + 1,500 + 2,000 + 3,000 = 86,500`

The Oregon bond interest is federal tax-exempt interest on Form 1040 line 2a and is not included in federal AGI. The 529-to-Roth rollover is excluded from federal income.

2025 Form 1040, page 1, line 11a: "Subtract line 10 from line 9. This is your adjusted gross income." Line 11b carries that amount.

### Schedule CA Part I entries

**Column B (subtractions)**

1. **Line 2b - U.S. Treasury note interest: `1,500`.**
   - Rule (`60ab07e7-2025-540-ca-instructions.html`, Part I, Section B, line 2): "Enter in column B the interest you received from: ... U.S. Treasury bills, notes, and bonds."
2. **Line 7 - unemployment compensation: `2,000`.**
   - Rule (same instructions, line 7): "California excludes unemployment compensation from taxable income. Enter on line 7, column B the amount of unemployment compensation shown in column A."
3. **Line 8b - California lottery winnings: `3,000`.**
   - Rule (same instructions, line 8b): "California lottery winnings - California excludes California lottery winnings from taxable income. Enter in column B the amount of California lottery winnings included in the federal amount on line 8b, column A."

Column B total, Schedule CA line 27:

`1,500 + 2,000 + 3,000 = 6,500`

**Column C (additions)**

1. **Line 2a - Oregon bond tax-exempt interest: `1,000`.**
   - Rule (same instructions, line 2): "Enter in column C the interest you identified as tax-exempt interest on your federal Form 1040 or 1040-SR, line 2a, and which you received from: ... Non-California state bonds."
2. **Line 8z - 529-to-Roth IRA rollover: `5,000`.**
   - Rule (same instructions, line 8z): "Rollover distribution from an IRC Section 529 plan to a Roth IRA is includible in California taxable income. For California purposes, enter the rollover distribution amount from an IRC Section 529 plan to a Roth IRA that was excluded from income for federal purposes on line 8z, column C."

Column C total, Schedule CA line 27:

`1,000 + 5,000 = 6,000`

### Form 540 computation

- line 13 = federal AGI = `86,500`
- line 14 = Schedule CA line 27 column B = `6,500`
- line 15 = `86,500 - 6,500 = 80,000`
- line 16 = Schedule CA line 27 column C = `6,000`
- line 17 = `80,000 + 6,000 = 86,000`
- line 18 = 2025 Single standard deduction = `5,706`
- line 19 = `86,000 - 5,706 = 80,294`

Tax on line 31: taxable income `80,294` is `$100,000 or less`, so the 2025 California Tax Table is required. The 2025 Tax Table, page 4 (`0414ffb0-2025-540-taxtable.pdf`), row:

> `80,251 80,350  3,907  1,940  2,191`

under the columns `1 Or 3`, `2 Or 5`, `4`. For Single (column `1 Or 3`), the tax is `3,907`.

Exemption credit:

- line 7 personal: 1 x `$153` = `153`
- line 10 dependents: none = `0`
- line 11 = `153`
- federal AGI `86,500` is not more than the `$252,203` Single limitation, so no AGI Limitation Worksheet and line 32 = `153`

Remaining lines:

- line 33 = `3,907 - 153 = 3,754`
- line 35 = `3,754 + 0` (line 34) = `3,754`
- line 48 = `3,754 - 0` (line 47) = `3,754`
- line 62 = `0` (taxable income `80,294` is not more than `$1,000,000`)
- line 64 = `3,754 + 0` line 61 `+ 0` line 62 `+ 0` line 63 = `3,754`

## C2 - 2024, Married/RDP filing jointly, two dependents

### Facts and federal AGI

- W-2 box 1 federal wages: `140,000`
- Employer HSA contribution through cafeteria plan: `4,000` (W-2 box 12 code W, excluded from box 1)
- W-2 box 16 California wages: `144,000`
- California income tax refund for prior year, taxable federally: `900`
- Interest on U.S. savings bonds, in federal taxable interest: `2,000`
- No adjustments to income

Federal AGI:

`140,000 + 900 + 2,000 = 142,900`

The `4,000` employer HSA contribution is excluded from federal box 1 wages and is not in federal AGI.

2024 Form 1040, page 1, line 11: "Subtract line 10 from line 9. This is your adjusted gross income."

### Schedule CA Part I entries

**Column B (subtractions)**

1. **Line 1 - California income tax refund: `900`.**
   - Rule (`3914916d-2024-540-ca-instructions.html`, Part I, Section B, line 1): "California does not tax the state income tax refund. Enter in column B the amount of state tax refund entered in column A."
2. **Line 2b - U.S. savings bond interest: `2,000`.**
   - Rule (same instructions, line 2): "Enter in column B the interest you received from: U.S. savings bonds (except for interest from series EE U.S. savings bonds issued after 1989 that qualified for the Education Savings Bond Program exclusion)."

Column B total, Schedule CA line 27:

`900 + 2,000 = 2,900`

**Column C (additions)**

1. **Line 1h - employer HSA contribution: `4,000`.**
   - Rule (same instructions, line 1h): "Employer health savings account (HSA) contribution - Enter the amount of any employer HSA contribution from federal Form W-2, Wage and Tax Statement, box 12, code W on line 1h, column C."
   - This also explains why W-2 box 16 California wages are `144,000` while federal box 1 wages are `140,000`.

Column C total, Schedule CA line 27:

`4,000`

### Form 540 computation

- line 13 = federal AGI = `142,900`
- line 14 = Schedule CA line 27 column B = `2,900`
- line 15 = `142,900 - 2,900 = 140,000`
- line 16 = Schedule CA line 27 column C = `4,000`
- line 17 = `140,000 + 4,000 = 144,000`
- line 18 = 2024 Married/RDP filing jointly standard deduction = `11,080`
- line 19 = `144,000 - 11,080 = 132,920`

Tax on line 31: taxable income `132,920` is over `$100,000`, so the 2024 California Tax Rate Schedule is required. Because the filing status is Married/RDP filing jointly, Schedule Y applies. The 2024 rate schedule, page 1 (`80d4cb7e-2024-540-tax-rate-schedules.pdf`), Schedule Y row:

> `111,732  141,212  3,859.04 + 8.00%  111,732`

Computation:

`132,920 - 111,732 = 21,188`

`21,188 x 8.00% = 1,695.04`

`3,859.04 + 1,695.04 = 5,554.08`

Entered on Form 540 line 31 as `5,554` whole dollars, following the rate schedule's example of entering `$4,920` for a computed `$4,920.48`.

Exemption credit:

- line 7 personal: 2 x `$149` = `298`
- line 10 dependents: 2 x `$461` = `922`
- line 11 = `298 + 922 = 1,220`
- federal AGI `142,900` is not more than the `$489,719` Married/RDP filing jointly limitation, so no AGI Limitation Worksheet and line 32 = `1,220`

Remaining lines:

- line 33 = `5,554 - 1,220 = 4,334`
- line 35 = `4,334 + 0` (line 34) = `4,334`
- line 48 = `4,334 - 0` (line 47) = `4,334`
- line 62 = `0` (taxable income `132,920` is not more than `$1,000,000`)
- line 64 = `4,334 + 0` line 61 `+ 0` line 62 `+ 0` line 63 = `4,334`

## Uncertainties and alternate readings

1. **C1 529-to-Roth additional 2.5% tax.** The 2025 Schedule CA General Information says the rollover "is includible in California taxable income and subject to an additional tax of 2½%" (`60ab07e7-2025-540-ca-instructions.html`, "Special Rules for Certain Distributions from Qualified IRC Section 529 Tuition Plans"). The Form 540 line 63 instructions say FTB 3805P additional taxes are reported on line 63 (`2856af24-2025-540-booklet.html`, "Line 63 - Other Taxes and Credit Recapture"). The common facts state there is no line 63 amount, so line 63 is `0` in the submitted computation and line 64 contains only line 48. If the line 63 stipulation were removed, the documents would support an additional 2.5% amount on line 63 based on the `5,000` rollover.
2. **C1 Schedule CA line 2a/2b labeling.** The extracted Schedule CA (540) form shows a line 2b entry space but not a separately printed line 2a space, while the instructions direct the Oregon bond interest to column C as interest identified on federal Form 1040 line 2a. The `1,000` addition is described as line 2a column C; whether the printed form labels the entry 2a or 2b does not affect the line 27 column C total.
