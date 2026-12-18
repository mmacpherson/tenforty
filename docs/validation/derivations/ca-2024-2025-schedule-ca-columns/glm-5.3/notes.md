# CA Individual Income Tax — Blind Derivation Notes (Tax Years 2024 and 2025)

All amounts derived exclusively from the official documents in `/sources` (see `/sources/INDEX.md`).
Form 540 is "Whole dollars only" (Form 540 Side 1, exemptions header: "Whole dollars only").

## 1. Federal AGI (Form 540, line 13)

- 2024 Form 540, line 13 (7729c31d-2024-540.pdf, Side 2, p.2): "Enter federal adjusted gross income from federal Form 1040 or 1040-SR, line 11."
  - Form 1040 (2024), p.1, line 11 (0a7a5435-f1040--2024.pdf): "Subtract line 10 from line 9. This is your adjusted gross income."
- 2025 Form 540, line 13 (3be81dcc-2025-540.pdf, Side 2, p.2): "Enter federal adjusted gross income (AGI) from federal Form 1040 or 1040-SR, line 11b."
  - Form 1040 (2025), p.1, line 11a (3d31c226-f1040--2025.pdf): "Subtract line 10 from line 9. This is your adjusted gross income"; line 11b: "Amount from line 11a (adjusted gross income)."

Per the scenario facts ("Federal AGI is W-2 wages only (no other federal income or adjustments)"), federal AGI = wages for every scenario. No rounding needed (all whole dollars).

## 2. Lines 14–17 (CA adjustments and CA AGI)

- Form 540 line 14 (both years, Side 2, p.2): "California adjustments – subtractions. Enter the amount from Schedule CA (540), Part I, line 27, column B."
- Form 540 line 15 (both years): "Subtract line 14 from line 13. If less than zero, enter the result in parentheses. See instructions."
  - Booklet instructions, Line 15 – Subtotal (44637271-2024-540-booklet.pdf p.13; b48ee24b-2025-540-booklet.pdf p.13): "Subtract the amount on line 14 from the amount on line 13. Enter the result on line 15. If the amount on line 13 is less than zero, combine the amounts on line 13 and line 14 and enter the result in parentheses. For example: '(12,325).'"
- Form 540 line 16 (both years): "California adjustments – additions. Enter the amount from Schedule CA (540), Part I, line 27, column C."
  - Booklet instructions, Line 16 (both booklets, p.13): "Enter on line 16 the amount from Schedule CA (540), Part I, line 27, column C. If a negative amount, see Schedule CA (540), Part I, line 27 instructions."
- Form 540 line 17 (both years): "California adjusted gross income. Combine line 15 and line 16."

### Rule for negative Schedule CA Part I line 27 column totals (applies to A5 and A7)

Schedule CA (540) Instructions, Part I, Line 27 – Total
(44637271-2024-540-booklet.pdf p.65; b48ee24b-2025-540-booklet.pdf p.66; identical text in 3914916d-2024-540-ca-instructions.html and 60ab07e7-2025-540-ca-instructions.html):

> "Line 27 – Total: Subtract line 26 from line 10 in column B and column C. Also, transfer the amount from: Line 27, column B to Form 540, line 14. **If column B is a negative number, transfer the amount as a positive number to Form 540, line 16.** Line 27, column C to Form 540, line 16. **If column C is a negative number, transfer the amount as a positive number to Form 540, line 14.**"

- A5 (2025 HoH, column B = −2,500): line 14 = 0; line 16 = 2,500 (negative column B transferred as a positive number to line 16).
- A7 (2024 Single, column C = −3,000): line 16 = 0; line 14 = 3,000 (negative column C transferred as a positive number to line 14).
- A6 (line 14 = 50,000 > line 13 = 40,000): line 15 = −10,000, entered in parentheses per the form: "If less than zero, enter the result in parentheses." Line 17 = combine (−10,000) + 0 = (10,000). (The form has no "-0-" floor for lines 15/17; only line 19 does.)

## 3. Line 18 – Standard deduction

Form 540 line 18 (both years, Side 2, p.2): "Enter the larger of: Your California itemized deductions from Schedule CA (540), Part II, line 30; OR Your California standard deduction shown below for your filing status."
- 2024 (7729c31d-2024-540.pdf, Side 2): "• Single or Married/RDP filing separately. . . $5,540  • Married/RDP filing jointly, Head of household, or Qualifying surviving spouse/RDP. $11,080"
- 2025 (3be81dcc-2025-540.pdf, Side 2): "• Single or Married/RDP filing separately. . . $5,706  • Married/RDP filing jointly, Head of household, or Qualifying surviving spouse/RDP. $11,412"

All scenarios take the standard deduction (federal standard deduction taken, so there are no itemized deductions; the standard deduction is the larger amount). Line 18 = standard deduction for the filing status.

## 4. Line 19 – Taxable income

Form 540 line 19 (both years): "Subtract line 18 from line 17. This is your taxable income. If less than zero, enter -0-."

## 5. Line 31 – Tax (Tax Table vs. Tax Rate Schedule)

- 2024 Tax Rate Schedules (80d4cb7e-2024-540-tax-rate-schedules.pdf, p.1, booklet p.75) and 2025 (ad70ee34-2025-540-tax-rate-schedules.pdf, p.1, booklet p.75): "Use only if your taxable income on Form 540, line 19 is more than $100,000. If $100,000 or less, use the Tax Table."
- Tax Table (91aba43f-2024-540-taxtable.pdf; 0414ffb0-2025-540-taxtable.pdf), p.1 header: "Read down the column labeled 'If Your Taxable Income Is . . .' to find the range that includes your taxable income from Form 540, line 19 . . ."; columns are "1 or 3 (Single; Married/RDP Filing Separately), 2 or 5 (Married/RDP Filing Jointly; Qualifying Surviving Spouse/RDP), 4 (Head of Household)". The table itself ends: "OVER $100,000 YOU MUST COMPUTE YOUR TAX USING THE TAX RATE SCHEDULES."

Rows used (quoted):
- 2025 Tax Table, PDF p.4: "68,251 – 68,350 → 1 Or 3: 2,848; 2 Or 5: 1,460; 4: 1,471" (A1, Single).
- 2025 Tax Table, PDF p.5: "83,251 – 83,350 → 1 Or 3: 4,186; 2 Or 5: 2,068; 4: 2,371" (A2, Single).
- 2025 Tax Table, PDF p.3: "51,051 – 51,150 → 1 Or 3: 1,601; 2 Or 5: 800; 4: 800" (A5, Head of Household, column "4").
- 2024 Tax Table, PDF p.4: "81,451 – 81,550 → 1 Or 3: 4,122; 2 Or 5: 2,045; 4: 2,343" (A7, Single).
- 2024 Tax Table, PDF p.1, first row: "$1 – $50 → $0" (all statuses) — for A6, taxable income of $0; the rate schedule's first bracket ("$0 – $10,756: $0.00 + 1.00% of the amount over $0", 2024 Schedule X) likewise yields $0.00.

Rate schedule brackets used:
- 2024 Schedule Y – Married/RDP Filing Jointly (80d4cb7e-2024-540-tax-rate-schedules.pdf, p.1/booklet p.75), row: "over $111,732 but not over $141,212 → $3,859.04 + 8.00% of the amount over $111,732" (A3: taxable income 122,920).
- 2025 Schedule X – Single (ad70ee34-2025-540-tax-rate-schedules.pdf, p.1/booklet p.75), row: "over $72,724 but not over $371,479 → $3,201.97 + 9.30% of the amount over $72,724" (A4: taxable income 346,496).

Rounding for the rate schedule (both rate-schedule documents, "How to Figure Tax Using the ... Tax Rate Schedules", Step 4): "They round the amount from Step 3 to two decimals (if necessary) and add it to the tax amount for their income range. After rounding the result, they will enter $4,920 on Form 540, line 31." — i.e., the final tax is rounded to whole dollars.
- A3: 3,859.04 + 8% × (122,920 − 111,732) = 3,859.04 + 895.04 = 4,754.08 → **4,754**.
- A4: 3,201.97 + 9.3% × (346,496 − 72,724) = 3,201.97 + 25,460.80 = 28,662.77 → **28,663**.

## 6. Lines 11 and 32 – Exemption credits

Form 540 Side 1 (p.1):
- 2024: "7 Personal: If you checked box 1, 3, or 4 above, enter 1 in the box. If you checked box 2 or 5, enter 2 in the box. . . 7 X $149"; "10 Total dependent exemptions . . . X $461"; "11 Exemption amount: Add line 7 through line 10. Transfer this amount to line 32."
- 2025: same, with "$153" (lines 7/8/9) and "$475" (line 10).

Form 540 line 32 (Side 2, p.2):
- 2024: "Exemption credits. Enter the amount from line 11. If your federal AGI is more than $244,857, see instructions."
- 2025: "Exemption credits. Enter the amount from line 11. If your federal AGI is more than $252,203, see instructions."

Booklet instructions, Line 32 – Exemption Credits (44637271-2024-540-booklet.pdf p.14; b48ee24b-2025-540-booklet.pdf p.14): "Exemption credits reduce your tax. If your federal AGI on line 13 is more than the amount shown below for your filing status, your credits will be limited." Thresholds:
- 2024: "Single or married/RDP filing separately $244,857; Married/RDP filing jointly or qualifying surviving spouse/RDP $489,719; Head of household $367,291. Yes → Complete the AGI Limitation Worksheet that follows. No → Follow the instructions on Form 540, line 32."
- 2025: "Single or married/RDP filing separately $252,203; Married/RDP filing jointly or qualifying surviving spouse/RDP $504,411; Head of household $378,310."

**AGI Limitation Worksheet** (both booklets, p.14): "Use whole dollars only. a. Enter the amount from Form 540, line 13. b. Enter the amount for your filing status... c. Subtract line b from line a. d. Divide line c by $2,500 ($1,250 if married/RDP filing separately). If the result is not a whole number, round it to the next higher whole number. e. Multiply line d by $6. f. Add the numbers from the boxes on Form 540, lines 7, 8, and 9 (not the dollar amounts). g. Multiply line e by line f. h. Add the total dollar amount from Form 540, lines 7, 8, and 9. i. Subtract line g from line h. If zero or less, enter -0-. j. Enter the number from the box on Form 540, line 10 (not the dollar amount). k. Multiply line e by line j. l. Enter the dollar amount from Form 540, line 10. m. Subtract line k from line l. If zero or less, enter -0-. n. Add line i and line m. Enter the result here and on Form 540, line 32."

**The worksheet does not apply to any scenario:** the highest federal AGI is A4's $252,202 (2025 Single), and the form limits credits only if federal AGI is "more than $252,203" — $252,202 is not more than $252,203, so line 32 = line 11. All other AGIs are far below their status thresholds (2024 MFJ $489,719; 2025 HoH $378,310; 2024 Single $244,857).

Line 11 by scenario: A1/A2/A4 = 1 × $153 = $153; A3 = (2 × $149) + (1 × $461) = $759; A5 = (1 × $153) + (1 × $475) = $628; A6/A7 = 1 × $149 = $149.

## 7. Lines 33, 35, 47, 48

- Line 33 (both years): "Subtract line 32 from line 31. If less than zero, enter -0-." (A6: 0 − 149 < 0 → 0.)
- Line 34 = 0 (no Schedule G-1 / FTB 5870A amounts in any scenario).
- Line 35 (both years): "Add line 33 and line 34."
- Line 47 (both years, Side 3, p.3): "Add line 40 through line 46. These are your total credits" — all zero per scenario facts ("no credits on lines 40-46").
- Line 48 (both years): "Subtract line 47 from line 35. If less than zero, enter -0-."

## 8. Line 61 – AMT (checked against Schedule P (540))

Schedule P (540) (6ee39a55-2024-540-p.pdf; 87b27d16-2025-540-p.pdf), Side 2 (p.2):
- Line 15: "Enter taxable income from Form 540, line 19."
- Line 18: "If your federal adjusted gross income (AGI) is less than the amount for your filing status (listed below), skip this line and go to line 19. If you itemized deductions and your federal AGI is more than the amount for your filing status, see instructions." (No scenario itemizes; all federal AGIs are below these thresholds, so line 18 = 0.)
- Line 21 = AMTI = taxable income (no adjustments/preferences in any scenario).
- Line 22 exemption (2024: "Single or head of household, line 21 not over $337,678 → $90,048; Married/RDP filing jointly or qualifying surviving spouse/RDP, not over $450,238 → $120,065"; 2025: "Single or head of household, not over $347,808 → $92,749; Married/RDP filing jointly or qualifying surviving spouse/RDP, not over $463,745 → $123,667").
- Line 23: "Subtract line 22 from line 21. If zero or less, enter -0-."
- Line 24: "Tentative Minimum Tax. Multiply line 23 by 7.0% (.07)."
- Line 25: "Regular tax before credits from Form 540, line 31."
- Line 26: "Alternative Minimum Tax. Subtract line 25 from line 24. If zero or less, enter -0- here and on Form 540, line 61."

Checks (worst cases): A4 (2025 Single): AMTI 346,496 − 92,749 = 253,747; TMT = 7% × 253,747 = 17,762.29 → 17,762 < 28,663 → line 61 = 0. A3 (2024 MFJ): AMTI 122,920 − 120,065 = 2,855; TMT = 7% × 2,855 = 199.85 → 200 < 4,754 → line 61 = 0. All other scenarios have AMTI below the exemption (TMT = 0) → line 61 = 0 everywhere.

## 9. Line 62 – Mental Health Services Tax (2024) / Behavioral Health Services Tax (2025)

- 2024 booklet, p.16 (44637271-2024-540-booklet.pdf), "Line 62 – Mental Health Services Tax": "If your taxable income is more than $1,000,000, compute the Mental Health Services Tax using whole dollars only: 1. Taxable income from Form 540, line 19. 2. Less: $(1,000,000). 3. Subtotal. 4. Tax rate – 1%: .01. 5. Mental Health Services Tax – Multiply line 3 by line 4. Enter this amount here and on line 62."
- 2025 booklet, p.16 (b48ee24b-2025-540-booklet.pdf), "Line 62 – Behavioral Health Services Tax": identical rule ("If your taxable income is more than $1,000,000, compute the Behavioral Health Services Tax using whole dollars only...").

No scenario has taxable income above $1,000,000 (maximum: A4 at $346,496), so **line 62 = 0 in every scenario**.

## 10. Line 64 – Total tax

Form 540 line 64 (both years, Side 3, p.3): "Add line 48, line 61, line 62, and line 63. This is your total tax." (Line 61, line 62, line 63 = 0 in all scenarios, so line 64 = line 48.)

## 11. Rounding choices (all scenarios)

- All input amounts are whole dollars; Form 540 is "Whole dollars only."
- Lines 31 from the Tax Table are taken as printed (whole dollars).
- Lines 31 from the Tax Rate Schedules are rounded to whole dollars per the rate-schedule Step 4 example: A3 4,754.08 → 4,754; A4 28,662.77 → 28,663 (Step 3 rounded to two decimals first: 25,460.796 → 25,460.80).
- A6: line 15 and line 17 are negative and are shown on the form in parentheses, "(10,000)"; reported here as −10000. Line 19 is floored to -0- (0) per the form.

## 12. Uncertainties

None identified: every line is settled by the form text, the tax table/rate schedule, Schedule CA line 27 transfer instructions, the AGI Limitation Worksheet conditions (inapplicable in all scenarios), Schedule P (no AMT), and the line 62 instructions (no tax). The only edge conditions — A4's federal AGI of $252,202 vs. the "more than $252,203" trigger, and A6's $0 taxable income (below the Tax Table's first row of $1–$50 → $0) — are both resolved by the documents' own words.
