# Blind derivation notes — CA individual income tax, 2024 and 2025

Sources are only the official documents in `/sources` (see `/sources/INDEX.md` for URL and SHA-256 of each). Short names used below:

- **540-2024** = `7729c31d-2024-540.pdf`; **540-2025** = `3be81dcc-2025-540.pdf`
- **SCHCA-2024** = `e6efd18c-2024-540-ca.pdf`; **SCHCA-2025** = `0927485b-2025-540-ca.pdf`
- **CAI-2024** = `3914916d-2024-540-ca-instructions.html`; **CAI-2025** = `60ab07e7-2025-540-ca-instructions.html`
- **BK-2024** = `44637271-2024-540-booklet.pdf`; **BK-2025** = `b48ee24b-2025-540-booklet.pdf`
- **TT-2024** = `91aba43f-2024-540-taxtable.pdf`; **TT-2025** = `0414ffb0-2025-540-taxtable.pdf`
- **RS-2025** = `ad70ee34-2025-540-tax-rate-schedules.pdf` (no 2025 rate-schedule use in 2024)
- **F1040-2024** = `0a7a5435-f1040--2024.pdf`; **F1040-2025** = `3d31c226-f1040--2025.pdf`

## 1. Federal AGI (Form 540 line 13; 2025 uses 1040 line 11b)

Form 540 (2024), line 13: *"Enter federal adjusted gross income from federal Form 1040 or 1040-SR, line 11."* Form 540 booklet 2025, line 13: *"Line 13 – Federal Adjusted Gross Income (AGI) from federal Form 1040 or Form 1040-SR, line 11b."*

Carry-in from federal return per scenario facts (all above-the-line amounts zero; standard deduction federally):

- F1 (2024): 60,000 wages + 3,000 unemployment compensation (Fed Sch 1 line 7) = **63,000**
- F2 (2025): 120,000 wages + 1,200 CA income tax refund (Fed Sch 1 line 1) + 800 raffle prize (Fed Sch 1 line 8z) = **122,000**
- F3 (2024): 70,000 wages + 1,500 federally taxable interest (Oregon GO bonds; Form 1040 line 2b) = **71,500**. The 500 State of California bond interest is federally exempt (within the 2,000 on 1040 line 2a) and outside AGI.
- F4 (2025): 55,000 wages (employer HSA contribution 3,000, W-2 box 12 code W, excluded from box 1) = **55,000**
- F5 (2024): 50,000 wages + 2,000 unemployment compensation = **52,000** (1,000 LA County bond tax-exempt interest is on 1040 line 2a only)

## 2. Schedule CA (540), Part I — column B and column C adjustments

General carry rule (CAI-2024): *"Enter in Section A, line 1a through line 7, and Section B, line 1 through line 9a the same amounts entered on your federal Form 1040 ... and federal Schedule 1 (Form 1040) ... line 1 through line 9."* Line 27: *"Subtract line 26 from line 10. This amount should match the amount entered on federal Form 1040 or 1040-SR, line 11."*

**Unemployment compensation (Section B, line 7, column B).** CAI-2024: *"California excludes unemployment compensation from taxable income. Enter on line 7, column B the amount of unemployment compensation shown in column A."* → F1: column B 3,000; F5: column B 2,000.

**State income tax refund (Section B, line 1, column B).** CAI-2024: *"California does not tax the state income tax refund. Enter in column B the amount of state tax refund entered in column A."* → F2: column B 1,200.

**Bond interest (Section A, line 2).** CAI-2024 line 2 column B covers only *"U.S. savings bonds ... U.S. Treasury bills, notes, and bonds. Any other bonds or obligations of the United States and its territories..."* Column C covers *"the interest you identified as tax-exempt interest on your federal Form 1040 or 1040-SR, line 2a, and which you received from: ... Non-California state bonds. Non-California municipal bonds issued by a county, city, town, or other local government unit. Obligations of the District of Columbia..."*.

- F3: Oregon GO bond interest 1,500 is federally taxable (1040 line 2b), so it already sits in column A (1,500) and CA taxes it — no B/C entry. The 500 State of California bond interest is federally exempt and California-source, so it is in neither column. Line 27 col B = 0, col C = 0.
- F5: LA County bond interest 1,000 is federally exempt (not in column A) and California municipal interest is not on the column C addition list → no entry.
- Interest taxed by CA: no alternates identified.

**Employer HSA contribution (Section A, line 1h, column C).** CAI-2025/CAI-2024: *"Employer health savings account (HSA) contribution – Enter the amount of any employer HSA contribution from federal Form W-2, Wage and Tax Statement, box 12, code W on line 1h, column C."* Corroborating: *"California law does not recognize HSAs"*, and Sch C line 13: *"California law does not conform. Enter the amount from line 13, column A, on line 13, column B."* → F4: line 1h column C = 3,000. Consistency check: W-2 box 16 CA wages 58,000 = 55,000 + 3,000 (Form 540 line 12: *"This amount appears on federal Form W-2, box 16"*).

**All other income:** no California/federal differences in CAI-2024/2025 for wages (line 1a, absent military/tribal/treaty items), raffle prizes (line 8z: no listed exclusion for a private raffle prize).

Totals (Subtract line 26 from line 10):

| Case | Line 27 col B (subtractions) | Line 27 col C (additions) |
|---|---:|---:|
| F1 | 60,000 | 0 |
| F2 | 1,200 | 0 |
| F3 | 0 | 0 |
| F4 | 0 | 3,000 |
| F5 | 2,000 | 0 |

Form 540 lines 14 (col B) and 16 (col C) transfer these amounts. Line 15 = line 13 − line 14; line 17 = line 15 + line 16 (*"California adjusted gross income. Combine line 15 and line 16"*).

## 3. Standard deduction (Form 540 line 18–19)

*"Enter the larger of: Your California itemized deductions from Schedule CA (540), Part II, line 30; OR Your California standard deduction shown below for your filing status: Single or Married/RDP filing separately $5,540; Married/RDP filing jointly, Head of household, or Qualifying surviving spouse/RDP $11,080" (540-2024). 2025 amounts (BK-2025 California Standard Deduction Chart for Most People): Single/MFS **$5,706**; MFJ/HoH/QSS **$11,412**. Line 19: *"Subtract line 18 from line 17. This is your taxable income."*

## 4. Tax on line 31 — which table/schedule

BK-2025: *"Tax Table – If your taxable income on line 19 is $100,000 or less, use the tax table... Tax Rate Schedules – If your taxable income on line 19 is over $100,000, use the tax rate schedule for your filing status."* (Same rule in 2024 booklet.)

Tax table usage instruction (TT-2024/TT-2025): *"Read down the column labeled 'If Your Taxable Income Is...' to find the range that includes your taxable income from Form 540, line 19 ... Read across the columns labeled 'The Tax For Filing Status' until you find the tax that applies for your taxable income and filing status."* Filing-status columns: 1 or 3 / 2 or 5 / 4.

Rows used:

- F1: TT-2024 row "At least 54,451 But Not Over 54,550 → 1,848 (1 Or 3)"
- F3: TT-2024 row "65,951 66,050 → 2,740 (1 Or 3)"
- F5: TT-2024 row "44,451 44,550 → 1,248 (1 Or 3)"
- F4: TT-2025 row "46,551 46,650 → 710 (status 4)"
- F2: RS-2025 Schedule Y (MFJ/QSS), row "over $82,904 but not over $115,084: 2,044.02 + 6.00% of the amount over 82,904": 2,044.02 + 0.06 × (109,200 − 82,904) = 3,621.78.

Rounding: RS-2025 worked example: *"They round the amount from Step 3 to two decimals (if necessary) and add it to the tax amount for their income range ... they will enter $4,768 on Form 540, line 31"* for $4,768.10; Form 540 amount column is marked *"Whole dollars only."* Choice: round 3,621.78 to the nearest whole dollar → **3,622** on line 31. All other amounts are already whole dollars; Schedule CA amounts are entered as whole-positive numbers ("Enter all amounts as positive numbers unless instructed otherwise").

## 5. Exemption credits (lines 7–11, 32)

Per exemption dollar amounts (540-2024): line 7/8/9 each *"X $149"*, line 10 dependents *"X $461"*. (540-2025): line 7/8/9 *"X $153"*, line 10 dependents *"X $475."* Filing-status boxes: box 1 Single, box 2 MFJ, box 3 MFS, box 4 HoH, box 5 QSS. Line 7 instruction: *"If you checked box 1, 3, or 4 above, enter 1 in the box. If you checked box 2 or 5, enter 2 in the box."* So F2 (MFJ) gets 2 × $153 = 306; F4 (HoH) 1 × $153 plus 1 dependent × $475 = 628; F1/F3/F5: 149 each. Line 11: *"Add line 7 through line 10. Transfer this amount to line 32."*

Line 32 (540-2024): *"Exemption credits. Enter the amount from line 11. If your federal AGI is more than $244,857, see instructions."* BK-2024 worksheet thresholds: *"Single or married/RDP filing separately ... $244,857; Married/RDP filing jointly or qualifying surviving spouse/RDP ... $489,719; Head of household ... $367,291"* — applicable only if federal AGI exceeds the applicable amount. 2025 form line 32 threshold: **$252,203** (single/MFS column shown on the form).

Result: no case exceeds its threshold → line 32 = line 11 amount, no AGI Limitation Worksheet.

## 6. Lines 33, 35, 47/48, 61, 62, 63, 64

- Line 33 = line 31 − line 32 (*"Subtract line 32 from line 31. If less than zero, enter -0-"*). Line 34 = 0 (no G-1 / FTB 5870A amounts).
- Line 35 = *"Add line 33 and line 34."*
- Line 47 = *"Add line 40 through line 46. These are your total credits"* = 0 (scenario: no credits on lines 40–46). Line 48 = *"Subtract line 47 from line 35. If less than zero, enter -0-"*.
- Line 61 AMT = 0 (no Schedule P); line 62 = 0: *"If your taxable income is more than $1,000,000, compute the [Mental/Behavioral] Health Services Tax"* (BK-2024; renamed Behavioral Health Services Tax for 2025) — all taxable incomes far below 1,000,000; line 63 = 0 (no other taxes/recapture). Line 64 = *"Add line 48, line 61, line 62, and line 63. This is your total tax."*

## 7. Summary of results

| Case | Fed AGI | CA AGI (17) | TI (19) | Tax (31) | Exempt (32) | Total tax (64) |
|---|---:|---:|---:|---:|---:|---:|
| F1 2024, Single | 63,000 | 60,000 | 54,460 | 1,848 (Tax Table) | 149 | 1,699 |
| F2 2025, MFJ | 122,000 | 120,800 | 109,200 | 3,622 (Rate Sch Y) | 306 | 3,316 |
| F3 2024, Single | 71,500 | 71,500 | 65,960 | 2,740 (Tax Table) | 149 | 2,591 |
| F4 2025, HoH+dep | 55,000 | 58,000 | 46,588 | 710 (Tax Table) | 628 | 82 |
| F5 2024, MFS | 52,000 | 50,000 | 44,460 | 1,248 (Tax Table) | 149 | 1,099 |

No gaps requiring assumptions beyond quoted instructions; no uncertainties.
