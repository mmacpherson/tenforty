# CA Individual Income Tax — Blind Derivation Notes (Tax Years 2024 & 2025)

All amounts below were derived solely from the official documents in `/sources` (file names per `/sources/INDEX.md`). Form 540 uses "Whole dollars only" (Form 540, Side 1). Tax Table amounts are taken as printed. Tax Rate Schedule results are rounded per the booklet's four-step example (see §3).

## 1. Form 540 line map (both years)

Form 540 2024 (7729c31d-2024-540.pdf) and 2025 (3be81dcc-2025-540.pdf), Side 2:

- Line 13: "Enter federal adjusted gross income from federal Form 1040 or 1040-SR, line 11" (2024) / "Enter federal adjusted gross income (AGI) from federal Form 1040 or 1040-SR, line 11b" (2025).
- Line 14: "California adjustments – subtractions. Enter the amount from Schedule CA (540), Part I, line 27, column B." (Schedule CA (540), Side 4, Part I, line 27.)
- Line 15: "Subtract line 14 from line 13."
- Line 16: "California adjustments – additions. Enter the amount from Schedule CA (540), Part I, line 27, column C."
- Line 17: "California adjusted gross income. Combine line 15 and line 16."
- Line 18: "Enter the larger of: Your California itemized deductions from Schedule CA (540), Part II, line 30; OR Your California standard deduction shown below for your filing status: Single or Married/RDP filing separately **$5,540 (2024) / $5,706 (2025)**; Married/RDP filing jointly, Head of household, or Qualifying surviving spouse/RDP **$11,080 (2024) / $11,412 (2025)**." Schedule CA (540), Side 6, Part II, line 30: "Enter the larger of the amount on line 29 or your standard deduction shown below … Transfer the amount on line 30 to Form 540, line 18."
- Line 19: "Subtract line 18 from line 17. This is your taxable income. If less than zero, enter -0-."

Side 2 (Tax section): line 31 "Tax. Check the box if from: Tax Table / Tax Rate Schedule / FTB 3800 / FTB 3803"; line 32 "Exemption credits. Enter the amount from line 11. If your federal AGI is more than $244,857 [2024] / $252,203 [2025], see instructions."; line 33 "Subtract line 32 from line 31. If less than zero, enter -0-."; line 34 "Tax. See instructions. Check the box if from: Schedule G-1 / FTB 5870A"; line 35 "Add line 33 and line 34."

Side 3: line 47 "Add line 40 through line 46. These are your total credits."; line 48 "Subtract line 47 from line 35. If less than zero, enter -0-."; line 61 "Alternative Minimum Tax. Attach Schedule P (540)."; line 62 "Mental Health Services Tax [2024] / Behavioral Health Services Tax [2025]. See instructions."; line 63 "Other taxes and credit recapture. See instructions."; line 64 "Add line 48, line 61, line 62, and line 63. This is your total tax."

## 2. Exemption credits (Form 540 lines 7–11 → line 32)

Form 540, Side 1 (pre-printed amounts): 2024 — personal/blind/senior $149 each, dependent $461; 2025 — $153 each, dependent $475.

- Line 7: "Personal: If you checked box 1, 3, or 4 above, enter 1 in the box. If you checked box 2 or 5, enter 2 in the box."
- Line 9: "Senior: If you (or your spouse/RDP) are 65 or older, enter 1; if both are 65 or older, enter 2." Booklet (2025 booklet p. 12): "If you were 65 years of age or older by December 31, 2025, you should claim an additional exemption credit on line 9. If you are married/or an RDP, each spouse/RDP 65 years of age or older should claim an additional credit." (2024 booklet: same, "by December 31, 2024".)
- Line 10: "Total dependent exemptions … X $461 [$475]."
- Line 11: "Exemption amount: Add line 7 through line 10. Transfer this amount to line 32."

**AGI Limitation Worksheet (line 32)** — booklet p. 14, "Line 32 – Exemption Credits": "Exemption credits reduce your tax. If your federal AGI on line 13 is more than the amount shown below for your filing status, your credits will be limited." Thresholds: 2024 — Single/MFS $244,857, MFJ/QSS $489,719, HoH $367,291; 2025 — Single/MFS $252,203, MFJ/QSS $504,411, HoH $378,310. "Yes → Complete the AGI Limitation Worksheet that follows. No → Follow the instructions on Form 540, line 32." **No scenario's federal AGI exceeds its threshold, so the AGI Limitation Worksheet does not apply to any scenario; line 32 = line 11 in full.** (The worksheet phases out credits at $6 per $2,500 of AGI over the threshold, per exemption box — not needed here.)

Credit-limitation Boxes A–C (TMT limitation), booklet p. 14: Box C — "Is Form 540, line 17 more than: Single or head of household $337,678 [2024] / $347,808 [2025]; Married/RDP filing jointly or qualifying surviving spouse/RDP $450,238 [2024] / $463,745 [2025] … No → Your credits are not limited." All scenarios answer "No" (max line 17 = 150,000).

## 3. Line 31 tax: Tax Table vs. Tax Rate Schedules

Booklet p. 13, "Line 31 – Tax": "Tax Table – If your taxable income on line 19 is **$100,000 or less**, use the tax table beginning on page 69. Use the correct filing status column in the tax table. Tax Rate Schedules – If your taxable income on line 19 is **over $100,000**, use the tax rate schedule for your filing status on page 75."

Tax Table (2024: 91aba43f-2024-540-taxtable.pdf; 2025: 0414ffb0-2025-540-taxtable.pdf): columns headed "At Least … But Not Over", with tax columns "1 Or 3 (Single; Married/RDP Filing Separately)", "2 Or 5 (Married/RDP Filing Jointly; Qualifying Surviving Spouse/RDP)", "4 (Head of Household)". The final row is "At Least 99,951 – But Not Over 100,000" (Single $5,840 / MFJ $3,154 / HoH $3,871 in 2024; Single $5,736 / MFJ $3,068 / HoH $3,708 in 2025), followed by: "OVER $100,000 YOU MUST COMPUTE YOUR TAX USING THE TAX RATE SCHEDULES." So a taxable income of exactly $100,000 uses the table row 99,951–100,000; $100,001 uses the rate schedule.

Tax Rate Schedules (2024: 80d4cb7e-2024-540-tax-rate-schedules.pdf; 2025: ad70ee34-2025-540-tax-rate-schedules.pdf): "Use only if your taxable income on Form 540, line 19 is more than $100,000. If $100,000 or less, use the Tax Table."

Method/rounding (booklet "How to Figure Tax Using the … Tax Rate Schedules", 4-step example): subtract the bracket's starting amount from taxable income, multiply by the rate, "round the amount from Step 3 to two decimals (if necessary) and add it to the tax amount for your income range. After rounding the result" enter it on line 31 (example: $3,974.82 + $793.28 = $4,768.10 → "$4,768").

Rows and brackets used:
- 2025 Tax Table, p. 4: "72,851 – 72,950 → Single 3,218" (Q1); p. 4: "72,951 – 73,050 → Single 3,228 / MFJ 1,648 / HoH 1,753". 2024 Tax Table, p. 4: "72,951 – 73,050 → Single 3,331" (Q2).
- 2025 Tax Table, p. 5: "84,251 – 84,350 → Single 4,279" (I3); p. 3: "54,951 – 55,050 → Single 1,835 / MFJ 928 / HoH 928" (I4, HoH column); p. 5: "99,951 – 100,000 → Single 5,736 / MFJ 3,068 / HoH 3,708" (B1, MFJ column). 2024 Tax Table, p. 5: "99,951 – 100,000 → Single 5,840" (B3).
- 2024 Schedule Y (MFJ), over $80,490 but not over $111,732: "$1,984.52 + 6.00% of the amount over $80,490" (I1). 2025 Schedule Y, over $82,904 but not over $115,084: "$2,044.02 + 6.00% of the amount over $82,904" (I2, B2).
- 2024 Schedule X (Single), over $70,606 but not over $360,659: "$3,108.72 + 9.30% of the amount over $70,606" (B4).

## 4. Line 61 AMT — Schedule P (540) check

Schedule P (540) (2024: 6ee39a55-2024-540-p.pdf; 2025: 87b27d16-2025-540-p.pdf), Part I: line 1 "If you itemized deductions, go to line 2. If you did not itemize deductions, enter your standard deduction from Form 540, line 18, and go to line 6"; line 15 "Enter taxable income from Form 540, line 19"; Part II, line 22 exemption (if line 21 "not over"): 2024 — Single/HoH $90,048, MFJ/QSS $120,065, MFS $60,029; 2025 — Single/HoH $92,749, MFJ/QSS $123,667, MFS $61,830. Line 24: "Tentative Minimum Tax. Multiply line 23 by 7.0% (.07)." Line 26: "Subtract line 25 from line 24. If zero or less, enter -0- here and on Form 540, line 61."

Per-scenario check (line 61 = 0 in every case):
- Standard-deduction filers: AMTI = line 19 + line 18 add-back. Q1: 72,881 + 5,706 = 78,587 ≤ 92,749 → TMT = 0. Q2: 73,047 + 5,540 = 78,587 ≤ 90,048 → TMT = 0. I3: 84,294 + 5,706 = 90,000 ≤ 92,749 → TMT = 0. B1: 100,000 + 11,412 = 111,412 ≤ 123,667 → TMT = 0. B2: 111,413 ≤ 123,667 → TMT = 0. B3: 100,000 + 5,540 = 105,540 > 90,048 → TMT = 0.07 × 15,492 = $1,084.44 < regular tax $5,840 → AMT 0. B4: 105,541 → TMT = 0.07 × 15,493 = $1,084.51 < $5,842 → AMT 0.
- Itemizers (I1, I2, I4): AMTI = line 19 + itemized add-backs (Schedule P lines 2–6: medical above 2½% AGI, personal/real property taxes, certain home-mortgage interest, miscellaneous). The itemized composition is not specified, but the add-backs are bounded by total CA itemized deductions: I1 AMTI ≤ 110,000 + 40,000 = 150,000 → TMT ≤ 0.07 × (150,000 − 120,065) = $2,095.45 < $3,755; I2 TMT ≤ 0.07 × (150,000 − 123,667) = $1,843.31 < $3,670; I4 AMTI ≤ 55,000 + 15,000 = 70,000 ≤ 92,749 → TMT = 0. In every composition, TMT < regular tax, so line 61 = 0.

Also booklet p. 16, "Line 61 – Alternative Minimum Tax (AMT)": "If you claim certain types of deductions, exclusions, and credits, you may owe AMT if your total income is more than: $123,667 married/RDP filing jointly … $92,749 single or head of household" (2025; 2024: $120,065 / $90,048).

## 5. Line 62: Mental Health (2024) / Behavioral Health (2025) Services Tax

Booklet p. 16, Line 62: "If your taxable income is more than $1,000,000, compute the [Mental Health / Behavioral Health] Services Tax using whole dollars only: 1. Taxable income from Form 540, line 19 … 2. Less $(1,000,000) … 4. Tax rate – 1%." No scenario has taxable income over $1,000,000 → line 62 = 0 for all.

## 6. Line 34, lines 40–47, line 63

- Line 34 (booklet p. 13): Schedule G-1 applies only "If you received a qualified lump-sum distribution in [2024/2025] and you were born before January 2, [1935/1936]"; FTB 5870A applies to accumulation distributions from certain trusts. Neither applies in any scenario → line 34 = 0, so line 35 = line 33.
- Lines 40–46 (special credits) are $0 by the common facts → line 47 = 0, line 48 = line 35.
- Line 63 (other taxes/credit recapture): $0 by the common facts.

## 7. Federal AGI

- 2024 Form 1040 (0a7a5435-f1040--2024.pdf), p. 1: line 1a "Total amount from Form(s) W-2, box 1"; line 8 "Additional income from Schedule 1, line 10"; line 9 "Add lines 1z, 2b, 3b, 4b, 5b, 6b, 7, and 8. This is your total income"; line 10 "Adjustments to income from Schedule 1, line 26"; line 11 "Subtract line 10 from line 9. This is your adjusted gross income."
- 2025 Form 1040 (3d31c226-f1040--2025.pdf), p. 1: line 11a "Subtract line 10 from line 9. This is your adjusted gross income"; p. 2: line 11b "Amount from line 11a (adjusted gross income)"; line 13a "Qualified business income deduction from Form 8995 or Form 8995-A" (taken after AGI — it does not affect AGI).
- Schedule 1 (2fe9bc20-f1040s1--2024.pdf / 8dafec71-f1040s1--2025.pdf): p. 1 line 3 "Business income or (loss). Attach Schedule C"; line 10 → Form 1040 line 8; p. 2 line 15 "Deductible part of self-employment tax. Attach Schedule SE"; line 26 → Form 1040 line 10.
- Schedule SE (ac8ba97e-f1040sse--2024.pdf / 05bc2b3e-f1040sse--2025.pdf), p. 1, Part I: line 2 net profit from Schedule C line 31; line 4a "multiply line 3 by 92.35% (0.9235)"; line 7 SS base $168,600 (2024) / $176,100 (2025); line 10 "Multiply the smaller of line 6 or line 9 by 12.4% (0.124)"; line 11 "Multiply line 6 by 2.9% (0.029)"; line 13 "Deduction for one-half of self-employment tax. Multiply line 12 by 50% (0.50)."

**Q1/Q2 (self-employed) arithmetic**: SE line 4a = 20,000 × 0.9235 = 18,470; line 9 = 168,600 (2024) / 176,100 (2025) − 60,000 wages; line 10 = 18,470 × 0.124 = 2,290.28; line 11 = 18,470 × 0.029 = 535.63; line 12 = 2,825.91 (→ $2,826 in whole dollars); line 13 = ½ = 1,412.955 → **1,413** (whole dollars; 0.955 above the dollar, so unambiguous). AGI = 60,000 + 20,000 − 1,413 = **78,587** both years.

**QBI note (Q1/Q2)**: The federal qualified business income deduction is taken on 1040 line 13a, *after* AGI, so it cannot affect federal AGI. Schedule CA (540), Part I (Sides 1–4) has no line for the QBI deduction, and the Schedule CA instructions (3914916d-2024 / 60ab07e7-2025) contain no reference to "qualified business income" or "section 199A" — so it also never enters the CA AGI computation. The scenario's QBI descriptors (non-SSTB, no W-2 wages, no UBIA) therefore change no requested line. Combined with the common fact "no California adjustments except as stated," Schedule CA (540) Part I, line 27 columns B and C are $0, so 540 lines 14 and 16 are 0.

**All other scenarios**: wages are the only income, so federal AGI = wages (itemized/standard deductions and the QBI deduction are all below-AGI items). MFJ wages are the combined spouses' wages.

## 8. Rounding choices (stated per the task)

- All Form 540 lines: whole dollars ("Whole dollars only," Form 540 Side 1). Tax Table: amounts as printed. Tax Rate Schedule: per booklet Steps 1–4, the product is rounded to two decimals, summed with the bracket's base tax, and the result is rounded to a whole dollar (e.g., 4,768.10 → 4,768).
- Federal: SE tax computed to cents (2,825.91; $2,826 whole-dollar); one-half deduction 1,412.955 → 1,413 (nearest whole dollar; also exactly ½ of the whole-dollar 2,826). All other inputs are already whole dollars.

## 9. Scenario results summary

| Case | Yr | Fed AGI | 13 | 14 | 16 | 17 | 18 | 19 | 31 (source) | 32 | 33 | 35 | 48 | 62 | 64 |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| Q1 | 2025 | 78,587 | 78,587 | 0 | 0 | 78,587 | 5,706 | 72,881 | 3,218 (Table, row 72,851–72,950, Single) | 153 | 3,065 | 3,065 | 3,065 | 0 | 3,065 |
| Q2 | 2024 | 78,587 | 78,587 | 0 | 0 | 78,587 | 5,540 | 73,047 | 3,331 (Table, row 72,951–73,050, Single) | 149 | 3,182 | 3,182 | 3,182 | 0 | 3,182 |
| I1 | 2024 | 150,000 | 150,000 | 0 | 0 | 150,000 | 40,000 | 110,000 | 3,755 (Sch. Y) | 1,220 | 2,535 | 2,535 | 2,535 | 0 | 2,535 |
| I2 | 2025 | 150,000 | 150,000 | 0 | 0 | 150,000 | 40,000 | 110,000 | 3,670 (Sch. Y) | 1,256 | 2,414 | 2,414 | 2,414 | 0 | 2,414 |
| I3 | 2025 | 90,000 | 90,000 | 0 | 0 | 90,000 | 5,706 | 84,294 | 4,279 (Table, row 84,251–84,350, Single) | 153 | 4,126 | 4,126 | 4,126 | 0 | 4,126 |
| I4 | 2025 | 70,000 | 70,000 | 0 | 0 | 70,000 | 15,000 | 55,000 | 928 (Table, row 54,951–55,050, HoH) | 628 | 300 | 300 | 300 | 0 | 300 |
| B1 | 2025 | 111,412 | 111,412 | 0 | 0 | 111,412 | 11,412 | 100,000 | 3,068 (Table, row 99,951–100,000, MFJ) | 1,087 | 1,981 | 1,981 | 1,981 | 0 | 1,981 |
| B2 | 2025 | 111,413 | 111,413 | 0 | 0 | 111,413 | 11,412 | 100,001 | 3,070 (Sch. Y) | 1,087 | 1,983 | 1,983 | 1,983 | 0 | 1,983 |
| B3 | 2024 | 105,540 | 105,540 | 0 | 0 | 105,540 | 5,540 | 100,000 | 5,840 (Table, row 99,951–100,000, Single) | 298 | 5,542 | 5,542 | 5,542 | 0 | 5,542 |
| B4 | 2024 | 105,541 | 105,541 | 0 | 0 | 105,541 | 5,540 | 100,001 | 5,842 (Sch. X) | 298 | 5,544 | 5,544 | 5,544 | 0 | 5,544 |

Line 34 = 0, line 47 = 0, line 61 = 0, line 63 = 0 in every case (see §§4–6); hence line 64 = line 48 = line 35 = line 33 throughout.

The B1/B2 and B3/B4 pairs straddle the $100,000 boundary: taxable income of exactly $100,000 uses the Tax Table's final row ("$100,000 or less … use the tax table"), while $100,001 uses the Tax Rate Schedule ("over $100,000"). Note the resulting jump: B1 pays tax of $3,068 vs. B2's $3,070 (line 31) even though B2's AGI is $1 higher, and B3 $5,840 vs. B4 $5,842 (the rate-schedule values at $100,000/$100,001 are $5,842.36/$5,842.46 → $5,842 rounded, which is $2 above the table's $5,840 at $100,000).
