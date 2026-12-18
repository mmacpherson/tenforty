# California individual income tax, 2024 and 2025 — derivation notes

All amounts below come only from the documents in `/sources`. Page numbers are the
PDF page numbers; for the HTML booklets I cite the section heading. Line numbers are
the printed form line numbers. Amounts are whole dollars (Form 540 says "Whole dollars
only").

## 1. Starting point: federal AGI

| Form | Where AGI is reported | Quote |
|---|---|---|
| 2024 Form 1040 | p. 1, line 11 | "Subtract line 10 from line 9. This is your adjusted gross income" (`0a7a5435-f1040--2024.pdf`, p. 1) |
| 2025 Form 1040 | p. 1 line 11a and p. 2 line 11b | 11a: "Subtract line 10 from line 9. This is your adjusted gross income"; 11b: "Amount from line 11a (adjusted gross income)" (`3d31c226-f1040--2025.pdf`, pp. 1–2) |

Form 540 takes that figure directly:

- 2024 Form 540, p. 2, line 13: "Enter federal adjusted gross income from federal Form 1040 or 1040-SR, line 11."
- 2025 Form 540, p. 2, line 13: "Enter federal adjusted gross income (AGI) from federal Form 1040 or 1040-SR, line 11b."

Wages enter on Form 1040 line 1a ("Total amount from Form(s) W-2, box 1") and are totaled
on line 1z ("Add lines 1a through 1h"). Schedule C net profit enters Schedule 1 line 3
("Business income or (loss). Attach Schedule C"), is totaled on Schedule 1 line 10
("Combine lines 1 through 7 and 9. This is your additional income. Enter here and on
Form 1040, line 8"), and reaches Form 1040 line 8.

The qualified business income deduction is **below** the AGI line in both years:
2024 Form 1040 line 13 and 2025 Form 1040 line 13a ("Qualified business income deduction
from Form 8995 or Form 8995-A"). Consequently the QBI facts given for Q1/Q2 (non-SSTB,
no W-2 wages paid, no UBIA) cannot change federal AGI. No Schedule CA (540) line in the
provided forms addresses IRC §199A; Schedule CA Part I starts from federal AGI, so no
California adjustment is supported by the documents (see uncertainty 2).

## 2. Form 540 adjustments and California AGI

- Line 14 (subtractions) = Schedule CA (540), Part I, line 27, column B.
- Line 16 (additions) = Schedule CA (540), Part I, line 27, column C.
- Line 17: "California adjusted gross income. Combine line 15 and line 16" (Form 540, p. 2).

The common facts state there are no California adjustments except as stated, so lines 14
and 16 are 0 in every case; line 17 therefore equals line 13.

## 3. Standard deduction vs. itemized deductions (line 18)

Form 540, p. 2, line 18: "Enter the larger of Your California itemized deductions from
Schedule CA (540), Part II, line 30; OR Your California standard deduction shown below for
your filing status: • Single or Married/RDP filing separately .... $X • Married/RDP filing
jointly, Head of household, or Qualifying surviving spouse/RDP .... $Y".

Standard deduction amounts printed on the forms:

| Year | Single / MFS | MFJ / HOH / QSS | Source |
|---|---|---|---|
| 2024 | $5,540 | $11,080 | `7729c31d-2024-540.pdf`, p. 2, line 18 |
| 2025 | $5,706 | $11,412 | `3be81dcc-2025-540.pdf`, p. 2, line 18 |

Schedule CA (540) line 30 independently directs the same larger-of test: "Enter the larger
of the amount on line 29 or your standard deduction shown below" (`0927485b-2025-540-ca.pdf`,
p. 6; `e6efd18c-2024-540-ca.pdf`, p. 6). The amounts printed there match the Form 540
amounts (2024: 5,540 / 11,080; 2025: 5,706 / 11,412).

A federal standard-deduction election does not prevent California itemizing. The Schedule CA
(540) instructions say: "If you did not itemize deductions on your federal tax return but will
itemize deductions on your California tax return, first complete federal Schedule A (Form 1040),
Itemized Deductions. Then check the box at the top of Schedule CA (540), Part II and complete
line 1 through line 30." (`60ab07e7-2025-540-ca-instructions.html`, Part II; same text in the
2024 instructions.)

Line 19: "Subtract line 18 from line 17. This is your taxable income. If less than zero, enter -0-."

## 4. Exemption credits (lines 7–11, 32)

2025 Form 540, p. 1: line 7 "X $153", line 8 "X $153", line 9 "X $153"; p. 2, line 10
"X $475"; line 11: "Exemption amount: Add line 7 through line 10. Transfer this amount to
line 32."

2024 Form 540, p. 1: line 7 "X $149", line 8 "X $149", line 9 "X $149"; p. 2, line 10
"X $461"; line 11 as above.

Line 7 personal exemption: "If you checked box 1, 3, or 4 above, enter 1 in the box. If you
checked box 2 or 5, enter 2 in the box."
Line 9 senior exemption: "If you (or your spouse/RDP) are 65 or older, enter 1; if both are
65 or older, enter 2."

Line 32 = line 11 unless the AGI limitation applies:

- 2025 booklet, "Line 32 – Exemption Credits": the credit is limited if line 13 exceeds
  $252,203 (Single/MFS), $504,411 (MFJ/QSS), or $378,310 (HOH).
- 2024 booklet, "Line 32 – Exemption Credits": $244,857 (Single/MFS), $489,719 (MFJ/QSS),
  or $367,291 (HOH).

The AGI Limitation Worksheet is used only if AGI exceeds the filing-status threshold. Every
scenario here has AGI of at most $150,000, so no worksheet applies and line 32 = line 11.
The forms themselves print only the Single threshold ($244,857 for 2024, $252,203 for 2025)
next to line 32, with "see instructions" for the other statuses; the status-specific figures
are in the booklets quoted above.

## 5. Tax (line 31): Tax Table vs. Tax Rate Schedule

Booklet, "Line 31 – Tax": "Tax Table – If your taxable income on line 19 is $100,000 or less,
use the tax table. Use the correct filing status column in the tax table. Tax Rate Schedules –
If your taxable income on line 19 is over $100,000, use the tax rate schedule for your filing
status."

Tax Table instructions (p. 1 of each table PDF): "Read down the column labeled 'If Your
Taxable Income Is . . .' to find the range that includes your taxable income from Form 540,
line 19" and "Read across the columns labeled 'The Tax For Filing Status' until you find the
tax that applies for your taxable income and filing status." Filing status columns:
"1 or 3 (Single; Married/RDP Filing Separately) 2 or 5 (Married/RDP Filing Jointly;
Qualifying Surviving Spouse/RDP) 4 (Head of Household)". The table's last row is
99,951–100,000, followed by "OVER $100,000 YOU MUST COMPUTE YOUR TAX USING THE TAX
RATE SCHEDULES."

Rate schedules say: "Use only if your taxable income on Form 540, line 19 is more than
$100,000. If $100,000 or less, use the Tax Table." (`ad70ee34-2025-540-tax-rate-schedules.pdf`,
p. 1; `80d4cb7e-2024-540-tax-rate-schedules.pdf`, p. 1).

### Tax Table rows used

| Case | Year | Taxable income (line 19) | Row used | Column | Tax |
|---|---|---|---|---|---|
| Q1 | 2025 | 74,294 | 74,251 – 74,350 | 1 or 3 | 3,349 |
| Q2 | 2024 | 74,460 | 74,451 – 74,550 | 1 or 3 | 3,471 |
| I3 | 2025 | 84,294 | 84,251 – 84,350 | 1 or 3 | 4,279 |
| I4 | 2025 | 55,000 | 54,951 – 55,050 | 4 | 928 |
| B1 | 2025 | 100,000 | 99,951 – 100,000 | 2 or 5 | 3,068 |
| B3 | 2024 | 100,000 | 99,951 – 100,000 | 1 or 3 | 5,840 |

Citations (row text as printed): `0414ffb0-2025-540-taxtable.pdf` p. 4
"74,251 74,350 3,349 1,700 1,831"; p. 5 "84,251 84,350 4,279 2,128 2,441" and
"99,951 100,000 5,736 3,068 3,708"; p. 3 "54,951 55,050 1,835 928 928".
`91aba43f-2024-540-taxtable.pdf` p. 4 "74,451 74,550 3,471 1,745 1,920"; p. 5
"99,951 100,000 5,840 3,154 3,871".

### Tax Rate Schedule rows used

| Case | Year | Taxable income | Schedule / row | Computation | Line 31 |
|---|---|---|---|---|---|
| I1 | 2024 | 110,000 | Y: over 80,490 but not over 111,732 — 1,984.52 + 6.00% of excess over 80,490 | 1,984.52 + .06×29,510 = 1,984.52 + 1,770.60 = 3,755.12 | 3,755 |
| I2 | 2025 | 110,000 | Y: over 82,904 but not over 115,084 — 2,044.02 + 6.00% of excess over 82,904 | 2,044.02 + .06×27,096 = 2,044.02 + 1,625.76 = 3,669.78 | 3,670 |
| B2 | 2025 | 100,001 | Y: over 82,904 but not over 115,084 — 2,044.02 + 6.00% of excess over 82,904 | 2,044.02 + .06×17,097 = 2,044.02 + 1,025.82 = 3,069.84 | 3,070 |
| B4 | 2024 | 100,001 | X: over 70,606 but not over 360,659 — 3,108.72 + 9.30% of excess over 70,606 | 3,108.72 + .093×29,395 = 3,108.72 + 2,733.735 = 5,842.455 | 5,842 |

Sources: `80d4cb7e-2024-540-tax-rate-schedules.pdf`, p. 1 (Schedule X and Y);
`ad70ee34-2025-540-tax-rate-schedules.pdf`, p. 1 (Schedule X and Y).

Rounding: the rate-schedule worksheet says "They round the amount from Step 3 to two
decimals (if necessary) and add it to the tax amount for their income range. After rounding
the result, they will enter $4,768 on Form 540, line 31." (2024 and 2025 booklets; the
printed schedule examples show whole-dollar entry on line 31). B4's Step-3 amount
2,733.735 → 2,733.74, total 5,842.46 → 5,842; direct rounding of 5,842.455 also gives
5,842. All other rate-schedule results round unambiguously (3,755.12→3,755;
3,669.78→3,670; 3,069.84→3,070). Tax Table amounts are already whole dollars.

## 6. Lines 33, 35, 48, 62, 64

- Line 33: "Subtract line 32 from line 31. If less than zero, enter -0-."
- Line 35: "Add line 33 and line 34." (line 34 is blank/0 here)
- Line 48: "Subtract line 47 from line 35. If less than zero, enter -0-." (line 47 = 0; no credits on lines 40–46 per the facts)
- Line 62: 2025 "Behavioral Health Services Tax. See instructions." / 2024 "Mental Health Services Tax. See instructions." Booklet: "If your taxable income is more than $1,000,000, compute the ... tax using whole dollars only". Every line 19 here is $110,000 or less, so line 62 = 0.
- Line 64: "Add line 48, line 61, line 62, and line 63. This is your total tax."

Line 61 is 0 as stated; this is consistent with Schedule P (540) line 26 ("Alternative
Minimum Tax. ... enter here and on Form 540, line 61", `87b27d16-2025-540-p.pdf`, p. 1).
For Q1/Q2 the booklet's Box A note also applies: "If your business gross receipts are less
than $1,000,000 from all trades or businesses, you do not have to report alternative minimum
tax (AMT)" (2025 booklet, Box A).

## 7. Case-by-case arithmetic

### Q1 (2025, Single) and Q2 (2024, Single)
Federal AGI = 60,000 wages + 20,000 Schedule C = 80,000; no adjustments stated.
Line 13 = 80,000; 14 = 0; 16 = 0; 17 = 80,000.
Line 18 = 5,706 (2025) / 5,540 (2024).
Line 19 = 74,294 (2025) / 74,460 (2024).
Line 11 = 153 (2025) / 149 (2024).
Line 31 = 3,349 (2025 table row 74,251–74,350) / 3,471 (2024 table row 74,451–74,550).
Line 32 = 153 / 149 (below the single threshold in each year).
Line 33 = 3,196 / 3,322; 35 = 48 = 64 = 3,196 / 3,322; 62 = 0.

### I1 (2024, MFJ, 2 dependents, CA itemized 40,000)
13 = 150,000; 18 = larger of 40,000 and 11,080 = 40,000; 19 = 110,000.
7 = 2×149 = 298; 10 = 2×461 = 922; 11 = 1,220.
31 = Schedule Y = 3,755 (110,000 > 100,000).
32 = 1,220 (AGI ≤ 489,719); 33 = 2,535; 35 = 48 = 64 = 2,535; 62 = 0.

### I2 (2025, MFJ, 2 dependents, CA itemized 40,000)
13 = 150,000; 18 = larger of 40,000 and 11,412 = 40,000; 19 = 110,000.
7 = 2×153 = 306; 10 = 2×475 = 950; 11 = 1,256.
31 = Schedule Y = 3,670.
32 = 1,256 (AGI ≤ 504,411); 33 = 2,414; 35 = 48 = 64 = 2,414; 62 = 0.

### I3 (2025, Single, CA itemized 3,000, federal standard)
13 = 90,000; 18 = larger of 3,000 and 5,706 = 5,706; 19 = 84,294.
11 = 153. 31 = table row 84,251–84,350 = 4,279. 32 = 153; 33 = 4,126;
35 = 48 = 64 = 4,126; 62 = 0.
(The 3,000 figure is below the standard deduction; see uncertainty 3 — either reading
gives line 18 = 5,706.)

### I4 (2025, HOH, 1 dependent, CA itemized 15,000, federal standard)
13 = 70,000; 18 = larger of 15,000 and 11,412 = 15,000; 19 = 55,000.
7 = 153; 10 = 1×475 = 475; 11 = 628.
31 = table row 54,951–55,050, column 4 = 928. 32 = 628 (AGI ≤ 378,310);
33 = 300; 35 = 48 = 64 = 300; 62 = 0.

### B1 (2025, MFJ, both 65+, 1 dependent, wages 111,412)
13 = 111,412; 18 = 11,412; 19 = 100,000.
7 = 306; 9 = 2×153 = 306; 10 = 475; 11 = 1,087.
31 = table row 99,951–100,000, column 2 or 5 = 3,068 (line 19 is exactly 100,000, so the
Tax Table — not the rate schedule — applies).
32 = 1,087; 33 = 1,981; 35 = 48 = 64 = 1,981; 62 = 0.

### B2 (2025, MFJ, both 65+, 1 dependent, wages 111,413)
13 = 111,413; 18 = 11,412; 19 = 100,001.
11 = 1,087. 31 = Schedule Y = 3,070 (100,001 > 100,000).
32 = 1,087; 33 = 1,983; 35 = 48 = 64 = 1,983; 62 = 0.

### B3 (2024, Single, 65+, wages 105,540)
13 = 105,540; 18 = 5,540; 19 = 100,000.
7 = 149; 9 = 149; 11 = 298.
31 = table row 99,951–100,000, column 1 or 3 = 5,840.
32 = 298; 33 = 5,542; 35 = 48 = 64 = 5,542; 62 = 0.

### B4 (2024, Single, 65+, wages 105,541)
13 = 105,541; 18 = 5,540; 19 = 100,001.
11 = 298. 31 = Schedule X = 5,842 (100,001 > 100,000).
32 = 298; 33 = 5,544; 35 = 48 = 64 = 5,544; 62 = 0.

## 8. Rounding choices stated explicitly

1. Every Form 540 line is entered in whole dollars ("Whole dollars only" above line 7;
   "Use whole dollars only" on the Schedule CA line 30 worksheet).
2. Tax Table amounts are used exactly as printed (whole dollars).
3. Rate-schedule tax is computed to cents, Step 3 rounded to two decimals, then entered on
   line 31 as a whole dollar (Step 4 of the rate-schedule instructions). Specific instances:
   3,755.12→3,755; 3,669.78→3,670; 3,069.84→3,070; 5,842.455→5,842.
4. Exemption credits are exact integer products, no rounding needed.
5. No rounding of AGI, deductions, or taxable income was needed: all inputs are whole
   dollars.

## 9. Uncertainties and alternates

1. **Q1/Q2 self-employment tax deduction.** Schedule 1 line 15 is "Deductible part of
   self-employment tax. Attach Schedule SE" (both years), and Schedule 1 line 26 carries
   total adjustments to Form 1040 line 10. But `/sources` contains no Schedule SE or SE
   instructions, and the scenario does not state an adjustment. The supported maximum is
   therefore AGI = 80,000 (no adjustments); the alternative where the half-SE-tax deduction
   is claimed cannot be quantified from these documents. Reported as 80,000 with the
   alternative recorded in `alternates` and here.
2. **QBI / IRC §199A.** The QBI deduction is below the AGI line on Form 1040 (line 13 in
   2024, line 13a in 2025), so it cannot change federal AGI; no Schedule CA (540) line
   addresses it. The source set contains no further §199A guidance. No reported line is
   affected.
3. **I3's stated "Part II line 30 of 3,000".** Schedule CA line 30 is defined as the larger
   of line 29 (itemized) and the standard deduction, so a literal line 30 of 3,000 is
   internally inconsistent with that instruction. Under either reading Form 540 line 18 is
   5,706 (the single standard deduction), because Form 540 line 18 also takes the larger of
   the itemized amount and the standard deduction. No numeric difference.

No other point needed to be filled from memory: every amount, rate, threshold, and row above
comes from the cited document, page, and line/row.
