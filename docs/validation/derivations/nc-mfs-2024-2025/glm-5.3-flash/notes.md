# NC D-400, married filing separately, 2024 & 2025 — rules, quotations, citations

Sources (per /sources/INDEX.md):
- 2024 D-401 instructions: `f135ceb9-open.pdf` (https://www.ncdor.gov/2024-d-401-individual-income-tax-instructions/open)
- 2025 D-401 instructions: `ceaade92-open.pdf` (https://www.ncdor.gov/2025-d-401-individual-income-tax-instructions/open)
Page numbers below are the printed page numbers in each booklet.

## 1. Starting point — Line 7 (Federal Adjusted Gross Income)
- f135ceb9, p. 13–14, "Line 6 – Federal Adjusted Gross Income": "The starting point for determining North Carolina taxable income is federal adjusted gross income."
- Each filer's federal AGI = wages = $60,000.

## 2. Lines 7–10 (additions, Schedule S deductions, child deduction)
- Line 7 – Additions (p. 14, 2024 booklet): additions come only via D-400 Schedule S Part A; scenario states there are none. Line 9 – Deductions from federal AGI (p. 14) come only via Schedule S Part B; none stated.
- Line 10 – Child Deduction (p. 14, 2024): requires a qualifying child under IRC §24; "If you do not have a qualifying child … you cannot claim the child deduction." No children → Line 10 = 0.
- Therefore Lines 8–10 do not change the result in any scenario/year.

## 3. Line 11 — NC Standard Deduction or NC Itemized Deductions
Both booklets, p. 14:
- 2024: "On Line 11, enter either the N.C. standard deduction or N.C. itemized deductions, whichever is applicable. … Important: DO NOT enter the amount of your federal standard deduction or your federal itemized deductions on Line 11." (Same text, "NC", in ceaade92, p. 14.)
- N.C. Standard Deduction Chart (both booklets, p. 14), quoted:
  - "Single — $12,750"
  - "Married filing jointly/Qualifying widow(er)/Surviving spouse — $25,500"
  - "Married filing separately — If spouse does not claim itemized deductions $12,750; If spouse claims itemized deductions 0"
  - "Head of household — $19,125"
- Eligibility note: "If you are not eligible for the federal standard deduction, your N.C. standard deduction is ZERO." Each filer is a U.S. citizen with a 12-month year, so eligible; the chart amount applies.
- Note also (f135ceb9, p. 4 filing-threshold table): the same $12,750 / 0 split appears for "Married – Filing Separately" spouses itemizing, consistent with the deduction chart.
- NC itemized deductions (f135ceb9, p. 14): "N.C. Itemized Deductions. To compute North Carolina itemized deductions, complete Form D-400 Schedule A, Lines 1 through 10."

Scenario applications:
- M1: spouse does not claim itemized deductions → Line 11 = $12,750 (both years).
- M2: spouse claims itemized deductions on the NC return → chart gives $0; filer also has no Schedule A expenses (line 10 total $0), so Line 11 = $0 either way (both years).
- M3: filer claims NC itemized deductions; N.C. Schedule A line 10 total = $8,000 → Line 11 = $8,000 (both years).
- M4: spouse takes the NC standard deduction on the NC return, so the spouse "does not claim itemized deductions" on the NC return → chart gives $12,750 (both years).

## 4. Line 14 — NC Taxable Income
Both booklets, p. 14: "If you were a resident of North Carolina for the entire year, enter the amount from Line 12b on Line 14." All filers are full-year residents. Line 12b computes Line 7 minus applicable deductions (Lines 8, 9, 10, 11), so for each scenario:
- M1/M4: 60,000 − 12,750 = 47,250
- M2: 60,000 − 0 = 60,000
- M3: 60,000 − 8,000 = 52,000

## 5. Line 15 — NC Income Tax (rate, not table)
- f135ceb9, p. 7, "What is the Tax Rate?": "For tax year 2024, the individual income tax rate is 4.5%. To calculate your North Carolina tax liability, multiply your North Carolina taxable income by 4.5% (0.0450)."
- ceaade92, p. 7: "For tax year 2025, the individual income tax rate is 4.25%. To calculate your North Carolina tax liability, multiply your North Carolina taxable income by 4.25% (0.0425)."
- Both, p. 14, Line 15: "To calculate your North Carolina income tax, multiply Line 14 by the income tax rate of 4.5% (0.0450)" [2024] / "4.25% (0.0425)" [2025]. "If North Carolina taxable income is zero or less, enter a zero on Line 15."
Because Line 15 is computed by the rate formula (not a tax table), no tax-table row applies; the D-401 booklets contain no tax table.

## 6. Rounding
Both booklets, p. 4: "Round off to the nearest whole dollar. Drop amounts under 50 cents and increase amounts from 50 cents to 99 cents to the next whole dollar."

Arithmetic:
- M1/M4, 2024: 47,250 × 0.0450 = 2,126.25 → 2,126
- M1/M4, 2025: 47,250 × 0.0425 = 2,008.125 → 2,008
- M2, 2024: 60,000 × 0.0450 = 2,700; 2025: 60,000 × 0.0425 = 2,550
- M3, 2024: 52,000 × 0.0450 = 2,340; 2025: 52,000 × 0.0425 = 2,210

## 7. Caveat recorded in `uncertainties` (M4)
The chart row "If spouse does not claim itemized deductions / If spouse claims itemized deductions" does not state whether the spouse's itemizing is measured on the federal return or the NC return. The D-401 treats the NC election as independent of the federal one — f135ceb9, p. 20: "You may deduct from federal adjusted gross income either the N.C. standard deduction or N.C. itemized deductions even if you did not claim itemized deductions on your federal return." — which supports keying the row on the spouse's NC election (M4 = $12,750). If instead the row keyed on federal itemizing, M4's Line 11 would be $0 and Line 14 $60,000 in both years (Line 15: 2024 = $2,700; 2025 = $2,550); this alternate is recorded in the M4 `alternates` fields.
