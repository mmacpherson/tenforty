# NY individual income tax — 2024 and 2025 blind derivation notes

## Sources used

- 2024 Form IT-201: `dc1562c7-it201_2024_fill_in.pdf`
- 2024 Form IT-201-I instructions: `19113ba3-it201i_2024.pdf`
- 2024 NYS tax table: `d57c881e-it201i-2024.htm.html` (official “Tax tables for Form IT-201”)
- 2025 Form IT-201: `cfe63039-it201_2025_fill_in.pdf`
- 2025 Form IT-201-I instructions: `29489d6e-it201i_2025.pdf`
- 2025 NYS tax table: `9ab6b0c1-it201i-2025.htm.html` (official “Tax tables for Form IT-201”)
- Federal Form 1040: `0a7a5435-f1040--2024.pdf`, `3d31c226-f1040--2025.pdf`

The return is Form IT-201 because every scenario is a full-year New York State resident outside New York City and Yonkers.

## 1. Federal AGI and lines 19-21

Federal AGI is W-2 box 1 wages only in these facts. Form 1040 puts tax-exempt interest on line 2a and defines adjusted gross income on line 11:

> “1a Total amount from Form(s) W-2, box 1”; “2a Tax-exempt interest”; “11 ... This is your adjusted gross income.”
> — Form 1040 (2024) p. 2; Form 1040 (2025) p. 2.

Thus tax-exempt interest is not included in Form IT-201 line 19.

The instruction that decides line 20 is:

> “Line 20: Interest income on state and local bonds and obligations … Do you have interest income from state and local bonds and obligations from states other than New York State or its local governments? … If Yes, enter any such interest income that you received or that was credited to you during 2025 that was not included in your federal adjusted gross income.”
> — IT-201-I (2025) p. 7. The 2024 rule is the same with “during 2024”: IT-201-I (2024) p. 7.

Therefore:
- interest on another state's bonds, or another state's local-government bonds, is added on line 20;
- interest on New York State or New York local-government bonds is **not** added on line 20. It is also not in federal AGI, so it remains excluded without a subtraction line.

The instruction that decides line 21 is:

> “Line 21: Public employees 414(h) retirement contributions … Are you a public employee of New York State or its local governments? … If Yes, enter the amount of 414(h) retirement contributions, if shown on any federal Form W-2, Wage and tax statement …”
> — IT-201-I (2025) p. 8; IT-201-I (2024) p. 8.

The scenario facts state these are New York State public employee 414(h) contributions and are not in W-2 box 1, so the full amount is added on line 21.

Line 24 is “Add lines 19 through 23”; line 33 is “New York adjusted gross income (subtract line 32 from line 24)” — Form IT-201 p. 2. Lines 22-23 and 25-32 are zero except as stated, so line 24 = line 33 = line 19 + line 20 + line 21.

## 2. Standard deduction, dependent exemption, taxable income

The New York standard deduction table (both years, p. 11 of the IT-201-I) gives:

- Single and item C No: **$8,000**
- Married filing joint return: **$16,050**
- Head of household (with qualifying person): **$11,200**

Line 35 is line 33 minus line 34 (“Subtract line 34 from line 33 …”: Form IT-201 p. 2).

For 2025, line 36 is explicit:

> “The value of each New York State dependent exemption is $1,000. Multiply the number of your dependents listed on Form IT-201, item H … by 1,000, and enter the amount on line 36.”
> — IT-201-I (2025) p. 11.

For lines 37 and 38:

> “Subtract line 36 from line 35. The result is your taxable income. Enter this amount on both line 37 and line 38.”
> — IT-201-I (2024) p. 11; IT-201-I (2025) p. 11.

The 2024 line 36 wording is inconsistent. It says “The value of each New York State dependent exemption is $1,000” but then “Enter on line 36 the number of your dependents listed on Form IT-201, item H” (IT-201-I (2024) p. 11); the 2024 form line 36 label also says to enter the number of dependents. The primary F6 answer treats line 36 as $1,000 for one dependent, because line 37 subtracts line 36 from line 35 and a $1 subtraction would not match the stated $1,000 value; the 2025 instruction clarifies the multiplication. The literal count reading is preserved as an alternate for F6.

## 3. Line 39 — which method is required

The line 39 instruction (IT-201-I p. 12, both years) says:

> “Is line 33 (your New York adjusted gross income) $107,650 or less? … If Yes, find your New York State tax using the 2025 New York State Tax Table …; or if line 38 is $65,000 or more, use the New York State tax rate schedule below.”

So:
- if line 33 > $107,650: use the tax computation worksheet for the filing status and bracket; the table may not be used.
- if line 33 ≤ $107,650 and line 38 < $65,000: use the tax table.
- if line 33 ≤ $107,650 and line 38 ≥ $65,000: use the rate schedule.

### Tax table rows used

- 2024, Single, line 38 = 33,200: row “$33,200 … $33,250 … $1,663 … $1,495 … $1,579” under Single or Married filing separately / Married filing jointly / Head of a household. Single amount: **1,663**. (`d57c881e-it201i-2024.htm.html`, 2024 New York State Tax Table.)
- 2025, Married filing jointly, line 38 = 35,950: row “$35,950 … $36,000 … $1,814 … $1,646 … $1,730”. Married filing jointly amount: **1,646**. (`9ab6b0c1-it201i-2025.htm.html`, 2025 New York State Tax Table.)
- 2025, Single, line 38 = 55,000: row “$55,000 … $55,050 … $2,862 … $2,694 … $2,778”. Single amount: **2,862**. (`9ab6b0c1-it201i-2025.htm.html`, 2025 New York State Tax Table.)

### Rate-schedule rows used

- 2025 Single: “80,650 … 215,400 … $4,271 plus 6% of the excess over $80,650” (IT-201-I (2025) p. 33). F1: 4,271 + 0.06 × (82,000 − 80,650) = **4,352**.
- 2024 Married filing jointly: “27,900 … 161,550 … $1,202 plus 5.5% of the excess over $27,900” (IT-201-I (2024) p. 33). F8: 1,202 + 0.055 × (76,450 − 27,900) = 3,872.25 → **3,872**.

### Worksheets used

- F4 (2024 MFJ): worksheet 1, because line 33 = 152,000 > 107,650 but ≤ 25,000,000 and line 38 = 135,950 ≤ 161,550. The worksheet condition is quoted at IT-201-I (2024) p. 34. Computation:
  - line 1 = 152,000
  - line 2 = 135,950
  - line 3 = 135,950 × 5.5% = 7,477.25
  - line 4 = 1,202 + 5.5% × (135,950 − 27,900) = 7,144.75
  - line 5 = 7,477.25 − 7,144.75 = 332.50
  - line 6 = 152,000 − 107,650 = 44,350
  - line 7 = 44,350 ÷ 50,000 = 0.887 (four decimal places)
  - line 8 = 332.50 × 0.887 = 294.9275
  - line 9 = 7,144.75 + 294.9275 = 7,439.6775 → line 39 = **7,440**
- F6 (2024 HOH): worksheet 12, because line 33 = 124,000 > 107,650 and line 38 = 111,800 ≤ 269,300 (IT-201-I (2024) p. 38). Computation:
  - line 1 = 124,000
  - line 2 = 111,800
  - line 3 = 111,800 × 6% = 6,708
  - line 4 = 5,672 + 6% × (111,800 − 107,650) = 5,921
  - line 5 = 6,708 − 5,921 = 787
  - line 6 = 124,000 − 107,650 = 16,350
  - line 7 = 16,350 ÷ 50,000 = 0.327
  - line 8 = 787 × 0.327 = 257.349
  - line 9 = 5,921 + 257.349 = 6,178.349 → line 39 = **6,178**
- F7 (2025 Single): worksheet 7, because line 33 = 109,000 > 107,650 and line 38 = 101,000 ≤ 215,400 (IT-201-I (2025) p. 36). Computation:
  - line 1 = 109,000
  - line 2 = 101,000
  - line 3 = 101,000 × 6% = 6,060
  - line 4 = 4,271 + 6% × (101,000 − 80,650) = 5,492
  - line 5 = 6,060 − 5,492 = 568
  - line 6 = 109,000 − 107,650 = 1,350
  - line 7 = 1,350 ÷ 50,000 = 0.027
  - line 8 = 568 × 0.027 = 15.336
  - line 9 = 5,492 + 15.336 = 5,507.336 → line 39 = **5,507**

## 4. Line 40 household credit

Line 40 instruction: “If you marked No, use the appropriate table (1, 2, or 3) and the notes below to determine the amount to enter on line 40” (IT-201-I p. 12). Single uses table 1; married filing jointly and head of household use table 2.

Every scenario's federal AGI (line 19) exceeds the no-credit threshold:
- Single table 1: “28,000 … No credit is allowed; do not make an entry on Form IT-201, line 40.”
- Table 2: “32,000 … No credit is allowed; do not make an entry on Form IT-201, line 40.”

Thus line 40 = **0** in every case.

## 5. Line 46

Form IT-201 p. 3: line 44 is “Subtract line 43 from line 39”; line 46 is “Total New York State taxes (add lines 44 and 45).” With line 40 = 0 and no other credits or other taxes, line 43 = 0, line 44 = line 39, line 45 = 0, and line 46 = line 39.

## 6. Rounding

The general rule is on p. 2 of both instruction books:

> “When you enter amounts on your return, enter whole dollar amounts only. This includes amounts on any credit forms, schedules, or other forms you submit with your New York State return. Do not enter any cent amounts. We preprinted the zeros in that box. Instead, round cents to the nearest dollar using the following rules: Drop amounts that are less than 50 cents … Increase amounts that are 50 cents or more to the next dollar.”
> — IT-201-I (2024) p. 2; IT-201-I (2025) p. 2.

There is **no** instruction specifically telling the taxpayer to round each intermediate tax-computation-worksheet line to whole dollars. The worksheets do instruct rounding only on their line 7/8: “Divide line 6 by $50,000 and round the result to the fourth decimal place” (IT-201-I (2024) p. 34; IT-201-I (2025) p. 36). The primary worksheet results therefore carry cents through the worksheet and round the final line 9/line 39 amount under the general whole-dollar rule. For F4 this gives 7,440. If each worksheet line is instead rounded to whole dollars before the next operation, F4 gives 7,439; that alternate is recorded in the JSON.

## 7. Result summary

| Case | Year | Status | line 19 | line 20 | line 21 | line 33 | line 34 | line 35 | line 36 | line 38 | line 39 | line 40 | line 46 |
|---|---:|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| F1 | 2025 | Single | 80,000 | 10,000 | 0 | 90,000 | 8,000 | 82,000 | 0 | 82,000 | 4,352 | 0 | 4,352 |
| F2 | 2024 | Single | 40,000 | 1,200 | 0 | 41,200 | 8,000 | 33,200 | 0 | 33,200 | 1,663 | 0 | 1,663 |
| F3 | 2025 | MFJ | 50,000 | 2,000 | 0 | 52,000 | 16,050 | 35,950 | 0 | 35,950 | 1,646 | 0 | 1,646 |
| F4 | 2024 | MFJ | 150,000 | 2,000 | 0 | 152,000 | 16,050 | 135,950 | 0 | 135,950 | 7,440 | 0 | 7,440 |
| F5 | 2025 | Single | 60,000 | 0 | 3,000 | 63,000 | 8,000 | 55,000 | 0 | 55,000 | 2,862 | 0 | 2,862 |
| F6 | 2024 | HOH | 120,000 | 0 | 4,000 | 124,000 | 11,200 | 112,800 | 1,000 | 111,800 | 6,178 | 0 | 6,178 |
| F7 | 2025 | Single | 100,000 | 4,000 | 5,000 | 109,000 | 8,000 | 101,000 | 0 | 101,000 | 5,507 | 0 | 5,507 |
| F8 | 2024 | MFJ | 90,000 | 0 | 2,500 | 92,500 | 16,050 | 76,450 | 0 | 76,450 | 3,872 | 0 | 3,872 |

## 8. Uncertainties / alternates

1. **2024 line 36 dependent exemption.** The 2024 instructions state the $1,000 value but then literally say to enter the *number* of dependents, and the 2024 form label says the same. The primary result uses $1,000 for F6's one dependent; the literal count reading ($1) would make F6 line 37/38 = 112,799 and line 39/46 = 6,238. This is recorded in F6 `alternates` and in the top-level `uncertainties`.
2. **Rounding worksheet intermediates.** No specific worksheet-line rounding rule exists beyond line 7's four-decimal instruction. The primary F4 result carries cents and rounds at line 39 to 7,440; rounding each worksheet line first gives 7,439. This is recorded in F4 `alternates` and in the top-level `uncertainties`.
