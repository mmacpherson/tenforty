# NYS individual income tax — derivation notes (tax years 2024 and 2025)

All citations are to the official files listed in `/sources/INDEX.md`. Page numbers are the printed page numbers in the PDFs. The HTML tax-table files are cited by table title and printed row because they have no PDF pagination.

## Common rules applied

### Whole-dollar rounding

The general return instruction is: “When you enter amounts on your return, enter whole dollar amounts only. This includes amounts on any credit forms, schedules, or other forms you submit with your New York State return. Do not enter any cent amounts. We preprinted the zeros in that box. Instead, round cents to the nearest dollar using the following rules: • Drop amounts that are less than 50 cents. ... • Increase amounts that are 50 cents or more to the next dollar.” — **IT-201-I (2024), p. 2, “Entering whole dollar amounts.”** The same instruction appears at **IT-201-I (2025), p. 2.** Form IT-201-I (2024), p. 7 also says: “Enter only whole dollar amounts on your New York return.”

### Lines 19, 24, 32, 33, 34, 35, 36, 37, 38, 46

The 2024 form itself provides the arithmetic chain (**Form IT-201 (2024), p. 2–3**):

- Line 19: “Federal adjusted gross income (subtract line 18 from line 17)”
- Line 24: “Add lines 19 through 23”
- Line 32: “Add lines 25 through 31”
- Line 33: “New York adjusted gross income (subtract line 32 from line 24)”
- Line 34: “Enter your standard deduction or your itemized deduction (from Form IT-196)”
- Line 35: “Subtract line 34 from line 33 (if line 34 is more than line 33, leave blank)”
- Line 36: “Dependent exemptions (enter the number of dependents listed in item H)”
- Line 37: “Taxable income (subtract line 36 from line 35)”
- Line 38: “Taxable income (from line 37 on page 2)”
- Line 39: “NYS tax on line 38 amount”
- Line 40: “NYS household credit”
- Line 43: “Add lines 40, 41, and 42”
- Line 44: “Subtract line 43 from line 39 (if line 43 is more than line 39, leave blank)”
- Line 45: “Net other NYS taxes (Form IT-201-ATT, line 30)”
- Line 46: “Total New York State taxes (add lines 44 and 45)”

The 2025 form uses the same line ordering, with line 35 saying “(if line 34 is more than line 33, enter 0),” line 36 saying “Dependent exemption amount (multiply the number of dependents listed in item H by 1,000),” and line 44 saying “(if line 43 is more than line 39, enter 0)” — **Form IT-201 (2025), p. 2–3.**

### Standard deduction

For 2024: “Single and you marked item C No .......................... $ 8,000”; “Married filing joint return ......................................... 16,050.” — **IT-201-I (2024), p. 11, New York State standard deduction table.** The same amounts appear at **IT-201-I (2025), p. 11.**

### New York State tax (line 39)

For 2024: “Is line 33 (your New York adjusted gross income) $107,650 or less? • If Yes, find your New York State tax using the 2024 New York State Tax Table (visit www.tax.ny.gov and search: table); or if line 38 is $65,000 or more, use the New York State tax rate schedule below. Enter the tax due on line 39. • If No, see Tax computation – New York adjusted gross income of more than $107,650 below.” — **IT-201-I (2024), p. 12, Line 39.**

The “How to calculate your 2024 New York State tax” table confirms: with NYS AGI of “$107,650 or less (line 33)” and NYS taxable income “less than $65,000 (line 38),” use the “NYS tax table”; if NYS AGI “is more than $107,650 (line 33),” use “NYS tax computation.” — **IT-201-I (2024), p. 32.**

The 2025 rule is worded the same, substituting 2025 for 2024: **IT-201-I (2025), p. 12, Line 39.**

### Household credit (line 40)

“If you marked the Yes box at item C on the front of Form IT-201, you do not qualify for this credit. ... If you marked No, use the appropriate table (1, 2, or 3) and the notes below to determine the amount to enter on line 40.” — **IT-201-I (2024), p. 12, Line 40.** The filing-status directions are: “Filing status 1 only (Single): Use New York State household credit table 1”; “Filing status 2, 4, and 5: Use New York State household credit table 2.” — same page.

The table uses **federal adjusted gross income**, not New York AGI: “For most taxpayers, federal adjusted gross income is the amount from Form IT-201, line 19.” — **IT-201-I (2024), p. 13, Note 1 to tables 1–3.** The 2025 note is identical at **IT-201-I (2025), p. 13, Note 1.**

2024 table 1 (Single) has the row: “20,000 ... 25,000 ... $40,” and the row: “28,000 ... No credit is allowed; do not make an entry on Form IT-201, line 40.” — **IT-201-I (2024), p. 12, household credit table 1.** 2024 table 2 (married filing jointly, etc.) ends with: “32,000 ... No credit is allowed; do not make an entry on Form IT-201, line 40.” — same page. The 2025 tables have the same threshold rows at **IT-201-I (2025), p. 12.**

### Lines 25 and 27

The 2024 form directs the state/local tax refund and Social Security amounts from the federal-income lines onto the subtraction lines:

- Line 4: “Taxable refunds, credits, or offsets of state and local income taxes (also enter on line 25)” — **Form IT-201 (2024), p. 2.**
- Line 25: “Taxable refunds, credits, or offsets of state and local income taxes (from line 4)” — same page.
- Line 15: “Taxable amount of Social Security benefits (also enter on line 27)” — same page.
- Line 27: “Taxable amount of Social Security benefits (from line 15)” — same page.

The governing subtraction rule is stated in the Step 4 overview: “Similarly, New York State does not tax certain items of income taxed by the federal government. You must subtract these New York subtractions from your federal adjusted gross income.” — **IT-201-I (2024), p. 7, Step 4: Calculate your New York additions and subtractions.**

The 2025 form contains the same line 15/line 27 cross-reference at **Form IT-201 (2025), p. 2.** The 2025 instructions contain a separate “Line 25: Taxable refunds, credits, or offsets of state and local income taxes” heading, but its text addresses 2025 inflation refund checks: “If you received an inflation refund check from the Tax Department and included the check amount in the calculation of federal adjusted gross income reported on line 19, then enter that amount on line 25.” — **IT-201-I (2025), p. 8.** That instruction is not applicable to H1, which has no such refund and reports line 25 as zero.

**Documentation gap noted:** The 2024 IT-201-I PDF has no separate “Line 25” or “Line 27” instruction heading. The treatment is nevertheless settled by the official form's own line labels quoted above (“from line 4” and “from line 15”) together with the Step 4 subtraction overview. No amount was supplied from memory.

## Scenario H1 (2025, Single)

Facts: W-2 wages 40,000; taxable Social Security 6,000; no dependents; standard deduction.

- Federal AGI and line 19: 40,000 + 6,000 = **46,000**.
- Line 24: 46,000 + 0 = **46,000**.
- Line 27: the taxable Social Security amount is carried from line 15 to line 27, so **6,000**. Line 25 and line 31 are **0**. Line 32 = **6,000**.
- Line 33: 46,000 − 6,000 = **40,000**.
- Line 34: Single, item C = No, standard deduction **8,000** (**IT-201-I (2025), p. 11**).
- Line 35: 40,000 − 8,000 = **32,000**. Line 36 = **0**. Line 37 = **32,000**. Line 38 = **32,000**.
- Line 39: because line 33 is 40,000 (not more than 107,650) and line 38 is 32,000 (less than 65,000), use the **2025 New York State Tax Table**. The row is “At least 32,000 / But less than 32,050”; the Single or Married filing separately column prints **1,597** — **2025 New York State Tax Table, file `9ab6b0c1-it201i-2025.htm.html`**. Line 39 = **1,597**.
- Line 40: household credit table 1 (Single) uses federal AGI from line 19 = 46,000. The table says no credit is allowed above 28,000 (**IT-201-I (2025), p. 12**), so line 40 = **0**.
- Line 44 = 1,597 − 0 = **1,597**; line 45 = 0; line 46 = **1,597**.

## Scenario H2 (2024, Married filing jointly)

Facts: W-2 wages 120,000; NYS income-tax refund 2,500 (federal Schedule 1 line 1); gambling winnings 4,000 (federal Schedule 1 line 8b); no dependents; standard deduction.

- Federal AGI and line 19: 120,000 + 2,500 + 4,000 = **126,500**.
- Line 24: 126,500 + 0 = **126,500**.
- Line 25: the NYS refund entered on line 4 is also subtracted on line 25, so **2,500**. Line 27 and line 31 are **0**. Line 32 = **2,500**.
- Line 33: 126,500 − 2,500 = **124,000**.
- Line 34: Married filing jointly standard deduction **16,050** (**IT-201-I (2024), p. 11**).
- Line 35: 124,000 − 16,050 = **107,950**. Line 36 = **0**. Line 37 = **107,950**. Line 38 = **107,950**.

### Line 39 — 2024 Tax computation worksheet 1 (Married filing jointly)

Because line 33 is 124,000, i.e. more than 107,650, the tax table/rate schedule alone cannot be used; the computation method applies (**IT-201-I (2024), pp. 12 and 32**). Worksheet 1 applies because AGI is more than 107,650 but not more than 25,000,000, and taxable income is $161,550 or less (**IT-201-I (2024), p. 34**). The worksheet's own lines are:

1. NYS AGI from line 33 = **124,000**
2. Taxable income from line 38 = **107,950**
3. 107,950 × 5.5% = **5,937.25**
4. Tax on 107,950 from the Married filing jointly rate schedule: the row is “27,900 161,550 1,202 plus 5.5% of the excess over 27,900” (**IT-201-I (2024), p. 33**). Thus 1,202 + 0.055 × (107,950 − 27,900) = 1,202 + 0.055 × 80,050 = 1,202 + 4,402.75 = **5,604.75**
5. 5,937.25 − 5,604.75 = **332.50**
6. 124,000 − 107,650 = **16,350**
7. 16,350 ÷ 50,000 = **0.327** (the worksheet says “round the result to the fourth decimal place” — **IT-201-I (2024), p. 34**)
8. 332.50 × 0.327 = **108.7275**
9. 5,604.75 + 108.7275 = **5,713.4775**

Line 39 result before whole-dollar rounding is 5,713.4775. Under the general whole-dollar rule (**IT-201-I (2024), p. 2**), line 39 = **5,713**.

- Line 40: household credit table 2 (Married filing jointly) uses federal AGI from line 19 = 126,500; the table allows no credit above 32,000 (**IT-201-I (2024), p. 12**), so line 40 = **0**.
- Line 44 = 5,713 − 0 = **5,713**; line 45 = 0; line 46 = **5,713**.

## Scenario H3 (2024, Single)

Facts: W-2 wages 18,500; NYS income-tax refund 2,000; no dependents; standard deduction.

- Federal AGI and line 19: 18,500 + 2,000 = **20,500**.
- Line 24: 20,500 + 0 = **20,500**.
- Line 25: the NYS refund entered on line 4 is also subtracted on line 25, so **2,000**. Line 27 and line 31 are **0**. Line 32 = **2,000**.
- Line 33: 20,500 − 2,000 = **18,500**.
- Line 34: Single, item C = No, standard deduction **8,000** (**IT-201-I (2024), p. 11**).
- Line 35: 18,500 − 8,000 = **10,500**. Line 36 = **0**. Line 37 = **10,500**. Line 38 = **10,500**.
- Line 39: because line 33 is 18,500 (not more than 107,650) and line 38 is 10,500 (less than 65,000), use the **2024 New York State Tax Table**. The row is “At least 10,500 / But less than 10,550”; the Single or Married filing separately column prints **431** — **2024 New York State Tax Table, file `d57c881e-it201i-2024.htm.html`**. Line 39 = **431**.
- Line 40: household credit table 1 (Single) uses federal AGI from line 19 = 20,500. The row “20,000 ... 25,000 ... $40” applies (**IT-201-I (2024), p. 12**), so line 40 = **40**.
- Line 44 = 431 − 40 = **391**; line 45 = 0; line 46 = **391**.

## Rounding of worksheet lines and line 39

The only express rounding rule inside the tax computation worksheet is on its line 7/8: “Divide line 6 by $50,000 and round the result to the fourth decimal place.” — **IT-201-I (2024), p. 34** (and **IT-201-I (2025), p. 34**). There is **no separate instruction** in the worksheet or in the line 39 instructions that says to round the worksheet's line 9 result or line 39 itself to whole dollars. The general whole-dollar rule on **IT-201-I (2024), p. 2** therefore governs the amount entered on the return, giving H2 line 39 = 5,713.

Because the worksheet line 9 result is 5,713.4775, the unrounded result is also shown in H2's `alternates` as `line_39` and `line_46` = 5,713.4775. For H1 and H3, the line 39 amounts come directly from whole-dollar tax-table entries, so there is no fractional line 39 result to alternate.
