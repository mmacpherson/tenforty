# Notes — NY individual income tax, 2024 and 2025 (blind derivation)

Worked only from `/sources`: IT-201-I instructions (`19113ba3-it201i_2024.pdf`,
`29489d6e-it201i_2025.pdf`), Form IT-201 fill-in PDFs, and the tax-table pages
(`9ab6b0c1-it201i-2025.htm-nys.html`, etc.). All figures below were re-derived; nothing from memory.

## Rounding

The only rounding rules in the instructions:

> "Entering whole dollar amounts — When you enter amounts on your return, enter whole dollar amounts only. ... Do not enter any cent amounts. We preprinted the zeros in that box. Instead, round cents to the nearest dollar using the following rules: • Drop amounts that are less than 50 cents. For example, $1.39 becomes $1. • Increase amounts that are 50 cents or more to the next dollar. For example, $2.50 becomes $3."
> — IT-201-I (2024) and (2025), **Page 2 of 41**.

> "8 Divide line 7 by $50,000 and round the result to the fourth decimal place."
> — every tax computation worksheet, IT-201-I, tax computation section (worksheet 1 at Page 34 of 41).

There is **no instruction on rounding the other worksheet lines** (lines 3–7, 9, 10) and no
instruction saying how the line 9/10 worksheet result is rounded other than that it is
entered on line 39 (whole-dollar rule above). I applied the general whole-dollar rule to the
final amount entered on line 39, kept worksheet intermediates unrounded (except worksheet
line 8, fourth decimal), and put the rounded-intermediates variant of line 39 in `alternates`
where it changes the outcome (N1/N2: 5,973 vs 5,974; N3: 6,174 vs 6,175; N4: 7,355 vs 7,354;
N7: 18,831 vs 18,830). N5, N6, N8, N9, N10, N11, N12 are unaffected.

## Lines 19 → 33

Federal AGI is W-2 wages only; lines 20–32 are 0, so line 33 = line 19.
Form IT-201 (page 2): "33 New York adjusted gross income (subtract line 32 from line 24)".

## Lines 34–36

- "Compare the Form IT-196, line 49 amount to your New York standard deduction amount from
  the standard deduction table. 4. For a greater tax benefit, enter the larger of the
  Standard or Itemized deduction on line 34" — IT-201-I, Page 11 of 41.
- Standard deduction table (IT-201-I, **Page 11 of 41**; identical 2024/2025):
  Single item C Yes **$3,100**; Single item C No **$8,000**; MFJ **$16,050**; MFS **$8,000**;
  HoH **$11,200**; qualifying surviving spouse **$16,050**.
- Form IT-201 (page 2): "35 Subtract line 34 from line 33 (if line 34 is more than line 33,
  leave blank)".
- Dependent exemption: 2024: "Enter on line 36 the number of your dependents... The value of
  each New York State dependent exemption is $1,000." 2025: "Multiply the number of your
  dependents listed on Form IT-201, item H ... by 1,000." — **Page 11 of 41**.
- "37 Taxable income (subtract line 36 from line 35)"; "38 Taxable income (from line 37 on
  page 2)". Instruction (Page 11 of 41): "Subtract line 36 from line 35. The result is your
  taxable income. Enter this amount on both line 37 and line 38. If line 36 is more than
  line 35, leave line 37 and line 38 blank."

## Line 39 method (both years identical rules)

IT-201-I, **Page 12 of 41**:

> "Is line 33 (your New York adjusted gross income) $107,650 or less?
> • If Yes, find your New York State tax using the [year] New York State Tax Table
>   (visit www.tax.ny.gov and search: table); or if line 38 is $65,000 or more, use the
>   New York State tax rate schedule below. Enter the tax due on line 39.
> • If No, see Tax computation – New York adjusted gross income of more than $107,650 below."

- line 33 ≤ 107,650 and line 38 < 65,000 → **tax table** (N12).
- line 33 ≤ 107,650 and line 38 ≥ 65,000 → **rate schedule** (N9, N10).
- line 33 > 107,650 → **tax computation worksheet**, keyed to filing status and line 38
  (N1, N2 → WS1; N3, N8 → WS7; N4 → WS12; N5 → WS8; N6 → WS3; N7 → WS13; N11 → WS1).

### Rate schedule (IT-201-I, Page 33 of 41; identical both years)

- MFJ/QSS: 0–17,150: 4%; 17,150–23,600: 686 + 4.5% of excess; 23,600–27,900: 976 + 5.25%;
  27,900–161,550: "1,202 plus 5.5% of the excess over 27,900"; 161,550–323,200: 8,553 + 6%;
  323,200–2,155,350: "18,252 plus 6.85% of the excess over 323,200"; ...
- Single/MFS: "over 13,900 but not over 80,650: 600 plus 5.5% of the excess over 13,900";
  "over 80,650 but not over 215,400: 4,271 plus 6%"; "over 215,400 but not over 1,077,550:
  12,356 plus 6.85% of the excess over 215,400".
- HoH: "over 20,900 but not over 107,650: 901 plus 5.5% of the excess over 20,900";
  "over 107,650 but not over 269,300: 5,672 plus 6%"; "over 269,300 but not over 1,616,450:
  15,371 plus 6.85% of the excess over 269,300".

### Tax computation worksheets (IT-201-I, Pages 34–39 of 41)

Headings scope them: "Married filing jointly and qualifying surviving spouse" (WS1–6),
"Single and married filing separately" (WS7–11), "Head of household" (WS12–16).
Key lines quoted:

- WS1/WS7/WS12 pattern: "3 Multiply line 2 by 5.5%/6% (Stop: If the line 1 amount is $157,650
  or more, skip lines 4 through 8 and enter the line 3 amount on line 9)"; "4 Enter your New
  York State tax on the line 2 amount from the New York State tax rate schedule"; "5 Subtract
  line 4 from line 3"; "6 Enter the excess of line 1 over $107,650"; "7 Divide line 6 by
  $50,000 and round the result to the fourth decimal place"; "8 Multiply line 5 by line 7";
  WS1: "9 Add lines 4 and 8" (WS7 line 9 likewise); "Enter here and on line 39."
- WS8/WS3/WS13 pattern: "3 Enter your New York State tax on the line 2 amount from the New
  York State tax rate schedule"; "4 Recapture Base amount" (568 / 1,140 / 787); "5 Incremental
  Benefit amount" (1,831 / 2,747 / 2,289); "6 Enter the excess of line 1 over $215,400 /
  $323,200 / $269,300"; "7 Enter the lesser of line 6 or $50,000"; "8 Divide line 7 by $50,000
  and round the result to the fourth decimal place"; "9 Multiply line 5 by line 8";
  "10 Add lines 3, 4, and 9"; "Enter here and on line 39."

## Line 40 household credit (IT-201-I, Pages 12–13 of 41)

> "If you marked the Yes box at item C on the front of Form IT-201, you do not qualify for
> this credit." Otherwise: status  → table 1; statuses
> (and  = qualifying surviving spouse) → table 2.

- Table 1 (Single): "7,000 ... 20,000 ... 45" — N12 (fed AGI 16,000) gets **45**;
  "28,000 ... No credit is allowed; do not make an entry on Form IT-201, line 40."
- Table 2: no credit for fed AGI "over ... 32,000" → 0 for all other scenarios here.
- Table 2 counts "the number of dependents listed on Form IT-201, item H, plus one for you
  (and one for your spouse if Married filing joint return)".

## Lines 41–46 (Form IT-201, page 3)

"41 Resident credit" = 0 (no other state); "42 Other NYS nonrefundable credits" = 0;
"43 Add lines 40, 41, and 42"; "44 Subtract line 43 from line 39 (if line 43 is more than
line 39, leave blank)"; 45 = 0 (no Form IT-201-ATT other taxes); "46 Total New York State
taxes (add lines 44 and 45)".

## 2025 tax table row used (N12)

`9ab6b0c1-it201i-2025.htm-nys.html`, "Tax tables for Form IT-201", 2025 New York State Tax
Table, header: "If your taxable income is: | And you are: | At least / But less than |
Single or Married filing separately | Married filing jointly | Head of a household".
Income line "at least 8,000 but less than 8,050" → Single column **321**.

## Result summary (line 39)

| Case | Line 39 | Method |
|---|---:|---|
| N1/N2 | 5,973 | Worksheet 1 |
| N3 | 6,174 | Worksheet 7 |
| N4 | 7,355 | Worksheet 12 |
| N5 | 26,852 | Worksheet 8 |
| N6 | 21,880 | Worksheet 3 |
| N7 | 18,831 | Worksheet 13 |
| N8 | 9,120 | Worksheet 7 (Stop rule: 160,000 ≥ 157,650 → line 9 = line 3) |
| N9 | 3,686 | Rate schedule (single, 13,900–80,650 bracket) |
| N10 | 4,120 | Rate schedule (MFJ, 27,900–161,550 bracket) |
| N11 | 5,104 | Worksheet 1 (QSS uses MFJ/QSS schedules) |
| N12 | 321 | 2025 tax table row 8,000–8,050, Single |

Line 44 = 0 in N12? No: N12 line 44 = 321 − 45 = 276; all other lines 44 = line 39
(household credit 0).
