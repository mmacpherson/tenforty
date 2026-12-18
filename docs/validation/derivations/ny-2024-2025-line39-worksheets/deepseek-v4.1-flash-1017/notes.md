# NYS IT-201 blind derivation — 2024 and 2025

All citations are to the files in `/sources`. Page numbers for the instruction
PDFs are the printed page labels in each footer (`IT-201-I (2025) Page N of 41`);
the PDF page position equals that label. Form pages are cited as `p.2`, `p.3`
(as printed on the form).

Sources used:

| file | document |
|---|---|
| `cfe63039-it201_2025_fill_in.pdf` | Form IT-201 (2025) |
| `dc1562c7-it201_2024_fill_in.pdf` | Form IT-201 (2024) |
| `29489d6e-it201i_2025.pdf` | Instructions IT-201-I (2025) |
| `19113ba3-it201i_2024.pdf` | Instructions IT-201-I (2024) |
| `9ab6b0c1-it201i-2025.htm.html` | 2025 New York State Tax Table (IT-201 sheet) |
| `d57c881e-it201i-2024.htm.html` | 2024 New York State Tax Table (IT-201 sheet) |

## 1. Building lines 19 and 33

Federal AGI is W-2 wages only, so IT-201 line 1 = wages, line 17 = wages,
line 18 = 0, and line 19 = wages (Form IT-201 p.2: "19 Federal adjusted gross
income (subtract line 18 from line 17)"). No scenario has an addition or
subtraction, so line 32 = 0 and line 33 = line 19 (p.2: "33 New York adjusted
gross income (subtract line 32 from line 24)").

## 2. Line 34 — standard vs itemized

IT-201-I (2025) p.11: "You may take either the New York standard deduction or
the New York itemized deduction … 3. Compare the Form IT-196, line 49 amount to
your New York standard deduction amount from the standard deduction table.
4. For a greater tax benefit, enter the larger of the Standard or Itemized
deduction on line 34 …" (2024 wording, p.11: "For greater tax savings, enter the
larger of the Standard or Itemized deduction on line 34").

Standard deduction table, IT-201-I (2025) p.11 and IT-201-I (2024) p.11 (the two
years are identical):

```
Single and you marked item C Yes ....  $ 3,100
Single and you marked item C No .....    8,000
Married filing joint return .........   16,050
Married filing separate return ......    8,000
Head of household (with qualifying
  person) ...........................   11,200
Qualifying surviving spouse .........   16,050
```

Nobody in the scenarios can be claimed as a dependent, so item C = No.

## 3. Line 36 — dependent exemption (the one real document conflict)

**2025.** IT-201-I (2025) p.11: "Line 36: Dependent exemption amount — The value
of each New York State dependent exemption is $1,000. Multiply the number of your
dependents listed on Form IT-201, item H … by 1,000, and enter the amount on
line 36." Form IT-201 (2025) p.2 agrees: "36 Dependent exemption amount
(multiply the number of dependents listed in item H by 1,000)". → count × 1,000.

**2024.** The 2024 documents ask for the *number*:
- Form IT-201 (2024) p.2: "36 Dependent exemptions (enter the number of
  dependents listed in item H)" and "37 Taxable income (subtract line 36 from
  line 35)".
- IT-201-I (2024) p.11: "Enter on line 36 the number of your dependents listed on
  Form IT-201, item H (and on Form IT-201 – item H continued …)".

but the same 2024 paragraph opens with "The value of each New York State
dependent exemption is $1,000." The 2024 form therefore carries two readings
(count, or count × $1,000). Primary answers follow the literal entry instruction
in the 2024 form and 2024 instructions (enter the count: N2 = 2, N4 = N7 = N11 =
1); the count × $1,000 reading is given for every affected case in `alternates`.
See `uncertainties` in `submission.json`.

## 4. Lines 37 and 38

IT-201-I (2025) p.11: "Lines 37 and 38: Taxable income — Subtract line 36 from
line 35. The result is your taxable income. Enter this amount on both line 37 and
line 38." Form IT-201 p.3: "38 Taxable income (from line 37 on page 2)".

## 5. Line 39 — which method (the three-way switch)

Form IT-201-I (2025) p.12: "Line 39 – New York State tax. Is line 33 (your New
York adjusted gross income) $107,650 or less? • If Yes, find your New York State
tax using the 2025 New York State Tax Table …; or if line 38 is $65,000 or more,
use the New York State tax rate schedule below. Enter the tax due on line 39.
• If No, see Tax computation – New York adjusted gross income of more than
$107,650 below."

The decision table, IT-201-I (2025) p.32 "How to calculate your 2025 New York
State tax" (identical structure at 2024 p.32, with "2024" in the headings):

| If your: | and your | then use the: |
|---|---|---|
| NYS adjusted gross income is $107,650 or less (line 33) | NYS taxable income is less than $65,000 (line 38) | NYS tax table |
| NYS adjusted gross income is $107,650 or less (line 33) | NYS taxable income is $65,000 or more (line 38) | NYS tax rate schedule |
| NYS adjusted gross income is more than $107,650 (line 33) | (no line-38 condition) | NYS tax computation |

So line 33 controls first: any line 33 above $107,650 goes to a tax computation
worksheet even if line 38 is small; only line 33 ≤ $107,650 can use the table,
and then only when line 38 < $65,000.

Rate schedule, IT-201-I (2025) p.33 (2024 p.33 identical):

```
Married filing jointly and qualifying surviving spouse
over            but not over    tax
0               17,150          4% of line 38
17,150          23,600          686 plus 4.5% of excess over 17,150
23,600          27,900          976 plus 5.25% ...
27,900          161,550         1,202 plus 5.5% ...
161,550         323,200         8,553 plus 6% ...
323,200         2,155,350       18,252 plus 6.85% ...
Single and married filing separately
0               8,500           4%
8,500           11,700          340 plus 4.5%
11,700          13,900          484 plus 5.25%
13,900          80,650          600 plus 5.5%
80,650          215,400         4,271 plus 6%
215,400         1,077,550       12,356 plus 6.85%
Head of household
0               12,800          4%
12,800          17,650          512 plus 4.5%
17,650          20,900          730 plus 5.25%
20,900          107,650         901 plus 5.5%
107,650         269,300         5,672 plus 6%
269,300         1,616,450       15,371 plus 6.85%
```

Tax computation worksheets (IT-201-I 2025 p.34/36/38; 2024 same pages):

| status | sheet | covers | recapture base | incremental benefit |
|---|---|---|---|---|
| MFJ/QSS | ws 1 | line 38 ≤ 161,550 | — (6%−5.5% phase-out) | — |
| MFJ/QSS | ws 2 | 161,550 < line 38 ≤ 323,200 | 333 | 807 |
| MFJ/QSS | ws 3 | 323,200 < line 38 ≤ 2,155,350 | 1,140 | 2,747 |
| Single/MFS | ws 7 | line 38 ≤ 215,400 | — | — |
| Single/MFS | ws 8 | 215,400 < line 38 ≤ 1,077,550 | 568 | 1,831 |
| HOH | ws 12 | line 38 ≤ 269,300 | — | — |
| HOH | ws 13 | 269,300 < line 38 ≤ 1,616,450 | 787 | 2,289 |

All worksheets share: line 1 = line 33; line 2 = line 38; for the "flat" sheets
(1, 7, 12) line 3 = line 2 × the top rate (5.5% / 6% / 6%), then line 4 = rate
schedule tax on line 2, line 5 = 3 − 4, line 6 = line 1 − the status threshold
($107,650), line 7 = line 6 ÷ $50,000 rounded to 4 decimals, line 8 = line 5 ×
line 7, line 9 = line 4 + line 8. For the "recapture" sheets (3, 8, 13) line 3 =
rate schedule tax on line 2, lines 4-5 = recapture base / incremental benefit,
line 6 = line 1 − the bracket floor ($323,200 / $215,400 / $269,300), line 7 =
lesser of line 6 or $50,000, line 8 = line 7 ÷ $50,000 rounded to 4 decimals,
line 9 = line 5 × line 8, line 10 = lines 3 + 4 + 9. Both end "Enter here and on
line 39."

Worksheet 7 and 12 line 3 carry a Stop: "(Stop: If the line 1 amount is $157,650
or more, skip lines 4 through 8 and enter the line 3 amount on line 9)". This
bites N8 (line 1 = 160,000): lines 4-8 are not filled and line 9 = line 3.

## 6. Line 40 — NYS household credit

IT-201-I (2025) p.12: "If you marked the Yes box at item C on the front of Form
IT-201, you do not qualify for this credit … If you marked No, use the
appropriate table (1, 2, or 3)". Item C = No in every scenario. The credit is
keyed to **federal adjusted gross income** ("Note 1 For most taxpayers, federal
adjusted gross income is the amount from Form IT-201, line 19", p.13).

Table 1 (Single), p.12: `over 7,000, but not over 20,000 … 45`; `over 28,000 …
No credit is allowed`. Table 2 (MFJ, HOH, QSS), p.12, last row: `32,000 … No
credit is allowed; do not make an entry on Form IT-201, line 40.`

Only N12 (Single, federal AGI 16,000) is inside a table: table 1 row
"7,000 … 20,000 … 45" → line 40 = 45. Every other scenario has federal AGI above
the table ceiling (28,000 Single / 32,000 all other statuses) → 0.

## 7. Lines 43, 44, 45, 46

Form IT-201 p.3: "43 Add lines 40, 41, and 42"; "44 Subtract line 43 from line 39
(if line 43 is more than line 39, enter 0)"; "45 Net other NYS taxes (Form
IT-201-ATT, line 30)"; "46 Total New York State taxes (add lines 44 and 45)".
Lines 41 and 42 are 0 (no credits but the household credit), line 45 is 0 by
assumption, so line 43 = line 40 and line 46 = line 44 = line 39 − line 40
(floored at 0).

## 8. The tax table actually used (N12 only)

`9ab6b0c1-it201i-2025.htm.html`, section "2025 New York State Tax Table":
"If your New York adjusted gross income, Form IT-201, line 33 is more than
$107,650, you cannot use these tables." Columns: "At least | But less than |
Single or Married filing separately | Married filing jointly* | Head of a
household". The row used:

```
At least 8,000   But less than 8,050   321   321   321
```

(immediately preceded by `7,950 | 8,000 | 319 | 319 | 319`). Line 38 = 8,000 is
"at least 8,000", so the $321 row applies, not $319.

No 2024 scenario reaches the 2024 tax table (N9 has line 38 = 70,000 ≥ 65,000 →
rate schedule; N2/N4/N7/N11 have line 33 > 107,650 → worksheets).

## 9. Rounding

The only rounding rule in the instructions is the general entry rule, IT-201-I
(2025) p.2 "Entering whole dollar amounts" (identical at 2024 p.2):

> "When you enter amounts on your return, enter whole dollar amounts only. This
> includes amounts on any credit forms, schedules, or other forms you submit with
> your New York State return. Do not enter any cent amounts. We preprinted the
> zeros in that box. Instead, round cents to the nearest dollar using the
> following rules: • Drop amounts that are less than 50 cents. For example,
> $1.39 becomes $1. • Increase amounts that are 50 cents or more to the next
> dollar. For example, $2.50 becomes $3."

The tax computation worksheets order exactly one intermediate rounding, e.g.
IT-201-I (2025) p.34 worksheet 1 line 7: "Divide line 6 by $50,000 and round the
result to the fourth decimal place" (same order at line 8 of worksheets 3, 8, 13).

**There is no instruction anywhere in the provided documents that rounds the other
worksheet lines, nor one that rounds the line 9 / line 10 worksheet result before
it is entered on line 39** — only the general "round cents to the nearest dollar"
rule applies to the amount actually entered on line 39. Accordingly:

* lines 1, 2, 4, 5, 6 (and 4, 5 of the recapture sheets) are reported exactly as
  computed (whole dollars, except where a percentage produces cents);
* line 3 and the other percentage lines are carried unrounded to the cent;
* line 7 (flat sheets) / line 8 (recapture sheets) is rounded to 4 decimals as
  the worksheet orders;
* line 8/9 (flat) or 9/10 (recapture) are carried unrounded, and only the line 39
  entry is rounded to a whole dollar, half-cent up, per p.2.

Because the general rule already tells us to round line 39, no "both ways" line
39 alternates are needed for rounding; every case's arithmetic string shows the
exact pre-rounding value (e.g. N1: 5,973.3775 → 5,973; N6: 21,879.592 → 21,880;
N9: 3,685.50 → 3,686).

## 10. Case-by-case results

| # | Year | Status | fed AGI | 19 | 33 | 34 | 35 | 36 | 37=38 | method | 39 | 40 | 43 | 44 | 46 |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| N1 | 2025 | MFJ | 130,000 | 130,000 | 130,000 | 16,050 | 113,950 | 2,000 | 111,950 | ws 1 | 5,973 | 0 | 0 | 5,973 | 5,973 |
| N2 | 2024 | MFJ | 130,000 | 130,000 | 130,000 | 16,050 | 113,950 | 2 | 113,948 | ws 1 | 6,083 | 0 | 0 | 6,083 | 6,083 |
| N3 | 2025 | Single | 120,000 | 120,000 | 120,000 | 8,000 | 112,000 | 0 | 112,000 | ws 7 | 6,292 | 0 | 0 | 6,292 | 6,292 |
| N4 | 2024 | HOH | 140,000 | 140,000 | 140,000 | 11,200 | 128,800 | 1 | 128,799 | ws 12 | 7,450 | 0 | 0 | 7,450 | 7,450 |
| N5 | 2025 | Single | 400,000 | 400,000 | 400,000 | 8,000 | 392,000 | 0 | 392,000 | ws 8 | 26,852 | 0 | 0 | 26,852 | 26,852 |
| N6 | 2025 | MFJ | 360,000 | 360,000 | 360,000 | 30,000 | 330,000 | 0 | 330,000 | ws 3 | 21,880 | 0 | 0 | 21,880 | 21,880 |
| N7 | 2024 | HOH | 300,000 | 300,000 | 300,000 | 11,200 | 288,800 | 1 | 288,799 | ws 13 | 18,899 | 0 | 0 | 18,899 | 18,899 |
| N8 | 2025 | Single | 160,000 | 160,000 | 160,000 | 8,000 | 152,000 | 0 | 152,000 | ws 7 (Stop) | 9,120 | 0 | 0 | 9,120 | 9,120 |
| N9 | 2024 | Single | 90,000 | 90,000 | 90,000 | 20,000 | 70,000 | 0 | 70,000 | rate sched. | 3,686 | 0 | 0 | 3,686 | 3,686 |
| N10 | 2025 | MFJ | 100,000 | 100,000 | 100,000 | 16,050 | 83,950 | 3,000 | 80,950 | rate sched. | 4,120 | 0 | 0 | 4,120 | 4,120 |
| N11 | 2024 | QSS | 115,000 | 115,000 | 115,000 | 16,050 | 98,950 | 1 | 98,949 | ws 1 | 5,159 | 0 | 0 | 5,159 | 5,159 |
| N12 | 2025 | Single | 16,000 | 16,000 | 16,000 | 8,000 | 8,000 | 0 | 8,000 | tax table | 321 | 45 | 45 | 276 | 276 |

Alternates for N2/N4/N7/N11 under the count × $1,000 reading of 2024 line 36:
N2 → line 36 = 2,000, line 37 = 38 = 111,950, line 39 = 5,973;
N4 → 1,000 / 127,800 / 7,390; N7 → 1,000 / 287,800 / 18,831;
N11 → 1,000 / 97,950 / 5,104.

## 11. What the documents do not settle

1. **2024 line 36 value** (count vs count × $1,000) — see section 3; the 2024 form
   and instructions contradict themselves, and nothing else in `/sources`
   resolves it. Both readings are reported.
2. **Rounding of worksheet intermediate lines** — the instructions say nothing
   about rounding lines 3-6, 8, 9 (or 9, 10); only the 4-decimal rounding of the
   phase-out ratio is stated. The primary answers carry them unrounded and round
   only line 39 under the p.2 whole-dollar rule. This choice can move line 39 by
   at most a dollar (it moves none of the twelve cases relative to rounding
   worksheet lines to the cent first, except that N6's 21,879.592 would still be
   21,880 and N9/N10's .50/.75 results are schedule results, not worksheet
   results).
