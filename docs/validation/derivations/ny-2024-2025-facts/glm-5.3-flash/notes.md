# Notes — NY Form IT-201, tax years 2024 and 2025

Sources used (all in /sources, URLs and SHA-256 in /sources/INDEX.md):

- `dc1562c7-it201_2024_fill_in.pdf` — Form IT-201 (2024)
- `cfe63039-it201_2025_fill_in.pdf` — Form IT-201 (2025)
- `19113ba3-it201i_2024.pdf` — Instructions for Form IT-201 (2024), cited as "IT-201-I (2024)"
- `29489d6e-it201i_2025.pdf` — Instructions for Form IT-201 (2025), cited as "IT-201-I (2025)"
- `d57c881e-it201i-2024.htm.html` (URL …/it201i-2024.htm) — 2024 New York State Tax Table (and NYC tables)
- `9ab6b0c1-it201i-2025.htm-nys.html` (URL …/it201i-2025.htm) — 2025 New York State Tax Table (and NYC tables)

## 1. Overview of the computation chain (both years, Form IT-201, page 2–3)

- Line 19 Federal adjusted gross income = wages (W-2 box 1). Federal-tax-exempt municipal-bond
  interest is not in federal AGI (given as common fact on the task; the 1040s in /sources are
  consistent — tax-exempt interest is reported on federal Form 1040, line 2a, which is
  not included in line 9 AGI).
- Line 24 "Add lines 19 through 23" (Form IT-201 (2024), p. 2, line 24; same wording for 2025).
- Line 33 "New York adjusted gross income (subtract line 32 from line 24)" (Form IT-201, p. 2, line 33).
  All scenario subtractions are 0, so line 33 = line 24.
- Line 34: standard deduction from the standard deduction table — "Head of household (with
  qualifying person) …… 11,200"; single (item C marked No) 8,000; married filing joint return
  16,050 (IT-201-I (2024), p. 11, "New York State standard deduction table"; identical table and
  amounts in IT-201-I (2025), p. 11). Nobody itemizes ("For greater tax savings, enter the larger
  of the Standard or Itemized deduction on line 34" — the standard deduction is taken).
- Line 36: 2024 form: "Dependent exemptions (enter the number of dependents listed in item H)";
  IT-201-I (2024), p. 11: "The value of each New York State dependent exemption is $1,000. Enter
  on line 36 the number of your dependents listed on Form IT-201, item H…". 2025 form: "Dependent
  exemption amount (multiply the number of dependents listed in item H by 1,000)"; IT-201-I
  (2025), p. 11: "The value of each New York State dependent exemption is $1,000. Multiply the
  number of your dependents listed on Form IT-201, item H … by 1,000, and enter the amount on
  line 36."
- Lines 37/38: "Subtract line 36 from line 35. The result is your taxable income. Enter this
  amount on both line 37 and line 38." (IT-201-I (2024), p. 11; identical in IT-201-I (2025), p. 11.)
  ⚠ See "Known inconsistency" (§7) about the 2024 line-36 wording.
- Line 44: "Subtract line 43 from line 39 (if line 43 is more than line 39, leave blank)" where
  line 43 "Add lines 40, 41, and 42" (Form IT-201 (2024), p. 3, lines 43–44). All scenario credits
  other than line 40 are 0, so line 44 = line 39 − line 40.
- Line 46: "Total New York State taxes (add lines 44 and 45)" (Form IT-201 (2024), p. 3, line 46).
  Line 45 (net other NYS taxes) is 0 → line 46 = line 44.

## 2. Additions, lines 20 and 21 (quoted rules)

IT-201-I (2024), p. 7 (Line 20 header block) and IT-201-I (2025), p. 7:

> "Line 20: Interest income on state and local bonds and obligations — Do you have interest
> income from state and local bonds and obligations from states other than New York State or its
> local governments? • If Yes, enter any such interest income that you received or that was
> credited to you during 2024 that was not included in your federal adjusted gross income. This
> includes interest income on: – state and local bonds, – interest and dividend income from
> tax-exempt bond mutual funds, and – tax-exempt money market funds that invest in obligations of
> states other than New York."

(the word is "2024" for the 2024 instructions; "2025" in theirs). So interest on bonds of New
York State, a New York county/city, etc. is **not** added (NYS and its local governments are
excluded), while interest on bonds of any other state or locality **is** added on line 20. No
interest on U.S. government bonds exists in any scenario, so line 28 stays 0.

IT-201-I (2024), p. 8 (Line 21):

> "Line 21: Public employees 414(h) retirement contributions — Are you a public employee of New
> York State or its local governments? • If Yes, enter the amount of 414(h) retirement
> contributions, if shown on any wage and tax statement, federal Form W-2, if you are: – a member
> of the New York State and Local Retirement Systems, … Do not enter contributions to a section
> 401(k) deferred arrangement, section 403(b) annuity, or section 457 deferred compensation plan."

(The task's common fact identifies the filers as New York State public employees with §414(h)
retirement contributions shown in W-2 box 14, not included in box 1.)

## 3. Line 39 — which method the instructions require

Identical wording both years (IT-201-I (2024), p. 12; IT-201-I (2025), p. 12), "Line 39 – New
York State tax":

> "Is line 33 (your New York adjusted gross income) $107,650 or less?
> • If Yes, find your New York State tax using the 2024 [2025] New York State Tax Table (visit
>   www.tax.ny.gov and search: table); or if line 38 is $65,000 or more, use the New York State
>   tax rate schedule below. Enter the tax due on line 39.
> • If No, see Tax computation – New York adjusted gross income of more than $107,650 below."

The NYS tax table itself says (Tax Table pages, e.g. 2025 htm):

> "If your New York adjusted gross income, Form IT-201, line 33 is more than $107,650, you cannot
> use these tables." and "$65,000 or more—compute your New York State tax using New York State
> tax rate schedule. If the amount on Form IT-201, line 33, is more than $107,650, see Tax
> computation – New York adjusted gross income of more than $107,650."

So, by scenario:
- line 38 < $65,000 and line 33 ≤ $107,650 → 2024/2025 **New York State Tax Table**;
- line 38 ≥ $65,000 and line 33 ≤ $107,650 → **New York State tax rate schedule**
  (IT-201-I, p. 33);
- line 33 > $107,650 → **tax computation worksheet** for the filing status (IT-201-I, pp. 34–39).

### Tax table rows used (quoted)

2024 table (/sources/d57c881e-it201i-2024.htm.html, "2024 New York State Tax Table"):

> "At least 33,200 — But less than 33,250 — Single or Married filing separately 1,663 —
> Married filing jointly 1,495 — Head of a household 1,579."

2025 table (/sources/9ab6b0c1-it201i-2025.htm-nys.html, "2025 New York State Tax Table"):

> "At least 35,950 — But less than 36,000 — Single 1,814 — Married filing jointly 1,646 —
> Head of a household 1,730."
> "At least 49,000 — But less than 49,050 — Single 2,532 — Married filing jointly 2,364 —
> Head of a household 2,448."
> "At least 55,000 — But less than 55,050 — Single 2,862 — Married filing jointly 2,694 —
> Head of a household 2,778."

Example line printed with the table: "A married couple … their taxable income on line 38 is
$38,275 … the amount shown where the income line and filing status column meet is $1,773. This is
the tax amount they must write on Form IT-201, line 39."

### Tax rate schedule rows used (both years' schedules are identical; IT-201-I, p. 33)

> "Single and married filing separately — If line 38 is: over $80,650 but not over $215,400 →
> 4,271 plus 6% of the excess over $80,650."
> "Married filing jointly and qualifying surviving spouse — If line 38 is: over $27,900 but not
> over $161,550 → 1,202 plus 5.5% of the excess over $27,900."

### Tax computation worksheets used

- F4 (2024, MFJ): **Tax computation worksheet 1** — "If your New York adjusted gross income
  (line 33) is more than $107,650, but not more than $25,000,000, and your taxable income (line
  38) is $161,550 or less, then you must calculate your tax using this worksheet." Lines:
  1 AGI; 2 taxable income; 3 "Multiply line 2 by 5.5% (.055) (Stop: If the line 1 amount is
  $157,650 or more, skip lines 4 through 8 and enter the line 3 amount on line 9)"; 4 "Enter
  your New York State tax on the line 2 amount from the New York State tax rate schedule";
  5 "Subtract line 4 from line 3"; 6 "Enter the excess of line 1 over $107,650"; 7 "Divide line
  6 by $50,000 and round the result to the fourth decimal place"; 8 "Multiply line 5 by line 7";
  9 "Add lines 4 and 8 … Enter here and on line 39." (IT-201-I (2024), p. 34.)
- F6 (2024, HoH): **Tax computation worksheet 12** — same structure but line 3 is
  "Multiply line 2 by 6% (.06) (Stop: If the line 1 amount is $157,650 or more, skip lines 4
  through 8 and enter the line 3 amount on line 9)" (HoH, taxable income $269,300 or less).
  (IT-201-I (2024), p. 38.)
- F7 (2025, Single): **Tax computation worksheet 7** — same as worksheet 1's structure; line 3
  "Multiply line 2 by 6% (0.06) (Stop: If the line 1 amount is $157,650 or more, skip lines 4
  through 8 and enter the line 3 amount on line 9)". (IT-201-I (2025), p. 36.)

## 4. Line 40 — New York State household credit (both years)

IT-201-I (2024), p. 12 and IT-201-I (2025), p. 12: "If you marked No, use the appropriate table
(1, 2, or 3)… • Filing status (A) only (Single): Use New York State household credit table 1";
"(D) 85 or more". Table 1: "If your federal adjusted gross income is over $28,000 → No credit is
allowed; do not make an entry on Form IT-201, line 40." Table 2: over $32,000 → no credit. Note 1
says the credit is keyed to federal AGI (line 19), not NY AGI:

> "Note 1 For most taxpayers, federal adjusted gross income is the amount from Form IT-201,
> line 19. …"

Every scenario's federal AGI (line 19) is at least $28,000 (Single) / $32,000 (others), so line
40 = 0 in all scenarios.

## 5. Rounding (quoted, with pages)

IT-201-I (2024) p. 3 and IT-201-I (2025) p. 3, "Entering whole dollar amounts":

> "When you enter amounts on your return, enter whole dollar amounts only. … Do not enter any
> cent amounts. We preprinted the zeros in that box. Instead, round cents to the nearest dollar
> using the following rules: • Drop amounts that are less than 50 cents. For example, $1.39
> becomes $1. • Increase amounts that are 50 cents or more to the next dollar. For example,
> $2.50 becomes $3."

The only rounding instruction specific to worksheet computation is on each worksheet's line 7:

> "Divide line 6 [line 7 on wksht?] — Divide line 6 by $50,000 and round the result to the fourth
> decimal place."

There is **no separate instruction** on rounding the line 39 amount produced by the rate schedule
or the worksheet's final "Enter here and on line 39" result; the general whole-dollar/round-cents
rule on p. 3 is the only rounding instruction available. It was applied to line 39 (and hence
lines 44 and 46). Where the line-39 result had cents below $0.50, both "round to nearest" and
truncation give the same integer except in scenario F6 — see alternates there.

## 6. Scenario computations (all amounts whole dollars unless noted)

Common: additions 20/21 as applicable; subtractions all 0.

### F1 — 2025, Single, wages 80,000; tax-exempt interest 10,000 (all Ohio bonds)
- 19 = 80,000 (tax-exempt interest is not in federal AGI)
- 20 = 10,000 (Ohio bonds → line-20 addition); 21 = 0; 24 = 90,000; 33 = 90,000
- 34 = 8,000; 35 = 82,000; 36 = 0; 37 = 38 = 82,000
- 39: line 33 (90,000) ≤ 107,650 but line 38 (82,000) ≥ 65,000 → rate schedule, Single:
  4,271 + 6% × (82,000 − 80,650) = 4,271 + 6% × 1,350 = 4,271 + 81.00 = 4,352.00 → 4,352
- 40 = 0 (fed AGI 80,000 > 28,000, table 1); 44 = 4,352; 45 = 0; 46 = 4,352

### F2 — 2024, Single, wages 40,000; tax-exempt interest 3,000 (NJ city 1,200; NY State 1,800)
- 19 = 40,000; 20 = 1,200 (NJ-city bonds; NY-State bonds exempt); 21 = 0; 24 = 41,200; 33 = 41,200
- 34 = 8,000; 35 = 33,200; 36 = 0; 37 = 38 = 33,200
- 39: line 38 < 65,000 and line 33 ≤ 107,650 → tax table; row "At least 33,200, but less than
  33,250", Single = 1,663
- 40 = 0; 44 = 1,663; 46 = 1,663

### F3 — 2025, MFJ, wages 50,000; tax-exempt interest 2,000 (all California)
- 19 = 50,000; 20 = 2,000; 21 = 0; 24 = 52,000; 33 = 52,000
- 34 = 16,050; 35 = 35,950; 36 = 0; 37 = 38 = 35,950
- 39: tax table row "At least 35,950, but less than 36,000", Married filing jointly = 1,646
- 40 = 0; 44 = 1,646; 46 = 1,646

### F4 — 2024, MFJ, wages 150,000; tax-exempt interest 5,000 (Texas 2,000; NY county 3,000)
- 19 = 150,000; 20 = 2,000 (Texas only; NY-county bonds not added); 21 = 0; 24 = 152,000;
  33 = 152,000
- 34 = 16,050; 35 = 135,950; 36 = 0; 37 = 38 = 135,950
- 39: line 33 = 152,000 > 107,650 → worksheet 1:
  - w1 = 152,000; w2 = 135,950
  - w3 = .055 × 135,950 = 7,477.25
  - Stop rule: line 1 = 152,000 < 157,650, so lines 4–8 are not skipped
  - w4 = 1,202 + .055 × (135,950 − 27,900) = 1,202 + 5,942.75 = 7,144.75
  - w5 = 7,477.25 − 7,144.75 = 332.50
  - w6 = 152,000 − 107,650 = 44,350
  - w7 = 44,350 ÷ 50,000 = 0.8870
  - w8 = 332.50 × 0.8870 = 294.7475
  - w9 = 7,144.75 + 294.7475 = 7,439.4975 → line 39 = 7,439 (round cents; $0.4975 < $0.50)
- 40 = 0; 44 = 7,439; 46 = 7,439

### F5 — 2025, Single, wages 60,000; §414(h) contributions 3,000
- 19 = 60,000; 20 = 0; 21 = 3,000; 24 = 63,000; 33 = 63,000
- 34 = 8,000; 35 = 55,000; 36 = 0; 37 = 38 = 55,000
- 39: tax table row "At least 55,000, but less than 55,050", Single = 2,862
- 40 = 0; 44 = 2,862; 46 = 2,862

### F6 — 2024, HoH, wages 120,000; §414(h) 4,000; one dependent
- 19 = 120,000; 20 = 0; 21 = 4,000; 24 = 124,000; 33 = 124,000
- 34 = 11,200; 35 = 112,800
- 36 = 1,000 (see §7; the indicated 2024 amount: 1 dependent × $1,000)
- 37 = 38 = 111,800
- 39: line 33 = 124,000 > 107,650 → worksheet 12 (HoH):
  - w1 = 124,000; w2 = 111,800
  - w3 = .06 × 111,800 = 6,708.00
  - Stop rule: line 1 = 124,000 < 157,650 → continue
  - w4 = 901 + .055 × (111,800 − 20,900) = 901 + 4,999.50 = 5,900.50
  - w5 = 6,708.00 − 5,900.50 = 807.50
  - w6 = 124,000 − 107,650 = 16,350
  - w7 = 16,350 ÷ 50,000 = 0.3270
  - w8 = 807.50 × 0.3270 = 264.0525
  - w9 = 5,900.50 + 264.0525 = 6,164.5525 → line 39 = 6,165 (increase; $0.5525 ≥ $0.50)
- 40 = 0; 44 = 6,165; 46 = 6,165
- Alternate reading (line 36 entered as the count "1", i.e. 2024 form's literal parenthetical):
  37 = 38 = 112,799; w2 = 112,799; w3 = 6,767.94; w4 = 5,955.445; w5 = 812.495; w6 = 16,350;
  w7 = 0.3270; w8 = 265.685865; w9 = 6,221.130865 → line 39 = 6,221; line 44/46 = 6,221.

### F7 — 2025, Single, wages 100,000; §414(h) 5,000; tax-exempt interest 6,000 (Illinois 4,000; NYC 2,000)
- Line-20 rule adds interest from states "other than New York State or its local governments".
  Bonds of New York City are obligations of a **local government of New York State**, so the
  $2,000 NYC-bond interest is NOT added on line 20; only the $4,000 Illinois interest is:
- 19 = 100,000; 20 = 4,000; 21 = 5,000; 24 = 109,000; 33 = 109,000
- 34 = 8,000; 35 = 101,000; 36 = 0; 37 = 38 = 101,000
- 39: line 33 = 109,000 > 107,650 → worksheet 7 (Single; taxable ≤ 215,400):
  - w1 = 109,000; w2 = 101,000
  - w3 = .06 × 101,000 = 6,060.00
  - Stop: line 1 = 109,000 < 157,650 → continue
  - w4 = 4,271 + .06 × (101,000 − 80,650) = 4,271 + 1,221.00 = 5,492.00
  - w5 = 6,060 − 5,492 = 568.00
  - w6 = 109,000 − 107,650 = 1,350
  - w7 = 1,350 ÷ 50,000 = 0.0270
  - w8 = 568.00 × 0.0270 = 15.336
  - w9 = 5,492.00 + 15.336 = 5,507.336 → line 39 = 5,507 (drop $0.336)
- 40 = 0; 44 = 5,507; 46 = 5,507
- Alternate (rejected) reading, F7: if the NYC $2,000 were also treated as a line-20 addition,
  then 20 = 6,000, 24 = 111,000, 33 = 111,000, 35 = 37 = 38 = 103,000, w1 = 111,000,
  w2 = 103,000, w3 = 6,180, w4 = 4,271 + .06 × (103,000 − 80,650) = 5,612, w5 = 568,
  w6 = 3,350, w7 = 0.0670, w8 = 568 × 0.0670 = 38.056, w9 = 5,650.056 → 39 = 5,650; 46 = 5,650.
  This conflicts with the printed line-20 rule quoted in §2, so it is not primary; it is
  recorded in F7's `alternates`.

### F8 — 2024, MFJ, wages 90,000; §414(h) 2,500; tax-exempt interest 1,500 (all NY State bonds)
- 19 = 90,000; 20 = 0 (NY-State bonds are not added); 21 = 2,500; 24 = 92,500; 33 = 92,500
- 34 = 16,050; 35 = 76,450; 36 = 0; 37 = 38 = 76,450
- 39: line 33 = 92,500 ≤ 107,650; line 38 = 76,450 ≥ 65,000 → rate schedule, MFJ:
  1,202 + 5.5% × (76,450 − 27,900) = 1,202 + 2,670.25 = 3,872.25 → 3,872
- 40 = 0; 44 = 3,872; 46 = 3,872

## 7. Known inconsistency (2024 line 36) and uncertainties

- The 2024 documents are internally inconsistent about line 36. The 2024 form says
  "Dependent exemptions (enter the number of dependents listed in item H)" and IT-201-I (2024)
  p. 11 says "Enter on line 36 the number of your dependents…", yet line 37 is computed as
  "subtract line 36 from line 35" and the same page states "The value of each New York State
  dependent exemption is $1,000." The 2025 form resolves the same computation as "multiply the
  number of dependents listed in item H by 1,000". Primary treatment: line 36 = $1,000 per
  dependent (F6: 1,000), consistent with the $1,000 exemption value and with the 2025 form's
  explicit formula. The alternate (count) reading is recorded in F6's `alternates`.
- No instruction text tells filers how to round the line-39 result computed by the rate schedule
  or at the worksheets' "Enter here and on line 39" step beyond the general "round cents to the
  nearest dollar" rules quoted in §5. Only F6 is affected if truncation were used instead
  (6,164 vs 6,165); that reading is in F6's `alternates` as well.
