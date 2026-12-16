# CA Form 540 (2024, 2025) — blind derivation notes

All figures come only from the documents in `/sources`. Files are cited by their
INDEX.md filename, PDF page, or, for the HTML booklets/instruction pages, the named
section heading (HTML has no fixed pages).

## 1. Federal AGI → Form 540 line 13

Federal AGI is W-2 wages only (given common facts).

- **2024**: Form 1040 (2024), p1, line 11 — "Subtract line 10 from line 9. This is your
  adjusted gross income." (`0a7a5435-f1040--2024.pdf`)
- **2025**: Form 1040 (2025), p2, line 11b — "Amount from line 11a (adjusted gross
  income)"; line 11a, p1 — "Subtract line 10 from line 9. This is your adjusted gross
  income." (`3d31c226-f1040--2025.pdf`)
- Form 540 line 13 picks it up: 2024 "Enter federal adjusted gross income from federal
  Form 1040 or 1040-SR, line 11" (`7729c31d-2024-540.pdf`, p2); 2025 "... line 11b"
  (`3be81dcc-2025-540.pdf`, p2).

## 2. Lines 14–17 (Schedule CA adjustments)

Form 540 p2 (both years):

- line 14 = Schedule CA (540) Part I, line 27, column B.
- line 15 = line 13 − line 14; the printed line says "If less than zero, enter the
  result in parentheses. See instructions."
- line 16 = Schedule CA (540) Part I, line 27, column C.
- line 17 = "Combine line 15 and line 16."

The booklet gives the line 15 rule:
> "Subtract the amount on line 14 from the amount on line 13. Enter the result on
> line 15. If the amount on line 13 is less than zero, combine the amounts on line 13
> and line 14 and enter the result in parentheses. For example: "(12,325).""
> — 2024 Form 540 Booklet (`9db325be-2024-540-booklet.html`), "Line 15 – Subtotal";
> identical in 2025 booklet (`2856af24-2025-540-booklet.html`).

### Negative column totals (the governing rule)

Schedule CA (540) Instructions, Part I, "Line 27 – Total" — identical in both years
(`3914916d-2024-540-ca-instructions.html`; `60ab07e7-2025-540-ca-instructions.html`):

> "If column B is a negative number, transfer the amount as a positive number to
> Form 540, line 16.
> If column C is a negative number, transfer the amount as a positive number to
> Form 540, line 14."

Consequences applied:

- **A5** col B = −2,500 → line 14 = 0, line 16 = +2,500.
- **A7** col C = −3,000 → line 16 = 0, line 14 = +3,000.
- **A6** col B = +50,000 (not negative) → line 14 = 50,000, so line 15 = −10,000
  (entered as "(10,000)"; reported as −10000). Line 17 = −10,000; line 19 is floored.

## 3. Line 18 — standard deduction

Form 540 p2 preprinted amounts and the booklet "Line 18 – California Itemized
Deductions or California Standard Deduction":

| Status | 2024 | 2025 |
|---|---:|---:|
| Single / MFS | $5,540 | $5,706 |
| MFJ, HOH, QSS/RDP | $11,080 | $11,412 |

"Enter the larger of" itemized deductions or the standard deduction. Common facts say
the standard deduction is used, so line 18 is the chart amount (itemized = 0).

## 4. Line 19 — taxable income

Form 540 p2: "Subtract line 18 from line 17. This is your taxable income. If less than
zero, enter -0-." Thus A6 (−15,540) becomes 0.

## 5. Line 31 — tax: Tax Table vs Rate Schedule

2024 booklet "Line 31 – Tax":
> "Tax Table – If your taxable income on line 19 is $100,000 or less, use the tax
> table. Use the correct filing status column in the tax table.
> Tax Rate Schedules – If your taxable income on line 19 is over $100,000, use the tax
> rate schedule for your filing status."

2025 booklet has identical wording. The rate-schedule PDFs repeat: "Use only if your
taxable income on Form 540, line 19 is more than $100,000. If $100,000 or less, use
the Tax Table."

Table column order (headers on every table page): **1 Or 3** (Single / MFS),
**2 Or 5** (MFJ / QSS), **4** (HOH).

| Case | Taxable income | Method | Row / bracket | Tax |
|---|---:|---|---|---:|
| A1 | 68,294 | 2025 Tax Table, status 1 | 68,251–68,350, col "1 Or 3" = 2,848 | 2,848 |
| A2 | 83,294 | 2025 Tax Table, status 1 | 83,251–83,350, col "1 Or 3" = 4,186 | 4,186 |
| A3 | 122,920 | 2024 Schedule Y (MFJ) | 111,732–141,212 | 4,754 |
| A4 | 346,496 | 2025 Schedule X (Single) | 72,724–371,479 | 28,663 |
| A5 | 51,088 | 2025 Tax Table, status 4 | 51,051–51,150, col "4" = 800 | 800 |
| A7 | 81,460 | 2024 Tax Table, status 1 | 81,451–81,550, col "1 Or 3" = 4,122 | 4,122 |

Rate-schedule arithmetic and rounding (see "How to Figure Tax Using the ... California
Tax Rate Schedules", Step 4): "They multiply the result from Step 2 by the percentage
for their range ... They round the amount from Step 3 to two decimals (if necessary)
and add it to the tax amount for their income range. After rounding the result, they
will enter $4,920 on Form 540, line 31." (The example yields 4,920.48 → 4,920.)

- A3: 3,859.04 + 0.08 × 11,188 = 3,859.04 + 895.04 = **4,754.08 → 4,754**.
- A4: 3,201.97 + 0.093 × 273,772 = 3,201.97 + 25,460.796 = **28,662.766 → 28,663**.

## 6. Line 32 — exemption credits and the AGI Limitation Worksheet

Form 540 p2 line 32: "Exemption credits. Enter the amount from line 11. If your federal
AGI is more than [$244,857 (2024) / $252,203 (2025)], see instructions."

Booklet "Line 32 – Exemption Credits" thresholds:

| Status | 2024 | 2025 |
|---|---:|---:|
| Single / MFS | $244,857 | $252,203 |
| MFJ / QSS | $489,719 | $504,411 |
| HOH | $367,291 | $378,310 |

None of the six AGIs exceed the applicable threshold, so **no AGI Limitation Worksheet
is required** in any case. In particular, A4's 2025 AGI is 252,202, which is *not more
than* 252,203.

Exemption amounts (preprinted on the forms):

| Line | 2024 | 2025 |
|---|---:|---:|
| 7 personal (each) | $149 | $153 |
| 8 blind | $149 | $153 |
| 9 senior | $149 | $153 |
| 10 dependent (each) | $461 | $475 |

Line 32 = line 11 = line 7 + line 8 + line 9 + line 10:
A1/A2/A4 = 153; A3 = 2×149 + 461 = 759; A5 = 153 + 475 = 628; A6/A7 = 149.

## 7. Lines 33, 35, 48, 62, 64

- line 33 = line 31 − line 32, "If less than zero, enter -0-" (A6: 0).
- line 34 = 0 (no Schedule G-1 / FTB 5870A); line 35 = line 33 + line 34.
- line 47 = 0 (no credits on lines 40–46 as given); line 48 = line 35 − line 47,
  "If less than zero, enter -0-".
- line 61 = 0 (given: no AMT per Schedule P).
- line 63 = 0 (given).
- line 62: 2024 "Mental Health Services Tax" / 2025 "Behavioral Health Services Tax":
  > "If your taxable income is more than $1,000,000, compute the ... Tax using whole
  > dollars only: Taxable income from Form 540, line 19. Less: $(1,000,000) ...
  > Tax rate – 1%: .01."
  All taxable incomes here are ≤ 1,000,000, so line 62 = 0 in every case.
- line 64 = line 48 + line 61 + line 62 + line 63.

## 8. Rounding choices

- Standard deduction and exemption amounts are whole dollars (preprinted).
- Tax Table amounts are read directly in whole dollars (no interpolation).
- Rate-schedule results: 8% and 9.3% products computed to full precision, final tax
  rounded to whole dollars as the schedule's Step 4 directs (4,754.08 → 4,754;
  28,662.766 → 28,663).
- All subtractions are exact integer dollars; no other rounding was needed.
- Negative line 15 (A6) is shown in parentheses on the form; JSON stores it as −10000.

## 9. Matters not fully settled by the documents

- **A6**: The form instructs parentheses for a negative line 15, but does not say how a
  negative line 17 should be displayed once line 19 is floored at -0-. Both
  "line 17 = −10,000" and "line 17 = 0" are consistent with the printed text; all lines
  from 19 onward are 0 either way. This is recorded in `alternates`/`uncertainties`.
- The Schedule CA Part I line 27 column B/C totals were supplied by the task and were
  not recomputed from individual adjustment items.
