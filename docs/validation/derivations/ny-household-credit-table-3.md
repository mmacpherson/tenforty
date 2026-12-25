# New York household credit table 3 (married filing separately), 2018-2025

Evidence kind: **published table rows** (the line 40 amounts) and an
**independent derivation** (the whole returns at the end). Transcribed from the
sources below by a Claude Code agent session on 2026-12-24 (tenforty-nbxb),
before either backend was run on any table 3 cell. Used by
`tests/parity/backend_parity_test.py` (OTS strict xfails and controls) and
`tests/ny_household_credit_test.py` (graph whole returns).

## Sources

Retrieved 2026-12-24 (UTC) with `curl -A curl/8`.

| Year | Document | Table 3 on | SHA-256 |
|---|---|---|---|
| 2018 | https://www.tax.ny.gov/pdf/2018/inc/it201i_2018.pdf | PDF p. 22; notes p. 23 | `5621df1fd34d0e17dc3e13ad29e7c870e759343244053f5fab937df8b86d81cd` |
| 2019 | https://www.tax.ny.gov/pdf/2019/inc/it201i_2019.pdf | PDF p. 22; notes p. 23 | `0e8561940c1c2e62e07c4ab2e7fcff5d31930eb886a794eddf64d46d6d27bd7f` |
| 2020 | https://www.tax.ny.gov/pdf/2020/inc/it201i_2020.pdf | PDF p. 22; notes p. 23 | `0888dde5879a442ecd3e1d30fab7e3c5598ee1fb55768fcc00627704b3cb42df` |
| 2021 | https://www.tax.ny.gov/pdf/2021/inc/it201i_2021.pdf | PDF p. 20; notes p. 21 | `b9afb293d539869c7eeaa5e4a0802cbdcd6afcbb21c78d87b28db176be21e510` |
| 2022 | https://www.tax.ny.gov/pdf/2022/printable-pdfs/inc/it201i-2022.pdf | PDF p. 15, notes on the same page | `a82a7674a3fda3ee732843f21a000177ebbcfb2cc03a039282b4727c90b5d5b2` |
| 2023 | https://www.tax.ny.gov/forms/html-instructions/2023/it/it201i-2023.htm (no PDF at the usual paths) | "Line 40" section | `e553d5db8af898a4750af1a3ca5abbe8b17f9ebce3d675abd1072e2a4f3202ed` |
| 2024 | https://www.tax.ny.gov/pdf/2024/inc/it201i_2024.pdf | PDF p. 12; notes p. 13 | `19113ba3858ed5e8716ef037f375f146688ef805f9b5fdca1290670725927fbe` |
| 2025 | https://www.tax.ny.gov/pdf/2025/inc/it201i_2025.pdf | PDF p. 12; notes p. 13 | `29489d6eed7529bc1388e57a5bf0814e6e6d94d02288c5c83a377d21e3773f72` |
| 2024 | NYS tax table, https://www.tax.ny.gov/pit/file/tax-tables/it201i-2024.htm | rows below | `7992fc2c7031ca99d5179e22051893ec98dd9050a4fedf22976b0c5259f97b54` |
| 2025 | NYS tax table, https://www.tax.ny.gov/pit/file/tax-tables/it201i-2025.htm | rows below | `63ca2d178ed4ec912a77fd24c312b9fecc650dc2dc5e5abffabd88bdff2569cd` |

The 2024 and 2025 hashes are the ones recorded in
[ny-household-credit-boundaries.md](ny-household-credit-boundaries.md).

## Table 3 as published

"New York State household credit table 3 (see Note 5) / Filing status ③ only
(Married filing separate return)". Column heading (2024 and 2025): "If your
federal adjusted gross income (see Note 4) total from both returns is:" and
"And the number of dependents (from both returns) listed on Form IT-201, item
H (Form IT-203, item I) plus one for you and one for your spouse is:". 2018 and
2019 say "federal AGI"; 2020-2022 say "recomputed federal AGI" (line 19a).
Rows are "Over / but not over"; the last column is "over 7 (see Note 3)".

| Over | But not over | 1 | 2 | 3 | 4 | 5 | 6 | 7 | over 7 |
|---|---|---|---|---|---|---|---|---|---|
| $ (see Note 2) | $5,000 | $45 | 53 | 60 | 68 | 75 | 83 | 90 | 8 |
| 5,000 | 6,000 | 38 | 45 | 53 | 60 | 68 | 75 | 83 | 8 |
| 6,000 | 7,000 | 33 | 40 | 48 | 55 | 63 | 70 | 78 | 8 |
| 7,000 | 20,000 | 30 | 38 | 45 | 53 | 60 | 68 | 75 | 8 |
| 20,000 | 22,000 | 30 | 35 | 40 | 45 | 50 | 55 | 60 | 5 |
| 22,000 | 25,000 | 25 | 30 | 35 | 40 | 45 | 50 | 55 | 5 |
| 25,000 | 28,000 | 20 | 23 | 25 | 28 | 30 | 33 | 35 | 3 |
| 28,000 | 32,000 | 10 | 13 | 15 | 18 | 20 | 23 | 25 | 3 |
| 32,000 | | "No credit is allowed; do not make an entry on Form IT-201, line 40." | | | | | | | |

Every row and column above is printed identically in all eight years.

Notes (2025 wording, p. 13; the earlier years differ only as stated):

- Note 2: "This amount could be 0 or a negative amount."
- Note 3: "For each individual over 7, add the amount in this column to the
  column 7 amount."
- Note 4: "For most taxpayers, federal adjusted gross income is the amount from
  Form IT-201, line 19 (or Form IT-203, line 19, Federal amount column).
  However, if on your NYS returns you or your spouse entered special condition
  code A6 (for Build America Bond interest), federal adjusted gross income is
  the line 19 amount minus any Build America Bond interest that was included in
  the line 19 amount. If your spouse was not required to file a New York State
  return, use your spouse's federal adjusted gross income as reported on their
  federal return (minus any Build America Bond interest included in that
  amount)." 2020-2022 say "recomputed federal AGI ... line 19a".
- Note 5: "The credit amounts have been rounded." 2018-2020 add "(see page 5)",
  where the rounding rule is "drop amounts below 50 cents and increase amounts
  from 50 to 99 cents to the next dollar".

How the separate credit is split: the instructions do not halve anything on
the return. Each spouse enters the table 3 amount for the combined federal AGI
and the combined household. The printed amounts are table 2's halved and
rounded half up (for example 105 / 2 = 52.5, printed 53), and the over-7
column is table 2's (15, 10, 5) halved and rounded (8, 5, 3), so beyond seven
people table 3 adds $8, $5 or $3 a person to column 7, not half of table 2's
total.

Column 1 is printed but no separate household reaches it: the count always
includes "one for you and one for your spouse", so it is at least 2.

## OpenTaxSolver's table 3, cell by cell

OTS's line 40 block (`taxsolve_NY_IT201_<year>.c`, the married filing
separately `else` branch; 2025 lines 1560-1567, 2024 lines 1561-1568; the
identical text in every release from 2018, and in both live amalgamations)
computes each row as a base plus a per-person step from column 1, with
`Exemptions` as the column:

```c
    if (L[19] <  5000.0) L[40] = 45.0 + 8.0 * (Exemptions-1); else
    if (L[19] <  6000.0) L[40] = 37.5 + 8.0 * (Exemptions-1); else
    if (L[19] <  7000.0) L[40] = 32.5 + 8.0 * (Exemptions-1); else
    if (L[19] < 20000.0) L[40] = 30.0 + 8.0 * (Exemptions-1); else
    if (L[19] < 22000.0) L[40] = 30.0 + 5.0 * (Exemptions-1); else
    if (L[19] < 25000.0) L[40] = 25.0 + 5.0 * (Exemptions-1); else
    if (L[19] < 28000.0) L[40] = 20.0 + 3.0 * (Exemptions-1); else
    if (L[19] < 32000.0) L[40] = 10.0 + 3.0 * (Exemptions-1); else  L[40] = 0.0;
```

The published table is table 2 halved and rounded cell by cell, so its steps
alternate (for example 45, 53, 60, 68: +8, +7, +8); OTS's steps are always the
rounded step of the over-7 column. OTS minus published, columns 2-7 and two
over-7 columns (8 and 9 people), for every year 2018-2025:

| Row (federal AGI) | 2 | 3 | 4 | 5 | 6 | 7 | 8 | 9 |
|---|---|---|---|---|---|---|---|---|
| up to $5,000 | 0 | +1 (61 v 60) | +1 (69 v 68) | +2 (77 v 75) | +2 (85 v 83) | +3 (93 v 90) | +3 (101 v 98) | +3 (109 v 106) |
| $5,000-6,000 | +0.5 (45.5 v 45) | +0.5 (53.5 v 53) | +1.5 (61.5 v 60) | +1.5 (69.5 v 68) | +2.5 (77.5 v 75) | +2.5 (85.5 v 83) | +2.5 (93.5 v 91) | +2.5 (101.5 v 99) |
| $6,000-7,000 | +0.5 (40.5 v 40) | +0.5 (48.5 v 48) | +1.5 (56.5 v 55) | +1.5 (64.5 v 63) | +2.5 (72.5 v 70) | +2.5 (80.5 v 78) | +2.5 (88.5 v 86) | +2.5 (96.5 v 94) |
| $7,000-20,000 | 0 | +1 (46 v 45) | +1 (54 v 53) | +2 (62 v 60) | +2 (70 v 68) | +3 (78 v 75) | +3 (86 v 83) | +3 (94 v 91) |
| $20,000-22,000 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| $22,000-25,000 | 0 | 0 | 0 | 0 | 0 | 0 | 0 | 0 |
| $25,000-28,000 | 0 | +1 (26 v 25) | +1 (29 v 28) | +2 (32 v 30) | +2 (35 v 33) | +3 (38 v 35) | +3 (41 v 38) | +3 (44 v 41) |
| $28,000-32,000 | 0 | +1 (16 v 15) | +1 (19 v 18) | +2 (22 v 20) | +2 (25 v 23) | +3 (28 v 25) | +3 (31 v 28) | +3 (34 v 31) |

Of the 48 printed cells a separate household can reach (columns 2-7), 32
differ and 16 agree; every over-7 cell differs in the six rows whose
amounts were rounded. In column 1, which no separate household reaches, OTS
also gives $37.50 and $32.50 for the printed $38 and $33. Where they differ
OTS's credit is the larger, by the amount in the cell above.

Confirmed by running OTS (`tenforty.core.evaluate_form`, `Status Married/Sep`,
`Exemptions` 1-9, `L36` 0, wages at $4,000, $5,500, $6,500, $13,000, $21,000, $23,500,
$26,500 and $30,000, clear of every row ceiling so report 28 does not enter):
line 40 is exactly the formula above in every year 2018-2025.

Not part of this finding, and recorded elsewhere: the `<` comparisons
(report 28); OTS keys the table on the filer's own `L[19]`, with no input for
the spouse's federal AGI that Note 4 adds; and tenforty's OTS input map never
sets `Exemptions` (MAP-NY-EXEMPTIONS, tenforty-r91.5), so a typed
`backend="ots"` separate return gets OTS's formula at `Exemptions` 0 (for
example $22 at $13,000), which is no table 3 cell.

## Whole returns (2024 and 2025)

Married filing separately, no dependents of the filer's own, the spouse's
federal AGI $0, so table 3's income is the filer's wages and the household is
two plus the spouse's dependents. Standard deduction $8,000 (p. 11). Line 21
public employee 414(h) contributions raise New York AGI while federal AGI, which
picks the row, stays at wages: they give the low rows positive taxable income.
Line 39 is the NYS tax table row ("Single or Married filing separately"
column), identical in 2024 and 2025. Line 46 = line 39 - line 40 (lines 41,
42 and 45 are 0).

| Wages | 414(h) | Household | Line 38 | Tax table row | Line 39 | Line 40 (table 3) | Line 46 | OTS line 40 |
|---|---|---|---|---|---|---|---|---|
| 4,000 | 10,000 | 3 | 6,000 | 6,000-6,050 | 241 | 60 | 181 | 61 |
| 5,500 | 10,000 | 2 | 7,500 | 7,500-7,550 | 301 | 45 | 256 | 45.50 |
| 6,500 | 9,000 | 4 | 7,500 | 7,500-7,550 | 301 | 55 | 246 | 56.50 |
| 13,000 | 0 | 5 | 5,000 | 5,000-5,050 | 201 | 60 | 141 | 62 |
| 26,500 | 0 | 7 | 18,500 | 18,500-18,550 | 854 | 35 | 819 | 38 |
| 30,000 | 0 | 9 | 22,000 | 22,000-22,050 | 1,047 | 25 + 2 x 3 = 31 | 1,016 | 34 |
| 21,000 | 0 | 4 | 13,000 | 13,000-13,050 | 554 | 45 | 509 | 45 (agrees) |

Row checks against the 2025 rate schedule at the row midpoint, rounded half
up: $5,025 x 4% = $201; $13,025: $340 + 4.5% x $3,200 + 5.25% x $1,325 =
$553.56, so $554; $18,525: $600 + 5.5% x $4,625 = $854.38, so $854;
$22,025: $600 + 5.5% x $8,125 = $1,046.88, so $1,047.

On OTS (through `evaluate_form` with `Exemptions` set and `L36` 0, wages
only) 2024 and 2025 line 46 is $139, $816 and $1,013 for the $13,000, $26,500 and $30,000
returns, against $141, $819 and $1,016, and $509 for the $21,000 control. The
tax is lower by the credit difference where line 39 exceeds both credits, and
unchanged where both credits cover the remaining tax.

`L36` is set to 0 explicitly in every OTS probe. Left unset, the 2018-2020
releases enter $2,000 of dependent exemptions on line 36 (line 38 $16,500 at
$26,500 of wages, against $18,500 from 2021), which leaves line 40 unchanged
but would shift line 38 and line 46.
