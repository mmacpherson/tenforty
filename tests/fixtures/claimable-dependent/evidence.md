# Filers who can be claimed as a dependent, federal 2018-2025

`cases.csv` is copied byte for byte from an independent derivation made on
2026-12-24 (sources retrieved 2026-12-25 UTC). The deriving agent worked only
from IRS publications: it read no tenforty code, ran no tenforty backend and
saw no tenforty output. Nothing in the file was produced or adjusted from
tenforty. The derivation's own check (`derive.py --verify`: VERIFY OK over
464 rows, 133 hand checks, 193 quoted snippets and 33 source hashes) passed,
and a tamper test made it fail. The conductor of this change reran that
verification and recomputed every row's standard deduction and taxable
income before the file was copied. The only change is line endings: the
derivation wrote CRLF, and the repository stores every text file with LF
(`.gitattributes`). Every byte between line endings is the derivation's
(source SHA-256, CRLF:
`142055f65a27765144719d6e18e44eebbdff2b4f7739e5df877ce438b71cbe53`; with LF:
`fb0c2c66724794b90ed4c8da81b985067c22502a820ca14c1f4a8897c21643da`).
`tests/claimable_dependent_fixture_test.py` checks both.

464 rows: 244 returns of a filer (or joint spouse) someone can claim as a
dependent and 220 not-claimable controls, one control per distinct status,
incomes and boxes. 58 rows a year: Single, Married filing jointly (one spouse
or both claimable), Married filing separately and Head of household; wages,
taxable interest and, for 2024-2025, Schedule C net profit; the age-65 or
blind box on Single rows. Every worksheet line, taxable income, tax and total
tax is a column.

## Evidence kinds

Every row is an **independent derivation** from the instructions. Where the
tax is not zero, the tax is a **published Tax Table row** (`tax_table_row`
names the row, column and page). There is no published worked example of
the worksheet in these sources.

- **Standard deduction**: the Standard Deduction Worksheet for Dependents in
  each year's Form 1040 instructions. Line 1 is earned income; line 2 is
  earned income plus the add-on if earned income is more than the test
  amount, otherwise the minimum; line 3 is the basic amount for the filing
  status; line 4a is the smaller of lines 2 and 3; line 4b is the age-65 and
  blind boxes at the per-box amount; line 4c = 4a + 4b.
- **Earned income**: the worksheet footnote ("the total of the amount(s) you
  reported on Form 1040 ... line 1z, and Schedule 1, lines 3, 6, 8r, 8t, and
  8u minus the amount, if any, on Schedule 1, line 15", 2022-2025 wording;
  each year's wording in the table below). On a joint return the derivation
  uses combined wages, its reading of "line 1z".
- **Self-employment rows (2024-2025)**: Schedule SE lines 2-13 and Form 8995,
  each multiplied line rounded to the cent half-up.
- **2025 age-65 rows**: the Schedule 1-A Part V senior deduction, which the
  instructions do not deny a dependent (p.110).

| Year | Worksheet page | Test X | Add-on A | Minimum M | Basic S/MFS, MFJ, HOH | Per box married / single-HOH | Form 8615 threshold | Earned income footnote |
|---|---|---|---|---|---|---|---|---|
| 2018 | p.35 | 700 | 350 | 1,050 | 12,000, 24,000, 18,000 | 1,300 / 1,600 | 2,100 | line 1; Schedule 1 lines 12 and 18, less line 27 |
| 2019 | p.30 | 750 | 350 | 1,100 | 12,200, 24,400, 18,350 | 1,300 / 1,650 | 2,200 | line 1; Schedule 1 lines 3 and 6, less line 14 |
| 2020 | p.33 | 750 | 350 | 1,100 | 12,400, 24,800, 18,650 | 1,300 / 1,650 | 2,200 | as 2019 |
| 2021 | p.33 | 750 | 350 | 1,100 | 12,550, 25,100, 18,800 | 1,350 / 1,700 | 2,200 | line 1; Schedule 1 lines 3 and 6, less line 15 |
| 2022 | p.34 | 750 | 400 | 1,150 | 12,950, 25,900, 19,400 | 1,400 / 1,750 | 2,300 | line 1z; Schedule 1 lines 3, 6, 8r, 8t, 8u, less line 15 |
| 2023 | p.34 | 850 | 400 | 1,250 | 13,850, 27,700, 20,800 | 1,500 / 1,850 | 2,500 | as 2022 |
| 2024 | p.34 | 850 | 450 | 1,300 | 14,600, 29,200, 21,900 | 1,550 / 1,950 | 2,600 | as 2022 |
| 2025 | p.35 | 900 | 450 | 1,350 | 15,750, 31,500, 23,625 | 1,600 / 2,000 | 2,700 | as 2022 |

X + A = M every year, so line 2 is the larger of earned income plus A and M,
and earned income X - 1, X and X + 1 gives M, M and M + 1.

## Rows to read with care

- **`form_8615_may_apply=yes`** (8 rows, interest one dollar over the Form
  8615 threshold): Form 8615 may apply, depending on age, support and a
  living parent, which the case does not fix. Tax and total tax are blank.
- **`joint_return_test_note` starting "CONFLICT"** (16 rows, joint returns
  with wages 3,000 plus interest 2,000): a married person who files jointly
  can be claimed only on a joint return filed only to claim a refund, which
  a return with tax is not. The rows are the worksheet's arithmetic, not a
  valid real return.
- **Married filing separately**: the spouse is assumed not to itemize.

## Sources

The final editions in the IRS prior-year archive
(`https://www.irs.gov/pub/irs-prior/`), retrieved 2026-12-25 between 03:11
and 03:15 UTC (2026-12-24 Pacific), each with its SHA-256 in the
derivation's `sources/retrieved.txt`:

- `i1040gi--YYYY.pdf` and `f1040--YYYY.pdf`, 2018-2025: the worksheet,
  Exception 1, the joint-return dependency text, the Tax Table and the
  standard deduction amounts.
- `i8615--YYYY.pdf`, 2018-2025: Who Must File (conditions 1-5 and the
  threshold).
- `f1040sse--2024.pdf`, `f1040sse--2025.pdf`, `i1040sse--2024.pdf`,
  `i1040sse--2025.pdf`: Schedule SE.
- `f8995--2024.pdf`, `f8995--2025.pdf`, `i8995--2024.pdf`, `i8995--2025.pdf`:
  the QBI deduction on the self-employment rows.
- `f1040s1a--2025.pdf`: the 2025 senior deduction.
