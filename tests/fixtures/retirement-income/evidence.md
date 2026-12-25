# Retirement income, federal 2024-2025

`cases.csv` and `published_examples.csv` are copied unchanged from an
independent derivation made on 2026-12-24 (sources retrieved 2026-12-25 UTC).
The deriving agent worked only from IRS publications: it read no tenforty code,
ran no tenforty backend and saw no tenforty output. Nothing in either file was
produced or adjusted from tenforty. The derivation's own check
(`derive.py sources . --verify`) printed VERIFY OK: 172 quoted source strings
found on their stated pages, all 2,062 Tax Table rows per year checked against
the Rev. Proc. rate tables, the Tax Computation Worksheet checked at 7 points
per status, the 8 Pub. 915 worked examples reproduced line by line, and 140 hand
values agreeing. A one-cent tamper of a hand value made it fail.

The only change is line endings: the derivation wrote CRLF, and the repository
stores every text file with LF (`.gitattributes`). Every byte between line
endings is the derivation's.

| File | Source SHA-256 (CRLF) | SHA-256 here (LF) |
|---|---|---|
| `cases.csv` | `b1477a90b77b0a396f0a43d7622865be41eae999747e7f278d0b697450596e51` | `82017301eb1ac320adfe9f05d19abff0c9fd71bb6622e0b3c5bf1dd9f4098273` |
| `published_examples.csv` | `b0f3174120852ebe9871a1b8ba2f0a7e0fa2458d3b52c8a9a58b68b5719e54ed` | `c24c9c963d3877f955bc5ae98092e8afb1e03231724c74bb743d522305a111f0` |

## What the rows are

`cases.csv` has 864 rows, 432 per year. Each row is one federal return whose
income is some mix of W-2 wages, Social Security benefits (Form SSA-1099 box 5),
traditional IRA and pension distributions (Form 1099-R box 1 and the taxable
amount), unemployment compensation (Form 1099-G box 1) and tax-exempt interest,
for every filing status. Married filing separately appears twice: `MFSA`, the
filer lived apart from the spouse all year, and `MFSW`, the filer lived with the
spouse at some time in the year. Every row carries each Social Security Benefits
Worksheet line (`SSWS_L1` to `SSWS_L18`), Form 1040 lines 6b, 9, 11, 12, 15 and
16, the 2025 Schedule 1-A senior deduction lines, and total tax (`L24`).

The rows have no adjustments (worksheet line 6 = 0), no itemizing, no
dependents, no credits and no other taxes. Every recipient is over 59 1/2, so no
distribution is early. 65 or older means born before January 2, 1960 (2024) or
January 2, 1961 (2025); nobody is blind.

`published_examples.csv` is Pub. 915 Worksheet 1, Examples 1 to 4, for 2024 and
for 2025, as published. Pub. 915's worksheet has an extra exclusions line 5, so
its line numbers run one higher than the Form 1040 worksheet from line 5 on.

## Evidence kinds

- **Published worked example**: `published_examples.csv`, Pub. 915 (Nov 22,
  2024 and Nov 18, 2025 revisions), Worksheet 1, Examples 1-4 each year.
  <https://www.irs.gov/pub/irs-prior/p915--2024.pdf>,
  <https://www.irs.gov/pub/irs-prior/p915--2025.pdf>.
- **Independent derivation**: every row of `cases.csv`, from the Social Security
  Benefits Worksheet (Form 1040 instructions 2024 p.32, 2025 p.32), the standard
  deduction chart for people born before January 2, 1960 / 1961 (2024 p.34,
  2025 p.35), Schedule 1-A Part V (2025), and the Tax Table (2024 pp.64-75, 2025
  pp.68-79) or the Tax Computation Worksheet at $100,000 or more. Each row's
  `source_note` names its sources.
- **Published table row**: each row's tax is the Tax Table row containing its
  taxable income, in the filing status column (qualifying surviving spouse uses
  the married filing jointly column).

## Rounding and tolerance

The derivation keeps exact cents on every worksheet line, line 6b, AGI,
Schedule 1-A lines 34-35 and taxable income: the instructions make whole-dollar
rounding optional and no line here requires it. tenforty's tests therefore
check every worksheet line, line 6b, AGI and taxable income to the cent
(tolerance 0.005), and total tax to the cent as well: the Tax Table gives whole
dollars, and the Tax Computation Worksheet's cents are kept by both sides.

## Rows tenforty refuses

None of the 864 rows is outside what tenforty computes. Married filing
separately rows pass `lived_with_spouse` (False for `MFSA`, True for `MFSW`).
The OTS reference (2024-2025, tests only) refuses the 64 `MFSW` rows with
Social Security benefits: OTS has no input for a separate filer who lived with
the spouse and uses the $25,000 base amount for every separate return (upstream
OTS report 30).
