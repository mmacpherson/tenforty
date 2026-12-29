# Schedule R, credit for the elderly, federal 2024-2025

`cases.csv` and `published_examples.csv` are copied unchanged from an
independent derivation made on 2026-12-24 (sources retrieved 2026-12-25 UTC).
The deriving agent worked only from IRS publications: it read no tenforty code,
ran no tenforty backend and saw no tenforty output. It read the sibling
derivation in `tests/fixtures/retirement-income/` only for the 24 household
inputs of group A, and cross-checked its AGI, taxable income and tax for those
rows against it. Nothing in either file was produced or adjusted from tenforty.
The derivation's own check (`derive.py sources . --verify`) printed VERIFY OK:
86 quoted strings found on their stated pages, 57 thresholds and rates compared
with the source text, the 2023-2025 Tax Tables checked contiguous, 111 hand
values agreeing and 56 published-example lines reproduced. A one-cent tamper of
a hand value made it fail.

The only change is line endings: the derivation wrote CRLF, and the repository
stores every text file with LF (`.gitattributes`). Every byte between line
endings is the derivation's.

| File | Source SHA-256 (CRLF) | SHA-256 here (LF) |
|---|---|---|
| `cases.csv` | `90101309d24729bf20b28681d767fa4541c3c0bebaebba32b3d340c1fc6c91f2` | `e6554899342e6c7734c61fc9a7a1f1eaf5910c6254cba3e9fdc4e6522a9258d7` |
| `published_examples.csv` | `7f2577b0f1b0b92d3116c689b14971e24a9a4c710459ee4de919af91e99b1253` | `33500573f270caf64be817619a8486c101f144e1ba655024fe997938ebf30dc2` |

## What the rows are

`cases.csv` has 342 rows (175 for 2024, 167 for 2025), each one return with
Schedule R lines 10 to 22, the Credit Limit Worksheet and the Form 1040 lines
they read:

| Group | Rows | What |
|---|---|---|
| `A_sibling_possible` | 24 | the 24 retirement-income returns (IRA or pension 10,000, no Social Security) where Table 1 does not rule the credit out; all have tax 0 and credit 0 |
| `B_agi_limit`, `B_nontaxable_limit`, `B_line15_threshold` | 108 | each status and year at the Table 1 AGI limit, the nontaxable limit and the line 15 amount, at the limit and one dollar either side |
| `C_tax_limit`, `C_tax_zero`, `C_line18_other_tax`, `C_ss_partly_taxable` | 16 | the 2024 Single window where the credit is positive, its 2025 counterpart (tax 0), Schedule 2 line 3 tax of 300 on a joint return, a 20 foreign tax credit, and partly taxable Social Security |
| `D_grid` | 192 | 6 statuses x 2 years x pension 6,000 / 10,000 / 14,000 / 17,000 x Social Security 0 / 2,000 / 4,000 / 6,000 |
| `E_disability` | 2 | the under-65 disability route (boxes 2 and 6) |

Boxes: Single, head of household and qualifying surviving spouse take box 1;
married filing jointly takes box 3 (both 65 or older) or box 7 (one 65 or
older, the other under 65 and not disabled); married filing separately takes
box 8 (lived apart from the spouse all year).

`published_examples.csv` has 56 lines from the Schedule R instructions'
Examples 1 and 2 (2024 and 2025) and Pub. 524 (2023)'s five-step example and
Examples 1 and 2.

## Evidence kinds

- **Published worked example**: every line of `published_examples.csv`, from
  the Instructions for Schedule R (2024, Dec 18, 2024; 2025, Nov 14, 2025),
  <https://www.irs.gov/pub/irs-prior/i1040sr--2024.pdf>,
  <https://www.irs.gov/pub/irs-prior/i1040sr--2025.pdf>, and Pub. 524 (2023, the
  last revision), <https://www.irs.gov/pub/irs-pdf/p524.pdf>.
- **Independent derivation**: every row of `cases.csv`, from Schedule R Part
  III (2024, 2025), its instructions' Table 1, line 13a rule and Credit Limit
  Worksheet, the Form 1040 instructions' standard deduction chart and Tax Table,
  and Schedule 1-A (2025). Each row's `source_note` names its sources.
- **Published table row**: each row's tax is the Tax Table row containing its
  taxable income, in the filing status column.

## Rounding and tolerance

The derivation keeps cents on every line: lines 17 and 20 can end in half cents
or less (0.075), and nothing on Schedule R requires whole dollars. tenforty's
tests check every line to the cent (tolerance 0.005).

The published examples round to whole dollars where the IRS printed them so:
the 2025 Example 1 prints lines 20 and 22 as $8 for 7.50. Those two lines are
checked at the tolerance whole-dollar rounding implies, half a dollar
(|computed - published| <= 0.50); every other published line is a whole
number and is checked to the cent. Every example takes the disability route
or is a 2023 return, which tenforty's graph does not compute, so the test is
synthetic age-route arithmetic on a return with the same line 10 and line 15
amounts and the example's published AGI, checked at the published
checkpoints. Of the 56 rows, the six line 11 rows are not computed, line 13c
(entered as nontaxable Social Security) and line 21 (entered as Schedule 2
tax) are supplied, and the five-step example's "-0-" line 19 stop is checked
by sign; the rest are graph outputs compared with the published figure.

## Rows tenforty does not compute

- The 2 `E_disability` rows: the under-65 disability route (Schedule R boxes 2,
  4, 5, 6 and 9) needs facts no input carries (retired on permanent and total
  disability, a physician's statement, taxable disability income). It is listed
  in the guide and coverage as out of scope.
- Line 13b is always 0: no input carries nontaxable veterans' or other
  non-Internal Revenue Code pensions. Every row here has line 13b = 0.
- The 2 `C_line18_other_tax` rows and the foreign tax credit row
  (`C-2024-S-pen17000-ftc20`) give Schedule 2 line 3 and Schedule 3 line 1
  amounts no public input carries; the test sets those graph input lines
  directly and checks the rest of the return.
