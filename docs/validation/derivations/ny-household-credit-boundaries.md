# New York household credit at each row ceiling, 2024 and 2025

Evidence kind: **independent derivation** from published table rows. Derived
by hand from the sources below by a Claude Code agent session on 2026-12-24
(tenforty-32q9), before either backend was run at any ceiling other than
Single $20,000 and $25,000, whose backend values were already known from the
parity failure that opened the issue. Used by
`tests/ny_household_credit_test.py` (graph, whole returns) and
`tests/parity/backend_parity_test.py` (OTS strict xfails).

## Sources

Retrieved 2026-12-24 (UTC) with `curl -A curl/8`.

| Document | URL | SHA-256 |
|---|---|---|
| IT-201-I 2024 | https://www.tax.ny.gov/pdf/2024/inc/it201i_2024.pdf | `19113ba3858ed5e8716ef037f375f146688ef805f9b5fdca1290670725927fbe` |
| IT-201-I 2025 | https://www.tax.ny.gov/pdf/2025/inc/it201i_2025.pdf | `29489d6eed7529bc1388e57a5bf0814e6e6d94d02288c5c83a377d21e3773f72` |
| IT-201 2024 | https://www.tax.ny.gov/pdf/2024/inc/it201_2024_fill_in.pdf | `dc1562c7b4ddbf40272f33a5cc1b895ace421f389e21027883bdb65c83513f6e` |
| IT-201 2025 | https://www.tax.ny.gov/pdf/2025/inc/it201_2025_fill_in.pdf | `cfe63039ffa4374f5fff67b7d2b37c5bdb802211fac55c69386e8f15c20d3e08` |
| NYS tax table 2024 | https://www.tax.ny.gov/pit/file/tax-tables/it201i-2024.htm | `7992fc2c7031ca99d5179e22051893ec98dd9050a4fedf22976b0c5259f97b54` |
| NYS tax table 2025 | https://www.tax.ny.gov/pit/file/tax-tables/it201i-2025.htm | `63ca2d178ed4ec912a77fd24c312b9fecc650dc2dc5e5abffabd88bdff2569cd` |

The tax table rows used below also match `tests/fixtures/ny_tax_table/`
(retrieved 2026-12-16).

For OTS's earlier years the same household credit rows were confirmed in the
IT-201-I for 2018-2021 (`https://www.tax.ny.gov/pdf/<year>/inc/it201i_<year>.pdf`),
2022 (`https://www.tax.ny.gov/pdf/2022/printable-pdfs/inc/it201i-2022.pdf`) and
2023 (`https://www.tax.ny.gov/forms/html-instructions/2023/it/it201i-2023.htm`).

## Rules

- **Household credit** (IT-201-I p. 12, 2024 and 2025 alike). Table 1,
  "Filing status ① only (Single)": "If your federal adjusted gross income (see
  Note 1) is over: but not over ... enter on Form IT-201, line 40:" with rows
  ($ (see Note 2) to $5,000, $75), (5,000-6,000, 60), (6,000-7,000, 50),
  (7,000-20,000, 45), (20,000-25,000, 40), (25,000-28,000, 20), and "28,000 No
  credit is allowed". Table 2, "Filing status ②, ④ and ⑤", and table 3,
  "Filing status ③ only (Married filing separate return)", use the same "Over
  / but not over" columns with ceilings $5,000, $6,000, $7,000, $20,000,
  $22,000, $25,000, $28,000 and $32,000, and a column for the number of
  dependents "plus one for you (and one for your spouse if Married filing
  joint return)" (table 3: "from both returns ... plus one for you and one for
  your spouse"). Federal AGI equal to a ceiling is "not over" it, so it takes
  that row.
- **Federal AGI** (p. 13, Note 1): "For most taxpayers, federal adjusted gross
  income is the amount from Form IT-201, line 19", less Build America Bond
  interest under code A6 (none here). Note 4 (table 3) totals both returns;
  the spouse here has $0 federal AGI and no dependents.
- **Standard deduction** (p. 11): Single (item C No) and separate $8,000;
  joint and qualifying surviving spouse $16,050; head of household $11,200.
  Line 36: $1,000 per dependent.
- **Line 39** (p. 12): New York AGI of $107,650 or less and line 38 under
  $65,000: the NYS tax table, $50 rows "At least / But less than".
- **Lines 44 and 46** (Form IT-201): line 44 is line 39 less line 43 ("if line
  43 is more than line 39, leave blank" in 2024, "enter 0" in 2025); line 46
  adds line 45 (0 here).

W-2-only returns: federal AGI equals wages. The low ceilings use 414(h)
contributions (line 21), which New York adds to its AGI but federal AGI leaves
out, so the row is chosen by wages alone.

## Arithmetic

Household size: 1 Single; 2 joint (you and spouse); 2 head of household and
qualifying surviving spouse (you and one dependent); 2 separate (you and
spouse). Tax table column: Single or separate; joint or qualifying surviving
spouse; head of household.

| Status | Deps | Wages | 414(h) | Line 38 | Tax table row | Line 39 | Table, column | Line 40 | Line 46 |
|---|---|---|---|---|---|---|---|---|---|
| Single | 0 | 20,000 | 0 | 12,000 | 12,000-12,050 | 501 | 1 | 45 | 456 |
| Single | 0 | 25,000 | 0 | 17,000 | 17,000-17,050 | 772 | 1 | 40 | 732 |
| Single | 0 | 28,000 | 0 | 20,000 | 20,000-20,050 | 937 | 1 | 20 | 917 |
| Joint | 0 | 20,000 | 0 | 3,950 | 3,950-4,000 | 159 | 2, col 2 | 75 | 84 |
| Joint | 0 | 22,000 | 0 | 5,950 | 5,950-6,000 | 239 | 2, col 2 | 70 | 169 |
| Joint | 0 | 25,000 | 0 | 8,950 | 8,950-9,000 | 359 | 2, col 2 | 60 | 299 |
| Joint | 0 | 28,000 | 0 | 11,950 | 11,950-12,000 | 479 | 2, col 2 | 45 | 434 |
| Joint | 0 | 32,000 | 0 | 15,950 | 15,950-16,000 | 639 | 2, col 2 | 25 | 614 |
| Head of household | 1 | 20,000 | 0 | 7,800 | 7,800-7,850 | 313 | 2, col 2 | 75 | 238 |
| Head of household | 1 | 22,000 | 0 | 9,800 | 9,800-9,850 | 393 | 2, col 2 | 70 | 323 |
| Head of household | 1 | 25,000 | 0 | 12,800 | 12,800-12,850 | 513 | 2, col 2 | 60 | 453 |
| Head of household | 1 | 28,000 | 0 | 15,800 | 15,800-15,850 | 648 | 2, col 2 | 45 | 603 |
| Head of household | 1 | 32,000 | 0 | 19,800 | 19,800-19,850 | 844 | 2, col 2 | 25 | 819 |
| Qualifying surviving spouse | 1 | 20,000 | 0 | 2,950 | 2,950-3,000 | 119 | 2, col 2 | 75 | 44 |
| Qualifying surviving spouse | 1 | 22,000 | 0 | 4,950 | 4,950-5,000 | 199 | 2, col 2 | 70 | 129 |
| Qualifying surviving spouse | 1 | 25,000 | 0 | 7,950 | 7,950-8,000 | 319 | 2, col 2 | 60 | 259 |
| Qualifying surviving spouse | 1 | 28,000 | 0 | 10,950 | 10,950-11,000 | 439 | 2, col 2 | 45 | 394 |
| Qualifying surviving spouse | 1 | 32,000 | 0 | 14,950 | 14,950-15,000 | 599 | 2, col 2 | 25 | 574 |
| Separate | 0 | 20,000 | 0 | 12,000 | 12,000-12,050 | 501 | 3, col 2 | 38 | 463 |
| Separate | 0 | 22,000 | 0 | 14,000 | 14,000-14,050 | 607 | 3, col 2 | 35 | 572 |
| Separate | 0 | 25,000 | 0 | 17,000 | 17,000-17,050 | 772 | 3, col 2 | 30 | 742 |
| Separate | 0 | 28,000 | 0 | 20,000 | 20,000-20,050 | 937 | 3, col 2 | 23 | 914 |
| Separate | 0 | 32,000 | 0 | 24,000 | 24,000-24,050 | 1,157 | 3, col 2 | 13 | 1,144 |
| Single | 0 | 5,000 | 10,000 | 7,000 | 7,000-7,050 | 281 | 1 | 75 | 206 |
| Single | 0 | 6,000 | 10,000 | 8,000 | 8,000-8,050 | 321 | 1 | 60 | 261 |
| Single | 0 | 7,000 | 10,000 | 9,000 | 9,000-9,050 | 364 | 1 | 50 | 314 |
| Joint | 0 | 5,000 | 20,000 | 8,950 | 8,950-9,000 | 359 | 2, col 2 | 105 | 254 |
| Joint | 0 | 6,000 | 20,000 | 9,950 | 9,950-10,000 | 399 | 2, col 2 | 90 | 309 |
| Joint | 0 | 7,000 | 20,000 | 10,950 | 10,950-11,000 | 439 | 2, col 2 | 80 | 359 |
| Separate | 0 | 5,000 | 10,000 | 7,000 | 7,000-7,050 | 281 | 3, col 2 | 53 | 228 |
| Separate | 0 | 6,000 | 10,000 | 8,000 | 8,000-8,050 | 321 | 3, col 2 | 45 | 276 |
| Separate | 0 | 7,000 | 10,000 | 9,000 | 9,000-9,050 | 364 | 3, col 2 | 40 | 324 |

The 2024 and 2025 tax tables give the same amounts on every row used here,
and the household credit pages are identical, so each row holds for both
years. Rounding: the tax table rows are whole dollars as printed; the credits
are printed whole dollars (table 3, Note 5: "The credit amounts have been
rounded"); no other rounding enters.

Row checks against the 2025 rate schedule (p. 33), at the row midpoint and
rounded half up: Single $20,025: $600 + 5.5% x $6,125 = $936.88, so $937;
separate $24,025: $600 + 5.5% x $10,125 = $1,156.88, so $1,157; joint
$15,975: 4% = $639; head of household $19,825: $730 + 5.25% x $2,175 =
$844.19, so $844.
