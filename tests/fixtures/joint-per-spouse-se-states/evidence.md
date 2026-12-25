# PA-40 line 4 and MA Form 1 line 11 with a business per spouse, 2024 and 2025

Evidence kind: **independent derivation**. 54 rows (22 Pennsylvania, 32
Massachusetts; half per year) were derived from the official state and IRS
documents without access to tenforty code or output, and checked against 149
hand-worked values, including every PA row's line 4 and every MA row's lines
11a and 11b. The derivation was delivered on 2026-12-25 (sources retrieved the
same day, UTC) with its sources, script and hand checks; this directory carries
`cases.csv` cell for cell as delivered. Only the line endings changed, from
CRLF to LF, under the repository's `.gitattributes` (`* text=auto eol=lf`). As
delivered the file's SHA-256 was
`2f72e21cca9e86e2f4176db53c52e99b0fa2b7c0de5efe9d4cf2bdc2fb142a40`; with LF
endings it is
`faa14288e20abb417a94dc38478ec9db1f65c042a22bccfff37a313cdd908884`.

## Sources

- [2024](https://www.pa.gov/content/dam/copapwp-pagov/en/revenue/documents/formsandpublications/formsforindividuals/pit/documents/2024/2024_pa-40in.pdf)
  and [2025](https://www.pa.gov/content/dam/copapwp-pagov/en/revenue/documents/formsandpublications/formsforindividuals/pit/documents/2025/2025_pa-40in.pdf)
  PA-40 instructions, p.15 "Reporting Net Income, Gains, and Losses
  on Lines 4, 5, and 6 Only" (rules 1-3), p.4 (whole dollars), p.20 (line 9:
  positive amounts only), p.21 (line 12: 3.07%); 61 Pa. Code 115.5(d); DFO-02
  (EX) 12-25 pp.15 and 41, as corroboration.
- MA Form 1 instructions, [2024](https://www.mass.gov/doc/2024-form-1-instructions/download)
  and [2025](https://www.mass.gov/doc/2025-form-1-instructions/download), 2024 PDF p.10 and 2025 PDF pp.11-12, line 11: each
  spouse's own Social Security and Medicare withheld plus their own
  self-employment tax, "not more than $2,000 each"; "Payment amounts may not
  be combined or transferred from one spouse to the other". Whole-dollar
  method: 2024 PDF p.8, 2025 PDF pp.9-10.
- IRS Schedule SE and instructions, 2024 and 2025 (each spouse's own
  schedule); IRS Pub. 15 (6.2% and 1.45%).

## Conventions

- PA: each spouse's PA Schedule C is rounded to whole dollars, half up, before
  line 4 adds them (row p10 gives 100,001; the round-on-total reading, 100,000,
  is in the `alt_*` columns). One spouse's loss never offsets the other's
  profit; two losses add, with the loss oval. Line 12 is rounded to whole
  dollars; Tax Forgiveness is not computed, so line 12 is tax before it.
- MA: each line adds W-2 Social Security (6.2% of box 3), Medicare (1.45% of
  box 5) and the unrounded Schedule SE line 12 to the penny, then rounds and
  caps at $2,000. Box 1 = box 3 = box 5 in every row. Rows marked
  `ALTERNATIVES_PERMITTED` also list round-first and federal whole-dollar
  values the forms allow.
- No railroad or public retirement contributions, optional methods, farm
  income or Additional Medicare Tax withholding; residents all year.

## How the tests compare

`tests/joint_per_spouse_se_states_test.py` evaluates every row on the graph:
PA line 4 (`pa_40_L4Net`), line 9, line 11 and line 12, public taxable income,
and public tax bounded by line 12; MA lines 11a, 11b and 11. Figures are whole
dollars and the graph is exact, so the bound is 1e-8 dollars. Every row,
including the alternative-permitted ones, matches the primary value: the graph
rounds each PA schedule before adding and adds each MA line to the penny before
rounding once.
