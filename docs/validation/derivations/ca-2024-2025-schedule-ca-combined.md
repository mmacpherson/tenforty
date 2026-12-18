# California Form 540, 2024 and 2025: Schedule CA columns with the state facts

Evidence kind: **Independent derivation.** Derived 2026-12-18 from official FTB
and IRS documents only, with no repository access and no tax software output.
Two open-weight models ran it cold on the same task and sources: DeepSeek V4.1
Flash 1017 (primary record) and GLM-5.3 Flash. Run id
`cold-ca-ca-columns-combined-20261218T155532Z`. They agree on all 34 figures.
The verbatim task, source index and both submissions are archived in
[`ca-2024-2025-schedule-ca-combined/`](ca-2024-2025-schedule-ca-combined/).

Each case mixes Schedule CA (540) Part I entries that tenforty makes from its
own inputs (`taxable_exempt_interest`, the exempt part of `schedule_1_income`,
`state_wages`) with entries only `income_subtractions` and `income_additions`
can carry. The models report the full line 27 totals; the facts take those
totals less tenforty's own entries, so a correct result shows nothing is
counted twice.

## Figures and hand check

Rules quoted from the Schedule CA (540) instructions (2024 and 2025, Part I):
line 7 unemployment, "Enter on line 7, column B"; Section B line 1, "California
does not tax the state income tax refund. Enter in column B"; line 2, U.S.
Treasury and savings bond interest in column B and non-California state bonds
in column C; line 8b, California lottery winnings in column B; line 1h, "Enter
the amount of any employer HSA contribution ... box 12, code W on line 1h,
column C"; line 8z, a section 529 rollover to a Roth IRA excluded federally in
column C.

| Case | Year | Status | Col B entries | Col C entries | Line 17 | Line 18 | Line 19 | Line 31 | Line 32 | Line 64 |
| --- | --- | --- | --- | --- | ---: | ---: | ---: | ---: | ---: | ---: |
| C1 | 2025 | Single | unemployment 2,000; CA lottery 3,000; Treasury interest 1,500 = 6,500 | Oregon bonds 1,000; 529 rollover 5,000 = 6,000 | 86,000 | 5,706 | 80,294 | 3,907 | 153 | 3,754 |
| C2 | 2024 | MFJ, 2 dependents | CA refund 900; savings bond interest 2,000 = 2,900 | HSA 4,000 | 144,000 | 11,080 | 132,920 | 5,554 | 1,220 | 4,334 |

Rechecked by hand before tenforty was run:

- C1: federal AGI 80,000 + 2,000 + 3,000 + 1,500 = 86,500; line 17 = 86,500 -
  6,500 + 6,000 = 86,000; line 19 = 86,000 - 5,706 = 80,294; 2025 Tax Table row
  80,251-80,350, single column, 3,907 (tests/fixtures/ca_tax_table/); less the
  $153 personal credit, 3,754.
- C2: federal AGI 140,000 + 900 + 2,000 = 142,900; line 17 = 142,900 - 2,900 +
  4,000 = 144,000; line 19 = 144,000 - 11,080 = 132,920; 2024 Schedule Y,
  3,859.04 + 8% of (132,920 - 111,732) = 5,554.08, so 5,554; less 2 x 149 + 2
  x 461 = 1,220, 4,334.

## In tenforty inputs

- C1: `w2_income=80_000`, `schedule_1_income=5_000` (unemployment and lottery)
  with `taxable_other_income=0`, `taxable_interest=1_500`,
  `tax_exempt_interest=1_000` with `taxable_exempt_interest=1_000`,
  `income_subtractions=1_500` (6,500 less the 5,000 tenforty subtracts),
  `income_additions=5_000` (6,000 less the 1,000 tenforty adds).
- C2: `w2_income=140_000`, `state_wages=144_000`, `schedule_1_income=900` with
  `taxable_other_income=0`, `taxable_interest=2_000`, `num_dependents=2`,
  `income_subtractions=2_000` (2,900 less 900), `income_additions=0` (4,000
  less the 4,000 tenforty adds from box 16).
