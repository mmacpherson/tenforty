# Mississippi Form 80-105 readings of the natural inputs, 2024 and 2025

Evidence kind: **Independent derivation**. DeepSeek-V4.1-Flash-1017 and
GLM-5.3-Flash, separately, in sandboxes holding only the official documents
below and the scenarios, with no repository and no tenforty output
(`cold-derive`, run `cold-ms-ms-no-surprises-2-20261218T211343Z`,
2026-12-18). They agree on 136 of 140 figures and on every line 13, 16 and
17 figure. Each figure was also derived by hand from the booklets before
tenforty was run; the hand values equal DeepSeek's in every cell. Reviewer:
Claude Opus 5.5.

The scenarios are in [task.md](ms-no-surprises-2024-2025/task.md); both
submissions are archived beside it. An earlier run the same day
(`cold-ms-ms-no-surprises-20261218T210224Z`) had only the two forms, not the
instruction booklets, because the booklets were not in the corpus; it was
stopped before it finished and is not evidence.

## Sources

| Document | URL | SHA-256 |
|---|---|---|
| 2024 Form 80-100 instructions (Rev. 10/24) | https://www.dor.ms.gov/sites/default/files/Forms/Individual/80100241.pdf | 35d4d7f235cbe22ad05d02ec95845c07b75af714912d8bebf18cc60397972cb7 |
| 2025 Form 80-100 instructions (Rev. 12/25) | https://www.dor.ms.gov/sites/default/files/tax-forms/individual/80100251%202.pdf | f0d2eb70d26f0934dba9d7dbceb21ee519d038061210f703c084cfcc85f85824 |
| 2024 Form 80-105 | https://www.dor.ms.gov/sites/default/files/tax-forms/individual/80105248.pdf | 10a2f6bf680cc196168a85d8917db8fab4c070c9eec1a009eb77efa2837ab834 |
| 2025 Form 80-105 | https://www.dor.ms.gov/sites/default/files/tax-forms/individual/80105258%201.pdf | 57fa91016bf72d1ad734b83528985d8ea0a85501e4a0dbf1f44db83c6827d4fa |

Retrieved 2026-12-18.

## Figures adopted

Inputs in tenforty terms (tests/ms_no_surprises_test.py): Social Security,
pensions, unemployment and gambling winnings go in `schedule_1_income`, with
the Mississippi-taxed part as `taxable_other_income`; other-state bond
interest is `taxable_exempt_interest`; box 16 is `state_wages`.

| Case | Year | line 38 | line 43 | line 47 | line 48 | line 13 | line 10 | line 12 | line 14 | line 15 | line 16 | line 17 |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| M1 | 2024 | 50000 | 3000 | 0 | 0 | 53000 | 0 | 6000 | 2300 | 6000 | 44700 | 1631 |
| M1 | 2025 | 50000 | 3000 | 0 | 0 | 53000 | 0 | 6000 | 2300 | 6000 | 44700 | 1527 |
| M2 | 2024 | 40000 | 0 | 3000 | 0 | 43000 | 1500 | 7500 | 2300 | 7500 | 33200 | 1090 |
| M2 | 2025 | 40000 | 0 | 3000 | 0 | 43000 | 1500 | 7500 | 2300 | 7500 | 33200 | 1021 |
| M3 | 2024 | 50000 | 0 | 0 | 0 | 50000 | 0 | 6000 | 2300 | 6000 | 41700 | 1490 |
| M3 | 2025 | 50000 | 0 | 0 | 0 | 50000 | 0 | 6000 | 2300 | 6000 | 41700 | 1395 |
| M4 | 2024 | 80000 | 0 | 0 | 0 | 80000 | 0 | 6000 | 13600 | 6000 | 60400 | 2369 |
| M4 | 2025 | 80000 | 0 | 0 | 0 | 80000 | 0 | 6000 | 13600 | 6000 | 60400 | 2218 |
| M5 | 2024 | 30000 | 0 | 0 | 1000 | 31000 | 0 | 6000 | 2300 | 6000 | 22700 | 597 |
| M5 | 2025 | 30000 | 0 | 0 | 1000 | 31000 | 0 | 6000 | 2300 | 6000 | 22700 | 559 |

## Disagreement and how it was settled

M1, both years: GLM put the $2,000 of Alabama bond interest on line 48
(Schedule N) and DeepSeek on line 43. The 2024 instructions, Line 43 (p. 11),
say: "Interest income from obligations of the U.S. Government, the State of
Mississippi and subdivisions thereof is exempt. Interest on obligations of
other countries, states, cities, or political subdivisions outside of
Mississippi is taxable." The rule sits under line 43, so line 43 is adopted;
the 2025 booklet has the same text. Lines 49 to 17 are the same either way.

## Hand check

Rules, the same in both booklets: Line 11 Single $6,000; standard deduction
Single $2,300 (p. 5); $1,500 per line 9 box, including age 65 (p. 6); tax 0%
on the first $10,000 and 4.7% (2024, p. 21) or 4.4% (2025, p. 22) on the
rest; whole dollars, 50 cents and over up.

- Line 38 is W-2 box 16 ("The amount shown on your Wage and Tax Statement
  (Form W-2) in the box 'State wages, tips, etc.'", Line 38).
- Line 46: "Social Security benefits, Railroad Retirement benefits, and
  retirement income from federal, state, and private retirement systems are
  exempt in total." Line 47: unemployment "is taxable for Mississippi income
  tax purposes."
- FAQ 7, "How do I report gambling winnings?": Mississippi casino winnings on a W-2G "are not
  included in Mississippi income"; non-Mississippi gambling goes on Schedule
  N.
- Line 14 and Schedule A: "State income taxes ... are not deductible on your
  itemized deductions schedule."

Arithmetic:

- M1: 50,000 + (1,000 + 2,000) = 53,000; less 2,300 and 6,000 = 44,700;
  34,700 x 4.7% = 1,630.90 -> 1,631; x 4.4% = 1,526.80 -> 1,527.
- M2: 40,000 + 3,000 = 43,000; exemptions 6,000 + 1,500 = 7,500; 33,200;
  23,200 x 4.7% = 1,090.40 -> 1,090; x 4.4% = 1,020.80 -> 1,021.
- M3: line 38 50,000 (box 16); 41,700; 31,700 x 4.7% = 1,489.90 -> 1,490;
  x 4.4% = 1,394.80 -> 1,395.
- M4: itemized 2,500 + 9,100 + 2,000 = 13,600 (state income tax 3,500 left
  out) > 2,300; 80,000 - 13,600 - 6,000 = 60,400; 50,400 x 4.7% = 2,368.80
  -> 2,369; x 4.4% = 2,217.60 -> 2,218.
- M5: 30,000 + 1,000 = 31,000; 22,700; 12,700 x 4.7% = 596.90 -> 597;
  x 4.4% = 558.80 -> 559.

The CHANGELOG example (Single, wages 50,000 and 2,000 of Alabama bond
interest, 2024) is M1 without the bank interest: 52,000 - 8,300 = 43,700;
33,700 x 4.7% = 1,583.90 -> 1,584.
